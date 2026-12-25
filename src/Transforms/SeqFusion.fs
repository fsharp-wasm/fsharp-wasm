/// Eager consumption of seq pipelines — list / array comprehensions, `[a .. b]`, `Seq.toList (Seq.collect …)`.
///
/// Fable emits these as a lazy `Seq.delay (fun () -> Seq.collect … (rangeDouble …))` chain.  Nothing here builds an
/// IEnumerator: the producer tree is walked once and every element is PUSHED into the consumer's `yieldTo`, so the
/// whole pipeline becomes plain loops (no closures, no allocation besides the result).  A shape that is not
/// understood returns None and the caller reports it as before — fusion never guesses.
module WasmGc.Transforms.SeqFusion

open Fable
open Fable.AST
open Fable.AST.Fable
open WasmGc.Core.AST
open WasmGc.Runtime.Types
open WasmGc.Builder.Core
open WasmGc.Runtime.Runtime
open WasmGc.Runtime.LoopHelpers
open WasmGc.Runtime.LoopPrimitives

open WasmGc.Patterns.ListShape
open WasmGc.Patterns.ListPatterns
open WasmGc.Patterns.ArrayOps

open WasmGc.Util.FableQuery

/// element → statement (void) that consumes it
type private Yield = WExpr -> WExpr

let rec private strip (e: Fable.Expr) = match e with TypeCast(inner, _) -> strip inner | _ -> e

/// A call into one of the collection modules: (module, selector, args).
let private (|StreamCall|_|) (e: Fable.Expr) =
    match e with
    | Call(Import(({ Selector = sel; Path = path } as import), _, _), info, _, _) when not (isHostImport import) ->
        (match System.IO.Path.GetFileNameWithoutExtension path with
         | "Seq" | "List" | "Array" as stem -> Some(stem, sel, info.Args)
         | _ -> None)
    | _ -> None

let private (|SeqCall|_|) (e: Fable.Expr) =
    match e with
    | StreamCall("Seq", sel, args) -> Some(sel, args)
    | _ -> None

/// Effect-free expressions (conservative).  `List.map f (List.filter g xs)` is strict: all of `g` runs before any
/// of `f`.  Interleaving them per element, which fusion does, is only unobservable when both are pure.
let rec private isPure (e: Fable.Expr) : bool =
    match e with
    | Value((NumberConstant _ | StringConstant _ | BoolConstant _ | CharConstant _ | UnitConstant | ValueKind.Null _), _) -> true
    | Value(NewTuple(values, _), _) -> List.forall isPure values
    | IdentExpr i -> not i.IsMutable
    | TypeCast(inner, _) -> isPure inner
    | Operation(Binary(_, a, b), _, _, _) | Operation(Logical(_, a, b), _, _, _) -> isPure a && isPure b
    | Operation(Unary(_, a), _, _, _) -> isPure a
    | Get(inner, (TupleIndex _ | FieldGet _), _, _) -> isPure inner
    | IfThenElse(c, t, el, _) -> isPure c && isPure t && isPure el
    | Let(_, value, body) -> isPure value && isPure body
    | _ -> false

/// `a .. b`, `a .. s .. b` (`rangeDouble` covers every integral type up to 32 bits and the floats; the 64-bit integers and
/// chars have their own) as (start, step, stop); `rangeChar` has no step, so it counts by one.
let private (|RangeCall|_|) (e: Fable.Expr) =
    match e with
    | Call(Import({ Selector = sel; Path = path }, _, _), info, _, _) when path.EndsWith "Range.fs" ->
        (match sel, info.Args with
         | ("rangeDouble" | "rangeInt64" | "rangeUInt64"), [ start; step; stop ] -> Some(start, step, stop)
         | "rangeChar", [ start; stop ] -> Some(start, Value(NumberConstant(NumberValue.Int32 1, NumberInfo.Empty), None), stop)
         | _ -> None)
    | _ -> None

/// A shape `fuse` starts from (as opposed to a plain list / array, which other handlers already convert directly).
let private isProducer (e: Fable.Expr) =
    match strip e with
    | SeqCall _ | RangeCall _ -> true
    | StreamCall(_, ("map" | "filter" | "where"), [ UnaryLambda _; _ ]) -> true      // a stage of a chain
    | _ -> false

/// The element type of a `seq<'T>` (what a parameter or a result says): a seq is a strict list at run time.
let private seqElemType (t: Fable.Type) : Fable.Type option =
    match t with
    | Type.DeclaredType(ent, [ e ]) when ent.FullName = "System.Collections.Generic.IEnumerable`1" -> Some e
    | _ -> None

/// What a collection holds: a list, an array, a ResizeArray or a seq.
let private elementType (t: Fable.Type) : Fable.Type option =
    match t with
    | Type.List e | Type.Array(e, _) -> Some e
    | _ -> seqElemType t

/// `concat src` is `collect id src`: every inner collection is walked by what it is (a list, an array, a ResizeArray), not taken for a list.
let private concatAsCollect (src: Fable.Expr) (t: Fable.Type) : Fable.Expr option =
    elementType src.Type
    |> Option.map (fun inner ->
        let x : Fable.Ident = { Name = freshName (); Type = inner; IsMutable = false; IsThisArgument = false; IsCompilerGenerated = true; IsInlineIfLambda = false; Range = None }
        Call(Import({ Selector = "collect"; Path = "./Seq.fs"; Kind = LibraryImport(LibraryImportInfo.Create()) }, Any, None),
             CallInfo.Create(args = [ Lambda(x, IdentExpr x, None); src ]), t, None))

/// How the elements of a range are counted.  `Narrow`: fits an i32, counted in i64 so that a limit at the end of the type cannot
/// wrap around.  `Wide`: a 64-bit integer, which has no wider type to count in, so the trip count is computed up front, unsigned,
/// as .NET does.  `Real`: a float, advanced by repeated addition.  `signed` is whether the values and the step are.
type private RangeKind =
    | Narrow of signed: bool
    | Wide of signed: bool
    | Real of WType

let private rangeKind (t: Fable.Type) : RangeKind option =
    match t with
    | Type.Char -> Some(Narrow true)
    | Type.Number(NumberKind.UInt32, _) -> Some(Narrow false)
    | Type.Number((NumberKind.Int8 | NumberKind.UInt8 | NumberKind.Int16 | NumberKind.UInt16 | NumberKind.Int32), _) -> Some(Narrow true)
    | Type.Number(NumberKind.Int64, _) -> Some(Wide true)
    | Type.Number(NumberKind.UInt64, _) -> Some(Wide false)
    | Type.Number(NumberKind.Float32, _) -> Some(Real WType.F32)
    | Type.Number(NumberKind.Float64, _) -> Some(Real WType.F64)
    | _ -> None

/// A range the loop can walk: both ends are numbers of one kind. An end the backend cannot translate has no such type; the
/// ordinary call reports it, and taking the range here again from there would never end.
let private (|LoopRange|_|) (e: Fable.Expr) =
    match e with
    | RangeCall(start, step, stop) ->
        match rangeKind start.Type with
        | Some kind when rangeKind stop.Type = Some kind -> Some(kind, start, step, stop)
        | _ -> None
    | _ -> None

let private i64Const (n: int64) = WExpr.Const(WConst.I64 n)
let private cmp op a b = WExpr.Compare(op, a, b)
let private bin64 op a b = WExpr.Binary(op, a, b, WType.I64)

/// Does the step run up (Some true), down (Some false), or is that known only at run time (None)?  An unsigned step never runs down.
let private direction (signed: bool) (step: Fable.Expr) =
    match signed, step with
    | false, _ -> Some true
    | _, FloatLit f -> Some(f > 0.0)
    | _ -> None

/// `step = 0` raises ArgumentException in .NET.
let private rejectZeroStep (work: WType) (stp: WExpr) = wasmWhen (cmp WCompareOp.Eq stp (makeNumericZero work)) (raiseNet Net.Argument)

/// Counted in the type `work` (i64 for the narrow integers, the float type itself for the floats): the loop variable is moved in and out of it.
let private counted (transform: TransformFn) (ctx: Ctx) (yieldTo: Yield) signed (work: WType) (enter: WExpr -> WExpr) (leave: WExpr -> WExpr) start step stop : WExpr =
    let direction = direction signed step
    wasm {
        let! i = mutTy work (enter (transform ctx start))
        let! stp = enter (transform ctx step)
        let! lim = enter (transform ctx stop)
        do! rejectZeroStep work stp
        let le = cmp WCompareOp.LeS i.Val lim
        let ge = cmp WCompareOp.GeS i.Val lim
        let guard =
            match direction with
            | Some true -> le
            | Some false -> ge
            | None -> wasmIf (cmp WCompareOp.GtS stp (makeNumericZero work)) le ge
        while! guard do
            do! yieldTo (leave i.Val)
            do! i.Set(WExpr.Binary(WBinaryOp.Add, i.Val, stp, work))
    }

/// A 64-bit integer range: `(stop - start) / |step|` more elements follow the first, counted in an unsigned i64 so the difference
/// of the extremes (and `Int64.MinValue` as a step) cannot overflow; the loop variable itself never leaves [start, stop].
let private wide (transform: TransformFn) (ctx: Ctx) (yieldTo: Yield) signed start step stop : WExpr =
    let direction = direction signed step
    wasm {
        let! first = transform ctx start
        let! stp = transform ctx step
        let! lim = transform ctx stop
        do! rejectZeroStep WType.I64 stp
        let pick up down =
            match direction with
            | Some true -> up
            | Some false -> down
            | None -> wasmIf (cmp WCompareOp.GtS stp (i64Const 0L)) up down
        let inRange = pick (cmp (if signed then WCompareOp.LeS else WCompareOp.LeU) first lim) (cmp WCompareOp.GeS first lim)
        let distance = pick (bin64 WBinaryOp.Sub lim first) (bin64 WBinaryOp.Sub first lim)
        let size = pick stp (bin64 WBinaryOp.Sub (i64Const 0L) stp)
        let! more = mutTy WType.I32 inRange
        let! left = mutTy WType.I64 (bin64 WBinaryOp.DivU distance size)
        let! v = mutTy WType.I64 first
        while! more.Val do
            do! yieldTo v.Val
            do! WExpr.If(
                    cmp WCompareOp.Eq left.Val (i64Const 0L),
                    more.Set(i32Const 0),
                    sequence [ left.Set(bin64 WBinaryOp.Sub left.Val (i64Const 1L)); v.Set(bin64 WBinaryOp.Add v.Val stp) ],
                    WType.Void)
    }

/// `start, step .. stop`; a zero step raises.
let private range (transform: TransformFn) (ctx: Ctx) (yieldTo: Yield) kind start step stop : WExpr =
    match kind with
    | Narrow signed ->
        let extend = if signed then WUnaryOp.ExtendI32S else WUnaryOp.ExtendI32U
        counted transform ctx yieldTo signed WType.I64 (fun e -> WExpr.Unary(extend, e, WType.I64)) (fun e -> WExpr.Unary(WUnaryOp.WrapI64, e, WType.I32)) start step stop
    | Wide signed -> wide transform ctx yieldTo signed start step stop
    | Real ty -> counted transform ctx yieldTo true ty id id start step stop

/// Walk the producer `e`, calling `yieldTo` for every element it generates.
let rec private fuse (transform: TransformFn) (ctx: Ctx) (yieldTo: Yield) (e: Fable.Expr) : WExpr option =
    let bound (x: Ident) = ctx.WithLocal(x.Name, mapTypeKnown ctx x.Type)
    match strip e with
    | SeqCall("delay", [ UnaryLambda(_, body) ]) -> fuse transform ctx yieldTo body
    // conversions between the collection kinds do not change the sequence of elements
    | StreamCall(_, ("toList" | "ofSeq" | "toArray" | "ofArray" | "ofList" | "toSeq"), [ x ]) -> fuse transform ctx yieldTo x
    // List.init / Array.init n f  =  f 0, f 1, … (f pure, so the evaluation order against other stages is unobservable)
    | StreamCall(stem, "init", [ n; UnaryLambda(x, f) ]) when stem <> "Seq" && isPure f ->
        let wf = transform (bound x) f
        Some(range transform ctx (fun i -> yieldTo (WExpr.Let(x.Name, i, wf))) (Narrow true) (Value(NumberConstant(NumberValue.Int32 0, NumberInfo.Empty), None)) (Value(NumberConstant(NumberValue.Int32 1, NumberInfo.Empty), None)) (Operation(Binary(BinaryMinus, n, Value(NumberConstant(NumberValue.Int32 1, NumberInfo.Empty), None)), [], Type.Number(NumberKind.Int32, NumberInfo.Empty), None)))
    // `while` in a comprehension: the guard is run before every round, what the body yields is pushed on as it comes
    | SeqCall("enumerateWhile", [ UnaryLambda(_, guard); body ]) ->
        fuse transform ctx yieldTo body
        |> Option.map (fun walked ->
            let test = transform ctx guard
            wasm {
                while! test do
                    do! walked
            })
    | SeqCall("concat", [ src ]) -> concatAsCollect src e.Type |> Option.bind (fuse transform ctx yieldTo)
    | SeqCall("empty", _) -> Some WExpr.Nop
    | SeqCall("singleton", [ x ]) -> Some(yieldTo (transform ctx x))
    | SeqCall("append", [ a; b ]) ->
        fuse transform ctx yieldTo a
        |> Option.bind (fun wa -> fuse transform ctx yieldTo b |> Option.map (fun wb -> WExpr.Sequence [ wa; wb ]))
    | SeqCall("collect", [ UnaryLambda(x, inner); src ]) ->
        fuse transform (bound x) yieldTo inner
        |> Option.bind (fun body -> fuse transform ctx (fun elem -> WExpr.Let(x.Name, elem, body)) src)
    | StreamCall(stem, "map", [ UnaryLambda(x, f); src ]) when stem = "Seq" || isPure f ->
        let wf = transform (bound x) f
        fuse transform ctx (fun elem -> WExpr.Let(x.Name, elem, yieldTo wf)) src
    | StreamCall(stem, ("filter" | "where"), [ UnaryLambda(x, pred); src ]) when stem = "Seq" || isPure pred ->
        let wp = transform (bound x) pred
        let xT = mapTypeKnown ctx x.Type
        fuse transform ctx (fun elem -> WExpr.Let(x.Name, elem, wasmWhen wp (yieldTo (WExpr.LocalGet(x.Name, xT))))) src
    // `a; b; seqExpr`: the statements run, then the sequence is walked (the `()` arm of a `match` inside a comprehension)
    | Sequential exprs when not exprs.IsEmpty ->
        let init, last = List.splitAt (exprs.Length - 1) exprs
        fuse transform ctx yieldTo last.Head
        |> Option.map (fun walked -> WExpr.Sequence((init |> List.map (transform ctx)) @ [ walked ]))
    | IfThenElse(guard, thenE, elseE, _) ->
        fuse transform ctx yieldTo thenE
        |> Option.bind (fun wt ->
            fuse transform ctx yieldTo elseE |> Option.map (fun we -> WExpr.If(transform ctx guard, wt, we, WType.Void)))
    // a mutable local that a closure captures and something assigns lives in a shared cell, as it does in an ordinary `let` (`match d.TryGetValue k with …` in a comprehension: the out
    // argument is `FSharpRef(fun () -> v, fun x -> v <- x)`)
    | Let(x, value, body) when x.IsMutable && WasmGc.Runtime.FreeVars.capturedAndAssigned x.Name body ->
        let ty = mapTypeKnown ctx x.Type
        let cellIdx = getOrAddRefCellType ctx ty
        let ctx' = { ctx.WithLocal(x.Name, WType.Ref(cellIdx, false)) with BoxedLocals = Map.add x.Name ty ctx.BoxedLocals }
        fuse transform ctx' yieldTo body
        |> Option.map (fun wb -> WExpr.Let(x.Name, WExpr.StructNew(cellIdx, [ transform ctx value ], WType.Ref(cellIdx, false)), wb))
    | Let(x, value, body) ->
        fuse transform (bound x) yieldTo body |> Option.map (fun wb -> WExpr.Let(x.Name, transform ctx value, wb))
    // the arguments say it is an int32 range; the type of the call itself is a list or a `seq<int>`, whichever the source wrote
    | LoopRange(kind, start, step, stop) ->
        Some(range transform ctx yieldTo kind start step stop)
    | src ->
        match src.Type with
        // a list, or a `seq<'T>` that no stage above explains (a parameter, the result of a function, `Seq.zip`): at run time both are a list
        | Type.List _ | Type.DeclaredType _ when (match src.Type with Type.List _ -> true | t -> (seqElemType t).IsSome) ->
            tryListTypeInfo ctx src
            |> Option.map (fun (elemWT, consIdx) ->
                listIter (LabelGen "fz") (mkListShape elemWT consIdx) (transform ctx src) yieldTo)
        // a ResizeArray: the first Count elements of its data array (the length is read once, before the walk)
        | Type.Array(t, ArrayKind.ResizeArray) ->
            let elemWT = mapTypeKnown ctx t
            let arrIdx, _ = getOrAddResizeArrayTypeFor ctx t elemWT
            let a = mkArrayShape elemWT arrIdx
            Some(wasm {
                let! rav = transform ctx src
                let! arr = WExpr.Cast(WExpr.StructGet(rav, 0, WType.Ref(arrIdx, true)), WType.Ref(arrIdx, false))
                let! n = WExpr.StructGet(rav, 1, WType.I32)
                let! i = mut (i32Const 0)
                while! (ltS i.Val n) do
                    do! yieldTo (a.Get(arr, i.Val))
                    do! i.Set(add i.Val (i32Const 1))
            })
        | Type.Array(t, _) ->
            let elemWT = mapTypeKnown ctx t
            let a = mkArrayShape elemWT (getOrAddArrayTypeFor ctx t elemWT)
            Some(wasm {
                let! arr = transform ctx src
                let! i = mut (i32Const 0)
                while! (ltS i.Val (a.Len arr)) do
                    do! yieldTo (a.Get(arr, i.Val))
                    do! i.Set(add i.Val (i32Const 1))
            })
        // a portable collection (HashSet, Dictionary, Stack, Queue) read as a seq: the cast to `seq<_>` is converted by its ToSeqList() into a list, which is walked
        | _ when (seqElemType e.Type).IsSome ->
            tryListTypeInfo ctx e
            |> Option.map (fun (elemWT, consIdx) ->
                listIter (LabelGen "fz") (mkListShape elemWT consIdx) (transform ctx e) yieldTo)
        | _ -> None

/// A call whose result is a fused pipeline: the chain `[a .. b] |> List.map f |> List.filter g |> List.fold h 0`
/// becomes ONE loop (no intermediate lists), and `Seq.toList` / `Seq.toArray` over any seq expression likewise.
/// Stages of `List` / `Array` must be pure (see `isPure`); the consumer's own lambda may do anything.
/// None = not a fusable shape: the call is compiled the ordinary way.
let trySeqFusionInline (transform: TransformFn) (ctx: Ctx) (call: Fable.Expr) : WExpr option =
    // the elements are consed onto a reversed accumulator list, which is turned around (list) or poured back to
    // front into the array
    let collect (t: Fable.Type) (producer: Fable.Expr) (finish: ListShape -> WExpr -> WExpr) =
        tryListTypeInfoFromElemType ctx t
        |> Option.bind (fun (elemWT, consIdx) ->
            let s = mkListShape elemWT consIdx
            let acc = freshName ()
            let accGet = WExpr.LocalGet(acc, s.BaseTy)
            fuse transform ctx (fun elem -> WExpr.Assign(acc, s.Cons elem accGet)) producer
            |> Option.map (fun body -> WExpr.LetMut(acc, s.Nil, WExpr.Sequence [ body; finish s accGet ])))
    let toList (t: Fable.Type) (producer: Fable.Expr) = collect t producer (fun s rev -> listRevInPlace (LabelGen "fzl") s rev)
    match call with
    // a range that is a `seq` value (`f (seq { 1 .. 100 })`, the result of a function): Fable gives the range call itself, not a `Seq.delay` of it; a seq is a strict list, so it is the list of the range
    | LoopRange _ when (seqElemType call.Type).IsSome -> toList (seqElemType call.Type).Value call
    | StreamCall(stem, selector, args) ->
        let toArray (t: Fable.Type) (producer: Fable.Expr) =
            collect t producer (fun s rev ->
                let elemWT = mapTypeKnown ctx t
                let arrTypeIdx = getOrAddArrayTypeFor ctx t elemWT
                let a, gen = mkArrayShape elemWT arrTypeIdx, LabelGen "fza"
                wasm {
                    let! len = listLength gen s rev
                    let! arr = arrayNew arrTypeIdx len (makeNumericZero elemWT) (WType.Ref(arrTypeIdx, false))
                    let! i = mut (sub len (i32Const 1))
                    do! listIter gen s rev (fun elem -> sequence [ a.Set(arr, i.Val, elem); i.Set(sub i.Val (i32Const 1)) ])
                    return arr
                })
        // a consumer folds the elements of `src` into an accumulator
        let consume (src: Fable.Expr) (init: WExpr) (accT: WType) (step: WExpr -> WExpr -> WExpr) =
            let acc : WVar = { Name = freshName (); Ty = accT }
            fuse transform ctx (fun elem -> acc.Set(step acc.Val elem)) src
            |> Option.map (fun body ->
                match accT with
                | WType.Void -> WExpr.Sequence [ init; body ]   // a state of type unit holds nothing: no local, the steps run for their effect
                | _ -> WExpr.LetMut(acc.Name, init, WExpr.Sequence [ body; acc.Val ]))
        let numeric (t: Fable.Type) = match mapTypeKnown ctx t with WType.I32 | WType.I64 | WType.F32 | WType.F64 as w -> Some w | _ -> None
        match stem, selector, args, call.Type with
        // a `seq` that is a value (the result of a function, an argument, `Seq.delay` of a `seq { }`): a seq is a strict list, so it is what `Seq.toList` of it is, built by one loop
        | "Seq", ("delay" | "singleton" | "empty" | "append" | "collect" | "concat"), _, resultT when (seqElemType resultT).IsSome -> toList (seqElemType resultT).Value call
        // stages that materialise their result
        | ("List" | "Array"), ("map" | "filter" | "where"), [ UnaryLambda(_, f); src ], Type.List t when isProducer src && isPure f -> toList t call
        | ("List" | "Array"), ("map" | "filter" | "where"), [ UnaryLambda(_, f); src ], Type.Array(t, _) when isProducer src && isPure f -> toArray t call
        | _, ("toList" | "ofSeq"), [ src ], Type.List t when isProducer src -> toList t src
        | _, ("toArray" | "ofSeq"), [ src ], Type.Array(t, _) when isProducer src -> toArray t src
        // Array.concat xs  =  Seq.toArray (Seq.collect id xs): the inner arrays are walked in place, one result array is built
        | "Array", "concat", [ src ], Type.Array(t, _) ->
            match src.Type with
            | ListOf(Type.Array _) | ArrayOf(Type.Array _) -> concatAsCollect src (Type.List t) |> Option.bind (toArray t)
            | _ -> None
        // consumers
        | _, "fold", [ BinaryLambda(a, x, body); init; src ], accFT when isProducer src ->
            let accT = mapTypeKnown ctx accFT
            let elemT = match src.Type with ListOf et | ArrayOf et -> mapTypeKnown ctx et | _ -> WType.I32
            let wBody = transform (ctx.WithLocal(a.Name, accT).WithLocal(x.Name, elemT)) body
            consume src (transform ctx init) accT (fun acc elem -> WExpr.Let(a.Name, acc, WExpr.Let(x.Name, elem, wBody)))
        | _, "sum", (src :: _), accFT when isProducer src ->
            numeric accFT |> Option.bind (fun accT -> consume src (makeNumericZero accT) accT (fun acc elem -> checkedAdd acc elem accT))
        | _, "sumBy", [ UnaryLambda(x, body); src ], accFT when isProducer src ->
            numeric accFT |> Option.bind (fun accT ->
                let elemT = match src.Type with ListOf et | ArrayOf et -> mapTypeKnown ctx et | _ -> WType.I32
                let wBody = transform (ctx.WithLocal(x.Name, elemT)) body
                consume src (makeNumericZero accT) accT (fun acc elem -> checkedAdd acc (WExpr.Let(x.Name, elem, wBody)) accT))
        // `for i in 0 .. 2 .. 9 do body` (a range with a step is not a counting loop in Fable's AST) and `Seq.iter f (seq { … })`
        | _, ("iter" | "iterate"), [ UnaryLambda(x, body); src ], _ when isProducer src ->
            let elemT = match src.Type with ListOf et | ArrayOf et -> mapTypeKnown ctx et | _ -> WType.I32
            let wBody = transform (ctx.WithLocal(x.Name, elemT)) body
            fuse transform ctx (fun elem -> WExpr.Let(x.Name, elem, wBody)) src
        | _, ("length" | "count"), [ src ], _ when isProducer src ->
            consume src (i32Const 0) WType.I32 (fun acc _ -> add acc (i32Const 1))
        | _ -> None
    | _ -> None
