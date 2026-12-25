/// Array inline Replacements — Fable dispatch ONLY. No WExpr loop generation.
/// All algorithms delegated to WasmGc.Patterns.Array (pure, Fable-free).
/// Covers typed arrays: create, init, fill, copy, map, filter, fold, iter,
/// exists, forAll, sort, sortWith, sortBy, reverse, concat, choose,
/// collect, zip, unzip, head/tail/take/skip/splitAt, and instance-method HOFs.
/// Array Replacements — Fable dispatch + WExpr generation.
/// All Fable.Expr argument extraction and WType resolution lives here.
/// WExpr algorithm logic is delegated to WasmGc.Patterns.Array where refactored.
/// sortWith uses shared $arraySortWith BCL helper (not inlined — saves ~40 WExpr/call).
module WasmGc.Transforms.ArrayReplacements

open Fable
open Fable.AST
open Fable.AST.Fable
open WasmGc.Core.AST
open WasmGc.Runtime.Types
open WasmGc.Builder.Core
open WasmGc.Runtime.Runtime
open WasmGc.Runtime.LoopHelpers

open WasmGc.Patterns
open WasmGc.Patterns.ListShape
open WasmGc.Patterns.ListPatterns
open WasmGc.Patterns.ArrayOps

open WasmGc.Runtime.LoopPrimitives
open WasmGc.Util.FableQuery

// ─────────────────────────────────────────────────────────────────
// Array higher-order functions
// ─────────────────────────────────────────────────────────────────

// ── Type extraction ─────────────────────────────────────────────────────────

/// Extract element type only for F# array shapes: Fable.Type.Array<T, _>.
/// This is intentionally array-specific and complements (does not replace):
/// - ListCombinators.seqElemType for List/seq/IEnumerable-like shapes
/// - LoopHelpers.tryListTypeInfo for list registry resolution

let private arrElemT = function ArrayOf e -> Some e | _ -> None

/// A new array of `n` non-null references, element `i` being `elem i`.  A non-null reference has no default value to fill a fresh array with
/// (`array.new_default` is not valid for it), so the first element fills it, and no element at all is the empty array.
let private arrayBuiltBy (arrIdx: int) (arrRefT: WType) (n: WExpr) (elem: WExpr -> WExpr) : WExpr =
    wasm {
        let! res = wasmIf (WExpr.Compare(WCompareOp.GtS, n, i32Zero))
                       (arrayNew arrIdx n (elem i32Zero) arrRefT)
                       (arrayNewFixed arrIdx [] arrRefT)
        do! Wasm.for_ n (fun i -> arraySet res i (elem i))
        return res
    }

/// The first `n` elements of `buf` in an array of their own: what a buffer that was made as long as its source becomes when it is only partly filled.
let private arrayHead (acc: ArrayAccess) (buf: WExpr) (n: WExpr) : WExpr =
    wasm {
        let! dst = arrayNew acc.TypeIdx n acc.Default acc.RefT
        do! arrayCopy dst i32Zero buf i32Zero n
        return dst
    }

/// Is this the type of a `seq<'T>` (what a `seq` parameter, or a coercion to `seq`, says)?
let isSeqType (t: Fable.Type) =
    match t with
    | Fable.Type.DeclaredType(e, [ _ ]) -> e.FullName = "System.Collections.Generic.IEnumerable`1"
    | _ -> false

/// An array where a `seq<'T>` is expected: `seq` is represented as a (strict) list, so the array is copied into one.
/// A list passes as it is; any other argument is returned unchanged (the caller reports what it cannot convert).
let coerceToSeq (ctx: Ctx) (argType: Fable.Type) (w: WExpr) : WExpr =
    let unsupported what =
        WasmGc.Core.Diagnostics.unsupported ctx.Diagnostics
            $"a {what} where a seq<'T> is expected"
            "A seq is a list here: lists, arrays, ResizeArrays and strings convert, other collections (Set, Map) do not yet — use `Set.toList` first."
        w
    match argType with
    // a ResizeArray as a seq: a snapshot of its first Count elements as a list (the way Stack / Queue / HashSet do)
    | Fable.Type.Array(elemFableT, Fable.ArrayKind.ResizeArray) ->
        match tryListTypeInfoFromElemType ctx elemFableT with
        | Some(elemT, consIdx) ->
            let s = mkListShape elemT consIdx
            let arrIdx, _ = getOrAddResizeArrayTypeFor ctx elemFableT elemT
            wasm {
                let! rav = w
                let! data = WExpr.Cast(WExpr.StructGet(rav, 0, WType.Ref(arrIdx, true)), WType.Ref(arrIdx, false))
                return! arrayToListRev (LabelGen "r2s") s data (WExpr.StructGet(rav, 1, WType.I32)) (fun ar i -> arrayGet ar i elemT)
            }
        | None -> w
    // a string as a seq<char>: its characters, copied into a list the way an array's elements are
    | Fable.Type.String ->
        match tryListTypeInfoFromElemType ctx Fable.Type.Char with
        | Some(elemT, consIdx) ->
            let s = mkListShape elemT consIdx
            let charsIdx = getOrAddArrayType ctx WType.I32
            let chars = WExpr.Call(ctx.UseHelper "$strToChars", [ w ], WType.Ref(charsIdx, false))
            wasm {
                let! a = chars
                return! arrayToListRev (LabelGen "s2s") s a (arrayLen a) (fun ar i -> arrayGet ar i elemT)
            }
        | None -> w
    | Fable.Type.DeclaredType(e, _) when e.FullName.StartsWith "Microsoft.FSharp.Collections.FSharpSet" || e.FullName.StartsWith "Microsoft.FSharp.Collections.FSharpMap" ->
        unsupported "Set or Map"
    | _ ->
    match arrElemT argType with
    | Some elemFableT ->
        match tryListTypeInfoFromElemType ctx elemFableT with
        | Some(elemT, consIdx) ->
            let s = mkListShape elemT consIdx
            let gen = LabelGen("a2s")
            wasm {
                let! a = w
                return! arrayToListRev gen s a (arrayLen a) (fun ar i -> arrayGet ar i elemT)
            }
        | None -> w
    | None -> w

/// The elements of a seq (a list here), a list or a ResizeArray (its first Count elements) in a new array of `elemFT`: what `Array.ofSeq` and `Seq.toArray` of one are.  `None` when the
/// element type has no list in this module.
let seqToArray (ctx: Ctx) (elemFT: Fable.Type) (srcType: Fable.Type) (wSrc: WExpr) : WExpr option =
    let elemT = mapTypeKnown ctx elemFT
    let arrIdx = getOrAddArrayTypeFor ctx elemFT elemT
    let arrRefT = WType.Ref(arrIdx, false)
    match tryListTypeInfoFromElemType ctx elemFT with
    | Some(listElemT, consIdx) ->
        let s = mkListShape listElemT consIdx
        let gen = LabelGen("ofs")
        let wList = coerceToSeq ctx srcType wSrc
        Some(wasm {
            let! lst = wList
            let! len = listLength gen s lst
            let! arr = arrayNew arrIdx len (makeNumericZero elemT) arrRefT
            do! listFold gen s lst (i32Const 0) WType.I32
                    (fun idx elem -> sequence [ arraySet arr idx elem; add idx (i32Const 1) ])
            return arr
        })
    | None -> None

/// What `NewArray ArrayFrom src` is (Fable's `Array.ofSeq src` and `Seq.toArray src` of a seq that is not built in place): a new array with the elements of `src`.  An array is
/// copied, a seq (a list here), a list or a ResizeArray (its first Count elements) is walked.
let arrayFrom (ctx: Ctx) (elemFT: Fable.Type) (srcType: Fable.Type) (wSrc: WExpr) : WExpr option =
    match srcType with
    | Fable.Type.Array(_, kind) when kind <> Fable.ArrayKind.ResizeArray ->
        let elemT = mapTypeKnown ctx elemFT
        let arrIdx = getOrAddArrayTypeFor ctx elemFT elemT
        Some(wasm {
            let! src = wSrc
            let! dst = arrayNew arrIdx (arrayLen src) (makeNumericZero elemT) (WType.Ref(arrIdx, false))
            do! arrayCopy dst (i32Const 0) src (i32Const 0) (arrayLen src)
            return dst
        })
    | _ -> seqToArray ctx elemFT srcType wSrc

// let private shapeOf (ctx: Ctx) et =
//    let wt = mapTypeKnown ctx et
//    mkArrayShape wt (getOrAddArrayType ctx wt)

// ── Main dispatch ────────────────────────────────────────────────────────────

let tryArrayInline
        (transform : TransformFn)
        (ctx       : Ctx)
        (selector  : string)
        (fableArgs : Fable.Expr list)
        (wArgs     : WExpr list)       // pre-compiled args (for trivial cases)
        (resultFableType : Fable.Type)
        : WExpr option =

    // let w f = transform ctx f
    // let inline none () = None

    let ty = mapTypeKnown ctx resultFableType
    match selector with
    // Array.create n initVal
    | "create" ->
        match arrElemT resultFableType, wArgs with
        | Some elemFableT, [wSize; wInit] ->
            let elemT = mapTypeKnown ctx elemFableT
            let arrTypeIdx = getOrAddArrayTypeFor ctx elemFableT elemT
            Some(arrayNew arrTypeIdx wSize wInit (WType.Ref(arrTypeIdx, false)))
        | _ -> None
    // Array.zeroCreate n
    | "zeroCreate" ->
        match arrElemT resultFableType, wArgs with
        | Some elemFableT, [wSize] ->
            let elemT = mapTypeKnown ctx elemFableT
            let arrTypeIdx = getOrAddArrayTypeFor ctx elemFableT elemT
            Some(arrayNew arrTypeIdx wSize (makeNumericZero elemT) (WType.Ref(arrTypeIdx, false)))
        | _ -> None
    // Array.length
    | "length" ->
        match fableArgs with
        | [arrArg] when arrElemT arrArg.Type |> Option.isSome ->
            Some(arrayLen (List.head wArgs))
        | _ -> None
    // Array.get / Array.item
    | ("get" | "item") ->
        let arrFableArg, arrWArgIdx, idxWArgIdx =
            match fableArgs with
            | [a; _] when arrElemT a.Type |> Option.isSome -> a, 0, 1
            | [_; a] when arrElemT a.Type |> Option.isSome -> a, 1, 0
            | _ -> List.head fableArgs, 0, 1
        match arrElemT arrFableArg.Type, wArgs with
        | Some elemFableT, [w0; w1] ->
            let elemT = mapTypeKnown ctx elemFableT
            let wArr = if arrWArgIdx = 0 then w0 else w1
            let wIdx = if idxWArgIdx = 0 then w0 else w1
            match arrFableArg.Type with
            | ResizeArrayOf _ ->
                let (arrTypeIdx, _) = getOrAddResizeArrayTypeFor ctx elemFableT elemT
                Some(atElement arrTypeIdx wArr wIdx (fun data i -> arrayGet data i elemT))
            | _ -> Some(arrayGet wArr wIdx elemT)
        | _ -> None
    // ResizeArray.[idx] <- v → Array.setItem(ar, idx, value)
    | "setItem" ->
        match fableArgs with
        | [arrArg; _; _] ->
            match arrElemT arrArg.Type with
            | Some elemFableT ->
                let elemT = mapTypeKnown ctx elemFableT
                match wArgs with
                | [wArr; wIdx; wVal] ->
                    match arrArg.Type with
                    | ResizeArrayOf _ ->
                        let (arrTypeIdx, _) = getOrAddResizeArrayTypeFor ctx elemFableT elemT
                        Some(atElement arrTypeIdx wArr wIdx (fun data i -> arraySet data i wVal))
                    | _ ->
                        Some(arraySet wArr wIdx wVal)
                | _ -> None
            | None -> None
        | _ -> None
    // Array.set
    | "set" ->
        match fableArgs with
        | [arrArg; _; _] when arrElemT arrArg.Type |> Option.isSome ->
            match wArgs with
            | [wArr; wIdx; wVal] -> Some(arraySet wArr wIdx wVal)
            | _ -> None
        | _ -> None
    // Array.copy
    | "copy" ->
        match fableArgs with
        | [arrArg] ->
            match arrElemT arrArg.Type with
            | Some elemFableT ->
                let elemT = mapTypeKnown ctx elemFableT
                let arrTypeIdx = getOrAddArrayTypeFor ctx elemFableT elemT
                let arrRef = WType.Ref(arrTypeIdx, false)
                let wSrc = List.head wArgs
                let gen = LabelGen("acpy")
                Some(wasm {
                    let! src = wSrc
                    let! dst = arrayNew arrTypeIdx (arrayLen src) (makeNumericZero elemT) arrRef
                    do! arrayCopy dst (i32Const 0) src (i32Const 0) (arrayLen src)
                    return dst
                })
            | None -> None
        | _ -> None
    // System.Array.IndexOf(a, x [, start [, count]]): the first index whose element is structurally equal to x, or -1
    | "indexOf" ->
        match fableArgs, wArgs with
        | arrArg :: _, wArr :: wItem :: rest0 when (arrElemT arrArg.Type).IsSome ->
            let rest = rest0 |> List.filter (fun w -> exprWType w = WType.I32)     // start, count; Fable also passes the (unused) equality comparer
            let elemFableT = (arrElemT arrArg.Type).Value
            let elemT = mapTypeKnown ctx elemFableT
            let a = mkArrayShape elemT (getOrAddArrayTypeFor ctx elemFableT elemT)
            Some(wasm {
                let! arr = wArr
                let! x = wItem
                let! len = a.Len arr
                let! start = (match rest with st :: _ -> st | [] -> i32Const 0)
                let! stop = (match rest with [ _; count ] -> add start count | _ -> len)
                let! i = mut start
                let! found = mut (i32Const -1)
                while! (wasmAnd (WExpr.Compare(WCompareOp.LtS, found.Val, i32Const 0)) (ltS i.Val stop)) do
                    do! wasmWhen (WasmGc.Runtime.Equality.structuralEquals ctx (a.Get(arr, i.Val)) x) (found.Set i.Val)
                    do! i.Set(add i.Val (i32Const 1))
                return found.Val
            })
        | _ -> None
    // Array.fill
    // Array.blit source sourceIndex target targetIndex count and System.Array.Copy(source, sourceIndex, target, targetIndex, count) arrive as
    // copyTo / copyToArray with those arguments (Copy(source, target, count): without the indices).  array.copy moves overlapping ranges
    // correctly and traps out of range, where Array.Copy throws.  Both were an unhandled import call — compiled to nothing, with a warning.
    | "copyTo" | "copyToArray" ->
        let copy src srcIdx dst dstIdx n =
            wasm {
                let! s = src
                let! si = srcIdx
                let! d = dst
                let! di = dstIdx
                let! count = n
                do! WExpr.ArrayCopy(d, di, s, si, count)
            }
        match wArgs with
        | [ wSrc; wSrcIdx; wDst; wDstIdx; wCount ] -> Some(copy wSrc wSrcIdx wDst wDstIdx wCount)
        | [ wSrc; wDst; wCount ] -> Some(copy wSrc (i32Const 0) wDst (i32Const 0) wCount)
        | _ -> None
    | "fill" ->
        match arrElemT resultFableType with
        | Some elemFableT ->
            let elemT = mapTypeKnown ctx elemFableT
            let arrTypeIdx = getOrAddArrayTypeFor ctx elemFableT elemT
            let arrRefT = WType.Ref(arrTypeIdx, false)
            // `Array.zeroCreate<'T> n` fills with `null` (`Unchecked.defaultof`) whatever 'T is: for a number that is zero
            let fillValue (v: WExpr) =
                match v, elemT with
                | WExpr.Const(WConst.Null _), (WType.I32 | WType.I64 | WType.F32 | WType.F64) -> WasmGc.Builder.Core.makeNumericZero elemT
                | _ -> v
            match wArgs with
            | [_; _; wCount; wValue] -> Some(arrayNew arrTypeIdx wCount (fillValue wValue) arrRefT)
            | [_; wCount; wValue]    -> Some(arrayNew arrTypeIdx wCount (fillValue wValue) arrRefT)
            | [wCount; wValue]       -> Some(arrayNew arrTypeIdx wCount (fillValue wValue) arrRefT)
            | _ -> None
        | None ->
            match fableArgs, wArgs with
            | [arrArg; _; _; _], [wArr; wStart; wCount; wVal] when arrElemT arrArg.Type |> Option.isSome ->
                let gen = LabelGen("fill")
                Some(wasm {
                    let! lim = add wStart wCount
                    let! i = mut wStart
                    while! (ltS i.Val lim) do
                        do! arraySet wArr i.Val wVal
                        do! i.Set(add i.Val (i32Const 1))
                })
            | _ -> None
    // Array.iter / iterate
    | ("iter" | "iterate") ->
        match fableArgs with
        | [UnaryLambda(farg, fbody); arrArg]
        | [UnaryLambda(farg, fbody); arrArg; _]
        | [_; UnaryLambda(farg, fbody); arrArg] ->
            match arrElemT arrArg.Type with
            | Some elemFableT ->
                let elemT = mapTypeKnown ctx elemFableT
                let arrTypeIdx = getOrAddArrayTypeFor ctx elemFableT elemT
                let a = mkArrayShape elemT arrTypeIdx
                let gen = LabelGen("aiter")
                let wArr = transform ctx arrArg
                let ctx' = ctx.WithLocal(farg.Name, elemT)
                let wBody = transform ctx' fbody
                Some(arrayIter gen a wArr
                    (fun elem -> WExpr.Let(farg.Name, elem, wBody)))
            | None -> None
        | _ -> None
    // Array.iteri / iterateIndexed
    | ("iteri" | "iterateIndexed") ->
        match fableArgs with
        | [BinaryLambda(fidx, farg, fbody); arrArg]
        | [BinaryLambda(fidx, farg, fbody); arrArg; _]
        | [_; BinaryLambda(fidx, farg, fbody); arrArg] ->
            match arrElemT arrArg.Type with
            | Some elemFableT ->
                let elemT = mapTypeKnown ctx elemFableT
                let arrTypeIdx = getOrAddArrayTypeFor ctx elemFableT elemT
                let a = mkArrayShape elemT arrTypeIdx
                let gen = LabelGen("aiteri")
                let wArr = transform ctx arrArg
                let ctx' = ctx.WithLocal(fidx.Name, WType.I32).WithLocal(farg.Name, elemT)
                let wBody = transform ctx' fbody
                Some(arrayIteri gen a wArr
                    (fun idx elem ->
                        WExpr.Let(fidx.Name, idx, WExpr.Let(farg.Name, elem, wBody))))
            | None -> None
        | _ -> None
    // Array.map
    | "map" ->
        match fableArgs with
        | [UnaryLambda(farg, fbody); arrArg]
        | [UnaryLambda(farg, fbody); arrArg; _]
        | [_; UnaryLambda(farg, fbody); arrArg] ->
            match arrElemT arrArg.Type with
            | Some elemFableT ->
                let elemT = mapTypeKnown ctx elemFableT
                let arrTypeIdx = getOrAddArrayTypeFor ctx elemFableT elemT
                let resultFableT = match resultFableType with | ArrayOf t -> t | _ -> elemFableT
                let resultElemT = mapTypeKnown ctx resultFableT
                let resultArrIdx = getOrAddArrayTypeFor ctx resultFableT resultElemT
                let a = mkArrayShape elemT arrTypeIdx
                let ra = mkArrayShape resultElemT resultArrIdx
                let gen = LabelGen("amap")
                let wArr = transform ctx arrArg
                let ctx' = ctx.WithLocal(farg.Name, elemT)
                let wBody = transform ctx' fbody
                Some(arrayMap gen a ra wArr
                    (fun elem -> WExpr.Let(farg.Name, elem, wBody)))
            | None -> None
        | _ -> None
    // Array.mapi / mapIndexed
    | ("mapi" | "mapIndexed") ->
        match fableArgs with
        | [BinaryLambda(fidx, farg, fbody); arrArg]
        | [BinaryLambda(fidx, farg, fbody); arrArg; _]
        | [_; BinaryLambda(fidx, farg, fbody); arrArg] ->
            match arrElemT arrArg.Type with
            | Some elemFableT ->
                let elemT = mapTypeKnown ctx elemFableT
                let arrTypeIdx = getOrAddArrayTypeFor ctx elemFableT elemT
                let resultFableT = match resultFableType with | ArrayOf t -> t | _ -> elemFableT
                let resultElemT = mapTypeKnown ctx resultFableT
                let resultArrIdx = getOrAddArrayTypeFor ctx resultFableT resultElemT
                let a = mkArrayShape elemT arrTypeIdx
                let ra = mkArrayShape resultElemT resultArrIdx
                let gen = LabelGen("amapi")
                let wArr = transform ctx arrArg
                let ctx' = ctx.WithLocal(fidx.Name, WType.I32).WithLocal(farg.Name, elemT)
                let wBody = transform ctx' fbody
                Some(arrayMapi gen a ra wArr
                    (fun idx elem ->
                        WExpr.Let(fidx.Name, idx,
                            WExpr.Let(farg.Name, elem, wBody))))
            | None -> None
        | _ -> None
    // Array.fold
    | "fold" ->
        match fableArgs with
        | FoldArgs(farg1, farg2, fbody, initArg, arrArg) ->
            match arrElemT arrArg.Type with
            | Some elemFableT ->
                let elemT = mapTypeKnown ctx elemFableT
                let arrTypeIdx = getOrAddArrayTypeFor ctx elemFableT elemT
                let a = mkArrayShape elemT arrTypeIdx
                let gen = LabelGen("afold")
                let wArr = List.last wArgs
                let wInit = transform ctx initArg
                let accT = mapTypeKnown ctx initArg.Type
                let ctx' = ctx.WithLocal(farg1.Name, accT).WithLocal(farg2.Name, elemT)
                let wBody = transform ctx' fbody
                Some(arrayFold gen a wArr wInit accT
                    (fun acc elem ->
                        WExpr.Let(farg1.Name, acc,
                            WExpr.Let(farg2.Name, elem, wBody))))
            | None -> None
        | _ -> None
    // ── slices: Array.take / skip / truncate ──
    // take / skip raise when the count leaves the array (negative: ArgumentException, too large:
    // InvalidOperationException); truncate clamps to [0, length].
    | "take" | "skip" | "truncate" ->
        match fableArgs, wArgs with
        | [ _; arrArg ], [ wN; wSrc ] ->
            match arrElemT arrArg.Type with
            | Some elemFableT ->
                let elemT = mapTypeKnown ctx elemFableT
                let arrTypeIdx = getOrAddArrayTypeFor ctx elemFableT elemT
                let checks n len =
                    match selector with
                    | "take" -> [ wasmWhen (ltS n i32Zero) (raiseNet Net.Argument); wasmWhen (gtS n len) (raiseNet Net.InvalidOperation) ]
                    | "skip" -> [ wasmWhen (gtS n len) (raiseNet Net.ArgumentOutOfRange) ]
                    | _ -> []
                Some(wasm {
                    // skip: a count <= 0 keeps the whole array
                    let! n = if selector = "skip" then wasmIf (ltS wN (i32Const 0)) (i32Const 0) wN else wN
                    let! src = wSrc
                    let! len = arrayLen src
                    do! WExpr.Sequence(checks n len)
                    let! count =
                        match selector with
                        | "take" -> n
                        | "skip" -> sub len n
                        | _ -> wasmIf (ltS n (i32Const 0)) (i32Const 0) (wasmIf (gtS n len) len n)
                    let! start = if selector = "skip" then n else i32Const 0
                    let! dst = arrayNew arrTypeIdx count (makeNumericZero elemT) (WType.Ref(arrTypeIdx, false))
                    do! arrayCopy dst (i32Const 0) src start count
                    return dst
                })
            | None -> None
        | _ -> None
    // ── search: Array.find / tryFind / findBack / tryFindBack (a missing element raises / is None), tryItem, tryLast ──
    | "find" | "tryFind" | "findBack" | "tryFindBack" ->
        match fableArgs with
        | [ UnaryLambda(farg, fbody); arrArg ] ->
            match arrElemT arrArg.Type with
            | Some elemFableT ->
                let elemT = mapTypeKnown ctx elemFableT
                let a = mkArrayShape elemT (getOrAddArrayTypeFor ctx elemFableT elemT)
                let wPred = transform (ctx.WithLocal(farg.Name, elemT)) fbody
                let found elem = WExpr.Let(farg.Name, elem, wPred)
                let search = if selector.EndsWith "Back" then arraySearchBack else arraySearch
                if selector.StartsWith "try" then
                    let optT, some, none = optionRepr ctx elemT
                    Some(search (LabelGen "atry") a (transform ctx arrArg) optT found (fun _ e -> some e) none)
                else
                    Some(search (LabelGen "afind") a (transform ctx arrArg) elemT found (fun _ e -> e) (raiseNet Net.KeyNotFound))
            | None -> None
        | _ -> None
    // ── Array.tryPick: the first `Some` the callback returns (once per element, the result is kept) ──
    | "tryPick" ->
        match fableArgs with
        | [ UnaryLambda(farg, fbody); arrArg ] ->
            match arrElemT arrArg.Type with
            | Some elemFableT ->
                let elemT = mapTypeKnown ctx elemFableT
                let a = mkArrayShape elemT (getOrAddArrayTypeFor ctx elemFableT elemT)
                let wBody = transform (ctx.WithLocal(farg.Name, elemT)) fbody
                let resTy = exprWType wBody
                Some(arrayPick (LabelGen "apick") a (transform ctx arrArg) resTy (fun elem -> WExpr.Let(farg.Name, elem, wBody)) (WExpr.Const(WConst.Null resTy)))
            | None -> None
        | _ -> None
    // Array.head / Array.last: the element, ArgumentException on an empty array
    | "head" | "last" ->
        match fableArgs, wArgs with
        | [ arrArg ], [ wSrc ] ->
            match arrElemT arrArg.Type with
            | Some elemFableT ->
                let elemT = mapTypeKnown ctx elemFableT
                let a = mkArrayShape elemT (getOrAddArrayTypeFor ctx elemFableT elemT)
                Some(wasm {
                    let! src = wSrc
                    let! len = arrayLen src
                    do! wasmWhen (ltS len (i32Const 1)) (raiseNet Net.Argument)
                    return a.Get(src, (if selector = "last" then sub len (i32Const 1) else i32Const 0))
                })
            | None -> None
        | _ -> None
    | "tryItem" | "tryLast" | "tryHead" ->
        match fableArgs, wArgs with
        | (arrArg :: _), _ ->
            match arrElemT (List.last fableArgs).Type with
            | Some elemFableT ->
                let elemT = mapTypeKnown ctx elemFableT
                let a = mkArrayShape elemT (getOrAddArrayTypeFor ctx elemFableT elemT)
                let optT, some, none = optionRepr ctx elemT
                let wSrc = List.last wArgs
                Some(wasm {
                    let! src = wSrc
                    let! len = arrayLen src
                    let! i = match selector with "tryLast" -> sub len (i32Const 1) | "tryHead" -> i32Const 0 | _ -> List.head wArgs
                    return! wasmIf (wasmOr (ltS i (i32Const 0)) (geS i len)) none (some (a.Get(src, i)))
                })
            | None -> None
        | _ -> None
    // ── Array.exactlyOne / tryExactlyOne: the one element of an array of one (ArgumentException / None for any other length) ──
    | "exactlyOne" | "tryExactlyOne" ->
        match fableArgs, wArgs with
        | [ arrArg ], [ wSrc ] ->
            match arrElemT arrArg.Type with
            | Some eFT ->
                let eT = mapTypeKnown ctx eFT
                let a = mkArrayShape eT (getOrAddArrayTypeFor ctx eFT eT)
                if selector = "exactlyOne" then
                    Some(wasm {
                        let! src = wSrc
                        do! wasmWhen (ne (arrayLen src) (i32Const 1)) (raiseNet Net.Argument)
                        return a.Get(src, i32Zero)
                    })
                else
                    let _, some, none = optionRepr ctx eT
                    Some(wasm {
                        let! src = wSrc
                        return! wasmIf (ne (arrayLen src) (i32Const 1)) none (some (a.Get(src, i32Zero)))
                    })
            | None -> None
        | _ -> None
    // ── Array.takeWhile / skipWhile: the elements before the first one that fails the predicate / from it on ──
    | "takeWhile" | "skipWhile" ->
        match fableArgs, wArgs with
        | [ UnaryLambda(farg, fbody); arrArg ], [ _; wSrc ] ->
            match arrElemT arrArg.Type with
            | Some eFT ->
                let eT = mapTypeKnown ctx eFT
                let acc = arrayAccessFor ctx eFT eT
                let wPred = transform (ctx.WithLocal(farg.Name, eT)) fbody
                Some(wasm {
                    let! src = wSrc
                    let! len = arrayLen src
                    let! k = mut i32Zero
                    while! (wasmAnd (ltS k.Val len) (WExpr.Let(farg.Name, acc.Read src k.Val, wPred))) do
                        do! k.Set(add k.Val i32One)
                    let start, count = if selector = "skipWhile" then k.Val, sub len k.Val else i32Zero, k.Val
                    let! dst = arrayNew acc.TypeIdx count acc.Default acc.RefT
                    do! arrayCopy dst i32Zero src start count
                    return dst
                })
            | None -> None
        | _ -> None
    // ── Array.splitAt n arr — (the first n, the rest); ArgumentException when n leaves the array ──
    | "splitAt" ->
        match fableArgs, wArgs, ty with
        | [ _; arrArg ], [ wN; wSrc ], WType.Ref(tupleIdx, _) ->
            match arrElemT arrArg.Type with
            | Some eFT ->
                let acc = arrayAccessFor ctx eFT (mapTypeKnown ctx eFT)
                Some(wasm {
                    let! n = wN
                    let! src = wSrc
                    let! len = arrayLen src
                    do! wasmWhen (ltS n i32Zero) (raiseNet Net.Argument)
                    do! wasmWhen (gtS n len) (raiseNet Net.InvalidOperation)
                    let! first = arrayNew acc.TypeIdx n acc.Default acc.RefT
                    do! arrayCopy first i32Zero src i32Zero n
                    let! rest = arrayNew acc.TypeIdx (sub len n) acc.Default acc.RefT
                    do! arrayCopy rest i32Zero src n (sub len n)
                    return structNew tupleIdx [ first; rest ] (WType.Ref(tupleIdx, false))
                })
            | None -> None
        | _ -> None
    // ── Array.partition pred arr — (the elements that satisfy it, the others), each in order; the predicate runs once per element ──
    | "partition" ->
        match fableArgs, wArgs, ty with
        | [ UnaryLambda(farg, fbody); arrArg ], [ _; wSrc ], WType.Ref(tupleIdx, _) ->
            match arrElemT arrArg.Type with
            | Some eFT ->
                let eT = mapTypeKnown ctx eFT
                let acc = arrayAccessFor ctx eFT eT
                let wPred = transform (ctx.WithLocal(farg.Name, eT)) fbody
                let elem = WExpr.LocalGet(farg.Name, eT)
                Some(wasm {
                    let! src = wSrc
                    let! len = arrayLen src
                    // both halves are as long as the source and cut to what they hold at the end
                    let! yes = arrayNew acc.TypeIdx len acc.Default acc.RefT
                    let! no = arrayNew acc.TypeIdx len acc.Default acc.RefT
                    let! ny = mut i32Zero
                    let! nn = mut i32Zero
                    do! Wasm.for_ len (fun i ->
                            WExpr.Let(farg.Name, acc.Read src i,
                                wasmIf wPred
                                    (sequence [ acc.Write yes ny.Val elem; ny.Set(add ny.Val i32One) ])
                                    (sequence [ acc.Write no nn.Val elem; nn.Set(add nn.Val i32One) ])))
                    let! a = arrayHead acc yes ny.Val
                    let! b = arrayHead acc no nn.Val
                    return structNew tupleIdx [ a; b ] (WType.Ref(tupleIdx, false))
                })
            | None -> None
        | _ -> None
    // ── Array.average / averageBy — the mean of floats (or of the projection); ArgumentException for an empty array ──
    | "average" | "averageBy" ->
        let proj, arrArg =
            match fableArgs with
            | UnaryLambda(x, body) :: arr :: _ -> Some(x, body), Some arr
            | arr :: _ -> None, Some arr
            | [] -> None, None
        match arrArg |> Option.bind (fun arr -> arrElemT arr.Type |> Option.map (fun t -> arr, t)), ty with
        | Some(arr, eFT), (WType.F64 | WType.F32) ->
            let eT = mapTypeKnown ctx eFT
            let a = mkArrayShape eT (getOrAddArrayTypeFor ctx eFT eT)
            let term =
                match proj with
                | Some(x, body) ->
                    let wBody = transform (ctx.WithLocal(x.Name, eT)) body
                    (fun elem -> WExpr.Let(x.Name, elem, wBody))
                | None -> id
            Some(wasm {
                let! src = transform ctx arr
                let! len = arrayLen src
                do! wasmWhen (ltS len (i32Const 1)) (raiseNet Net.Argument)
                let! total = arrayFold (LabelGen "aavg") a src (makeNumericZero ty) ty (fun acc elem -> checkedAdd acc (term elem) ty)
                return WExpr.Binary(WBinaryOp.DivS, total, WExpr.Unary(WUnaryOp.ConvertI32S, len, ty), ty)
            })
        | _ -> None
    // ── Array.pick f arr — the payload of the first `Some` the callback returns (once per element); KeyNotFoundException when there is none ──
    | "pick" ->
        match fableArgs with
        | [ UnaryLambda(farg, fbody); arrArg ] ->
            match arrElemT arrArg.Type with
            | Some eFT ->
                let eT = mapTypeKnown ctx eFT
                let a = mkArrayShape eT (getOrAddArrayTypeFor ctx eFT eT)
                let wBody = transform (ctx.WithLocal(farg.Name, eT)) fbody
                match exprWType wBody with
                | WType.Ref(optIdx, _) as resTy ->
                    Some(wasm {
                        let! r = arrayPick (LabelGen "apicku") a (transform ctx arrArg) resTy (fun elem -> WExpr.Let(farg.Name, elem, wBody)) (WExpr.Const(WConst.Null resTy))
                        do! wasmWhen (refIsNull r) (raiseNet Net.KeyNotFound)
                        return WasmGc.Transforms.OptionResultTransforms.unwrapSome r optIdx ty
                    })
                | _ -> None
            | None -> None
        | _ -> None
    // Array.foldBack f arr state — right to left
    | "foldBack" ->
        match fableArgs with
        | [BinaryLambda(farg, sacc, fbody); arrArg; initArg] ->
            match arrElemT arrArg.Type with
            | Some elemFableT ->
                let elemT = mapTypeKnown ctx elemFableT
                let a = mkArrayShape elemT (getOrAddArrayTypeFor ctx elemFableT elemT)
                let accT = mapTypeKnown ctx initArg.Type
                let wBody = transform (ctx.WithLocal(farg.Name, elemT).WithLocal(sacc.Name, accT)) fbody
                Some(wasm {
                    let! src = List.item 1 wArgs
                    let! acc = mutTy accT (transform ctx initArg)
                    let! i = mut (sub (a.Len src) (i32Const 1))
                    while! (geS i.Val (i32Const 0)) do
                        do! acc.Set(WExpr.Let(farg.Name, a.Get(src, i.Val), WExpr.Let(sacc.Name, acc.Val, wBody)))
                        do! i.Set(sub i.Val (i32Const 1))
                    return acc.Val
                })
            | None -> None
        | _ -> None
    // Array.sub arr start count  (Fable: getSubArray) — ArgumentException when the range leaves the array
    | "getSubArray" ->
        match fableArgs, wArgs with
        | [arrArg; _; _], [wSrc; wStart; wCount] ->
            match arrElemT arrArg.Type with
            | Some elemFableT ->
                let elemT = mapTypeKnown ctx elemFableT
                let arrTypeIdx = getOrAddArrayTypeFor ctx elemFableT elemT
                Some(wasm {
                    let! src = wSrc
                    let! start = wStart
                    let! count = wCount
                    do! wasmWhen (wasmOr (ltS start i32Zero) (ltS count i32Zero)) (raiseNet Net.Argument)
                    do! wasmWhen (ltS (sub (arrayLen src) start) count) (raiseNet Net.ArgumentOutOfRange)
                    let! dst = arrayNew arrTypeIdx count (makeNumericZero elemT) (WType.Ref(arrTypeIdx, false))
                    do! arrayCopy dst (i32Const 0) src start count
                    return dst
                })
            | None -> None
        | _ -> None
    // Array.exists / Array.forAll
    | ("exists" | "forAll") ->
        let sel = selector
        match fableArgs with
        | [UnaryLambda(farg, fbody); arrArg]
        | [UnaryLambda(farg, fbody); arrArg; _]
        | [_; UnaryLambda(farg, fbody); arrArg] ->
            match arrElemT arrArg.Type with
            | Some elemFableT ->
                let elemT = mapTypeKnown ctx elemFableT
                let arrTypeIdx = getOrAddArrayTypeFor ctx elemFableT elemT
                let a = mkArrayShape elemT arrTypeIdx
                let gen = LabelGen("aexi")
                let wArr = transform ctx arrArg
                let ctx' = ctx.WithLocal(farg.Name, elemT)
                let wPred = transform ctx' fbody
                if sel = "exists" then
                    Some(arrayExists gen a wArr
                        (fun elem -> WExpr.Let(farg.Name, elem, wPred)))
                else
                    Some(arrayForAll gen a wArr
                        (fun elem -> WExpr.Let(farg.Name, elem, wPred)))
            | None -> None
        | _ -> None
    // Array.filter
    | "filter" | "where" ->
        match fableArgs with
        | [UnaryLambda(farg, fbody); arrArg]
        | [UnaryLambda(farg, fbody); arrArg; _]
        | [_; UnaryLambda(farg, fbody); arrArg] ->
            match arrElemT arrArg.Type with
            | Some elemFableT ->
                let elemT = mapTypeKnown ctx elemFableT
                let arrTypeIdx = getOrAddArrayTypeFor ctx elemFableT elemT
                let a = mkArrayShape elemT arrTypeIdx
                let gen = LabelGen("afilt")
                let wArr = transform ctx arrArg
                let ctx' = ctx.WithLocal(farg.Name, elemT)
                let wPred = transform ctx' fbody
                Some(arrayFilter gen a wArr
                    (fun elem -> WExpr.Let(farg.Name, elem, wPred)))
            | None -> None
        | _ -> None
    // ── Array.distinct arr — the first of each equal elements, in order (equal by content: strings, records, unions) ──
    | "distinct" | "Array_distinct" ->
        match fableArgs with
        | arrArg :: _ ->   // Fable passes the equality comparer after the array; equality is by content here
            match arrElemT arrArg.Type with
            | Some elemFableT ->
                let elemT = mapTypeKnown ctx elemFableT
                let a = mkArrayShape elemT (getOrAddArrayTypeFor ctx elemFableT elemT)
                let gen = LabelGen("adist")
                // an element is kept when none of those kept before it is equal to it
                Some(arrayFilterWith gen a (transform ctx arrArg)
                        (fun buf kept elem ->
                            eq (arrayExistsIn gen a buf kept (fun seen -> WasmGc.Runtime.Equality.structuralEquals ctx seen elem)) i32Zero))
            | None -> None
        | _ -> None
    // ── Array.countBy f arr — [| (key, count); … |], the keys in the order they first appear (equal by content: strings, tuples, unions) ──
    | "countBy" | "Array_countBy" ->
        match fableArgs with
        | UnaryLambda(farg, fbody) :: arrArg :: _ ->   // Fable passes the equality comparer after the array; equality is by content here
            match arrElemT arrArg.Type with
            | Some eFT ->
                let eT = mapTypeKnown ctx eFT
                let keyFT = fbody.Type
                let keyT = mapTypeKnown ctx keyFT
                let keysIdx = getOrAddArrayTypeFor ctx keyFT keyT
                let countsIdx = getOrAddArrayType ctx WType.I32
                let tupleIdx = getOrAddTupleType ctx [keyT; WType.I32]
                let tupleRefT = WType.Ref(tupleIdx, false)
                let resArrIdx = getOrAddArrayType ctx tupleRefT
                let gen = LabelGen("acntb")
                let kv = gen.Next("k")
                let wArr = transform ctx arrArg
                let wKey = transform (ctx.WithLocal(farg.Name, eT)) fbody
                Some(wasm {
                    let! src = wArr
                    // at most one distinct key per element: the keys and their counts are cut to `n` at the end
                    let! keys = arrayNew keysIdx (arrayLen src) (makeNumericZero keyT) (WType.Ref(keysIdx, false))
                    let! counts = arrayNew countsIdx (arrayLen src) i32Zero (WType.Ref(countsIdx, false))
                    let! n = mut i32Zero
                    let! at = mut (i32Const -1)
                    let! j = mut i32Zero
                    do! Wasm.for_ (arrayLen src) (fun idx ->
                            WExpr.Let(farg.Name, arrayGet src idx eT,
                                WExpr.Let(kv, wKey,
                                    let key = WExpr.LocalGet(kv, keyT)
                                    sequence [
                                        at.Set(i32Const -1)
                                        j.Set i32Zero
                                        makeWhileLoop (wasmAnd (ltS at.Val i32Zero) (ltS j.Val n.Val))
                                            (sequence [
                                                wasmWhen (WasmGc.Runtime.Equality.structuralEquals ctx (arrayGet keys j.Val keyT) key) (at.Set j.Val)
                                                j.Set(add j.Val i32One) ])
                                        wasmIf (geS at.Val i32Zero)
                                            (arraySet counts at.Val (add (arrayGet counts at.Val WType.I32) i32One))
                                            (sequence [ arraySet keys n.Val key; arraySet counts n.Val i32One; n.Set(add n.Val i32One) ]) ])))
                    return! arrayBuiltBy resArrIdx (WType.Ref(resArrIdx, false)) n.Val (fun idx ->
                                structNew tupleIdx [arrayGet keys idx keyT; arrayGet counts idx WType.I32] tupleRefT)
                })
            | None -> None
        | _ -> None
    // ── Array.distinctBy f arr — the first element of each key, in order (keys equal by content: strings, tuples, unions); f runs once per element ──
    | "distinctBy" | "Array_distinctBy" ->
        match fableArgs with
        | UnaryLambda(farg, fbody) :: arrArg :: _ ->   // Fable passes the equality comparer after the array; equality is by content here
            match arrElemT arrArg.Type with
            | Some eFT ->
                let eT = mapTypeKnown ctx eFT
                let elem = arrayAccessFor ctx eFT eT
                let keyT = mapTypeKnown ctx fbody.Type
                let key = arrayAccess ctx keyT
                let wKey = transform (ctx.WithLocal(farg.Name, eT)) fbody
                let kv = LabelGen("adstb").Next("k")
                Some(wasm {
                    let! src = transform ctx arrArg
                    let! len = arrayLen src
                    let! kept = arrayNew elem.TypeIdx len elem.Default elem.RefT   // the elements that stay, in order
                    let! keys = arrayNew key.TypeIdx len key.Default key.RefT      // and their keys
                    let! n = mut i32Zero
                    let! seen = mut i32Zero
                    let! j = mut i32Zero
                    do! Wasm.for_ len (fun idx ->
                            WExpr.Let(farg.Name, elem.Read src idx,
                                WExpr.Let(kv, wKey,
                                    let k = WExpr.LocalGet(kv, keyT)
                                    sequence [
                                        seen.Set i32Zero
                                        j.Set i32Zero
                                        makeWhileLoop (wasmAnd (eq seen.Val i32Zero) (ltS j.Val n.Val))
                                            (sequence [
                                                wasmWhen (WasmGc.Runtime.Equality.structuralEquals ctx (key.Read keys j.Val) k) (seen.Set i32One)
                                                j.Set(add j.Val i32One) ])
                                        wasmWhen (eq seen.Val i32Zero)
                                            (sequence [ key.Write keys n.Val k
                                                        elem.Write kept n.Val (WExpr.LocalGet(farg.Name, eT))
                                                        n.Set(add n.Val i32One) ]) ])))
                    return! arrayHead elem kept n.Val
                })
            | None -> None
        | _ -> None
    // ── Array.groupBy f arr — [| (key, the elements of that key); … |], the keys in the order they first appear, the elements in their order (keys equal by content) ──
    | "groupBy" | "Array_groupBy" ->
        match fableArgs, ty with
        | UnaryLambda(farg, fbody) :: arrArg :: _, WType.Ref(resArrIdx, _) ->
            match arrElemT arrArg.Type with
            | Some eFT ->
                let eT = mapTypeKnown ctx eFT
                let elem = arrayAccessFor ctx eFT eT
                let keyFT = fbody.Type
                let keyT = mapTypeKnown ctx keyFT
                let key = arrayAccess ctx keyT
                let ints = arrayAccess ctx WType.I32
                match mapTypeKnown ctx (Fable.Type.Tuple([ keyFT; Fable.Type.Array(eFT, Fable.ArrayKind.MutableArray) ], false)) with
                | WType.Ref(tupleIdx, _) ->
                    let tupleRefT = WType.Ref(tupleIdx, false)
                    let wKey = transform (ctx.WithLocal(farg.Name, eT)) fbody
                    let kv = LabelGen("agrpb").Next("k")
                    Some(wasm {
                        let! src = transform ctx arrArg
                        let! len = arrayLen src
                        let! keys = arrayNew key.TypeIdx len key.Default key.RefT       // the distinct keys, in order of appearance
                        let! group = arrayNew ints.TypeIdx len i32Zero ints.RefT        // the group of each element
                        let! counts = arrayNew ints.TypeIdx len i32Zero ints.RefT       // the size of each group
                        let! n = mut i32Zero
                        let! at = mut i32Zero
                        let! j = mut i32Zero
                        do! Wasm.for_ len (fun idx ->
                                WExpr.Let(farg.Name, elem.Read src idx,
                                    WExpr.Let(kv, wKey,
                                        let k = WExpr.LocalGet(kv, keyT)
                                        sequence [
                                            at.Set(i32Const -1)
                                            j.Set i32Zero
                                            makeWhileLoop (wasmAnd (ltS at.Val i32Zero) (ltS j.Val n.Val))
                                                (sequence [
                                                    wasmWhen (WasmGc.Runtime.Equality.structuralEquals ctx (key.Read keys j.Val) k) (at.Set j.Val)
                                                    j.Set(add j.Val i32One) ])
                                            wasmWhen (ltS at.Val i32Zero) (sequence [ key.Write keys n.Val k; at.Set n.Val; n.Set(add n.Val i32One) ])
                                            ints.Write group idx at.Val
                                            ints.Write counts at.Val (add (ints.Read counts at.Val) i32One) ])))
                        // the elements in group order (a counting sort: stable and linear), then one slice per group
                        let! starts = arrayNew ints.TypeIdx (add n.Val i32One) i32Zero ints.RefT
                        do! Wasm.for_ n.Val (fun g -> ints.Write starts (add g i32One) (add (ints.Read starts g) (ints.Read counts g)))
                        let! fill = arrayNew ints.TypeIdx (add n.Val i32One) i32Zero ints.RefT
                        do! arrayCopy fill i32Zero starts i32Zero (add n.Val i32One)
                        let! sorted = arrayNew elem.TypeIdx len elem.Default elem.RefT
                        do! Wasm.for_ len (fun idx ->
                                let g = ints.Read group idx
                                sequence [ elem.Write sorted (ints.Read fill g) (elem.Read src idx)
                                           ints.Write fill g (add (ints.Read fill g) i32One) ])
                        return! arrayBuiltBy resArrIdx (WType.Ref(resArrIdx, false)) n.Val (fun g ->
                                    wasm {
                                        let! part = arrayNew elem.TypeIdx (ints.Read counts g) elem.Default elem.RefT
                                        do! arrayCopy part i32Zero sorted (ints.Read starts g) (ints.Read counts g)
                                        return structNew tupleIdx [ key.Read keys g; part ] tupleRefT
                                    })
                    })
                | _ -> None
            | None -> None
        | _ -> None
    // ── Array.windowed size arr — the runs of `size` neighbours: [| a0..a(size-1); a1..a(size); … |], none when the array is shorter; ArgumentException for a size below 1 ──
    | "windowed" ->
        match fableArgs, wArgs, ty with
        | [ _; arrArg ], [ wSize; wSrc ], WType.Ref(resArrIdx, _) ->
            match arrElemT arrArg.Type with
            | Some eFT ->
                let elem = arrayAccessFor ctx eFT (mapTypeKnown ctx eFT)
                Some(wasm {
                    let! size = wSize
                    let! src = wSrc
                    let! len = arrayLen src
                    do! wasmWhen (leS size i32Zero) (raiseNet Net.Argument)
                    let! n = wasmIf (gtS size len) i32Zero (add (sub len size) i32One)
                    return! arrayBuiltBy resArrIdx (WType.Ref(resArrIdx, false)) n (fun w ->
                                wasm {
                                    let! part = arrayNew elem.TypeIdx size elem.Default elem.RefT
                                    do! arrayCopy part i32Zero src w size
                                    return part
                                })
                })
            | None -> None
        | _ -> None
    // ── Array.chunkBySize size arr — consecutive pieces of `size` elements, the last one shorter; ArgumentException for a size below 1 ──
    | "chunkBySize" ->
        match fableArgs, wArgs, ty with
        | [ _; arrArg ], [ wSize; wSrc ], WType.Ref(resArrIdx, _) ->
            match arrElemT arrArg.Type with
            | Some eFT ->
                let elem = arrayAccessFor ctx eFT (mapTypeKnown ctx eFT)
                Some(wasm {
                    let! size = wSize
                    let! src = wSrc
                    let! len = arrayLen src
                    do! wasmWhen (leS size i32Zero) (raiseNet Net.Argument)
                    return! arrayBuiltBy resArrIdx (WType.Ref(resArrIdx, false)) (div_ (add len (sub size i32One)) size) (fun c ->
                                wasm {
                                    let! start = mul c size
                                    let! count = wasmIf (gtS (sub len start) size) size (sub len start)
                                    let! part = arrayNew elem.TypeIdx count elem.Default elem.RefT
                                    do! arrayCopy part i32Zero src start count
                                    return part
                                })
                })
            | None -> None
        | _ -> None
    // ── Array.splitInto count arr — at most `count` pieces as even as they can be, the first (length % pieces) of them one longer; ArgumentException for a count below 1 ──
    | "splitInto" ->
        match fableArgs, wArgs, ty with
        | [ _; arrArg ], [ wCount; wSrc ], WType.Ref(resArrIdx, _) ->
            match arrElemT arrArg.Type with
            | Some eFT ->
                let elem = arrayAccessFor ctx eFT (mapTypeKnown ctx eFT)
                Some(wasm {
                    let! count = wCount
                    let! src = wSrc
                    let! len = arrayLen src
                    do! wasmWhen (leS count i32Zero) (raiseNet Net.Argument)
                    let! pieces = wasmIf (gtS count len) len count
                    let! whole = div_ len (wasmIf (eq pieces i32Zero) i32One pieces)
                    let! extra = sub len (mul whole pieces)
                    return! arrayBuiltBy resArrIdx (WType.Ref(resArrIdx, false)) pieces (fun c ->
                                wasm {
                                    let! start = add (mul c whole) (wasmIf (ltS c extra) c extra)
                                    let! size = add whole (wasmIf (ltS c extra) i32One i32Zero)
                                    let! part = arrayNew elem.TypeIdx size elem.Default elem.RefT
                                    do! arrayCopy part i32Zero src start size
                                    return part
                                })
                })
            | None -> None
        | _ -> None
    // ── Array.zip3 / unzip3 — arrays of triples and back; ArgumentException when the lengths differ ──
    | "zip3" ->
        match fableArgs, wArgs with
        | [ xs; ys; zs ], [ wX; wY; wZ ] ->
            match arrElemT xs.Type, arrElemT ys.Type, arrElemT zs.Type with
            | Some xFT, Some yFT, Some zFT ->
                let xT, yT, zT = mapTypeKnown ctx xFT, mapTypeKnown ctx yFT, mapTypeKnown ctx zFT
                let tupleIdx = getOrAddTupleType ctx [ xT; yT; zT ]
                let tupleRefT = WType.Ref(tupleIdx, false)
                let resArrIdx = getOrAddArrayType ctx tupleRefT
                Some(wasm {
                    let! a = wX
                    let! b = wY
                    let! c = wZ
                    do! wasmWhen (wasmOr (ne (arrayLen a) (arrayLen b)) (ne (arrayLen a) (arrayLen c))) (raiseNet Net.Argument)
                    return! arrayBuiltBy resArrIdx (WType.Ref(resArrIdx, false)) (arrayLen a) (fun i ->
                                structNew tupleIdx [ arrayGet a i xT; arrayGet b i yT; arrayGet c i zT ] tupleRefT)
                })
            | _ -> None
        | _ -> None
    | "unzip3" ->
        match fableArgs, ty with
        | [ arrArg ], WType.Ref(resTupleIdx, _) ->
            match arrElemT arrArg.Type with
            | Some(Fable.Type.Tuple([ ta; tb; tc ], _) as tripleFT) ->
                let aT, bT, cT = mapTypeKnown ctx ta, mapTypeKnown ctx tb, mapTypeKnown ctx tc
                let tripleT = mapTypeKnown ctx tripleFT
                let aAcc, bAcc, cAcc = arrayAccessFor ctx ta aT, arrayAccessFor ctx tb bT, arrayAccessFor ctx tc cT
                Some(wasm {
                    let! src = transform ctx arrArg
                    let! n = arrayLen src
                    let! aArr = arrayNew aAcc.TypeIdx n aAcc.Default aAcc.RefT
                    let! bArr = arrayNew bAcc.TypeIdx n bAcc.Default bAcc.RefT
                    let! cArr = arrayNew cAcc.TypeIdx n cAcc.Default cAcc.RefT
                    do! Wasm.for_ n (fun idx -> wasm {
                            let! t = arrayGet src idx tripleT
                            do! aAcc.Write aArr idx (structGet t 0 aT)
                            do! bAcc.Write bArr idx (structGet t 1 bT)
                            return! cAcc.Write cArr idx (structGet t 2 cT)
                        })
                    return structNew resTupleIdx [ aArr; bArr; cArr ] (WType.Ref(resTupleIdx, false))
                })
            | _ -> None
        | _ -> None
    // ── Array.mapi2 / iteri2 — `f index x y` over two arrays of the same length (ArgumentException otherwise) ──
    | "mapIndexed2" | "iterateIndexed2" ->
        match fableArgs with
        | [ TernaryLambda(ix, x, y, body); xs; ys ] ->
            match arrElemT xs.Type, arrElemT ys.Type with
            | Some xFT, Some yFT ->
                let xT, yT = mapTypeKnown ctx xFT, mapTypeKnown ctx yFT
                let wBody = transform (ctx.WithLocal(ix.Name, WType.I32).WithLocal(x.Name, xT).WithLocal(y.Name, yT)) body
                let call i xv yv = WExpr.Let(ix.Name, i, WExpr.Let(x.Name, xv, WExpr.Let(y.Name, yv, wBody)))
                if selector = "iterateIndexed2" then
                    Some(wasm {
                        let! a = transform ctx xs
                        let! b = transform ctx ys
                        do! wasmWhen (ne (arrayLen a) (arrayLen b)) (raiseNet Net.Argument)
                        do! Wasm.for_ (arrayLen a) (fun i -> call i (arrayGet a i xT) (arrayGet b i yT))
                    })
                else
                    let res = arrayAccessFor ctx body.Type (mapTypeKnown ctx body.Type)
                    Some(wasm {
                        let! a = transform ctx xs
                        let! b = transform ctx ys
                        let! n = arrayLen a
                        do! wasmWhen (ne n (arrayLen b)) (raiseNet Net.Argument)
                        let! dst = arrayNew res.TypeIdx n res.Default res.RefT
                        do! Wasm.for_ n (fun i -> res.Write dst i (call i (arrayGet a i xT) (arrayGet b i yT)))
                        return dst
                    })
            | _ -> None
        | _ -> None
    // ── Array.removeAt index arr / insertAt index x arr / updateAt index x arr — a new array; ArgumentException when the index leaves the array (insertAt may take its end) ──
    | "removeAt" | "insertAt" | "updateAt" ->
        match arrElemT (List.last fableArgs).Type with
        | Some eFT when fableArgs.Length = (if selector = "removeAt" then 2 else 3) ->
            let elem = arrayAccessFor ctx eFT (mapTypeKnown ctx eFT)
            let wI, wSrc = List.head wArgs, List.last wArgs
            match selector with
            | "removeAt" ->
                Some(wasm {
                    let! i = wI
                    let! src = wSrc
                    let! len = arrayLen src
                    do! wasmWhen (wasmOr (ltS i i32Zero) (geS i len)) (raiseNet Net.Argument)
                    let! dst = arrayNew elem.TypeIdx (sub len i32One) elem.Default elem.RefT
                    do! arrayCopy dst i32Zero src i32Zero i
                    do! arrayCopy dst i src (add i i32One) (sub (sub len i) i32One)
                    return dst
                })
            | "insertAt" ->
                Some(wasm {
                    let! i = wI
                    let! v = List.item 1 wArgs
                    let! src = wSrc
                    let! len = arrayLen src
                    do! wasmWhen (wasmOr (ltS i i32Zero) (gtS i len)) (raiseNet Net.Argument)
                    let! dst = arrayNew elem.TypeIdx (add len i32One) elem.Default elem.RefT
                    do! arrayCopy dst i32Zero src i32Zero i
                    do! elem.Write dst i v
                    do! arrayCopy dst (add i i32One) src i (sub len i)
                    return dst
                })
            | _ ->
                Some(wasm {
                    let! i = wI
                    let! v = List.item 1 wArgs
                    let! src = wSrc
                    let! len = arrayLen src
                    do! wasmWhen (wasmOr (ltS i i32Zero) (geS i len)) (raiseNet Net.Argument)
                    let! dst = arrayNew elem.TypeIdx len elem.Default elem.RefT
                    do! arrayCopy dst i32Zero src i32Zero len
                    do! elem.Write dst i v
                    return dst
                })
        | _ -> None
    // ── Array.unfold generator state — the elements come newest first into a list (one step of the generator each, until it says None), and the array is filled from the back ──
    | "unfold" when (match resultFableType with ArrayOf _ -> true | _ -> false) ->
        match fableArgs, resultFableType with
        | [ UnaryLambda(farg, fbody); stateArg ], ArrayOf eFT ->
            let eT = mapTypeKnown ctx eFT
            match tryListTypeInfoFromElemType ctx eFT with
            | Some(_, consIdx) ->
                let s = mkListShape eT consIdx
                let gen = LabelGen("aunf")
                let arrIdx = getOrAddArrayTypeFor ctx eFT eT
                WasmGc.Transforms.ListTransforms.unfoldReversed transform ctx s farg fbody stateArg
                |> Option.map (fun reversed ->
                    wasm {
                        let! lst = reversed
                        let! len = listLength gen s lst
                        let! arr = arrayNew arrIdx len (makeNumericZero eT) (WType.Ref(arrIdx, false))
                        do! listFold gen s lst (sub len i32One) WType.I32
                                (fun idx elem -> sequence [ arraySet arr idx elem; sub idx i32One ])
                        return arr
                    })
            | None -> None
        | _ -> None
    // ── Array.replicate n x — n copies of x (x is evaluated once); ArgumentException for a negative count ──
    | "replicate" when (match resultFableType with ArrayOf _ -> true | _ -> false) ->
        match fableArgs, wArgs, resultFableType with
        | [ _; _ ], [ wN; wX ], ArrayOf eFT ->
            let eT = mapTypeKnown ctx eFT
            let arrIdx = getOrAddArrayTypeFor ctx eFT eT
            Some(wasm {
                let! n = wN
                do! wasmWhen (ltS n i32Zero) (raiseNet Net.Argument)
                return! arrayNew arrIdx n wX (WType.Ref(arrIdx, false))
            })
        | _ -> None
    // Array.init / initialize
    | ("init" | "initialize") when (match resultFableType with ArrayOf _ -> true | _ -> false) ->
        match fableArgs with
        | [lenArg; UnaryLambda(farg, fbody)]
        | [lenArg; UnaryLambda(farg, fbody); _]
        | [_; lenArg; UnaryLambda(farg, fbody)] ->
            let wLen = transform ctx lenArg
            let resultFableT = match resultFableType with | ArrayOf t -> t | _ -> Fable.Type.Any
            let resultElemT = mapTypeKnown ctx resultFableT
            let resultArrIdx = getOrAddArrayTypeFor ctx resultFableT resultElemT
            let resultArrRefT = WType.Ref(resultArrIdx, false)
            let gen = LabelGen("ainit")
            let ctx' = ctx.WithLocal(farg.Name, WType.I32)
            let wBody = transform ctx' fbody
            Some(wasm {
                let! res = arrayNew resultArrIdx wLen (makeNumericZero resultElemT) resultArrRefT
                do! Wasm.for_ (arrayLen res) (fun idx ->
                        WExpr.Let(farg.Name, idx,
                            arraySet res idx wBody))
                return res
            })
        | _ -> None
    // ── Array.reduce f arr — fold from the first element as accumulator; reduceBack from the last, `f element state`.  ArgumentException when empty ──
    | ("reduce" | "reduceBack") ->
        match fableArgs with
        | [BinaryLambda(farg1, farg2, fbody); arrArg] ->
            match arrElemT arrArg.Type with
            | Some elemFableT ->
                let back       = selector = "reduceBack"
                let elemT      = mapTypeKnown ctx elemFableT
                let wArr       = transform ctx arrArg
                let ctx'       = ctx.WithLocal(farg1.Name, elemT).WithLocal(farg2.Name, elemT)
                let wBody      = transform ctx' fbody
                Some(wasm {
                    let! src = wArr
                    let! len = arrayLen src
                    do! wasmWhen (ltS len (i32Const 1)) (raiseNet Net.Argument)
                    let! acc = mutTy elemT (arrayGet src (if back then sub len (i32Const 1) else i32Const 0) elemT)
                    let! i = mut (if back then sub len (i32Const 2) else i32Const 1)
                    while! (if back then geS i.Val (i32Const 0) else ltS i.Val len) do
                        let item = arrayGet src i.Val elemT
                        do! acc.Set(if back then WExpr.Let(farg1.Name, item, WExpr.Let(farg2.Name, acc.Val, wBody))
                                    else WExpr.Let(farg1.Name, acc.Val, WExpr.Let(farg2.Name, item, wBody)))
                        do! i.Set(if back then sub i.Val (i32Const 1) else add i.Val (i32Const 1))
                    return acc.Val
                })
            | None -> None
        | _ -> None
    // ── Array.sum arr — fold with additive zero ──
    | "sum" | "sumBy" ->
        let proj, arrArg =
            match fableArgs with
            | UnaryLambda(x, body) :: arr :: _ -> Some(x, body), Some arr
            | arr :: _ -> None, Some arr
            | [] -> None, None
        match arrArg |> Option.bind (fun arr -> arrElemT arr.Type |> Option.map (fun t -> arr, t)) with
        | Some(arr, elemFableT) ->
            let elemT = mapTypeKnown ctx elemFableT
            let a = mkArrayShape elemT (getOrAddArrayTypeFor ctx elemFableT elemT)
            // the sum has the type of the projection (`sumBy float` over ints), else of the elements
            let sumT = match proj with Some(_, body) -> mapTypeKnown ctx body.Type | None -> elemT
            let term =
                match proj with
                | Some(x, body) ->
                    let wBody = transform (ctx.WithLocal(x.Name, elemT)) body
                    (fun elem -> WExpr.Let(x.Name, elem, wBody))
                | None -> id
            Some(arrayFold (LabelGen "asum") a (transform ctx arr) (makeNumericZero sumT) sumT
                    (fun acc elem -> checkedAdd acc (term elem) sumT))
        | None -> None
    // ── Array.min / Array.max — fold from first element, keep extreme ──
    | "min" | "minBy" | "max" | "maxBy" ->
        // F# keeps the FIRST extreme: the accumulator is replaced only when the new key is strictly smaller
        // (larger).  Comparison is `<` / `>` on the key: IEEE for floats (NaN never wins), ordinal for strings,
        // structural for records / unions / tuples.
        let isMin = selector.StartsWith "min"
        let proj, arrArg =
            match fableArgs with
            | UnaryLambda(x, body) :: arr :: _ -> Some(x, body), Some arr
            | arr :: _ -> None, Some arr
            | [] -> None, None
        match arrArg |> Option.bind (fun arr -> arrElemT arr.Type |> Option.map (fun t -> arr, t)) with
        | Some(arr, elemFableT) ->
            let elemT = mapTypeKnown ctx elemFableT
            let keyFT = match proj with Some(_, body) -> body.Type | None -> elemFableT
            let keyT = mapTypeKnown ctx keyFT
            let a = mkArrayShape elemT (getOrAddArrayTypeFor ctx elemFableT elemT)
            let key =
                match proj with
                | Some(x, body) ->
                    let wBody = transform (ctx.WithLocal(x.Name, elemT)) body
                    (fun elem -> WExpr.Let(x.Name, elem, wBody))
                | None -> id
            let better (k: WExpr) (best: WExpr) =
                let unsigned = isUnsignedInt keyFT
                match keyT with
                | WType.I32 | WType.I64 | WType.F32 | WType.F64 ->
                    WExpr.Compare((match isMin, unsigned with
                                   | true, false -> WCompareOp.LtS | true, true -> WCompareOp.LtU
                                   | false, false -> WCompareOp.GtS | false, true -> WCompareOp.GtU), k, best)
                | _ ->
                    WExpr.Compare((if isMin then WCompareOp.LtS else WCompareOp.GtS),
                                  WasmGc.Runtime.Equality.compareValues ctx keyT k best, i32Const 0)
            Some(wasm {
                let! src = transform ctx arr
                let! len = arrayLen src
                do! wasmWhen (eq len i32Zero) (raiseNet Net.Argument)
                let! best = mutTy elemT (a.Get(src, i32Const 0))
                let! bestKey = mutTy keyT (key best.Val)
                let! i = mut (i32Const 1)
                while! (ltS i.Val len) do
                    let! e = a.Get(src, i.Val)
                    let! k = key e
                    do! wasmWhen (better k bestKey.Val) (sequence [ best.Set e; bestKey.Set k ])
                    do! i.Set(add i.Val (i32Const 1))
                return best.Val
            })
        | None -> None
    // ── Array.rev arr — new array with elements in reverse order ──
    | ("rev" | "reverse") ->
        let arrArgOpt = fableArgs |> List.tryFind (fun a -> arrElemT a.Type |> Option.isSome)
        match arrArgOpt with
        | Some arrArg ->
            match arrElemT arrArg.Type with
            | Some elemFableT ->
                let elemT      = mapTypeKnown ctx elemFableT
                let arrTypeIdx = getOrAddArrayTypeFor ctx elemFableT elemT
                let arrRefT    = WType.Ref(arrTypeIdx, false)
                let wArr       = transform ctx arrArg
                let gen        = LabelGen("arv")
                Some(wasm {
                    let! src = wArr
                    let! len = arrayLen src
                    let! res = arrayNew arrTypeIdx len (makeNumericZero elemT) arrRefT
                    do! Wasm.for_ len (fun i ->
                            arraySet res i (arrayGet src (sub (sub len (i32Const 1)) i) elemT))
                    return res
                })
            | None -> None
        | None -> None
    // ── Array.zip arr1 arr2 — parallel arrays → array of pairs ──
    | "zip" ->
        match fableArgs with
        | (arr1Arg :: arr2Arg :: _) ->
            match arrElemT arr1Arg.Type, arrElemT arr2Arg.Type with
            | Some e1FT, Some e2FT ->
                let e1T = mapTypeKnown ctx e1FT
                let e2T = mapTypeKnown ctx e2FT
                let tupleFableT = Fable.Type.Tuple([e1FT; e2FT], false)
                let tupleWType  = mapTypeKnown ctx tupleFableT
                let tupleIdx = getOrAddTupleType ctx [e1T; e2T]
                let tupleRefT   = WType.Ref(tupleIdx, false)
                let resArrIdx   = getOrAddArrayType ctx tupleRefT
                let resArrRefT  = WType.Ref(resArrIdx, false)
                let wArr1 = transform ctx arr1Arg
                let wArr2 = transform ctx arr2Arg
                let gen = LabelGen("azip")
                let a1ArrIdx = getOrAddArrayTypeFor ctx e1FT e1T
                let a2ArrIdx = getOrAddArrayTypeFor ctx e2FT e2T
                Some(wasm {
                    let! a1 = wArr1
                    let! a2 = wArr2
                    do! equalLengths a1 a2
                    return! arrayBuiltBy resArrIdx resArrRefT (arrayLen a1) (fun idx ->
                                structNew tupleIdx [arrayGet a1 idx e1T; arrayGet a2 idx e2T] tupleRefT)
                })
            | _ -> None
        | _ -> None
    // ── Array.pairwise arr — the pairs of neighbours: [| (a0, a1); (a1, a2); … |], empty below two elements ──
    | "pairwise" ->
        match fableArgs with
        | [arrArg] ->
            match arrElemT arrArg.Type with
            | Some eFT ->
                let eT = mapTypeKnown ctx eFT
                let tupleIdx = getOrAddTupleType ctx [eT; eT]
                let tupleRefT = WType.Ref(tupleIdx, false)
                let resArrIdx = getOrAddArrayType ctx tupleRefT
                let resArrRefT = WType.Ref(resArrIdx, false)
                let wArr = transform ctx arrArg
                Some(wasm {
                    let! a = wArr
                    // no element or one: no pair (a length of -1 would trap)
                    let! n = wasmIf (WExpr.Compare(WCompareOp.GtS, arrayLen a, i32Zero)) (sub (arrayLen a) i32One) i32Zero
                    return! arrayBuiltBy resArrIdx resArrRefT n (fun idx ->
                                structNew tupleIdx [arrayGet a idx eT; arrayGet a (add idx i32One) eT] tupleRefT)
                })
            | None -> None
        | _ -> None
    // ── Array.indexed arr — [| (0, a0); (1, a1); … |] ──
    | "indexed" ->
        match fableArgs with
        | [arrArg] ->
            match arrElemT arrArg.Type with
            | Some eFT ->
                let eT = mapTypeKnown ctx eFT
                let tupleIdx = getOrAddTupleType ctx [WType.I32; eT]
                let tupleRefT = WType.Ref(tupleIdx, false)
                let resArrIdx = getOrAddArrayType ctx tupleRefT
                let resArrRefT = WType.Ref(resArrIdx, false)
                let wArr = transform ctx arrArg
                Some(wasm {
                    let! a = wArr
                    return! arrayBuiltBy resArrIdx resArrRefT (arrayLen a) (fun idx ->
                                structNew tupleIdx [idx; arrayGet a idx eT] tupleRefT)
                })
            | None -> None
        | _ -> None
    // ── Array.unzip arr — array of pairs → two arrays ─────────────────────
    | "unzip" ->
        match fableArgs with
        | [arrArg] ->
            match arrElemT arrArg.Type with
            | Some(MaybeTuple(ta, tb)) ->
                let aT      = mapTypeKnown ctx ta
                let bT      = mapTypeKnown ctx tb
                let pairT   = mapTypeKnown ctx (Fable.Type.Tuple([ta; tb], false))
                match pairT with
                | WType.Ref(pairIdx, _) ->
                    let aArrIdx = getOrAddArrayTypeFor ctx ta aT
                    let bArrIdx = getOrAddArrayTypeFor ctx tb bT
                    let aArrRefT = WType.Ref(aArrIdx, false)
                    let bArrRefT = WType.Ref(bArrIdx, false)
                    let arrATupleWT = WType.Ref(aArrIdx, false)
                    let arrBTupleWT = WType.Ref(bArrIdx, false)
                    let _ = mapTypeKnown ctx (Fable.Type.Tuple([Fable.Type.Array(ta, Fable.ArrayKind.MutableArray); Fable.Type.Array(tb, Fable.ArrayKind.MutableArray)], false))
                    let resultTupleIdx = getOrAddTupleType ctx [arrATupleWT; arrBTupleWT]
                    let resultTupleRefT = WType.Ref(resultTupleIdx, false)
                    let pairArrIdx = getOrAddArrayType ctx pairT
                    let pairArrRefT = WType.Ref(pairArrIdx, false)
                    let wArr  = transform ctx arrArg
                    let gen = LabelGen("aunz")
                    Some(wasm {
                        let! src = wArr
                        let! n = arrayLen src
                        let! aArr = arrayNew aArrIdx n (makeNumericZero aT) aArrRefT
                        let! bArr = arrayNew bArrIdx n (makeNumericZero bT) bArrRefT
                        do! Wasm.for_ n (fun idx -> wasm {
                            let! p = arrayGet src idx pairT
                            do! arraySet aArr idx (structGet p 0 aT)
                            return! arraySet bArr idx (structGet p 1 bT)
                        })
                        return structNew resultTupleIdx [aArr; bArr] resultTupleRefT
                    })
                | _ -> None
            | _ -> None
        | _ -> None
    // ── Array.map2 f arr1 arr2 — apply f to each pair, collecting results ──
    | "map2" ->
        match fableArgs with
        | (BinaryLambda(farg1, farg2, fbody) :: arr1Arg :: arr2Arg :: _) ->
            match arrElemT arr1Arg.Type, arrElemT arr2Arg.Type with
            | Some e1FT, Some e2FT ->
                let e1T = mapTypeKnown ctx e1FT
                let e2T = mapTypeKnown ctx e2FT
                let resultFT = fbody.Type
                let resultET = mapTypeKnown ctx resultFT
                let resArrIdx  = getOrAddArrayTypeFor ctx resultFT resultET
                let resArrRefT = WType.Ref(resArrIdx, false)
                let arr1ArrIdx = getOrAddArrayTypeFor ctx e1FT e1T
                let arr2ArrIdx = getOrAddArrayTypeFor ctx e2FT e2T
                let wArr1 = transform ctx arr1Arg
                let wArr2 = transform ctx arr2Arg
                let wBody = transform (ctx.WithLocal(farg1.Name, e1T).WithLocal(farg2.Name, e2T)) fbody
                let gen = LabelGen("am2")
                Some(wasm {
                    let! a1 = wArr1
                    let! a2 = wArr2
                    do! equalLengths a1 a2
                    let! n = arrayLen a1
                    let! res = arrayNew resArrIdx n (makeNumericZero resultET) resArrRefT
                    do! Wasm.for_ n (fun idx ->
                            arraySet res idx
                                (WExpr.Let(farg1.Name, arrayGet a1 idx e1T,
                                    WExpr.Let(farg2.Name, arrayGet a2 idx e2T,
                                        wBody))))
                    return res
                })
            | _ -> None
        | _ -> None
    // ── Array.fold2 / forAll2 / exists2 / iter2 over two arrays of one length (ArgumentException otherwise); forall2 / exists2 stop at the first pair that decides ──
    | "fold2" | "forAll2" | "exists2" | "iterate2" ->
        let shape =
            match selector, fableArgs with
            | "fold2", [ TernaryLambda(acc, x, y, body); init; xs; ys ] -> Some(Some(acc, init), x, y, body, xs, ys)
            | ("forAll2" | "exists2" | "iterate2"), [ BinaryLambda(x, y, body); xs; ys ] -> Some(None, x, y, body, xs, ys)
            | _ -> None
        match shape with
        | None -> None
        | Some(fold, x, y, body, xs, ys) ->
            match arrElemT xs.Type, arrElemT ys.Type with
            | Some xFT, Some yFT ->
                let xT = mapTypeKnown ctx xFT
                let yT = mapTypeKnown ctx yFT
                let ctx' = ctx.WithLocal(x.Name, xT).WithLocal(y.Name, yT)
                let ctx' = match fold with Some(acc, init) -> ctx'.WithLocal(acc.Name, mapTypeKnown ctx init.Type) | None -> ctx'
                let wBody = transform ctx' body
                // the state: the accumulator (fold2), the verdict so far (forall2 holds until a pair fails, exists2 fails until one holds), or nothing (iter2)
                let stateT, init, continues, next =
                    match selector, fold with
                    | "fold2", Some(acc, init) ->
                        mapTypeKnown ctx init.Type, transform ctx init, (fun _ -> i32Const 1),
                        (fun st xv yv -> WExpr.Let(acc.Name, st, WExpr.Let(x.Name, xv, WExpr.Let(y.Name, yv, wBody))))
                    | "iterate2", _ ->
                        WType.I32, i32Const 0, (fun _ -> i32Const 1),
                        (fun st xv yv -> WExpr.Sequence [ WExpr.Let(x.Name, xv, WExpr.Let(y.Name, yv, wBody)); st ])
                    | _ ->
                        let undecided = if selector = "forAll2" then 1 else 0
                        WType.I32, i32Const undecided, (fun st -> eq st (i32Const undecided)),
                        (fun _ xv yv -> WExpr.Let(x.Name, xv, WExpr.Let(y.Name, yv, wBody)))
                ignore (getOrAddArrayTypeFor ctx xFT xT)
                ignore (getOrAddArrayTypeFor ctx yFT yT)
                Some(wasm {
                    let! a = transform ctx xs
                    let! b = transform ctx ys
                    do! equalLengths a b
                    let! n = arrayLen a
                    let! st = mutTy stateT init
                    let! i = mut (i32Const 0)
                    while! (wasmAnd (continues st.Val) (ltS i.Val n)) do
                        do! st.Set(next st.Val (arrayGet a i.Val xT) (arrayGet b i.Val yT))
                        do! i.Set(add i.Val (i32Const 1))
                    // iter2 is unit: nothing stays on the stack
                    return! (if selector = "iterate2" then WExpr.Nop else st.Val)
                })
            | _ -> None
    // ── Array.sortWith cmp arr — insertion sort with inline comparator ──
    | "sortWith" ->
        let cmpArgOpt = fableArgs |> List.tryHead
        let cmpParts =
            match cmpArgOpt with
            | None -> None
            | Some (BinaryLambda(arg1, arg2, body)) ->
                Some(arg1, arg2, body)
            | _ -> None
        match cmpParts with
        | None -> None
        | Some(farg1, farg2, fbody) ->
        let arrArgOpt = fableArgs |> List.tryFind (fun a -> arrElemT a.Type |> Option.isSome)
        match arrArgOpt with
        | None -> None
        | Some arrArg ->
        match arrElemT arrArg.Type with
        | None -> None
        | Some elemFableT ->
        let elemT      = mapTypeKnown ctx elemFableT
        let (arrElemT, arrDefault) =
            match elemT with
            | WType.Ref(idx, _) -> WType.Ref(idx, true), WExpr.Const(WConst.Null(WType.Ref(idx, true)))
            | t -> t, makeNumericZero t
        let readElem arrExpr idxExpr =
            match elemT with
            | WType.Ref(idx, false) ->
                cast (arrayGet arrExpr idxExpr arrElemT) (WType.Ref(idx, false))
            | _ -> arrayGet arrExpr idxExpr elemT
        let writeElem arrExpr idxExpr valExpr =
            arraySet arrExpr idxExpr valExpr
        let arrTypeIdx = getOrAddArrayTypeFor ctx elemFableT arrElemT
        let arrRefT    = WType.Ref(arrTypeIdx, false)
        let wArr       = transform ctx arrArg
        let ctx'       = ctx.WithLocal(farg1.Name, elemT)
        let ctx''      = ctx'.WithLocal(farg2.Name, elemT)
        let wCmp       = transform ctx'' fbody
        let inlineCmp aExpr bExpr =
            WExpr.Let(farg1.Name, aExpr,
                WExpr.Let(farg2.Name, bExpr,
                    wCmp))
        let gen = LabelGen("asw")
        Some(wasm {
            let! src = wArr
            let! len = arrayLen src
            let! res = arrayNew arrTypeIdx len arrDefault arrRefT
            do! arrayCopy res (i32Const 0) src (i32Const 0) len
            do! mergeSortInPlace res len elemT readElem writeElem inlineCmp
            return res
        })
    // ── Array.sort / sortDescending / sortBy / sortByDescending / sortInPlace / sortInPlaceBy ──
    // The ordering is the comparer Fable passes (`ObjectExpr { Compare = … }`: numbers, strings, structural),
    // applied to the key (the projection, evaluated once per element, or the element itself).  Stable;
    // Descending swaps the comparer's operands.  The copying variants return a fresh array.
    | "sort" | "sortDescending" | "sortBy" | "sortByDescending" | "sortInPlace" | "sortInPlaceBy" ->
        let descending, inPlace = selector.EndsWith "Descending", selector.StartsWith "sortInPlace"
        let parts =
            match fableArgs with
            | [ UnaryLambda(x, projBody); arrArg; cmpArg ] -> Some(Some(x, projBody), arrArg, cmpArg)
            | [ arrArg; cmpArg ] -> Some(None, arrArg, cmpArg)
            | _ -> None
        match parts with
        | Some(proj, arrArg, ComparerLambda(ca, cb, cbody)) ->
            match arrElemT arrArg.Type with
            | Some elemFableT ->
                let elemT = mapTypeKnown ctx elemFableT
                let keyT = match proj with Some(_, body) -> mapTypeKnown ctx body.Type | None -> elemT
                let elem, key = arrayAccessFor ctx elemFableT elemT, arrayAccess ctx keyT      // the keys are a temporary: they need not be packed
                let wCmp = transform (ctx.WithLocal(ca.Name, keyT).WithLocal(cb.Name, keyT)) cbody
                let ordered ka kb = WExpr.Let(ca.Name, ka, WExpr.Let(cb.Name, kb, wCmp))
                let cmp = if descending then (fun a b -> ordered b a) else ordered
                let wProj = proj |> Option.map (fun (x, body) -> x, transform (ctx.WithLocal(x.Name, elemT)) body)
                let sortStmt (arr: WExpr) (len: WExpr) : WExpr =
                    match wProj with
                    | None -> mergeSortInPlace arr len elemT elem.Read elem.Write cmp
                    | Some(x, projBody) ->
                        wasm {
                            let! keys = arrayNew key.TypeIdx len key.Default key.RefT
                            do! indexedLoop (LabelGen "akey") len (fun i ->
                                    key.Write keys i (WExpr.Let(x.Name, elem.Read arr i, projBody)))
                            do! mergeSortKeyed arr len elemT elem.Read elem.Write (Some(keys, keyT, key.Read, key.Write)) cmp
                        }
                if inPlace then
                    Some(wasm {
                        let! src = transform ctx arrArg
                        do! sortStmt src (arrayLen src)
                    })
                else
                    Some(wasm {
                        let! src = transform ctx arrArg
                        let! len = arrayLen src
                        let! copy = arrayNew elem.TypeIdx len elem.Default elem.RefT
                        do! arrayCopy copy (i32Const 0) src (i32Const 0) len
                        do! sortStmt copy len
                        return copy
                    })
            | None -> None
        | _ -> None
    // ── Array.findIndex pred arr — first index where pred holds, -1 if none ──
    | "findIndex" | "tryFindIndex" | "findIndexBack" | "tryFindIndexBack" ->
        match fableArgs with
        | [UnaryLambda(farg, fbody); arrArg] ->
            match arrElemT arrArg.Type with
            | Some elemFableT ->
                let elemT      = mapTypeKnown ctx elemFableT
                let arrTypeIdx = getOrAddArrayTypeFor ctx elemFableT elemT
                let a          = mkArrayShape elemT arrTypeIdx
                let gen        = LabelGen("afidx")
                let wArr       = transform ctx arrArg
                let ctx'       = ctx.WithLocal(farg.Name, elemT)
                let wPred      = transform ctx' fbody
                let index =
                    (if selector.EndsWith "Back" then arraySearchBack else arraySearch) gen a wArr WType.I32
                        (fun elem -> WExpr.Let(farg.Name, elem, wPred))
                        (fun idx _elem -> idx)
                        (i32Const -1)
                // findIndex raises KeyNotFoundException when nothing matches; tryFindIndex is `int option`
                // (a wrapper struct for the primitive, null = None)
                let isTry = selector.StartsWith "try"
                let optionIdx = getOrAddOptionType ctx WType.I32
                Some(wasm {
                    let! i = index
                    let missing = ltS i (i32Const 0)
                    return! (if isTry then wasmIf missing (WExpr.Const(WConst.Null ty)) (structNew optionIdx [ i ] ty)
                             else wasmIf missing (raiseNet Net.KeyNotFound) i)
                })
            | None -> None
        | _ -> None
    // ── Array.contains needle arr — true (1) if any element equals needle ──
    | "contains" ->
        let tryGetNeedleAndArr () =
            match fableArgs |> List.tryFindIndex (fun a -> arrElemT a.Type |> Option.isSome) with
            | Some idx when idx > 0 -> Some(fableArgs.[idx - 1], fableArgs.[idx])
            | _ -> None
        match tryGetNeedleAndArr () with
        | Some(needle, arrArg) ->
            match arrElemT arrArg.Type with
            | Some elemFableT ->
                let elemT      = mapTypeKnown ctx elemFableT
                let arrTypeIdx = getOrAddArrayTypeFor ctx elemFableT elemT
                let a          = mkArrayShape elemT arrTypeIdx
                let gen        = LabelGen("acont")
                let wArr       = transform ctx arrArg
                let wNeedle    = transform ctx needle
                Some(wasm {
                    let! needle = wNeedle
                    return! arrayExists gen a wArr
                        (fun elem -> WasmGc.Runtime.Equality.structuralEquals ctx elem needle)   // by content: strings, records, unions
                })
            | None -> None
        | None -> None
    // ── Array.scan f init arr — fold storing all intermediate accumulators ─────
    | "scan" ->
        match fableArgs with
        | [BinaryLambda(farg1, farg2, fbody); initArg; arrArg]
        | [BinaryLambda(farg1, farg2, fbody); initArg; arrArg; _] ->
            match arrElemT arrArg.Type with
            | Some elemFableT ->
                let accumFableT = initArg.Type
                let elemT    = mapTypeKnown ctx elemFableT
                let accT     = mapTypeKnown ctx accumFableT
                let arrTypeIdx  = getOrAddArrayTypeFor ctx elemFableT elemT
                let accArrIdx = getOrAddArrayTypeFor ctx accumFableT accT
                let srcA      = mkArrayShape elemT arrTypeIdx
                let srcRefT  = WType.Ref(arrTypeIdx, false)
                let accArrRefT = WType.Ref(accArrIdx, false)
                let wArr  = transform ctx arrArg
                let wInit = transform ctx initArg
                let gen = LabelGen("scan")
                let ctx'  = ctx.WithLocal(farg1.Name, accT).WithLocal(farg2.Name, elemT)
                let wBody = transform ctx' fbody
                Some(wasm {
                    let! src = wArr
                    let! res = arrayNew accArrIdx (add (arrayLen src) (i32Const 1)) (makeNumericZero accT) accArrRefT
                    let! acc = mutTy accT wInit
                    do! arraySet res (i32Const 0) acc.Val
                    do! arrayIteri gen srcA src (fun idx elem ->
                            WExpr.Let(farg1.Name, acc.Val,
                                WExpr.Let(farg2.Name, elem, wasm {
                                    do! acc.Set(wBody)
                                    return! arraySet res (add idx (i32Const 1)) acc.Val
                                })))
                    return res
                })
            | None -> None
        | _ -> None
    // ── Array.toList arr — convert GC array to linked list (right-to-left cons) ──
    | "toList" when (match resultFableType with | ListOf _ -> true | _ -> false) ->
        match List.tryHead fableArgs with
        | None -> None
        | Some arrArg ->
        match arrElemT arrArg.Type with
        | None -> None
        | Some elemFableT ->
        match tryListTypeInfoFromElemType ctx elemFableT with
        | None -> None
        | Some(elemT, consIdx) ->
            let s      = mkListShape elemT consIdx
            let gen    = LabelGen("atl")
            let wArr   = transform ctx arrArg
            let arrRefT = mapTypeKnown ctx arrArg.Type
            Some(wasm {
                let! a = wArr
                return! arrayToListRev gen s a (arrayLen a)
                    (fun ar i -> arrayGet ar i elemT)
            })
    // ── Array.append arr1 arr2 — new array = arr1 ++ arr2 ────────────────────
    | "append" ->
        match fableArgs with
        | [arrArg1; _]
        | [arrArg1; _; _] when arrElemT arrArg1.Type |> Option.isSome ->
            match arrElemT arrArg1.Type with
            | Some elemFableT ->
                let elemT = mapTypeKnown ctx elemFableT
                let arrTypeIdx = getOrAddArrayTypeFor ctx elemFableT elemT
                let arrRefT = WType.Ref(arrTypeIdx, false)
                let wArr1 = transform ctx arrArg1
                let wArr2 = transform ctx fableArgs.[1]
                let gen = LabelGen("app")
                Some(wasm {
                    let! a1 = wArr1
                    let! a2 = wArr2
                    let! l1 = arrayLen a1
                    let! res = arrayNew arrTypeIdx (add l1 (arrayLen a2)) (makeNumericZero elemT) arrRefT
                    do! arrayCopy res (i32Const 0) a1 (i32Const 0) l1
                    do! arrayCopy res l1 a2 (i32Const 0) (arrayLen a2)
                    return res
                })
            | None -> None
        | _ -> None
    // ── Array.choose f arr — apply f, keep Some values, unwrap ──────────────
    | "choose" ->
        match fableArgs with
        | [UnaryLambda(farg, fbody); arrArg]
        | [UnaryLambda(farg, fbody); arrArg; _]
        | [_; UnaryLambda(farg, fbody); arrArg] ->
            match arrElemT arrArg.Type with
            | Some inElemFableT ->
                let outElemFableT =
                    match resultFableType with
                    | ArrayOf t -> t
                    | _ -> Fable.Type.Any
                let inElemT    = mapTypeKnown ctx inElemFableT
                let outElemT   = mapTypeKnown ctx outElemFableT
                let inArrIdx   = getOrAddArrayTypeFor ctx inElemFableT inElemT
                let outArrIdx  = getOrAddArrayTypeFor ctx outElemFableT outElemT
                let inArrRefT  = WType.Ref(inArrIdx, false)
                let outArrRefT = WType.Ref(outArrIdx, false)
                let wArr       = transform ctx arrArg
                let ctx'       = ctx.WithLocal(farg.Name, inElemT)
                let wBody      = transform ctx' fbody
                let wBodyT     = mapTypeKnown ctx fbody.Type
                match wBodyT with
                | WType.Ref(optTypeIdx, _) ->
                    let optNullT   = WType.Ref(optTypeIdx, true)
                    let optNonNull = WType.Ref(optTypeIdx, false)
                    let inA        = mkArrayShape inElemT inArrIdx
                    let gen        = LabelGen("acho")
                    // Pass 1: count Somes
                    let countExpr src =
                        wasm {
                            let! cnt = mut (i32Const 0)
                            do! Wasm.for_ (arrayLen src) (fun i ->
                                    WExpr.Let(farg.Name, arrayGet src i inElemT, wasm {
                                        let! opt = wBody
                                        return! wasmWhen (refIsNotNull opt)
                                            (cnt.Set(add cnt.Val (i32Const 1)))
                                    }))
                            return cnt.Val
                        }
                    // Pass 2: fill result
                    let fillExpr src res =
                        wasm {
                            let! wi = mut (i32Const 0)
                            do! Wasm.for_ (arrayLen src) (fun i ->
                                    WExpr.Let(farg.Name, arrayGet src i inElemT, wasm {
                                        let! opt = wBody
                                        return! wasmWhen (refIsNotNull opt)
                                            (wasm {
                                                do! arraySet res wi.Val (OptionResultTransforms.unwrapSome opt optTypeIdx outElemT)
                                                return! wi.Set(add wi.Val (i32Const 1))
                                            })
                                    }))
                            return res
                        }
                    Some(wasm {
                        let! src = wArr
                        let! count = countExpr src
                        let! res = arrayNew outArrIdx count (makeNumericZero outElemT) outArrRefT
                        return! fillExpr src res
                    })
                // TODO: check AnyRef 
                | _ -> failwith("ArrayReplacements - choose - case not handled")
            | _ -> None
        | _ -> None
    // ── Array.collect f arr — apply f (returns array), concatenate results ───
    | "collect" ->
        match fableArgs with
        | [UnaryLambda(farg, fbody); arrArg]
        | [UnaryLambda(farg, fbody); arrArg; _] ->
            match arrElemT arrArg.Type with
            | Some inElemFableT ->
                let outElemFableT =
                    match resultFableType with
                    | ArrayOf t -> t
                    | _ -> Fable.Type.Any
                let inElemT    = mapTypeKnown ctx inElemFableT
                let outElemT   = mapTypeKnown ctx outElemFableT
                let inArrIdx   = getOrAddArrayTypeFor ctx inElemFableT inElemT
                let outArrIdx  = getOrAddArrayTypeFor ctx outElemFableT outElemT
                let inArrRefT  = WType.Ref(inArrIdx, false)
                let outArrRefT = WType.Ref(outArrIdx, false)
                let wArr       = transform ctx arrArg
                let ctx'       = ctx.WithLocal(farg.Name, inElemT)
                let wBody      = transform ctx' fbody
                let gen = LabelGen("acol")
                // Pass 1: compute total output length
                let countExpr src =
                    wasm {
                        let! tot = mut (i32Const 0)
                        do! Wasm.for_ (arrayLen src) (fun i ->
                                WExpr.Let(farg.Name, arrayGet src i inElemT, wasm {
                                    let! sub = wBody
                                    return! tot.Set(add tot.Val (arrayLen sub))
                                }))
                        return tot.Val
                    }
                // Pass 2: allocate + fill
                let fillExpr src res =
                    wasm {
                        let! out = mut (i32Const 0)
                        do! Wasm.for_ (arrayLen src) (fun i ->
                                WExpr.Let(farg.Name, arrayGet src i inElemT, wasm {
                                    let! sub = wBody
                                    do! arrayCopy res out.Val sub (i32Const 0) (arrayLen sub)
                                    return! out.Set(add out.Val (arrayLen sub))
                                }))
                        return res
                    }
                Some(wasm {
                    let! src = wArr
                    let! count = countExpr src
                    let! res = arrayNew outArrIdx count (makeNumericZero outElemT) outArrRefT
                    return! fillExpr src res
                })
            | None -> None
        | _ -> None
    | _ -> None
// These arrive as Get(arr, FieldGet "filter/some/every/forEach") as callee
// ─────────────────────────────────────────────────────────────────

/// `a.[lo..hi]`, `a.[..hi]`, `a.[lo..]` of an array or a string.  Fable emits `x.slice(lower, upper)` with `lower` still an option and `upper` an
/// option plus one (one past the end), or `x.length` when the slice is open at the end.  F# clamps both ends to the collection and gives an empty
/// result when lo > hi (checked against .NET); `finish lo n` builds the result from the clamped start and the count.
let isSliceBound (lower: Fable.Expr) = match lower with Value(NewOption _, _) -> true | _ -> false

let slice (transform: TransformFn) (ctx: Ctx) (len: WExpr) (lower: Fable.Expr) (upper: Fable.Expr) (finish: WExpr -> WExpr -> WExpr) : WExpr =
    let rec bound (e: Fable.Expr) : WExpr =
        match e with
        | Value(NewOption(Some x, _, _), _) -> transform ctx x
        | Value(NewOption(None, _, _), _) -> i32Const 0
        | Operation(Binary(BinaryPlus, a, b), _, _, _) -> add (bound a) (transform ctx b)
        | Get(_, ExprGet(Value(StringConstant "length", _)), _, _) -> len       // an open end: the collection's own length
        | _ -> transform ctx e
    wasm {
        let! l0 = bound lower
        let! h0 = bound upper
        let! hi = wasmIf (gtS h0 len) len h0
        let! lo = wasmIf (ltS l0 (i32Const 0)) (i32Const 0) (wasmIf (gtS l0 len) len l0)
        let! n = wasmIf (gtS hi lo) (sub hi lo) (i32Const 0)
        return finish lo n
    }

/// Handle array instance-style calls: arr.filter/some/every/forEach(lambda)
/// fieldName matches lowercase JS method name; returns None to fall through.
let tryArrayInstanceCall
        (transform: TransformFn)
        (ctx: Ctx)
        (fieldName: string)
        (arrExpr: Fable.Expr)
        (fableArgs: Fable.Expr list)
        (resultFableType: Fable.Type) : WExpr option =
    let ty = mapTypeKnown ctx resultFableType
    match fieldName, fableArgs with
    | ("filter"), [UnaryLambda(farg, fbody)] ->
        match arrElemT arrExpr.Type with
        | Some elemFableT ->
            let elemT = mapTypeKnown ctx elemFableT
            let arrTypeIdx = getOrAddArrayTypeFor ctx elemFableT elemT
            let a = mkArrayShape elemT arrTypeIdx
            let gen = LabelGen("ifilt")
            let wArr = transform ctx arrExpr
            let ctx' = ctx.WithLocal(farg.Name, elemT)
            let wPred = transform ctx' fbody
            Some(arrayFilter gen a wArr
                (fun elem -> WExpr.Let(farg.Name, elem, wPred)))
        | None -> None
    | ("some"), [UnaryLambda(farg, fbody)] ->
        match arrElemT arrExpr.Type with
        | Some elemFableT ->
            let elemT = mapTypeKnown ctx elemFableT
            let arrTypeIdx = getOrAddArrayTypeFor ctx elemFableT elemT
            let a = mkArrayShape elemT arrTypeIdx
            let gen = LabelGen("isome")
            let wArr = transform ctx arrExpr
            let ctx' = ctx.WithLocal(farg.Name, elemT)
            let wPred = transform ctx' fbody
            Some(arrayExists gen a wArr
                (fun elem -> WExpr.Let(farg.Name, elem, wPred)))
        | None -> None
    | ("every"), [UnaryLambda(farg, fbody)] ->
        match arrElemT arrExpr.Type with
        | Some elemFableT ->
            let elemT = mapTypeKnown ctx elemFableT
            let arrTypeIdx = getOrAddArrayTypeFor ctx elemFableT elemT
            let a = mkArrayShape elemT arrTypeIdx
            let gen = LabelGen("ievery")
            let wArr = transform ctx arrExpr
            let ctx' = ctx.WithLocal(farg.Name, elemT)
            let wPred = transform ctx' fbody
            Some(arrayForAll gen a wArr
                (fun elem -> WExpr.Let(farg.Name, elem, wPred)))
        | None -> None
    | ("forEach"), [UnaryLambda(farg, fbody)] ->
        match arrElemT arrExpr.Type with
        | Some elemFableT ->
            let elemT = mapTypeKnown ctx elemFableT
            let arrTypeIdx = getOrAddArrayTypeFor ctx elemFableT elemT
            let a = mkArrayShape elemT arrTypeIdx
            let gen = LabelGen("iforeach")
            let wArr = transform ctx arrExpr
            let ctx' = ctx.WithLocal(farg.Name, elemT)
            let wBody = transform ctx' fbody
            Some(arrayIter gen a wArr
                (fun elem -> WExpr.Let(farg.Name, elem, wBody)))
        | None -> None
    // `a.reduce(f)` is Array.reduce, `f state element` from the first element on; `a.reduceRight(f)` is Array.reduceBack, which Fable hands over as it is
    // written, `f element state`, from the last element back.  ArgumentException when empty
    | ("reduce" | "reduceRight"), [BinaryLambda(farg1, farg2, fbody)] ->
        match arrElemT arrExpr.Type with
        | Some elemFableT ->
            let back       = fieldName = "reduceRight"
            let elemT      = mapTypeKnown ctx elemFableT
            let wArr       = transform ctx arrExpr
            let ctx'       = ctx.WithLocal(farg1.Name, elemT).WithLocal(farg2.Name, elemT)
            let wBody      = transform ctx' fbody
            Some(wasm {
                let! src = wArr
                let! len = arrayLen src
                do! wasmWhen (ltS len (i32Const 1)) (raiseNet Net.Argument)
                let! acc = mutTy elemT (arrayGet src (if back then sub len (i32Const 1) else i32Const 0) elemT)
                let! i = mut (if back then sub len (i32Const 2) else i32Const 1)
                while! (if back then geS i.Val (i32Const 0) else ltS i.Val len) do
                    let item = arrayGet src i.Val elemT
                    do! acc.Set(if back then WExpr.Let(farg1.Name, item, WExpr.Let(farg2.Name, acc.Val, wBody))
                                else WExpr.Let(farg1.Name, acc.Val, WExpr.Let(farg2.Name, item, wBody)))
                    do! i.Set(if back then sub i.Val (i32Const 1) else add i.Val (i32Const 1))
                return acc.Val
            })
        | None -> None
    // `a.sort(cmp)` is `Array.sortInPlaceWith cmp a`: stable, in place
    | "sort", [ BinaryLambda(ca, cb, cbody) ] ->
        match arrElemT arrExpr.Type with
        | Some elemFableT ->
            let elemT = mapTypeKnown ctx elemFableT
            let elem = arrayAccessFor ctx elemFableT elemT
            let wCmp = transform (ctx.WithLocal(ca.Name, elemT).WithLocal(cb.Name, elemT)) cbody
            Some(wasm {
                let! src = transform ctx arrExpr
                do! mergeSortInPlace src (arrayLen src) elemT elem.Read elem.Write (fun a b -> WExpr.Let(ca.Name, a, WExpr.Let(cb.Name, b, wCmp)))
            })
        | None -> None
    // `a.[lo..hi]`, `a.[..hi]`, `a.[lo..]` (see `slice`)
    | "slice", [ lower; upper ] when isSliceBound lower ->
        match arrElemT arrExpr.Type with
        | Some elemFableT ->
            let elemT = mapTypeKnown ctx elemFableT
            let arrTypeIdx = getOrAddArrayTypeFor ctx elemFableT elemT
            let arrRefT = WType.Ref(arrTypeIdx, false)
            Some(wasm {
                let! src = transform ctx arrExpr
                return slice transform ctx (arrayLen src) lower upper (fun lo n ->
                    wasm {
                        let! dst = arrayNew arrTypeIdx n (makeNumericZero elemT) arrRefT
                        do! arrayCopy dst (i32Const 0) src lo n
                        return dst
                    })
            })
        | None -> None
    | _ -> None


// ─────────────────────────────────────────────────────────────────────────────
// Unified entry point (preferred over calling individual try* functions)
// ─────────────────────────────────────────────────────────────────────────────

/// Primary dispatch entry: routes all Array.* selectors to the correct handler.
let tryArr
        (transform       : TransformFn)
        (ctx             : Ctx)
        (selector        : string)
        (fableArgs       : Fable.Expr list)
        (resultFableType : Fable.Type)
        : WExpr option =
    let wArgs = fableArgs |> List.map (transform ctx)
    tryArrayInline transform ctx selector fableArgs wArgs resultFableType
