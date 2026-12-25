/// WasmGC inline replacements for List operations.
module WasmGc.Transforms.ListOps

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
open WasmGc.Transforms.ListTransforms

open WasmGc.Util.FableQuery

// ─────────────────────────────────────────────────────────────────────────────
// Shared: lambda / type guards using DSL
// ─────────────────────────────────────────────────────────────────────────────

/// The element type of a list, or of a `seq<'T>`: a seq is a strict list here, so what is written for lists serves both.
let private listOrSeqElem (t: Fable.Type) : Fable.Type option =
    match t with
    | Fable.Type.List e -> Some e
    | Fable.Type.DeclaredType(ent, [ e ]) when ent.FullName = "System.Collections.Generic.IEnumerable`1" -> Some e
    | _ -> None

/// Extract list element type and cons-struct index from a Fable.Expr argument.
let private listInfo ctx (arg: Fable.Expr) =
    match arg.Type with
    | ListOf _ -> tryListTypeInfo ctx arg
    | _        -> None

let tryListTakeSkipSortInline
        (transform: TransformFn)
        (ctx: Ctx)
        (selector: string)
        (fableArgs: Fable.Expr list)
        (resultFableType: Fable.Type) : WExpr option =
    match selector, fableArgs with
    // ── List.skip n xs ─────────────────────────────────────────────
    | "skip", nArg :: listArg :: _ ->
        match listInfo ctx listArg with
        | Some(elemT, consIdx) ->
            let s   = mkListShape elemT consIdx
            let gen = LabelGen "skip"
            Some(wasm {
                let! n   = mut (transform ctx nArg)
                let! ptr = mutTy s.BaseTy (transform ctx listArg)
                while! (wasmAnd (gtS n.Val (i32Const 0)) (refIsNotNull ptr.Val)) do
                    do! ptr.Set(s.Tail ptr.Val)
                    do! n.Set(sub n.Val (i32Const 1))
                do! wasmWhen (gtS n.Val (i32Const 0)) (raiseNet Net.ArgumentOutOfRange)      // fewer than n elements
                return ptr.Val
            })
        | None -> None
    // ── List.take n xs ─────────────────────────────────────────────
    // take raises when n is negative or exceeds the length; truncate clamps
    | ("take" | "truncate"), nArg :: listArg :: _ ->
        match listInfo ctx listArg with
        | Some(elemT, consIdx) ->
            let s   = mkListShape elemT consIdx
            let gen = LabelGen "take"
            let strict (error: string) (cond: WExpr) = if selector = "take" then wasmWhen cond (raiseNet error) else WExpr.Nop
            let revCollect = wasm {
                let! n   = mut (transform ctx nArg)
                do! strict Net.Argument (ltS n.Val (i32Const 0))
                let! ptr = mutTy s.BaseTy (transform ctx listArg)
                let! acc = mutTy s.BaseTy s.Nil
                while! (wasmAnd (gtS n.Val (i32Const 0)) (refIsNotNull ptr.Val)) do
                    do! acc.Set(s.Cons (s.Head ptr.Val) acc.Val)
                    do! ptr.Set(s.Tail ptr.Val)
                    do! n.Set(sub n.Val (i32Const 1))
                do! strict Net.InvalidOperation (gtS n.Val (i32Const 0))
                return acc.Val
            }
            Some(listRevInPlace gen s revCollect)
        | None -> None
    // ── List.skipWhile / List.takeWhile ────────────────────────────
    // The predicate is asked only of an element that exists (the test of the end of the list comes first), once per element.  takeWhile collects reversed and turns the result.
    | ("skipWhile" | "takeWhile"), UnaryLambda(farg, fbody) :: listArg :: _ ->
        match listInfo ctx listArg with
        | Some(elemT, consIdx) ->
            let s       = mkListShape elemT consIdx
            let wPred   = transform (ctx.WithLocal(farg.Name, elemT)) fbody
            let goesOn (cur: WExpr) = wasmIf (refIsNotNull cur) (WExpr.Let(farg.Name, s.Head cur, wPred)) (i32Const 0)
            if selector = "skipWhile" then
                Some(wasm {
                    let! ptr = mutTy s.BaseTy (transform ctx listArg)
                    while! (goesOn ptr.Val) do
                        do! ptr.Set(s.Tail ptr.Val)
                    return ptr.Val
                })
            else
                let revCollect = wasm {
                    let! ptr = mutTy s.BaseTy (transform ctx listArg)
                    let! acc = mutTy s.BaseTy s.Nil
                    while! (goesOn ptr.Val) do
                        do! acc.Set(s.Cons (s.Head ptr.Val) acc.Val)
                        do! ptr.Set(s.Tail ptr.Val)
                    return acc.Val
                }
                Some(listRevInPlace (LabelGen "tkw") s revCollect)
        | None -> None
    // ── List.sortBy / List.sortByDescending ────────────────────────
    // A stable merge sort of the elements by a key array, as Array.sortBy does: the ordering is the comparer Fable passes
    // (numbers, strings, structural), applied to the key (the projection, evaluated once per element); Descending swaps
    // its operands.  Without a comparer argument, the numeric order.  Reference elements and keys live nullable in the arrays.
    | ("sortBy" | "sortByDescending"), UnaryLambda(farg, fbody) :: listArg :: rest ->
        let descending = selector = "sortByDescending"
        match listInfo ctx listArg with
        | None -> None
        | Some(elemT, consIdx) ->
        let s          = mkListShape elemT consIdx
        let gen        = LabelGen "lsby"
        let keyT       = mapTypeKnown ctx fbody.Type
        let elem, key  = arrayAccess ctx elemT, arrayAccess ctx keyT
        let wKey       = transform (ctx.WithLocal(farg.Name, elemT)) fbody
        // `a` goes after `b`: the comparer's result is > 0
        let after : WExpr -> WExpr -> WExpr =
            match rest with
            | ComparerLambda(ca, cb, cbody) :: _ ->
                let wCmp = transform (ctx.WithLocal(ca.Name, keyT).WithLocal(cb.Name, keyT)) cbody
                fun a b -> WExpr.Let(ca.Name, a, WExpr.Let(cb.Name, b, wCmp))
            | _ -> fun a b -> WExpr.Compare(WCompareOp.GtS, a, b)
        let cmp = if descending then (fun a b -> after b a) else after
        Some(wasm {
            let! lst    = transform ctx listArg
            let! len    = listLength gen s lst
            let! arr    = arrayNew elem.TypeIdx len elem.Default elem.RefT
            let! keyArr = arrayNew key.TypeIdx  len key.Default  key.RefT
            let fillPhase =
                listFold gen s lst (i32Const 0) WType.I32
                    (fun idx e ->
                        wasm {
                            let! fe = e
                            let! fk = WExpr.Let(farg.Name, fe, wKey)
                            do! elem.Write arr idx fe
                            do! key.Write keyArr idx fk
                            return! add idx (i32Const 1)
                        })
            do! fillPhase
            do! mergeSortKeyed arr len elemT elem.Read elem.Write (Some(keyArr, keyT, key.Read, key.Write)) cmp
            // Rebuild the list from the array (back to front)
            return! arrayToListRev gen s arr len (fun a i -> elem.Read a i)
        })
    // ── List.sort / List.sortDescending ────────────────────────────
    | ("sort" | "sortDescending"), (listArg :: _) ->
        let descending = selector = "sortDescending"
        match tryListTypeInfo ctx listArg with
        | Some(elemT, consIdx) ->
            let s   = mkListShape elemT consIdx
            let gen = LabelGen("lsrt")
            let wLst = transform ctx listArg
            match elemT with
            | WType.Ref(idx, _) ->
                // For reference-typed elements, use nullable array + cast-back pattern
                let arrElemT   = WType.Ref(idx, true)
                let arrDefault = WExpr.Const(WConst.Null(arrElemT))
                let arrTypeIdx = getOrAddArrayType ctx arrElemT
                let arrRefT    = WType.Ref(arrTypeIdx, false)
                let readElem arrExpr idxExpr =
                    cast (arrayGet arrExpr idxExpr arrElemT) (WType.Ref(idx, false))
                let writeElem arrExpr idxExpr valExpr = arraySet arrExpr idxExpr valExpr
                let ltOp = if descending then WCompareOp.GtS else WCompareOp.LtS
                let inlineCmp a b =
                    match elemT with
                    | WType.Ref(si, _) when si = StringTypeIdx ->
                        let cmpRes = WExpr.Call(ctx.UseHelper("$strCompare"), [a; b], WType.I32)
                        WExpr.Compare(ltOp, cmpRes, i32Const 0)
                    | _ -> WExpr.Compare(ltOp, a, b)
                Some(wasm {
                    let! lst = wLst
                    let! len = listLength gen s lst
                    let! arr = arrayNew arrTypeIdx len arrDefault arrRefT
                    let fillPhase =
                        listFold gen s lst (i32Const 0) WType.I32
                            (fun idx elem -> sequence [arraySet arr idx elem; add idx (i32Const 1)])
                    do! fillPhase
                    do! mergeSortInPlace arr len elemT readElem writeElem
                            (fun a b -> inlineCmp b a)          // a goes after b  ⇔  b < a (ties keep their order)
                    return! arrayToListRev gen s arr len (fun a i -> readElem a i)
                })
            | _ ->
                // For numeric element types, delegate to the buildListSort combinator
                let arrTypeIdx = getOrAddArrayType ctx elemT
                let unsigned = (match listArg.Type with Fable.Type.List t -> WasmGc.Util.FableQuery.isUnsignedInt t | _ -> false)
                Some(buildListSort gen s arrTypeIdx wLst descending unsigned)
        | None -> None
    // ── List.sortWith cmp xs ──────────────────────────────────────
    | "sortWith", (cmpArg :: listArg :: _) ->
        let cmpParts =
            match cmpArg with
            | Fable.Expr.Lambda(a1, Fable.Expr.Lambda(a2, body, _), _) -> Some(a1, a2, body)
            | Fable.Expr.Lambda(a1, Fable.Expr.Delegate([a2], body, _, _), _) -> Some(a1, a2, body)
            | Fable.Expr.Delegate([a1; a2], body, _, _) -> Some(a1, a2, body)
            | Fable.Expr.Delegate([a1], Fable.Expr.Lambda(a2, body, _), _, _) -> Some(a1, a2, body)
            | _ -> None
        match cmpParts with
        | None -> None
        | Some(farg1, farg2, fbody) ->
        match tryListTypeInfo ctx listArg with
        | None -> None
        | Some(elemT, consIdx) ->
        let s   = mkListShape elemT consIdx
        let gen = LabelGen("lsw")
        let (arrElemT, arrDefault) =
            match elemT with
            | WType.Ref(idx, _) -> WType.Ref(idx, true), WExpr.Const(WConst.Null(WType.Ref(idx, true)))
            | t -> t, makeNumericZero t
        let readElem arrExpr idxExpr =
            match elemT with
            | WType.Ref(idx, false) ->
                cast (arrayGet arrExpr idxExpr arrElemT) (WType.Ref(idx, false))
            | _ -> arrayGet arrExpr idxExpr elemT
        let writeElem arrExpr idxExpr valExpr = arraySet arrExpr idxExpr valExpr
        let arrTypeIdx = getOrAddArrayType ctx arrElemT
        let arrRefT    = WType.Ref(arrTypeIdx, false)
        let ctx'  = ctx.WithLocal(farg1.Name, elemT)
        let ctx'' = ctx'.WithLocal(farg2.Name, elemT)
        let wCmp  = transform ctx'' fbody
        let wLst  = transform ctx listArg
        let inlineCmp a b = WExpr.Let(farg1.Name, a, WExpr.Let(farg2.Name, b, wCmp))
        Some(wasm {
            let! lst = wLst
            let! len = listLength gen s lst
            let! arr = arrayNew arrTypeIdx len arrDefault arrRefT
            let fillPhase =
                listFold gen s lst (i32Const 0) WType.I32
                    (fun idx elem ->
                        sequence [arraySet arr idx elem; add idx (i32Const 1)])
            do! fillPhase
            do! mergeSortInPlace arr len elemT readElem writeElem inlineCmp
            return! arrayToListRev gen s arr len (fun a i -> readElem a i)
        })
    // ── List.flatten / List.concat ─────────────────────────────────
    | ("flatten" | "concat"), (listArg :: _) ->
        let elemFableT =
            match listArg.Type with
            | Fable.Type.List(Fable.Type.List t) -> Some t
            | _ -> None
        match elemFableT with
        | None -> None
        | Some innerFableT ->
        match tryListTypeInfoFromElemType ctx innerFableT with
        | None -> None
        | Some(elemT, innerConsIdx) ->
        let outerElemFableT = Fable.Type.List innerFableT
        match tryListTypeInfoFromElemType ctx outerElemFableT with
        | None -> None
        | Some(outerElemT, outerConsIdx) ->
        let s   = mkListShape elemT innerConsIdx
        let os  = mkListShape outerElemT outerConsIdx
        let gen = LabelGen("flat")
        let wLst = transform ctx listArg
        let revResult =
            listFold gen os wLst s.Nil s.BaseTy
                (fun acc innerList ->
                    listFold gen s innerList acc s.BaseTy
                        (fun acc2 elem -> s.Cons elem acc2))
        Some(listRevInPlace gen s revResult)
    // ── List.zip xs ys, Seq.zip xs ys ──────────────────────────────
    // both walk the two lists together and stop at the end of the shorter one (what Seq.zip does; List.zip raises for lists of different lengths in .NET, and this has never)
    | "zip", (xsArg :: ysArg :: _) ->
        let xsElemFableT = listOrSeqElem xsArg.Type
        let ysElemFableT = listOrSeqElem ysArg.Type
        match xsElemFableT, ysElemFableT with
        | None, _ | _, None -> None
        | Some xElemFT, Some yElemFT ->
        let xElemT = mapTypeKnown ctx xElemFT
        let yElemT = mapTypeKnown ctx yElemFT
        let tupleFableT = Fable.Type.Tuple([xElemFT; yElemFT], false)
        let tupleWType  = mapTypeKnown ctx tupleFableT
        let tupleIdx    = getOrAddTupleType ctx [xElemT; yElemT]
        let tupleRefT = WType.Ref(tupleIdx, false)
        match tryListTypeInfoFromElemType ctx tupleFableT with
        | None -> None
        | Some(pairElemT, pairConsIdx) ->
        match tryListTypeInfo ctx xsArg, tryListTypeInfo ctx ysArg with
        | Some(_, xConsIdx), Some(_, yConsIdx) ->
            let sX   = mkListShape xElemT xConsIdx
            let sY   = mkListShape yElemT yConsIdx
            let sOut = mkListShape pairElemT pairConsIdx
            let gen  = LabelGen("zip")
            let wXs  = transform ctx xsArg
            let wYs  = transform ctx ysArg
            // Walk both lists in lockstep, consing reversed pairs
            Some(wasm {
                let! xp  = mutTy sX.BaseTy wXs
                let! yp  = mutTy sY.BaseTy wYs
                let! acc = mutTy sOut.BaseTy sOut.Nil
                while! (wasmAnd (refIsNotNull xp.Val) (refIsNotNull yp.Val)) do
                    do! acc.Set(sOut.Cons
                        (structNew tupleIdx [sX.Head xp.Val; sY.Head yp.Val] tupleRefT)
                        acc.Val)
                    do! xp.Set(sX.Tail xp.Val)
                    do! yp.Set(sY.Tail yp.Val)
                do! sameEnd xsArg xp.Val yp.Val
                return! listRevInPlace gen sOut acc.Val
            })
        | _ -> None
    // ── List.map2 f xs ys ──────────────────────────────────────────
    | "map2", (cmpArg :: xsArg :: ysArg :: _) ->
        let cmpParts =
            match cmpArg with
            | Fable.Expr.Lambda(a1, Fable.Expr.Lambda(a2, body, _), _) -> Some(a1, a2, body)
            | Fable.Expr.Lambda(a1, Fable.Expr.Delegate([a2], body, _, _), _) -> Some(a1, a2, body)
            | Fable.Expr.Delegate([a1; a2], body, _, _) -> Some(a1, a2, body)
            | Fable.Expr.Delegate([a1], Fable.Expr.Lambda(a2, body, _), _, _) -> Some(a1, a2, body)
            | _ -> None
        match cmpParts with
        | None -> None
        | Some(farg1, farg2, fbody) ->
        match tryListTypeInfo ctx xsArg, tryListTypeInfo ctx ysArg with
        | Some(xElemT, xConsIdx), Some(yElemT, yConsIdx) ->
            match tryListTypeInfoFromElemType ctx fbody.Type with
            | None -> None
            | Some(resultElemT, resultConsIdx) ->
            let sX   = mkListShape xElemT xConsIdx
            let sY   = mkListShape yElemT yConsIdx
            let sOut = mkListShape resultElemT resultConsIdx
            let gen  = LabelGen("m2")
            let ctx'  = ctx.WithLocal(farg1.Name, xElemT).WithLocal(farg2.Name, yElemT)
            let wBody = transform ctx' fbody
            let wXs   = transform ctx xsArg
            let wYs   = transform ctx ysArg
            Some(wasm {
                let! xp  = mutTy sX.BaseTy wXs
                let! yp  = mutTy sY.BaseTy wYs
                let! acc = mutTy sOut.BaseTy sOut.Nil
                while! (wasmAnd (refIsNotNull xp.Val) (refIsNotNull yp.Val)) do
                    do! acc.Set(sOut.Cons
                        (WExpr.Let(farg1.Name, sX.Head xp.Val,
                            WExpr.Let(farg2.Name, sY.Head yp.Val, wBody)))
                        acc.Val)
                    do! xp.Set(sX.Tail xp.Val)
                    do! yp.Set(sY.Tail yp.Val)
                do! sameEnd xsArg xp.Val yp.Val
                return! listRevInPlace gen sOut acc.Val
            })
        | _ -> None
    | _ -> None

// ─────────────────────────────────────────────────────────────────
// List primitives (no lambda — direct structural operations)
// ─────────────────────────────────────────────────────────────────

let tryListPrimitiveInline
        (ctx: Ctx)
        (selector: string)
        (wArgs: WExpr list)
        (ty: WType)
        (fableArgs: Fable.Expr list) : WExpr option =
    let listBaseRefT = WType.Ref(ListBaseTypeIdx, true)
    match selector, wArgs with
    | ("toList" | "ofList"), [wList] ->
        match tryListTypeInfo ctx (List.head fableArgs) with
        | Some _ -> Some wList
        | None   -> None
    // List.toArray (Array.ofList)
    | "toArray", [wList] ->
        match tryListTypeInfo ctx (List.head fableArgs) with
        | Some(elemT, consIdx) ->
            let s, gen = mkListShape elemT consIdx, LabelGen("l2a")
            let elemFable = match (List.head fableArgs).Type with ListOf t -> t | _ -> Fable.Type.Any
            let arrTypeIdx = getOrAddArrayTypeFor ctx elemFable elemT
            Some(wasm {
                let! lst = wList
                let! len = listLength gen s lst
                let! arr = arrayNew arrTypeIdx len (makeNumericZero elemT) (WType.Ref(arrTypeIdx, false))
                do! listFold gen s lst (i32Const 0) WType.I32
                        (fun idx elem -> sequence [ arraySet arr idx elem; add idx (i32Const 1) ])
                return arr
            })
        | None -> None
    | "head", [wList] ->
        let elemT = ty
        let elemKey = wTypeKey elemT
        match ctx.ListRegistry.TryGetValue(elemKey) with
        | true, listConsIdx ->
            Some(whenNonNull Net.Argument wList elemT (fun list -> structGet (cast list (WType.Ref(listConsIdx, false))) 0 elemT))
        | _ -> None
    | "tail", [wList] ->
        let innerFableType =
            match fableArgs with
            | [a] -> (match a.Type with | Fable.Type.List(t) -> t | _ -> Fable.Type.Any)
            | _ -> Fable.Type.Any
        let innerElemWType = mapTypeKnown ctx innerFableType
        let elemKey = wTypeKey innerElemWType
        match ctx.ListRegistry.TryGetValue(elemKey) with
        | true, consIdx ->
            Some(whenNonNull Net.Argument wList listBaseRefT (fun list -> structGet (cast list (WType.Ref(consIdx, false))) 1 listBaseRefT))
        | _ -> None
    | "isEmpty", [wList] when ty = WType.I32 ->
        match exprWType wList with
        | WType.Ref(_, _) -> Some(WExpr.RefIsNull(wList))
        | _ -> Some(eq wList (i32Const 0))
    | "length", [wList] when ty = WType.I32 ->
        let innerFableType =
            match fableArgs with
            | [a] ->
                match a.Type with
                | Fable.Type.List(t) | Fable.Type.DeclaredType(_, [t]) -> t
                | _ -> Fable.Type.Any
            | _ -> Fable.Type.Any
        let innerElemWType = mapTypeKnown ctx innerFableType
        let elemKey = wTypeKey innerElemWType
        match ctx.ListRegistry.TryGetValue(elemKey) with
        | true, consIdx ->
            let s   = mkListShape innerElemWType consIdx
            let gen = LabelGen("listlen")
            Some(listLength gen s wList)
        | _ -> None
    | ("reverse" | "rev"), [wList] ->
        let fableElemType =
            match fableArgs with
            | [a] -> (match a.Type with | Fable.Type.List(t) -> t | _ -> Fable.Type.Any)
            | _ -> Fable.Type.Any
        let elemT   = mapTypeKnown ctx fableElemType
        let elemKey = wTypeKey elemT
        match ctx.ListRegistry.TryGetValue(elemKey) with
        | true, consIdx ->
            let s   = mkListShape elemT consIdx
            let gen = LabelGen("rev")
            Some(listRev gen s wList)
        | _ -> None
    | "append", [wXs; wYs] ->
        let fableElemType =
            match fableArgs with
            | [a; _] -> (match a.Type with | Fable.Type.List(t) -> t | _ -> Fable.Type.Any)
            | _ -> Fable.Type.Any
        let elemT   = mapTypeKnown ctx fableElemType
        let elemKey = wTypeKey elemT
        match ctx.ListRegistry.TryGetValue(elemKey) with
        | true, consIdx ->
            let s   = mkListShape elemT consIdx
            let gen = LabelGen("app")
            // Reverse xs, then fold prepend onto ys
            let revXs = listRev gen s wXs
            Some(listFold gen s revXs wYs s.BaseTy (fun acc elem -> s.Cons elem acc))
        | _ -> None
    | "sum", _ when List.length wArgs <= 2 ->
        let listFableArg =
            match fableArgs with | [a] | [a; _] -> a | _ -> List.head fableArgs
        let listTypeInfo =
            match tryListTypeInfo ctx listFableArg with
            | Some ti -> Some ti
            | None ->
                let elemKey = wTypeKey ty
                match ctx.ListRegistry.TryGetValue(elemKey) with
                | true, listConsIdx -> Some(ty, listConsIdx)
                | _ -> None
        match listTypeInfo with
        | Some(elemT, consIdx) ->
            let s   = mkListShape elemT consIdx
            let gen = LabelGen("sum")
            let wList = match wArgs with | [a] | [a; _] -> a | _ -> s.Nil
            let zero = makeNumericZero elemT
            Some(listFold gen s wList zero elemT
                    (fun acc elem -> checkedAdd acc elem elemT))
        | None -> None
    | "item", [nExpr; wList] ->
        let innerFableType =
            match fableArgs with
            | [_; a] -> (match a.Type with | Fable.Type.List(t) -> t | _ -> Fable.Type.Any)
            | _ -> Fable.Type.Any
        let realElemT = mapTypeKnown ctx innerFableType
        let elemKey = wTypeKey realElemT
        match ctx.ListRegistry.TryGetValue(elemKey) with
        | true, consIdx ->
            let s   = mkListShape realElemT consIdx
            let gen = LabelGen("item")
            Some(wasm {
                let! cnt = mut nExpr
                do! wasmWhen (ltS cnt.Val (i32Const 0)) (raiseNet Net.Argument)      // ArgumentException
                let! ptr = mutTy s.BaseTy wList
                while! (wasmAnd (gtS cnt.Val (i32Const 0)) (refIsNotNull ptr.Val)) do
                    do! ptr.Set(s.Tail ptr.Val)
                    do! cnt.Set(sub cnt.Val (i32Const 1))
                return! whenNonNull Net.Argument ptr.Val realElemT s.Head
            })
        | _ -> None
    // List.tryItem n xs: Some the n-th element, None when n is negative or past the end
    | "tryItem", [nExpr; wList] ->
        match fableArgs with
        | [ _; listArg ] ->
            match listInfo ctx listArg with
            | Some(elemT, consIdx) ->
                let s = mkListShape elemT consIdx
                let optT, some, none = optionRepr ctx elemT
                Some(wasm {
                    let! cnt = mut nExpr
                    let! ptr = mutTy s.BaseTy wList
                    while! (wasmAnd (gtS cnt.Val (i32Const 0)) (refIsNotNull ptr.Val)) do
                        do! ptr.Set(s.Tail ptr.Val)
                        do! cnt.Set(sub cnt.Val (i32Const 1))
                    return! WExpr.If(wasmAnd (eq cnt.Val (i32Const 0)) (refIsNotNull ptr.Val), some (s.Head ptr.Val), none, optT)
                })
            | None -> None
        | _ -> None
    // a seq<'T> is a strict list here, so Seq.min / Seq.max take this road too (else they fell through to Math.min / Math.max on two references)
    | (("min" | "max") as sel), (wListArg :: _)
        when (match fableArgs with ha :: _ -> (listOrSeqElem ha.Type).IsSome | _ -> false) ->
        let listFableArg = List.head fableArgs
        let isMin = sel = "min"
        match tryListTypeInfo ctx listFableArg with
        | Some(elemT, consIdx) ->
            let s   = mkListShape elemT consIdx
            let gen = LabelGen("listmm")
            let cmpOp = if isMin then WCompareOp.LtS else WCompareOp.GtS
            Some(wasm {
                let! lst = wListArg
                let! nn  = s.NonEmpty lst
                let headElem = structGet nn 0 elemT
                let headTail = structGet nn 1 s.BaseTy
                let! best = mutTy elemT headElem
                do! listIter gen s headTail (fun elem ->
                    wasm {
                        let! h = elem
                        return! wasmWhen (WExpr.Compare(cmpOp, h, best.Val))
                            (best.Set h)
                    })
                return best.Val
            })
        | None -> None
    | "contains", (wNeedle :: wListArg :: _)
        when (match fableArgs with | _ :: ha :: _ -> (match ha.Type with | Fable.Type.List _ -> true | _ -> false) | _ -> false) ->
        let listFableArg = List.item 1 fableArgs
        match tryListTypeInfo ctx listFableArg with
        | Some(elemT, consIdx) ->
            let s   = mkListShape elemT consIdx
            let gen = LabelGen("lcont")
            Some(wasm {
                let! needle = wNeedle
                return! listSearch gen s wListArg WType.I32
                    (fun elem -> WasmGc.Runtime.Equality.structuralEquals ctx elem needle)   // by content: strings, records, unions
                    (fun _ -> i32Const 1)
                    (i32Const 0)
            })
        | None -> None
    | ("ofArray" | "ofSeq"), [wArr] ->
        match List.tryHead fableArgs with
        | None -> None
        | Some arrFableArg ->
        match arrFableArg.Type with
        | Fable.Type.Array(elemFableT, _) ->
            match tryListTypeInfoFromElemType ctx elemFableT with
            | None -> None
            | Some(elemT, consIdx) ->
                let s       = mkListShape elemT consIdx
                let gen     = LabelGen("ofa")
                let arrRefT = mapTypeKnown ctx arrFableArg.Type
                Some(wasm {
                    let! arr = wArr
                    return! arrayToListRev gen s arr (arrayLen arr)
                        (fun a i -> arrayGet a i elemT)
                })
        // a `seq<'T>` is a list here: ofSeq of one is that list
        | Fable.Type.DeclaredType(e, [ _ ]) when selector = "ofSeq" && e.FullName = "System.Collections.Generic.IEnumerable`1" -> Some wArr
        | _ -> None
    // List.last / Seq.last only: an array (Array.last) is the array module's, and cast to a list cell it would trap or not even validate
    | "last", [wList] when (match fableArgs with [ a ] -> (listOrSeqElem a.Type).IsSome | _ -> false) ->
        let innerFableType =
            match fableArgs with
            | [a] -> (listOrSeqElem a.Type).Value
            | _ -> Fable.Type.Any
        let elemT   = mapTypeKnown ctx innerFableType
        let elemKey = wTypeKey elemT
        match ctx.ListRegistry.TryGetValue(elemKey) with
        | true, consIdx ->
            let s   = mkListShape elemT consIdx
            let gen = LabelGen("last")
            Some(wasm {
                let! lst = wList
                let! nn  = s.NonEmpty lst
                let! v   = mutTy elemT (structGet nn 0 elemT)
                let! ptr = mutTy s.BaseTy (structGet nn 1 s.BaseTy)
                while! (refIsNotNull ptr.Val) do
                    do! v.Set(s.Head ptr.Val)
                    do! ptr.Set(s.Tail ptr.Val)
                return v.Val
            })
        | _ -> None
    // List.exactlyOne / tryExactlyOne (and Seq's): the element of a list of one; for any other length ArgumentException / None
    | ("exactlyOne" | "tryExactlyOne"), [wList] ->
        match fableArgs with
        | [ a ] ->
            match listOrSeqElem a.Type with
            | Some elem ->
                let elemT = mapTypeKnown ctx elem
                match ctx.ListRegistry.TryGetValue(wTypeKey elemT) with
                | true, consIdx ->
                    let s = mkListShape elemT consIdx
                    let optT, some, none = optionRepr ctx elemT
                    // the second test reads the cell, so it only runs once there is one
                    let notOne (cell: WExpr) = WExpr.If(WExpr.RefIsNull cell, i32Const 1, refIsNotNull (s.Tail cell), WType.I32)
                    if selector = "exactlyOne" then
                        Some(wasm {
                            let! lst = mutTy s.BaseTy wList
                            do! wasmWhen (notOne lst.Val) (WExpr.Throw WExpr.Nop)
                            return s.Head lst.Val
                        })
                    else
                        Some(wasm {
                            let! lst = mutTy s.BaseTy wList
                            return! WExpr.If(notOne lst.Val, none, some (s.Head lst.Val), optT)
                        })
                | _ -> None
            | None -> None
        | _ -> None
    // List.tryLast xs: Some the last element, None for the empty list; walks the cells and keeps the last one, so nothing is allocated on the way
    | "tryLast", [wList] ->
        match fableArgs with
        | [ listArg ] ->
            match listInfo ctx listArg with
            | Some(elemT, consIdx) ->
                let s = mkListShape elemT consIdx
                let optT, some, none = optionRepr ctx elemT
                Some(wasm {
                    let! lst = wList
                    let! ptr = mutTy s.BaseTy lst
                    let! last = mutTy s.BaseTy lst
                    while! (refIsNotNull ptr.Val) do
                        do! last.Set ptr.Val
                        do! ptr.Set(s.Tail ptr.Val)
                    return! WExpr.If(WExpr.RefIsNull last.Val, none, some (s.Head last.Val), optT)
                })
            | None -> None
        | _ -> None
    | _ -> None

// ─────────────────────────────────────────────────────────────────
// List.tryHead / List.tryFind
// ─────────────────────────────────────────────────────────────────

let tryListTryHeadInline
        (transform: TransformFn)
        (ctx: Ctx)
        (selector: string)
        (wArgs: WExpr list)
        (ty: WType)
        (fableArgs: Fable.Expr list) : WExpr option =
    match selector, wArgs with
    | ("tryHead" | "head"), [wList] when ty <> WType.I32 ->
        let innerFableType =
            match fableArgs with
            | [a] -> (match a.Type with | Fable.Type.List(t) -> t | _ -> Fable.Type.Any)
            | _ -> Fable.Type.Any
        let elemT = mapTypeKnown ctx innerFableType
        let elemKey = wTypeKey elemT
        match ctx.ListRegistry.TryGetValue(elemKey) with
        | true, listConsIdx ->
            let listNNRefT = WType.Ref(listConsIdx, false)
            let optT, some, none = optionRepr ctx elemT
            Some(wasm {
                let! tmp = wList
                return! WExpr.If(WExpr.RefIsNull tmp, none, some (structGet (cast tmp listNNRefT) 0 elemT), optT)
            })
        | _ -> None
    | _ -> None

let tryListFindIndexInline
        (transform: TransformFn)
        (ctx: Ctx)
        (selector: string)
        (fableArgs: Fable.Expr list)
        (ty: WType) : WExpr option =
    match selector, fableArgs with
    | "find", [UnaryLambda(farg, fbody); listArg] ->
        match listInfo ctx listArg with
        | Some(elemT, consIdx) ->
            let wPred = transform (ctx.WithLocal(farg.Name, elemT)) fbody
            Some(listSearch (LabelGen "lfind") (mkListShape elemT consIdx) (transform ctx listArg) elemT
                    (fun elem -> WExpr.Let(farg.Name, elem, wPred))
                    id
                    (raiseNet Net.KeyNotFound))                  // KeyNotFoundException
        | None -> None

    | "tryFind", [UnaryLambda(farg, fbody); listArg] ->
        match listInfo ctx listArg with
        | Some(elemT, consIdx) ->
            let s          = mkListShape elemT consIdx
            let gen        = LabelGen "tryf"
            let optT, some, none = optionRepr ctx elemT
            let wPred      = transform (ctx.WithLocal(farg.Name, elemT)) fbody
            Some(listSearch gen s (transform ctx listArg) optT
                    (fun elem -> WExpr.Let(farg.Name, elem, wPred))
                    some
                    none)
        | None -> None

    // tryPick f list: the first `Some` the callback returns (the callback runs once per element, so the result is kept, not recomputed).
    // pick: the payload of it; KeyNotFoundException when there is none.
    | ("tryPick" | "pick"), [UnaryLambda(farg, fbody); listArg] ->
        match listInfo ctx listArg with
        | Some(elemT, consIdx) ->
            let s      = mkListShape elemT consIdx
            let gen    = LabelGen "tryp"
            let wBody  = transform (ctx.WithLocal(farg.Name, elemT)) fbody
            let resTy  = exprWType wBody
            let wList  = transform ctx listArg
            let first =
                wasm {
                    let! cur = mutTy s.BaseTy wList
                    return! Wasm.labeledBlock gen "exit" resTy (fun ctrl -> wasm {
                        do! Wasm.labeledLoop gen "lp" (fun lp -> wasm {
                            if (refIsNotNull cur.Val) then
                                let! picked = WExpr.Let(farg.Name, s.Head cur.Val, wBody)
                                if (refIsNotNull picked) then
                                    do! ctrl.BreakWith picked
                                do! cur <== s.Tail cur.Val
                            else
                                do! lp.Break
                        })
                        return WExpr.Const(WConst.Null resTy)
                    })
                }
            match selector, resTy with
            | "tryPick", _ -> Some first
            | _, WType.Ref(optIdx, _) ->
                Some(wasm {
                    let! r = first
                    do! wasmWhen (refIsNull r) (WExpr.Throw WExpr.Nop)
                    return WasmGc.Transforms.OptionResultTransforms.unwrapSome r optIdx ty
                })
            | _ -> None
        | None -> None

    | ("findIndex" | "tryFindIndex"), [UnaryLambda(farg, fbody); listArg] ->
        match listInfo ctx listArg with
        | Some(elemT, consIdx) ->
            let s     = mkListShape elemT consIdx
            let gen   = LabelGen "fdi"
            let wPred = transform (ctx.WithLocal(farg.Name, elemT)) fbody
            let wList = transform ctx listArg
            if selector = "tryFindIndex" then
                let optTypeIdx = getOrAddOptionType ctx WType.I32
                let exitLbl    = gen.Next "exit"
                let lpLbl      = gen.Next "lp"
                Some(wasm {
                    let! cur = mutTy s.BaseTy wList
                    let! idx = mut (i32Const 0)
                    return! WExpr.Block(exitLbl, sequence [
                        WExpr.Loop(lpLbl,
                            wasmIf (refIsNotNull cur.Val)
                                (wasmIf (WExpr.Let(farg.Name, s.Head cur.Val, wPred))
                                    (WExpr.Break(exitLbl, Some(structNew optTypeIdx [idx.Val] ty)))
                                    (sequence [idx.Set(add idx.Val (i32Const 1));
                                               cur.Set(s.Tail cur.Val); continue_ lpLbl]))
                                WExpr.Nop, WType.Void)
                        nullConst ty], ty)
                })
            else
                let exitLbl = gen.Next "exit"
                let lpLbl   = gen.Next "lp"
                Some(wasm {
                    let! cur = mutTy s.BaseTy wList
                    let! idx = mut (i32Const 0)
                    return! WExpr.Block(exitLbl, sequence [
                        WExpr.Loop(lpLbl,
                            wasmIf (refIsNotNull cur.Val)
                                (wasmIf (WExpr.Let(farg.Name, s.Head cur.Val, wPred))
                                    (WExpr.Break(exitLbl, Some idx.Val))
                                    (sequence [idx.Set(add idx.Val (i32Const 1));
                                               cur.Set(s.Tail cur.Val); continue_ lpLbl]))
                                WExpr.Nop, WType.Void)
                        raiseNet Net.KeyNotFound], WType.I32)
                })
        | None -> None
    | _ -> None
