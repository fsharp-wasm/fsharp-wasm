/// Structural equality helpers for WasmGC.
/// Generates WFuncDecl equality functions for records and discriminated unions.
/// Extracted from Runtime.fs to separate concerns.
module WasmGc.Runtime.Equality

open WasmGc.Core.AST
open WasmGc.Runtime.Types
open WasmGc.Builder.Core
open WasmGc.Runtime.Locals

// ─────────────────────────────────────────────────────────────────
// Structural equality — Sprint 6
// ─────────────────────────────────────────────────────────────────

/// `a = b` for two strings (result: i32), by content.  A `string option` is a nullable reference, so an operand may be
/// null: null = null, and null differs from every string.  (`$strEq` itself takes non-null strings.)
let strEquals (ctx: Ctx) (a: WExpr) (b: WExpr) : WExpr =
    let strEq x y = WExpr.Call(ctx.UseHelper "$strEq", [x; y], WType.I32)
    let isNullLiteral e = match e with WExpr.Const(WConst.Null _) -> true | _ -> false
    match exprWType a, exprWType b with
    // `s = null` / `s <> null` (the string literal pattern `""` is `s <> null && s.Length = 0`): a null literal is typed as the string
    // it is compared with, so it must not reach $strEq, which takes non-null strings
    | _ when isNullLiteral a && isNullLiteral b -> i32Const 1
    | _ when isNullLiteral b -> WExpr.RefIsNull a
    | _ when isNullLiteral a -> WExpr.RefIsNull b
    | WType.Ref(_, false), WType.Ref(_, false) -> strEq a b
    | ta, tb ->
        let nonNull = WType.Ref(StringTypeIdx, false)
        let la, lb = WExpr.LocalGet("$seq_a", ta), WExpr.LocalGet("$seq_b", tb)
        WExpr.Let("$seq_a", a, WExpr.Let("$seq_b", b,
            wasmIf (and_ (WExpr.RefIsNull la) (WExpr.RefIsNull lb))
                (i32Const 1)
                (wasmIf (or_ (WExpr.RefIsNull la) (WExpr.RefIsNull lb))
                    (i32Const 0)
                    (strEq (WExpr.Cast(la, nonNull)) (WExpr.Cast(lb, nonNull))))))

/// Two objects of the host (externrefs) are equal when they are the same object, which only the host can tell: `Object.is`, imported from the module "global" like any
/// function a program names itself (runtime/global.js).  A hash of one is the same for all of them, which is correct and only slow.
let private hostSame (ctx: Ctx) (a: WExpr) (b: WExpr) : WExpr =
    WExpr.Call(ctx.RegisterExternFunc("global", "Object.is", [ WType.Externref; WType.Externref ], WType.I32), [ a; b ], WType.I32)

/// Which of .NET's two equalities is compiled: `=` (a NaN equals nothing), or the method `Equals` (equivalence-relation semantics: a NaN equals a NaN, wherever it stands).
type Equality =
    | Ieee
    | Reflexive

/// Whether a value of `ty` can hold a NaN: only then do the two equalities differ, and only then has a type a second equality function.
let private holdsFloat (ctx: Ctx) (ty: WType) : bool =
    let seen = System.Collections.Generic.HashSet<int>()
    let rec at (ty: WType) : bool =
        match ty with
        | WType.F32 | WType.F64 -> true
        | WType.Ref(idx, _) when idx = StringTypeIdx -> false
        // the element types of lists are told apart at run time only
        | WType.Ref(idx, _) when idx = ListBaseTypeIdx -> ctx.ListRegistry.Values |> Seq.exists (fun cons -> at (WType.Ref(cons, false)))
        | WType.Ref(idx, _) when idx < ctx.TypeDefs.Count && seen.Add idx ->
            match ctx.TypeDefs.[idx].Def with
            | WTypeDef.Struct(fields, _) ->
                fields |> List.exists (fun f -> at f.Type)
                || (match unionCases ctx idx with Some cases -> cases |> List.exists (fun c -> at (WType.Ref(c, false))) | None -> false)
            | WTypeDef.Array(elemT, _) -> at elemT
            | _ -> false
        | _ -> false
    at ty

/// `a` and `b` are the same number, or both are not one.
let private sameNumber (ctx: Ctx) (ty: WType) (a: WExpr) (b: WExpr) : WExpr =
    let name = if ty = WType.F32 then "$equalsER_f32" else "$equalsER_f64"
    if not (ctx.Functions.Exists(fun f -> f.Name = name)) then
        let x, y = WExpr.LocalGet("$eq_a", ty), WExpr.LocalGet("$eq_b", ty)
        let nan v = WExpr.Compare(WCompareOp.Ne, v, v)
        ctx.Functions.Add
            { Name = name; Params = [ "$eq_a", ty; "$eq_b", ty ]; Result = WType.I32; Locals = []
              Body = or_ (WExpr.Compare(WCompareOp.Eq, x, y)) (and_ (nan x) (nan y)); Exported = false }
    WExpr.Call(name, [ a; b ], WType.I32)

/// Names of the functions of one equality: `$equals_…` for `=`, `$equalsER_…` for `Equals`.
let private prefix (equality: Equality) =
    match equality with
    | Ieee -> "$equals"
    | Reflexive -> "$equalsER"

let private registry (ctx: Ctx) (equality: Equality) =
    match equality with
    | Ieee -> ctx.EqualityRegistry
    | Reflexive -> ctx.ReflexiveEqualityRegistry

/// Return a WExpr (result: i32) that compares two WExprs of the given WType.
/// Uses registered equality functions for nested struct/DU types.
let rec compareWith (equality: Equality) (ctx: Ctx) (ty: WType) (a: WExpr) (b: WExpr) : WExpr =
    match ty with
    | WType.Void -> WExpr.Sequence [ a; b; i32Const 1 ]
    | WType.F32 | WType.F64 when equality = Reflexive -> sameNumber ctx ty a b
    | WType.I32 | WType.I64 | WType.F32 | WType.F64 ->
        WExpr.Compare(WCompareOp.Eq, a, b)
    | WType.Ref(idx, _) when idx = StringTypeIdx -> strEquals ctx a b
    // a Set or a Map is equal to another by its bindings: the shape of its tree depends on the order it was built in, and its comparison is a closure
    | WType.Ref(idx, false) when ctx.CollectionTypes.ContainsKey idx ->
        match collectionBindingsHook ctx a, collectionBindingsHook ctx b with
        | Some la, Some lb ->
            let lt, na, nb = exprWType la, $"$col_a{idx}", $"$col_b{idx}"
            WExpr.Let(na, la, WExpr.Let(nb, lb, compareWith equality ctx lt (WExpr.LocalGet(na, lt)) (WExpr.LocalGet(nb, lt))))
        | _ -> WExpr.Compare(WCompareOp.RefEq, a, b)
    // a type that overrides Equals: the override decides (the other object is passed as the `obj` it is)
    | WType.Ref(idx, false) when (match ctx.EqualityOverrides.TryGetValue idx with | true, (Some _, _) -> true | _ -> false) ->
        WExpr.Call((fst ctx.EqualityOverrides.[idx]).Value, [ a; b ], WType.I32)
    | WType.Ref(idx, false) ->
        // Non-nullable ref: look up or generate structural equality (records, unions, tuples, arrays)
        match getOrAddEquals equality ctx idx with
        | Some funcName -> WExpr.Call(funcName, [a; b], WType.I32)
        | None ->
            // Not a structural type (closure, class, …) — reference equality
            WExpr.Compare(WCompareOp.RefEq, a, b)
    | WType.Ref(idx, true) ->
        // Nullable ref: if both null → 1, one null → 0, both non-null → recurse
        let nullA = WExpr.RefIsNull a
        let nullB = WExpr.RefIsNull b
        wasmIf (and_ nullA nullB)
            (i32Const 1)
            (wasmIf (or_ nullA nullB)
                (i32Const 0)
                // both non-null: cast to non-nullable and compare
                (match (if ctx.CollectionTypes.ContainsKey idx || ctx.EqualityOverrides.ContainsKey idx then None else getOrAddEquals equality ctx idx) with
                 | None when ctx.CollectionTypes.ContainsKey idx || ctx.EqualityOverrides.ContainsKey idx ->
                     compareWith equality ctx (WType.Ref(idx, false)) (WExpr.Cast(a, WType.Ref(idx, false))) (WExpr.Cast(b, WType.Ref(idx, false)))
                 | Some funcName ->
                     let aFixed = WExpr.Cast(a, WType.Ref(idx, false))
                     let bFixed = WExpr.Cast(b, WType.Ref(idx, false))
                     WExpr.Call(funcName, [aFixed; bFixed], WType.I32)
                 | None -> WExpr.Compare(WCompareOp.RefEq, a, b)))
    // an object of the host (a `JsObj`, an externref) is not an `eq` type, so `ref.eq` does not validate on it: the host says whether two are the same object
    | WType.Externref -> hostSame ctx a b
    | _ -> WExpr.Compare(WCompareOp.RefEq, a, b)

/// Generate an equality function for a record struct type.
/// `typeIdx` must be in ctx.TypeDefs; `fields` are the struct fields.
and private makeRecordEqualsFunc (equality: Equality) (ctx: Ctx) (funcName: string) (typeIdx: int) (fields: WField list) : WFuncDecl =
    let refT = WType.Ref(typeIdx, false)
    let aGet = WExpr.LocalGet("$eq_a", refT)
    let bGet = WExpr.LocalGet("$eq_b", refT)
    let body =
        if fields.IsEmpty then
            i32Const 1  // empty struct: always equal
        else
            let comps =
                fields |> List.mapi (fun i field ->
                    let fa = WExpr.StructGet(aGet, i, field.Type)
                    let fb = WExpr.StructGet(bGet, i, field.Type)
                    compareWith equality ctx field.Type fa fb)
            comps |> List.fold (fun acc cmp -> and_ acc cmp) (i32Const 1)
    let parms = [("$eq_a", refT); ("$eq_b", refT)]
    let paramNames = parms |> List.map fst |> Set.ofList
    { Name = funcName; Params = parms; Result = WType.I32
      Locals = collectLocals paramNames body |> List.distinctBy fst |> List.filter (fun (_, t) -> t <> WType.Void)
      Body = body; Exported = false }

/// Generate an equality function for a data-carrying DU base type.
/// `baseIdx` = type index of the base struct (tag field only).
/// `caseTypeIdxs` = type indices of case structs (baseIdx+1, baseIdx+2, ...).
and private makeDuEqualsFunc (equality: Equality) (ctx: Ctx) (funcName: string) (baseIdx: int) (caseTypeIdxs: int list) : WFuncDecl =
    let baseRefT = WType.Ref(baseIdx, false)
    let aGet = WExpr.LocalGet("$eq_a", baseRefT)
    let bGet = WExpr.LocalGet("$eq_b", baseRefT)
    let tagA = WExpr.StructGet(aGet, 0, WType.I32)
    let tagB = WExpr.StructGet(bGet, 0, WType.I32)
    // If tags differ → 0. If same → compare case fields.
    let caseEquality =
        if caseTypeIdxs.IsEmpty then i32Const 1 else
        // Build if-else chain: if tag=0 then compare_case0 else if tag=1 then ...
        let tagLocal = WExpr.LocalGet("$eq_tag", WType.I32)
        let indexedCases = caseTypeIdxs |> List.mapi (fun i caseIdx -> (i, caseIdx))
        let caseChain =
            List.foldBack (fun (i, caseIdx) (elseExpr: WExpr) ->
                let caseRef = WType.Ref(caseIdx, false)
                let caseDef = (ctx.TypeDefs :> System.Collections.Generic.IList<_>).[caseIdx]
                let caseFields =
                    match caseDef.Def with
                    | WTypeDef.Struct(fields, _) -> fields |> List.tail  // skip tag field
                    | _ -> []
                let caseEq =
                    if caseFields.IsEmpty then i32Const 1
                    else
                        let castedA = WExpr.Cast(aGet, caseRef)
                        let castedB = WExpr.Cast(bGet, caseRef)
                        let comps =
                            caseFields |> List.mapi (fun fi field ->
                                let fa = WExpr.StructGet(castedA, fi + 1, field.Type)
                                let fb = WExpr.StructGet(castedB, fi + 1, field.Type)
                                compareWith equality ctx field.Type fa fb)
                        comps |> List.fold (fun acc cmp -> and_ acc cmp) (i32Const 1)
                WExpr.If(
                    WExpr.Compare(WCompareOp.Eq, tagLocal, WExpr.Const(WConst.I32 i)),
                    caseEq, elseExpr, WType.I32)
            ) indexedCases (i32Const 0)
        WExpr.Let("$eq_tag", tagA, caseChain)
    let body =
        wasmIf
            (WExpr.Compare(WCompareOp.Ne, tagA, tagB))
            (i32Const 0)
            caseEquality
    let parms = [("$eq_a", baseRefT); ("$eq_b", baseRefT)]
    let paramNames = parms |> List.map fst |> Set.ofList
    { Name = funcName; Params = parms; Result = WType.I32
      Locals = collectLocals paramNames body |> List.distinctBy fst |> List.filter (fun (_, t) -> t <> WType.Void)
      Body = body; Exported = false }

/// Get or create the equality function of one kind for the struct / union / array / list at `typeIdx`, and return its name.  A type that cannot hold a NaN
/// has one function for both kinds.
and private getOrAddEquals (equality: Equality) (ctx: Ctx) (typeIdx: int) : string option =
    let equality = if equality = Reflexive && not (holdsFloat ctx (WType.Ref(typeIdx, false))) then Ieee else equality
    if typeIdx = ListBaseTypeIdx then Some(getOrAddListEquals equality ctx) else
    match (registry ctx equality).TryGetValue(typeIdx) with
    | true, funcName -> Some funcName
    | false, _ ->
        if typeIdx >= ctx.TypeDefs.Count then None else
        let entry = (ctx.TypeDefs :> System.Collections.Generic.IList<_>).[typeIdx]
        match entry.Def with
        | WTypeDef.Struct(fields, None) ->
            // a union is compared case by case; a class that has subclasses (System.Exception and its kin) has reference equality
            let cases = unionCases ctx typeIdx
            // A struct that holds function references (an interface's vtable, a closure) has no structural equality: function
            // references are not `eq` types, so `ref.eq` on them does not validate.  Two such structs are equal when they are the
            // same object.
            let holdsFunction =
                fields |> List.exists (fun f ->
                    match f.Type with
                    | WType.Ref(i, _) when i < ctx.TypeDefs.Count -> (match (ctx.TypeDefs :> System.Collections.Generic.IList<_>).[i].Def with WTypeDef.Func _ -> true | _ -> false)
                    | _ -> false)
            if (cases.IsNone && hasSubtypes ctx typeIdx) || holdsFunction then None else
            let funcName = $"{prefix equality}_{typeIdx}"
            // Pre-register to prevent infinite recursion on recursive types
            (registry ctx equality).[typeIdx] <- funcName
            let func =
                match cases with
                | Some caseIdxs -> makeDuEqualsFunc equality ctx funcName typeIdx caseIdxs
                | None -> makeRecordEqualsFunc equality ctx funcName typeIdx fields
            ctx.Functions.Add(func)
            Some funcName
        | WTypeDef.Array(elemT, _) ->
            let funcName = $"{prefix equality}_{typeIdx}"
            (registry ctx equality).[typeIdx] <- funcName
            let func = makeArrayEqualsFunc equality ctx funcName typeIdx elemT
            ctx.Functions.Add(func)
            Some funcName
        | _ -> None

/// Equality function of an array type: same length and equal elements, left to right (stops at the first difference).
and private makeArrayEqualsFunc (equality: Equality) (ctx: Ctx) (funcName: string) (typeIdx: int) (elemT: WType) : WFuncDecl =
    let refT = WType.Ref(typeIdx, false)
    let a, b = WExpr.LocalGet("$eq_a", refT), WExpr.LocalGet("$eq_b", refT)
    let i, ok = WExpr.LocalGet("$eq_i", WType.I32), WExpr.LocalGet("$eq_ok", WType.I32)
    // a packed array (bool[], byte[]: i8; i16) holds its elements in fewer bits and reads them as i32, as every other read of it does: compared as numbers, not as references
    let valueT = (match elemT with WType.I8 | WType.I16 -> WType.I32 | t -> t)
    let at arr = WExpr.ArrayGet(arr, i, valueT)
    let loop =
        whileLoop "$eq_loop" (and_ ok (WExpr.Compare(WCompareOp.LtS, i, WExpr.ArrayLen a)))
            (WExpr.Sequence [ WExpr.Assign("$eq_ok", compareWith equality ctx valueT (at a) (at b))
                              WExpr.Assign("$eq_i", add i (i32Const 1)) ])
    let body =
        wasmIf (WExpr.Compare(WCompareOp.Ne, WExpr.ArrayLen a, WExpr.ArrayLen b))
            (i32Const 0)
            (WExpr.LetMut("$eq_i", i32Const 0, WExpr.LetMut("$eq_ok", i32Const 1, WExpr.Sequence [ loop; ok ])))
    let parms = [ ("$eq_a", refT); ("$eq_b", refT) ]
    { Name = funcName; Params = parms; Result = WType.I32
      Locals = collectLocals (parms |> List.map fst |> Set.ofList) body |> List.distinctBy fst |> List.filter (fun (_, t) -> t <> WType.Void)
      Body = body; Exported = false }


// ── lists ──────────────────────────────────────────────────────────────────────────────────────────────────────
// Every list is the one base struct; each element type has its own cons subtype `{ head; tail }`.  Equality and
// ordering therefore dispatch on the node's runtime type: `$equals_list_vN` tests the registered cons types in turn
// and hands over to `$equals_list_<cons>`, which walks both lists.  `N` = number of element types registered at the
// time of the request, so a later request (more element types) gets a fresh dispatcher.

/// `(consIdx, head type)` of every registered list element type.
and private consTypes (ctx: Ctx) : (int * WType) list =
    [ for consIdx in ctx.ListRegistry.Values |> Seq.distinct ->
        consIdx, (match ctx.TypeDefs.[consIdx].Def with WTypeDef.Struct(f :: _, _) -> f.Type | _ -> WType.I32) ]

/// Add `decl` unless a function of that name exists already.
and private addOnce (ctx: Ctx) (decl: WFuncDecl) : string =
    if not (ctx.Functions.Exists(fun f -> f.Name = decl.Name)) then ctx.Functions.Add decl
    decl.Name

and private listFunc (ctx: Ctx) (name: string) (result: WType) (body: WExpr) : WFuncDecl =
    let baseRef = WType.Ref(ListBaseTypeIdx, false)
    let parms = [ ("$la", baseRef); ("$lb", baseRef) ]
    { Name = name; Params = parms; Result = result
      Locals = collectLocals (parms |> List.map fst |> Set.ofList) body |> List.distinctBy fst |> List.filter (fun (_, t) -> t <> WType.Void)
      Body = body; Exported = false }

/// Walk both lists in step.  `step headX headY` yields a verdict; the walk goes on while it equals `carryOn` and
/// ends with the verdict otherwise.  When either list ends, `onEnd` (given the two cursors) gives the result.
and private walkLists (consIdx: int) (headT: WType) (carryOn: int) (step: WExpr -> WExpr -> WExpr) (onEnd: WExpr -> WExpr -> WExpr) : WExpr =
    let baseRef, baseNull = WType.Ref(ListBaseTypeIdx, false), WType.Ref(ListBaseTypeIdx, true)
    let consT = WType.Ref(consIdx, false)
    let local n ty = WExpr.LocalGet(n, ty)
    let x, y = local "$lx" baseNull, local "$ly" baseNull
    let cx, cy = WExpr.Cast(x, consT), WExpr.Cast(y, consT)
    let verdict = local "$lh" WType.I32
    let finish v = WExpr.Sequence [ WExpr.Assign("$lr", v); WExpr.Assign("$ld", i32Const 1) ]
    let iteration =
        WExpr.If(or_ (WExpr.RefIsNull x) (WExpr.RefIsNull y),
            finish (onEnd x y),
            WExpr.Let("$lh", step (WExpr.StructGet(cx, 0, headT)) (WExpr.StructGet(cy, 0, headT)),
                WExpr.If(WExpr.Compare(WCompareOp.Ne, verdict, i32Const carryOn),
                    finish verdict,
                    WExpr.Sequence [ WExpr.Assign("$lx", WExpr.StructGet(cx, 1, baseNull))
                                     WExpr.Assign("$ly", WExpr.StructGet(cy, 1, baseNull)) ],
                    WType.Void)),
            WType.Void)
    WExpr.LetMut("$lx", WExpr.Cast(local "$la" baseRef, baseNull),
        WExpr.LetMut("$ly", WExpr.Cast(local "$lb" baseRef, baseNull),
            WExpr.LetMut("$lr", i32Const 0,
                WExpr.LetMut("$ld", i32Const 0,
                    WExpr.Sequence [ whileLoop "$lw" (WExpr.Compare(WCompareOp.Eq, local "$ld" WType.I32, i32Const 0)) iteration
                                     local "$lr" WType.I32 ]))))

/// Dispatcher: the first registered cons type the node is an instance of picks the walker.
and private listDispatch (ctx: Ctx) (name: string) (walkerPrefix: string) (walk: int -> WType -> WExpr) (whenNoMatch: WExpr) : string =
    let baseRef = WType.Ref(ListBaseTypeIdx, false)
    let a, b = WExpr.LocalGet("$la", baseRef), WExpr.LocalGet("$lb", baseRef)
    let types = consTypes ctx
    let perCons = types |> List.map (fun (consIdx, headT) -> consIdx, addOnce ctx (listFunc ctx $"{walkerPrefix}{consIdx}" WType.I32 (walk consIdx headT)))
    let dispatch =
        List.foldBack
            (fun (consIdx, fn) (rest: WExpr) ->
                WExpr.If(WExpr.RefTest(a, WType.Ref(consIdx, false)), WExpr.Call(fn, [ a; b ], WType.I32), rest, WType.I32))
            perCons whenNoMatch
    addOnce ctx (listFunc ctx name WType.I32 dispatch)

/// `$equals_list_vN(a, b)` (or `$equalsER_…`) for two NON-NULL lists: same length, equal heads.
and private getOrAddListEquals (equality: Equality) (ctx: Ctx) : string =
    let name = $"{prefix equality}_list_v{(consTypes ctx).Length}"
    match (registry ctx equality).TryGetValue ListBaseTypeIdx with
    | true, n when n = name -> n                    // built, or being built (a list of lists asks for itself)
    | _ ->
        (registry ctx equality).[ListBaseTypeIdx] <- name
        listDispatch ctx name $"{prefix equality}_list_c"
            (fun consIdx headT ->
                walkLists consIdx headT 1
                    (fun hx hy -> compareWith equality ctx headT hx hy)
                    (fun x y -> and_ (WExpr.RefIsNull x) (WExpr.RefIsNull y)))
            (i32Const 1)

/// `=` of two values of `ty` (what arrays, lists, dictionaries and `distinct` ask).
let compareByWType (ctx: Ctx) (ty: WType) (a: WExpr) (b: WExpr) : WExpr = compareWith Ieee ctx ty a b

/// Get or create the function of `=` for the struct / union / array / list at `typeIdx`.
let getOrAddStructuralEquals (ctx: Ctx) (typeIdx: int) : string option = getOrAddEquals Ieee ctx typeIdx

/// Get or create a structural equality function for a tuple type.
/// The tuple struct is in ctx.TupleRegistry by its wTypesKey.
let getOrAddTupleEquals (ctx: Ctx) (tupleTypeIdx: int) : string option =
    getOrAddStructuralEquals ctx tupleTypeIdx

// ─────────────────────────────────────────────────────────────────
// Structural ordering — `compare`, `<` `<=` `>` `>=` on records, unions, tuples, options
// ─────────────────────────────────────────────────────────────────

/// `compare a b` on numbers → -1 / 0 / 1.  Floats follow F#'s generic comparison: NaN is below every other value
/// and equal to itself —  x < y ? -1 : x > y ? 1 : x = y ? 0 : y = y ? -1 : (x = x ? 1 : 0).  `unsigned` orders the bits of
/// an integer as a number without a sign (uint32 and uint64 are the same i32 and i64 as the signed ones; 2^31 and 2^63 are the first to differ).
let numericCompareBy (unsigned: bool) (a: WExpr) (b: WExpr) (argTy: WType) : WExpr =
    // locals of their own: comparisons of different widths in one function are different locals
    let left, right = freshName (), freshName ()
    let x, y = WExpr.LocalGet(left, argTy), WExpr.LocalGet(right, argTy)
    let cmp op l r = WExpr.Compare(op, l, r)
    let i32 n = WExpr.Const(WConst.I32 n)
    let body =
        match argTy with
        | WType.F64 | WType.F32 ->
            WExpr.If(cmp WCompareOp.LtS x y, i32 -1,
                WExpr.If(cmp WCompareOp.GtS x y, i32 1,
                    WExpr.If(cmp WCompareOp.Eq x y, i32 0,
                        WExpr.If(cmp WCompareOp.Eq y y, i32 -1,
                            WExpr.If(cmp WCompareOp.Eq x x, i32 1, i32 0, WType.I32), WType.I32), WType.I32), WType.I32), WType.I32)
        | _ ->
            WExpr.If(cmp WCompareOp.Eq x y, i32 0, WExpr.If(cmp (if unsigned then WCompareOp.LtU else WCompareOp.LtS) x y, i32 -1, i32 1, WType.I32), WType.I32)
    WExpr.Let(left, a, WExpr.Let(right, b, body))

let numericCompare (a: WExpr) (b: WExpr) (argTy: WType) : WExpr = numericCompareBy false a b argTy

/// Is `ty` something `compareValues` can order structurally (a record / DU / tuple / option reference)?
let isStructuralRef (ty: WType) =
    match ty with
    | WType.Ref(idx, _) -> idx <> StringTypeIdx
    | _ -> false

/// Lexicographic combination of per-field comparisons (each -1 / 0 / 1): the first non-zero one wins.
let private lexicographic (comparisons: WExpr list) : WExpr =
    let i32 n = WExpr.Const(WConst.I32 n)
    match comparisons with
    | [] -> i32 0
    | _ ->
        // let c = cmp0 in if c <> 0 then c else (let c = cmp1 in …); the last one is returned as is
        let rec build (rest: WExpr list) : WExpr =
            match rest with
            | [ last ] -> last
            | first :: tail ->
                let c = WExpr.LocalGet("$cmp_c", WType.I32)
                WExpr.Let("$cmp_c", first, WExpr.If(WExpr.Compare(WCompareOp.Ne, c, i32 0), c, build tail, WType.I32))
            | [] -> i32 0
        build comparisons

/// -1 / 0 / 1 for two values of `ty`.  Structs and unions go through their registered `$compare_N`; `null`
/// (None) is below every non-null value, like F#'s option ordering.
let rec compareValues (ctx: Ctx) (ty: WType) (a: WExpr) (b: WExpr) : WExpr =
    let i32 n = WExpr.Const(WConst.I32 n)
    match ty with
    | WType.Void -> WExpr.Sequence [ a; b; i32 0 ]
    | WType.I32 | WType.I64 | WType.F32 | WType.F64 -> numericCompare a b ty
    | WType.Ref(idx, false) when idx = StringTypeIdx ->
        let c = WExpr.LocalGet("$cmp_s", WType.I32)
        WExpr.Let("$cmp_s", WExpr.Call(ctx.UseHelper "$strCompare", [ a; b ], WType.I32),
            WExpr.If(WExpr.Compare(WCompareOp.LtS, c, i32 0), i32 -1,
                WExpr.If(WExpr.Compare(WCompareOp.GtS, c, i32 0), i32 1, i32 0, WType.I32), WType.I32))
    // a Set or a Map is ordered by its bindings (see compareByWType)
    | WType.Ref(idx, false) when ctx.CollectionTypes.ContainsKey idx ->
        match collectionBindingsHook ctx a, collectionBindingsHook ctx b with
        | Some la, Some lb ->
            let lt, na, nb = exprWType la, $"$col_a{idx}", $"$col_b{idx}"
            WExpr.Let(na, la, WExpr.Let(nb, lb, compareValues ctx lt (WExpr.LocalGet(na, lt)) (WExpr.LocalGet(nb, lt))))
        | _ -> i32 0
    | WType.Ref(idx, false) ->
        match getOrAddStructuralCompare ctx idx with
        | Some funcName -> WExpr.Call(funcName, [ a; b ], WType.I32)
        | None -> i32 0
    | WType.Ref(idx, true) ->
        let nullA, nullB = WExpr.RefIsNull a, WExpr.RefIsNull b
        wasmIf (and_ nullA nullB) (i32 0)
            (wasmIf nullA (i32 -1)
                (wasmIf nullB (i32 1)
                    (compareValues ctx (WType.Ref(idx, false)) (WExpr.Cast(a, WType.Ref(idx, false))) (WExpr.Cast(b, WType.Ref(idx, false))))))
    | _ -> i32 0

/// Ordering function of a record (or tuple) struct: field by field.
and private makeRecordCompareFunc (ctx: Ctx) (funcName: string) (typeIdx: int) (fields: WField list) : WFuncDecl =
    let refT = WType.Ref(typeIdx, false)
    let aGet, bGet = WExpr.LocalGet("$cmp_x", refT), WExpr.LocalGet("$cmp_y", refT)
    let body =
        fields
        |> List.mapi (fun i f -> compareValues ctx f.Type (WExpr.StructGet(aGet, i, f.Type)) (WExpr.StructGet(bGet, i, f.Type)))
        |> lexicographic
    let parms = [ ("$cmp_x", refT); ("$cmp_y", refT) ]
    { Name = funcName; Params = parms; Result = WType.I32
      Locals = collectLocals (parms |> List.map fst |> Set.ofList) body |> List.distinctBy fst |> List.filter (fun (_, t) -> t <> WType.Void)
      Body = body; Exported = false }

/// Ordering function of a union: by case tag first, then the fields of the (equal) case.
and private makeDuCompareFunc (ctx: Ctx) (funcName: string) (baseIdx: int) (caseTypeIdxs: int list) : WFuncDecl =
    let i32 n = WExpr.Const(WConst.I32 n)
    let baseRefT = WType.Ref(baseIdx, false)
    let aGet, bGet = WExpr.LocalGet("$cmp_x", baseRefT), WExpr.LocalGet("$cmp_y", baseRefT)
    let tagA, tagB = WExpr.StructGet(aGet, 0, WType.I32), WExpr.StructGet(bGet, 0, WType.I32)
    let tag = WExpr.LocalGet("$cmp_tag", WType.I32)
    let caseChain =
        List.foldBack
            (fun (i, caseIdx) (elseExpr: WExpr) ->
                let caseRef = WType.Ref(caseIdx, false)
                let fields =
                    match (ctx.TypeDefs :> System.Collections.Generic.IList<_>).[caseIdx].Def with
                    | WTypeDef.Struct(fs, _) -> List.tail fs   // skip the tag
                    | _ -> []
                let cmp =
                    fields
                    |> List.mapi (fun fi f ->
                        compareValues ctx f.Type
                            (WExpr.StructGet(WExpr.Cast(aGet, caseRef), fi + 1, f.Type))
                            (WExpr.StructGet(WExpr.Cast(bGet, caseRef), fi + 1, f.Type)))
                    |> lexicographic
                WExpr.If(WExpr.Compare(WCompareOp.Eq, tag, i32 i), cmp, elseExpr, WType.I32))
            (caseTypeIdxs |> List.mapi (fun i c -> i, c))
            (i32 0)
    let body =
        WExpr.If(WExpr.Compare(WCompareOp.LtS, tagA, tagB), i32 -1,
            WExpr.If(WExpr.Compare(WCompareOp.GtS, tagA, tagB), i32 1,
                WExpr.Let("$cmp_tag", tagA, caseChain), WType.I32), WType.I32)
    let parms = [ ("$cmp_x", baseRefT); ("$cmp_y", baseRefT) ]
    { Name = funcName; Params = parms; Result = WType.I32
      Locals = collectLocals (parms |> List.map fst |> Set.ofList) body |> List.distinctBy fst |> List.filter (fun (_, t) -> t <> WType.Void)
      Body = body; Exported = false }

/// Get or create the structural ordering function for the struct / union / tuple at `typeIdx`.
and getOrAddStructuralCompare (ctx: Ctx) (typeIdx: int) : string option =
    if typeIdx = ListBaseTypeIdx then Some(getOrAddListCompare ctx) else
    match ctx.CompareRegistry.TryGetValue(typeIdx) with
    | true, funcName -> Some funcName
    | false, _ ->
        if typeIdx >= ctx.TypeDefs.Count then None else
        let defs = ctx.TypeDefs :> System.Collections.Generic.IList<_>
        match defs.[typeIdx].Def with
        | WTypeDef.Struct(fields, None) ->
            let cases = unionCases ctx typeIdx
            if cases.IsNone && hasSubtypes ctx typeIdx then None else      // a class hierarchy has no order
            let funcName = $"$compare_{typeIdx}"
            ctx.CompareRegistry.[typeIdx] <- funcName          // register first: recursive types
            let func =
                match cases with
                | Some caseIdxs -> makeDuCompareFunc ctx funcName typeIdx caseIdxs
                | None -> makeRecordCompareFunc ctx funcName typeIdx fields
            ctx.Functions.Add func
            Some funcName
        | _ -> None

/// `$compare_list_vN(a, b)` for two NON-NULL lists: lexicographic over the heads, the shorter prefix is smaller.
and getOrAddListCompare (ctx: Ctx) : string =
    let name = $"$compare_list_v{(consTypes ctx).Length}"
    match ctx.CompareRegistry.TryGetValue ListBaseTypeIdx with
    | true, n when n = name -> n
    | _ ->
        ctx.CompareRegistry.[ListBaseTypeIdx] <- name
        listDispatch ctx name "$compare_list_c"
            (fun consIdx headT ->
                walkLists consIdx headT 0
                    (fun hx hy -> compareValues ctx headT hx hy)
                    (fun x y -> wasmIf (WExpr.RefIsNull x) (wasmIf (WExpr.RefIsNull y) (i32Const 0) (i32Const -1)) (i32Const 1)))
            (i32Const 0)

/// `a` is strictly before `b` in F#'s ordering: numbers by the machine comparison (`unsigned` ones as such), everything else by `compareValues`.
/// What every sort, `min` and `max` asks, so that none of them compares a reference as a number.
let lessThan (ctx: Ctx) (ty: WType) (unsigned: bool) (a: WExpr) (b: WExpr) : WExpr =
    match ty with
    | WType.I32 | WType.I64 | WType.F32 | WType.F64 -> WExpr.Compare((if unsigned then WCompareOp.LtU else WCompareOp.LtS), a, b)
    | _ -> WExpr.Compare(WCompareOp.LtS, compareValues ctx ty a b, i32Const 0)

/// `a = b` (or `a.Equals b`) for two values of a struct / union / tuple / option type (anything but strings and primitives falls back
/// to reference equality).  An option is a NULLABLE reference — None is null — so both operands are bound once and
/// compared with the null-aware `compareByWType`.
let private equalsWith (equality: Equality) (ctx: Ctx) (a: WExpr) (b: WExpr) : WExpr =
    let isNullConst (e: WExpr) = match e with WExpr.Const(WConst.Null _) -> true | _ -> false
    // `x = null` / `x <> null` (what an array pattern `[| a |]` tests first): a null check, not a call of the structural equality of the type, whose parameters are not nullable
    if isNullConst b then WExpr.RefIsNull a
    elif isNullConst a then WExpr.RefIsNull b
    else
    let ty = exprWType a
    match ty with
    // `() = ()`: unit has the one value, so the two are equal; they are still evaluated
    | WType.Void -> WExpr.Sequence [ a; b; i32Const 1 ]
    | WType.Ref(idx, _) when ctx.CollectionTypes.ContainsKey idx -> compareWith equality ctx ty a b     // a Set or a Map: by its bindings
    | WType.Ref(idx, _) when (match ctx.EqualityOverrides.TryGetValue idx with | true, (Some _, _) -> true | _ -> false) -> compareWith equality ctx ty a b     // an override of Equals
    | WType.Ref(idx, nullable) when idx <> StringTypeIdx ->
        let func = getOrAddEquals equality ctx idx
        ctx.UseHelper "$strEq" |> ignore                      // fields may be strings
        if nullable then
            // one local per type: a function that compares an option and a list would otherwise bind `$eqn_a` at two types
            let na, nb = $"$eqn_a{idx}", $"$eqn_b{idx}"
            WExpr.Let(na, a, WExpr.Let(nb, b,
                compareWith equality ctx ty (WExpr.LocalGet(na, ty)) (WExpr.LocalGet(nb, ty))))
        else
            match func with
            | Some funcName -> WExpr.Call(funcName, [ a; b ], WType.I32)
            | None -> WExpr.Compare(WCompareOp.RefEq, a, b)       // a class, a closure: the same object
    // strings compare by content (generic code reaches `=` with a string only once instantiated)
    | WType.Ref(idx, _) when idx = StringTypeIdx -> strEquals ctx a b
    | WType.EqRef -> WExpr.Compare(WCompareOp.RefEq, a, b)
    | WType.Externref -> hostSame ctx a b
    | WType.F32 | WType.F64 when equality = Reflexive -> sameNumber ctx ty a b
    | _ -> WExpr.Compare(WCompareOp.Eq, a, b)

/// `a = b` of two values of a struct, a union, a tuple, an option, a list or an array.
let structuralEquals (ctx: Ctx) (a: WExpr) (b: WExpr) : WExpr = equalsWith Ieee ctx a b

/// `a.Equals b`: as `=`, but a NaN equals a NaN.
let reflexiveEquals (ctx: Ctx) (a: WExpr) (b: WExpr) : WExpr = equalsWith Reflexive ctx a b

// ─────────────────────────────────────────────────────────────────
// Structural hashing — `hash x`, Dictionary / HashSet keys
//   Consistent with `compareByWType`: whatever `=` calls equal hashes equal.  Primitives hash to their value
//   (as in .NET), strings by FNV-1a, records / tuples / unions / arrays / lists by an FNV fold over their parts.
//   References that are compared by identity (closures, anything without structure) hash to 0: correct, just slow.
// ─────────────────────────────────────────────────────────────────

[<Literal>]
let private FnvBasis = -2128831035   // 0x811C9DC5
[<Literal>]
let private FnvPrime = 16777619

/// Fold one more part into a running hash.
let private mix (h: WExpr) (x: WExpr) = mul (xor_ h x) (i32Const FnvPrime)

let private hashFunc (name: string) (parms: (string * WType) list) (body: WExpr) : WFuncDecl =
    { Name = name; Params = parms; Result = WType.I32
      Locals = collectLocals (parms |> List.map fst |> Set.ofList) body |> List.distinctBy fst |> List.filter (fun (_, t) -> t <> WType.Void)
      Body = body; Exported = false }

/// `$hash_N(x)` for the struct / union / array type at `typeIdx`, or None for types without structure.
let rec getOrAddStructuralHash (ctx: Ctx) (typeIdx: int) : string option =
    if typeIdx = ListBaseTypeIdx then Some(getOrAddListHash ctx) else
    match ctx.HashRegistry.TryGetValue typeIdx with
    | true, name -> Some name
    | false, _ ->
        if typeIdx >= ctx.TypeDefs.Count then None else
        let name = $"$hash_{typeIdx}"
        let defs = ctx.TypeDefs :> System.Collections.Generic.IList<_>
        let register (build: unit -> WFuncDecl) =
            ctx.HashRegistry.[typeIdx] <- name              // before the body: recursive types ask for themselves
            ctx.Functions.Add(build ())
            Some name
        let refT = WType.Ref(typeIdx, false)
        let self = WExpr.LocalGet("$h_a", refT)
        match defs.[typeIdx].Def with
        | WTypeDef.Struct(_, None) when ctx.UnionBases.Contains typeIdx ->
            // union: the tag, then the fields of the case the value is
            let cases = (unionCases ctx typeIdx).Value
            register (fun () ->
                let tag = WExpr.LocalGet("$h_tag", WType.I32)
                let seed = mix (i32Const FnvBasis) tag
                let caseHash caseIdx =
                    let caseRef = WType.Ref(caseIdx, false)
                    let fs = match defs.[caseIdx].Def with WTypeDef.Struct(fs, _) -> List.tail fs | _ -> []
                    fs |> List.mapi (fun fi f -> hashValue ctx f.Type (WExpr.StructGet(WExpr.Cast(self, caseRef), fi + 1, f.Type)))
                       |> List.fold mix seed
                let chain =
                    List.foldBack (fun (i, c) rest -> WExpr.If(WExpr.Compare(WCompareOp.Eq, tag, i32Const i), caseHash c, rest, WType.I32))
                        (cases |> List.mapi (fun i c -> i, c)) seed
                hashFunc name [ "$h_a", refT ] (WExpr.Let("$h_tag", WExpr.StructGet(self, 0, WType.I32), chain)))
        | WTypeDef.Struct(fields, None) ->
            register (fun () ->
                let parts = fields |> List.mapi (fun i f -> hashValue ctx f.Type (WExpr.StructGet(self, i, f.Type)))
                hashFunc name [ "$h_a", refT ] (parts |> List.fold mix (i32Const FnvBasis)))
        | WTypeDef.Array(elemT, _) ->
            register (fun () ->
                let i, h = WExpr.LocalGet("$h_i", WType.I32), WExpr.LocalGet("$h_h", WType.I32)
                let loop =
                    whileLoop "$h_loop" (WExpr.Compare(WCompareOp.LtS, i, WExpr.ArrayLen self))
                        (WExpr.Sequence [ WExpr.Assign("$h_h", mix h (hashValue ctx elemT (WExpr.ArrayGet(self, i, elemT))))
                                          WExpr.Assign("$h_i", add i (i32Const 1)) ])
                hashFunc name [ "$h_a", refT ] (WExpr.LetMut("$h_i", i32Const 0, WExpr.LetMut("$h_h", i32Const FnvBasis, WExpr.Sequence [ loop; h ]))))
        | _ -> None

/// The hash (an i32 expression) of `x`, a value of `ty`.
and hashValue (ctx: Ctx) (ty: WType) (x: WExpr) : WExpr =
    let local n t = WExpr.LocalGet(n, t)
    match ty with
    // a packed element (a `byte[]` or `bool[]` is an array of i8 here) is read as an i32, which is its hash; it must not fall to the last arm, which binds it to a local of the packed type
    | WType.I32 | WType.I8 | WType.I16 -> x
    | WType.I64 ->
        WExpr.Let("$h_x", x,
            WExpr.Unary(WUnaryOp.WrapI64,
                WExpr.Binary(WBinaryOp.Xor, local "$h_x" ty, WExpr.Binary(WBinaryOp.ShrU, local "$h_x" ty, WExpr.Const(WConst.I64 32L), WType.I64), WType.I64),
                WType.I32))
    | WType.F32 | WType.F64 ->
        // 0.0 and -0.0 are equal, so they hash alike; every other value by its bits
        let is32 = (ty = WType.F32)
        let bits = WExpr.Unary((if is32 then WUnaryOp.ReinterpretF32ToI32 else WUnaryOp.ReinterpretF64ToI64), local "$h_f" ty, (if is32 then WType.I32 else WType.I64))
        let zero = if is32 then WExpr.Const(WConst.F32 0.0f) else WExpr.Const(WConst.F64 0.0)
        WExpr.Let("$h_f", x,
            WExpr.If(WExpr.Compare(WCompareOp.Eq, local "$h_f" ty, zero), i32Const 0,
                (if is32 then bits else hashValue ctx WType.I64 bits), WType.I32))
    | WType.Ref(idx, false) when idx = StringTypeIdx -> WExpr.Call(ctx.UseHelper "$strHash", [ x ], WType.I32)
    // a Set or a Map hashes by its bindings, which is what makes equal ones hash alike
    | WType.Ref(idx, false) when ctx.CollectionTypes.ContainsKey idx ->
        match collectionBindingsHook ctx x with
        | Some lx -> hashValue ctx (exprWType lx) lx
        | None -> WExpr.Let("$h_d", x, i32Const 0)
    // a type that overrides GetHashCode: the override
    | WType.Ref(idx, false) when (match ctx.EqualityOverrides.TryGetValue idx with | true, (_, Some _) -> true | _ -> false) ->
        WExpr.Call((snd ctx.EqualityOverrides.[idx]).Value, [ x ], WType.I32)
    | WType.Ref(idx, false) ->
        match getOrAddStructuralHash ctx idx with
        | Some fn -> WExpr.Call(fn, [ x ], WType.I32)
        | None -> WExpr.Let("$h_d", x, i32Const 0)
    | WType.Ref(idx, true) ->
        // None / null hashes to 0
        let nonNull = WType.Ref(idx, false)
        WExpr.Let("$h_n", x,
            wasmIf (WExpr.RefIsNull(local "$h_n" ty)) (i32Const 0) (hashValue ctx nonNull (WExpr.Cast(local "$h_n" ty, nonNull))))
    | _ -> WExpr.Let("$h_d", x, i32Const 0)

/// `$hash_list_vN(list)` for a NON-NULL list: the heads folded in order; N as for `$equals_list_vN`.
and getOrAddListHash (ctx: Ctx) : string =
    let name = $"$hash_list_v{(consTypes ctx).Length}"
    match ctx.HashRegistry.TryGetValue ListBaseTypeIdx with
    | true, n when n = name -> n
    | _ ->
        ctx.HashRegistry.[ListBaseTypeIdx] <- name
        let baseRef, baseNull = WType.Ref(ListBaseTypeIdx, false), WType.Ref(ListBaseTypeIdx, true)
        let list = WExpr.LocalGet("$la", baseRef)
        let walk consIdx headT =
            let consT = WType.Ref(consIdx, false)
            let node, h = WExpr.LocalGet("$lx", baseNull), WExpr.LocalGet("$lh", WType.I32)
            let cons = WExpr.Cast(node, consT)
            WExpr.LetMut("$lx", WExpr.Cast(list, baseNull),
                WExpr.LetMut("$lh", i32Const FnvBasis,
                    WExpr.Sequence [ whileLoop "$lw" (WExpr.Unary(WUnaryOp.Eqz, WExpr.RefIsNull node, WType.I32))
                                         (WExpr.Sequence [ WExpr.Assign("$lh", mix h (hashValue ctx headT (WExpr.StructGet(cons, 0, headT))))
                                                           WExpr.Assign("$lx", WExpr.StructGet(cons, 1, baseNull)) ])
                                     h ]))
        let perCons = consTypes ctx |> List.map (fun (consIdx, headT) -> consIdx, addOnce ctx (hashFunc $"$hash_list_c{consIdx}" [ "$la", baseRef ] (walk consIdx headT)))
        let dispatch =
            List.foldBack (fun (consIdx, fn) rest -> WExpr.If(WExpr.RefTest(list, WType.Ref(consIdx, false)), WExpr.Call(fn, [ list ], WType.I32), rest, WType.I32))
                perCons (i32Const 0)
        addOnce ctx (hashFunc name [ "$la", baseRef ] dispatch)

/// `hash x` — what Fable's `numberHash` / `stringHash` / `safeHash` / `structuralHash` / `arrayHash` calls compile to.
let structuralHash (ctx: Ctx) (x: WExpr) : WExpr = hashValue ctx (exprWType x) x

/// `GetHashCode()` of something without a structural hash of its own (`identityHash`): values hash as above, but
/// references have no address to read, so they all hash to 0 (still correct, merely collides).
let identityHash (ctx: Ctx) (x: WExpr) : WExpr =
    match exprWType x with
    | WType.Ref(idx, _) when idx <> StringTypeIdx -> WExpr.Let("$h_d", x, i32Const 0)
    | _ -> structuralHash ctx x
