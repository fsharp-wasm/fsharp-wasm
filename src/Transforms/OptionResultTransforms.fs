/// WasmGC inline replacements for Option<'T> and Result<'T,'E>.
/// FableQuery DSL integrated — UnaryLambda replaces Lambda|Delegate([f]) throughout.
module WasmGc.Transforms.OptionResultTransforms

open Fable
open Fable.AST
open Fable.AST.Fable
open WasmGc.Core.AST
open WasmGc.Runtime.Types

open WasmGc.Builder.Core
open WasmGc.Runtime.Runtime
open WasmGc.Runtime.LoopHelpers
open WasmGc.Patterns.ListShape
open WasmGc.Util.FableQuery

// ─────────────────────────────────────────────────────────────────
// Option encoding helpers
// ─────────────────────────────────────────────────────────────────

/// Extract the inner value from a known-non-null option expression.
///   Direct-ref options  (inner is non-null ref):  ref.cast → non-null.
///   Wrapper-struct options (inner is primitive):  ref.cast → struct, struct.get[0].
let unwrapSome (opt: WExpr) (optTypeIdx: int) (innerT: WType) : WExpr =
    match innerT with
    | WType.Ref(innerIdx, false) -> cast opt (WType.Ref(innerIdx, false))
    | _ -> structGet (cast opt (WType.Ref(optTypeIdx, false))) 0 innerT

/// Wrap an inner value as a `Some`.
///   Direct-ref options:     the value itself IS the Some representation.
///   Wrapper-struct options: StructNew wrapping the value.
let private wrapSome (inner: WExpr) (resultOptTy: WType) : WExpr =
    match exprWType inner with
    | WType.Ref(_, false) -> inner
    | _ ->
        match resultOptTy with
        | WType.Ref(wrapperIdx, _) -> structNew wrapperIdx [inner] resultOptTy
        | _ -> inner

/// Shared skeleton for all Option combinators.
/// Binds `wOpt` to a CE local → tests RefIsNull → dispatches None / Some branches.
/// `onSome` receives the bound local (already a valid WExpr to pass to unwrapSome).
/// `ref.is_null` is TRUE for None, so the None branch is the `then` branch.
let private optBranch (wOpt: WExpr) (ty: WType) (onNone: WExpr) (onSome: WExpr -> WExpr) : WExpr =
    wasm {
        let! opt = wOpt
        return makeIf (refIsNull opt) onNone (onSome opt) ty
    }

// ─────────────────────────────────────────────────────────────────
// Option combinators
// ─────────────────────────────────────────────────────────────────

let tryOptionInline
        (transform: TransformFn)
        (ctx: Ctx)
        (selector: string)
        (fableArgs: Fable.Expr list)
        (ty: WType) : WExpr option =
    match selector, fableArgs with

    // Option.defaultArg / Option.defaultValue — None → default, Some x → x
    | ("defaultArg" | "defaultValue"), [optArg; defArg] ->
        match exprWType (transform ctx optArg) with
        | WType.Ref(optIdx, _) as wOptTy ->
            Some(optBranch (transform ctx optArg) ty (transform ctx defArg)
                    (fun opt -> unwrapSome opt optIdx ty))
        | _ -> None

    // Option.orElse ifNone opt — Some stays, None becomes `ifNone` (an option itself).  The call reaches the backend as (option, ifNone): the option first, as the other combinators have it.
    | "orElse", [optArg; ifNone] when isOptionType optArg.Type ->
        match exprWType (transform ctx optArg) with
        | WType.Ref _ -> Some(optBranch (transform ctx optArg) ty (transform ctx ifNone) id)
        | _ -> None

    // Option.flatten — Some (Some x) → Some x, Some None and None → None.  The outer option holds the inner one, which is a nullable reference, so it is the wrapper struct.
    | "flatten", [optArg] when isOptionType optArg.Type ->
        match exprWType (transform ctx optArg), ty with
        | WType.Ref(outerIdx, _), WType.Ref _ ->
            Some(optBranch (transform ctx optArg) ty (nullConst ty) (fun opt -> unwrapSome opt outerIdx ty))
        | _ -> None

    // Option.map — None → None, Some x → Some (f x)
    // DSL: UnaryLambda replaces Lambda(farg,...)|Delegate([farg],...) everywhere below
    | "map", [UnaryLambda(farg, fbody); optArg] when isOptionType optArg.Type ->
        let wOpt   = transform ctx optArg
        let innerT = mapTypeKnown ctx farg.Type
        match exprWType wOpt, ty with
        | WType.Ref(inOptIdx, _), WType.Ref(_, _) ->
            let wBody = transform (ctx.WithLocal(farg.Name, innerT)) fbody
            let none  = nullConst ty
            Some(optBranch wOpt ty none (fun opt ->
                WExpr.Let(farg.Name, unwrapSome opt inOptIdx innerT, wrapSome wBody ty)))
        | _ -> None

    // Option.bind — None → None, Some x → f x  (f returns option)
    | "bind", [UnaryLambda(farg, fbody); optArg] when isOptionType optArg.Type ->
        let wOpt   = transform ctx optArg
        let innerT = mapTypeKnown ctx farg.Type
        match exprWType wOpt with
        | WType.Ref(inOptIdx, _) ->
            let wBody = transform (ctx.WithLocal(farg.Name, innerT)) fbody
            Some(optBranch wOpt ty (nullConst ty)
                    (fun opt -> WExpr.Let(farg.Name, unwrapSome opt inOptIdx innerT, wBody)))
        | _ -> None

    // Option.get ("get") / `.Value` ("value") — unwrap Some; None raises what .NET raises for each
    | ("get" | "value"), [optArg] when isOptionType optArg.Type ->
        let wOpt = transform ctx optArg
        match exprWType wOpt with
        | WType.Ref(optIdx, _) ->
            let error = if selector = "get" then Net.Argument else Net.NullReference
            Some(whenNonNull error wOpt ty (fun opt -> unwrapSome opt optIdx ty))
        | _ -> None

    // Option.filter — None → None, Some x where pred x → Some x, else None
    | "filter", [UnaryLambda(farg, fbody); optArg] when isOptionType optArg.Type ->
        let wOpt   = transform ctx optArg
        let innerT = mapTypeKnown ctx farg.Type
        match exprWType wOpt with
        | WType.Ref(optIdx, _) ->
            let wPred = transform (ctx.WithLocal(farg.Name, innerT)) fbody
            let none  = nullConst ty
            Some(optBranch wOpt ty none (fun opt ->
                WExpr.Let(farg.Name, unwrapSome opt optIdx innerT,
                    makeIf wPred opt none ty)))
        | _ -> None

    // Option.toArray (and through it Option.toList) — [||] for None, [| x |] for Some x.  The base library's `toArray` is one function compiled for `int`:
    // an option of a string, a closure or a record has another representation, and a call that handed it one did not validate.
    | "toArray", [optArg] ->
        match optArg.Type with
        | Type.Option(elemT, _) ->
            let wOpt = transform ctx optArg
            match exprWType wOpt with
            | WType.Ref(optIdx, _) ->
                let innerT = mapTypeKnown ctx elemT
                let arrTy = WType.Ref(getOrAddArrayTypeFor ctx elemT innerT, false)
                let arrIdx = match arrTy with WType.Ref(i, _) -> i | _ -> 0
                Some(optBranch wOpt arrTy (arrayNewFixed arrIdx [] arrTy)
                        (fun opt -> arrayNewFixed arrIdx [ unwrapSome opt optIdx innerT ] arrTy))
            | _ -> None
        | _ -> None

    // Option.defaultWith — None → thunk (), Some x → x
    // Fable emits:  LibCall "Option" "defaultArgWith" [opt; thunk]  (reversed order)
    | "defaultArgWith", [optArg; UnaryLambda(_, fbody)] ->
        let wOpt = transform ctx optArg
        match exprWType wOpt with
        | WType.Ref(optIdx, _) ->
            Some(optBranch wOpt ty (transform ctx fbody)
                    (fun opt -> unwrapSome opt optIdx ty))
        | _ -> None

    | _ -> None

// ─────────────────────────────────────────────────────────────────
// Result<'T,'E> combinators
// ─────────────────────────────────────────────────────────────────

/// The two payloads of a result of a known instantiation: their types and how to read them off the bound result.
type private ResultPayloads =
    { OkFable: Fable.Type
      OkT: WType
      ErrT: WType
      Ok: WExpr -> WExpr
      Err: WExpr -> WExpr }

let tryResultInline
        (transform: TransformFn)  // Ctx -> Expr -> WExpr
        (ctx: Ctx)
        (selector: string)
        (fableArgs: Fable.Expr list)
        (ty: WType) : WExpr option =

    let resultInstKey (t: Fable.Type) =
        match t with
        | Type.DeclaredType(e, []) -> e.FullName
        | Type.DeclaredType(e, gs) ->
            let argKeys = gs |> List.map (fun t -> wTypeKey (mapTypeKnown ctx t)) |> String.concat ","
            $"{e.FullName}<{argKeys}>"
        | _ -> ""

    /// Shared skeleton: test the Ok tag (tag == 0) of an already bound result → Ok branch, Error branch.
    let resultIf (res: WExpr) (okCase: WExpr -> WExpr) (errCase: WExpr -> WExpr) =
        makeIf (eq (WExpr.TagOf res) i32Zero) (okCase res) (errCase res) ty

    /// The same, binding the result first.
    let resultBranch (wResult: WExpr) (okCase: WExpr -> WExpr) (errCase: WExpr -> WExpr) =
        wasm {
            let! res = wResult
            return resultIf res okCase errCase
        }

    // A payload of unit is no field of its case struct (the tag only): it is not read, not bound to a local, and what computes it is run for its effect alone.
    /// A case of a result of the output's instantiation (the case structs follow the base: Ok at +1, Error at +2).
    let caseOf (outBase: int) (isError: bool) (payloadT: WType) (payload: WExpr) =
        let index, tag = if isError then outBase + 2, i32One else outBase + 1, i32Zero
        if payloadT = WType.Void then WExpr.Sequence [ payload; WExpr.StructNew(index, [ tag ], ty) ]
        else WExpr.StructNew(index, [ tag; payload ], ty)

    let readPayload (res: WExpr) (caseIdx: int) (t: WType) =
        if t = WType.Void then WExpr.Nop else structGet (cast res (WType.Ref(caseIdx, false))) 1 t

    /// `body` with `x` bound to `arg`; a unit argument has no local.
    let letParam (x: Fable.Ident) (t: WType) (arg: WExpr) (body: WExpr) =
        if t = WType.Void then body else WExpr.Let(x.Name, arg, body)

    /// The Error branch of map and bind: `Error e → Error e`.  Every instantiation of the union is its own set of structs: when the result keeps its type
    /// (`Result<int,string>` → `Result<int,string>`) the Error value is returned as it is; when the Ok type changes (`Result<A,E>` → `Result<B,E>`) the value is
    /// not one of the output's type, so an Error of the output instantiation is built holding the same payload (the case structs follow the base: Ok at +1, Error at +2,
    /// see registerGenericUnion).
    let errorBranch (resultArg: Fable.Expr) : (WExpr -> WExpr) option =
        match resultArg.Type, ty with
        | Type.DeclaredType(_, [ _; errArg ]), WType.Ref(outBase, _) ->
            match ctx.GenericDuRegistry.TryGetValue(resultInstKey resultArg.Type) with
            | true, inBase when inBase = outBase -> Some id
            | true, inBase ->
                let errT = mapTypeKnown ctx errArg
                Some(fun res -> caseOf outBase true errT (readPayload res (inBase + 2) errT))
            | _ -> None
        | _ -> None

    /// Result.bind — extract Ok payload, run body, return wBody directly.  wBody itself produces the output Result.
    let withBindCase (resultArg: Fable.Expr) (farg: Fable.Ident) fbody =
        let instKey = resultInstKey resultArg.Type
        match ctx.GenericDuRegistry.TryGetValue(instKey), errorBranch resultArg with
        | (true, _), Some errCase ->
            match ctx.GenericDuRegistry.TryGetValue($"{instKey}#0") with
            | true, okCaseIdx ->
                let innerT = mapTypeKnown ctx farg.Type
                let wBody  = transform (ctx.WithLocal(farg.Name, innerT)) fbody
                Some(resultBranch (transform ctx resultArg) (fun res -> letParam farg innerT (readPayload res okCaseIdx innerT) wBody) errCase)
            | _ -> None
        | _ -> None

    /// Result.map — extract Ok payload, apply f, RE-WRAP in Ok(0, f(x)) of the OUTPUT instantiation: its Ok struct is at the output's base + 1, which is not the input's
    /// when f changes the type of the value (`Result<Todo list,E>` → `Result<Shadow,E>`: the input's struct has a list field, and a Shadow is not one).
    let withMapCase (resultArg: Fable.Expr) (farg: Fable.Ident) fbody =
        let instKey = resultInstKey resultArg.Type
        match ctx.GenericDuRegistry.TryGetValue(instKey), errorBranch resultArg, ty with
        | (true, _), Some errCase, WType.Ref(outBase, _) ->
            match ctx.GenericDuRegistry.TryGetValue($"{instKey}#0") with
            | true, okCaseIdx ->
                let innerT = mapTypeKnown ctx farg.Type
                let wBody  = transform (ctx.WithLocal(farg.Name, innerT)) fbody
                let made   = caseOf outBase false (mapTypeKnown ctx fbody.Type) wBody
                Some(resultBranch (transform ctx resultArg) (fun res -> letParam farg innerT (readPayload res okCaseIdx innerT) made) errCase)
            | _ -> None
        | _ -> None

    /// How a result of this instantiation is laid out (registerGenericUnion: the case structs follow the base, Ok at +1 and Error at +2, tag in field 0, the payload in field 1)
    /// and the two payloads.  None when the instantiation is not known: the call is then not inlined.
    let payloads (r: Fable.Expr) : ResultPayloads option =
        match r.Type with
        | Type.DeclaredType(_, [ okFable; errFable ]) ->
            match ctx.GenericDuRegistry.TryGetValue(resultInstKey r.Type) with
            | true, inBase ->
                let okT, errT = mapTypeKnown ctx okFable, mapTypeKnown ctx errFable
                let field offset t res = readPayload res (inBase + offset) t
                Some { OkFable = okFable; OkT = okT; ErrT = errT; Ok = field 1 okT; Err = field 2 errT }
            | _ -> None
        | _ -> None

    /// `f x` for a lambda `fun x -> body`: the body compiled with its parameter bound to `arg`.
    let applyTo (farg: Fable.Ident) fbody (argT: WType) (arg: WExpr) =
        letParam farg argT arg (transform (ctx.WithLocal(farg.Name, argT)) fbody)

    /// `f a b` for a lambda `fun a b -> body`.
    let applyTo2 (a: Fable.Ident) (aT: WType) (aVal: WExpr) (b: Fable.Ident) (bT: WType) (bVal: WExpr) fbody =
        letParam a aT aVal (letParam b bT bVal (transform ((ctx.WithLocal(a.Name, aT)).WithLocal(b.Name, bT)) fbody))

    match selector, fableArgs with

    // Result.isOk → tag == 0
    | "Result_IsOk",    [r] -> Some(eq (WExpr.TagOf(transform ctx r)) i32Zero)

    // Result.isError → tag != 0
    | "Result_IsError", [r] -> Some(ne (WExpr.TagOf(transform ctx r)) i32Zero)

    // Result.map f r — Ok x → Ok (f x), Error e → Error e
    | "Result_Map",  [UnaryLambda(farg, fbody); resultArg] ->
        withMapCase resultArg farg fbody

    // Result.bind f r — Ok x → f x (f returns Result), Error e → Error e
    | "Result_Bind", [UnaryLambda(farg, fbody); resultArg] ->
        withBindCase resultArg farg fbody

    // The rest of the module is `match r with Ok x → … | Error e → …` over the payloads of the instantiation.  Arguments are evaluated in the order the call has them
    // (a default, a needle or a state before the result, as F# does), each once.
    | "Result_Count", [r] -> Some(eq (WExpr.TagOf(transform ctx r)) i32Zero)

    | "Result_DefaultValue", [d; r] ->
        payloads r |> Option.map (fun c ->
            wasm {
                let! dv = transform ctx d
                return! resultBranch (transform ctx r) c.Ok (fun _ -> dv)
            })

    | "Result_DefaultWith", [UnaryLambda(farg, fbody); r] ->
        payloads r |> Option.map (fun c -> resultBranch (transform ctx r) c.Ok (fun res -> applyTo farg fbody c.ErrT (c.Err res)))

    // Result.mapError f r — Ok x → Ok x, Error e → Error (f e), both of the OUTPUT instantiation (as for map: its structs are not the input's when the error type changes)
    | "Result_MapError", [UnaryLambda(farg, fbody); r] ->
        match payloads r, ty with
        | Some c, WType.Ref(outBase, _) ->
            Some(resultBranch (transform ctx r)
                    (fun res -> caseOf outBase false c.OkT (c.Ok res))
                    (fun res -> caseOf outBase true (mapTypeKnown ctx fbody.Type) (applyTo farg fbody c.ErrT (c.Err res))))
        | _ -> None

    // Result.toOption / toValueOption — Ok x → Some x, Error _ → None (a value option is the same representation here)
    | ("Result_ToOption" | "Result_ToValueOption"), [r] ->
        payloads r |> Option.map (fun c ->
            let _, some, none = optionRepr ctx c.OkT
            resultBranch (transform ctx r) (c.Ok >> some) (fun _ -> none))

    | "Result_ToList", [r] ->
        match payloads r with
        | Some c ->
            match tryListTypeInfoFromElemType ctx c.OkFable with
            | Some(elemT, consIdx) ->
                let s = mkListShape elemT consIdx
                Some(resultBranch (transform ctx r) (fun res -> s.Cons (c.Ok res) s.Nil) (fun _ -> s.Nil))
            | None -> None
        | None -> None

    // as Option.toArray: the array type of the element, not the base library's (which is one function compiled for `int`)
    | "Result_ToArray", [r] ->
        match payloads r, ty with
        | Some c, WType.Ref(arrIdx, _) ->
            Some(resultBranch (transform ctx r) (fun res -> arrayNewFixed arrIdx [ c.Ok res ] ty) (fun _ -> arrayNewFixed arrIdx [] ty))
        | _ -> None

    | "Result_Contains", [v; r] ->
        payloads r |> Option.map (fun c ->
            wasm {
                let! needle = transform ctx v
                // unit equals unit: the Ok of a unit contains it
                let found res = if c.OkT = WType.Void then i32One else WasmGc.Runtime.Equality.structuralEquals ctx (c.Ok res) needle
                return! resultBranch (transform ctx r) found (fun _ -> i32Zero)
            })

    | ("Result_Exists" | "Result_ForAll" as sel), [UnaryLambda(farg, fbody); r] ->
        payloads r |> Option.map (fun c ->
            resultBranch (transform ctx r) (fun res -> applyTo farg fbody c.OkT (c.Ok res)) (fun _ -> if sel = "Result_Exists" then i32Zero else i32One))

    | "Result_Iterate", [UnaryLambda(farg, fbody); r] ->
        payloads r |> Option.map (fun c -> resultBranch (transform ctx r) (fun res -> applyTo farg fbody c.OkT (c.Ok res)) (fun _ -> WExpr.Nop))

    // Result.fold f s r — Ok x → f s x, Error _ → s
    | "Result_Fold", [BinaryLambda(acc, x, fbody); state; r] ->
        payloads r |> Option.map (fun c ->
            wasm {
                let! st = transform ctx state
                return! resultBranch (transform ctx r) (fun res -> applyTo2 acc ty st x c.OkT (c.Ok res) fbody) (fun _ -> st)
            })

    // Result.foldBack f r s — Ok x → f x s, Error _ → s
    | "Result_FoldBack", [BinaryLambda(x, acc, fbody); r; state] ->
        payloads r |> Option.map (fun c ->
            wasm {
                let! res = transform ctx r
                let! st = transform ctx state
                return resultIf res (fun res -> applyTo2 acc ty st x c.OkT (c.Ok res) fbody) (fun _ -> st)
            })

    | _ -> None
