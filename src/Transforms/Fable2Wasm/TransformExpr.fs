
/// Fable AST → WasmGc IR translation.
module WasmGc.Transforms.TransformExpr

open Fable
open Fable.AST
open Fable.AST.Fable
open WasmGc.Core.AST

open WasmGc.Builder.Core

open WasmGc.Runtime.Types
open WasmGc.Pipeline.Scope

module RT = WasmGc.Runtime.Runtime
module VT = WasmGc.Runtime.VTable
module Q  = WasmGc.Util.FableQuery

open WasmGc.Transforms.MathMap
open WasmGc.Transforms.ArrayReplacements
open WasmGc.Transforms.Show

open TransformConstruct
open TransformClosures
open TransformDispatch
open TransformOperation
open TransformTest
open TransformDecisionTree

module Scope = WasmGc.Pipeline.Scope

open TransformHelpers

/// Inline grow-and-set for ResizeArray.push.
/// wRav: the ResizeArray struct ref.  wVal: value to append.
let private resizeArrayPushInline (ctx: Ctx) (elemT: WType) (arrTypeIdx: int) (ravTypeIdx: int)
                                   (wRav: WExpr) (wVal: WExpr) : WExpr =
    let arrRefT   = WType.Ref(arrTypeIdx, true)
    let arrNNRefT = WType.Ref(arrTypeIdx, false)
    let zero      = makeNumericZero elemT
    wasm {
        let! rav  = wRav
        let! len  = WExpr.StructGet(rav, 1, WType.I32)
        let! data = WExpr.Cast(WExpr.StructGet(rav, 0, arrRefT), arrNNRefT)
        // When len = capacity, double the array and update the struct.
        do! WExpr.If(WExpr.Compare(WCompareOp.GeU, len, arrayLen(data)),
                wasm {
                    let! newCap = WExpr.Binary(WBinaryOp.Shl, arrayLen(data),
                                    i32One, WType.I32)
                    let! newDat = WExpr.ArrayNew(arrTypeIdx, newCap, zero, arrNNRefT)
                    do! WExpr.ArrayCopy(newDat, i32Zero,
                                        data,   i32Zero, len)
                    return! WExpr.StructSet(rav, 0, newDat)
                }, WExpr.Nop, WType.Void)
        // Re-read data (may have changed after grow)
        do! WExpr.ArraySet(WExpr.Cast(WExpr.StructGet(rav, 0, arrRefT), arrNNRefT), len, wVal)
        return! WExpr.StructSet(rav, 1,
            WExpr.Binary(WBinaryOp.Add, len, i32One, WType.I32))
    }

// the eval-Function get's called recursivly, but injected into module

// ─────────────────────────────────────────────────────────────────────────────
// JS Typed Array → WasmGC mapping
// Fable's standard replacements inject these when building result arrays for
// Array.map/init/scan/append/map2/choose/collect on typed (int/float) arrays.
// ─────────────────────────────────────────────────────────────────────────────

/// Map a JS typed array constructor name to (WasmGC element type, zero value).
/// Returns None for unknown names (not a typed array constructor).
let jsTypedArrayElemType (name: string) : (WType * WExpr) option =
    match name with
    | "Int8Array"    | "Uint8Array"
    | "Int16Array"   | "Uint16Array"
    | "Int32Array"   | "Uint32Array"    -> Some(WType.I32, i32Zero)
    | "BigInt64Array"| "BigUint64Array" -> Some(WType.I64, i64Const 0L)
    | "Float32Array"                   -> Some(WType.F32, f32Const 0.0f)
    | "Float64Array"                   -> Some(WType.F64, f64Const 0.0)
    | _                                -> None

/// Recursive entry point. Wraps transformExprCore with a single diagnostic
/// chokepoint: if a non-Unit-typed Fable expression compiles to Nop, that is
/// ALWAYS a compiler bug (the result is used as a value somewhere — a Let
/// binding, an If branch, a struct.new field — and Nop produces nothing on
/// the stack). Reporting it here, at the source expression, is far more
/// actionable than the resulting "expected i32 but nothing on stack" error
/// from wasm-tools three transforms later.
/// The wasm name of a module value or function of another file of the program: (file stem, selector) → qualified name.
let private importedName (ctx: Ctx) (info: Fable.ImportInfo) : string =
    let stem = FileKeys.keyOfImport ctx info.Path
    match Map.tryFind (stem, info.Selector) ctx.KnownFuncsByPath with
    | Some qualName -> qualName
    | None -> info.Selector

/// Read a module-level value that lives in a wasm global.  It is stored nullable (the initialiser has not run when the
/// global is declared); a non-null reference is cast on read.
let private readGlobal (qn: string) (ty: WType) : WExpr =
    match ty with
    | WType.Ref(idx, false) -> WExpr.Cast(WExpr.GlobalGet(qn, WType.Ref(idx, true)), ty)
    | _ -> WExpr.GlobalGet(qn, ty)

/// A use of the local function `name`: the type it is used at, and the use again with another binder in its place (`inside` renames what its arguments use).
let private lambdaUse (name: string) (e: Fable.Expr) : (Fable.Type * (Ident -> (Fable.Expr -> Fable.Expr) -> Fable.Expr)) option =
    match e with
    | Fable.Expr.CurriedApply(Fable.Expr.IdentExpr id, args, resultType, r) when id.Name = name ->
        let applied = List.foldBack (fun (a: Fable.Expr) acc -> Fable.Type.LambdaType(a.Type, acc)) args resultType
        Some(applied, fun binder inside -> Fable.Expr.CurriedApply(Fable.Expr.IdentExpr binder, List.map inside args, resultType, r))
    // a lambda of several arguments is a delegate: its uses are plain calls
    | Fable.Expr.Call(Fable.Expr.IdentExpr id, info, resultType, r) when id.Name = name ->
        let applied = Fable.Type.DelegateType(info.Args |> List.map (fun a -> a.Type), resultType)
        Some(applied, fun binder inside -> Fable.Expr.Call(Fable.Expr.IdentExpr binder, { info with Args = List.map inside info.Args }, resultType, r))
    // the lambda as a value (`within at put roots`): the type of that occurrence is the instance the use asks for
    | Fable.Expr.IdentExpr id when id.Name = name -> Some(id.Type, fun binder _ -> Fable.Expr.IdentExpr binder)
    | _ -> None

/// What the type parameters of a let-bound generic lambda are, where it is used at the type `applied`.
let private instanceAt (ctx: Ctx) (ident: Ident) (applied: Fable.Type) : Map<string, Fable.Type> =
    // an instance that names a type parameter of the enclosing function is as good as a concrete one in a specialisation: it is known there
    let known (t: Fable.Type) = genericParamNames t |> List.forall ctx.TypeSubst.ContainsKey
    unify ident.Type applied Map.empty
    |> Map.filter (fun name t -> not (ctx.TypeSubst.ContainsKey name) && known t)
    |> Map.map (fun _ t -> substitute ctx.FableSubst t)

/// Two instances that say the same about every parameter both of them name are one.
let private agree (a: Map<string, Fable.Type>) (b: Map<string, Fable.Type>) =
    a |> Map.forall (fun name t -> match Map.tryFind name b with Some other -> typeKey other = typeKey t | None -> true)

/// A let-bound generic lambda — `let mk id kind f = f (newNode id kind)` has the result of `f` as its type parameter `'a` — has a closure signature of concrete
/// types only.  They are what its uses in `body` state (`mk 1 KLabel (fun n -> …)` returns a `Node`): the instances they ask for, each with a type it is used at.
/// Empty for a lambda that is not generic, or whose uses state nothing.
let private lambdaInstances (ctx: Ctx) (ident: Ident) (value: Fable.Expr) (body: Fable.Expr) : (Map<string, Fable.Type> * Fable.Type) list =
    match value with
    | (Fable.Expr.Lambda _ | Fable.Expr.Delegate _) when not ident.IsMutable && hasGenericParam ident.Type ->
        let mutable instances : (Map<string, Fable.Type> * Fable.Type) list = []
        body
        |> Fable.Transforms.AST.visitFromInsideOut (fun e ->
            match lambdaUse ident.Name e with
            | Some(applied, _) ->
                let found = instanceAt ctx ident applied
                if not found.IsEmpty then
                    match instances |> List.tryFindIndex (fun (subst, _) -> agree found subst) with
                    | Some k ->
                        instances <-
                            instances |> List.mapi (fun i (subst, at) ->
                                if i = k then (found |> Map.fold (fun m name t -> Map.add name t m) subst), at else subst, at)
                    | None -> instances <- instances @ [ found, applied ]
            | None -> ()
            e)
        |> ignore
        instances
    | _ -> []

/// The context a lambda of that instance is compiled in.
let private instantiated (ctx: Ctx) (subst: Map<string, Fable.Type>) : Ctx =
    { ctx with
        TypeSubst = subst |> Map.fold (fun m name t -> Map.add name (mapTypeKnown ctx t) m) ctx.TypeSubst
        FableSubst = subst |> Map.fold (fun m name t -> Map.add name t m) ctx.FableSubst }

/// `let f = <generic lambda> in body` used at several instances (`styled (fun s -> s.Level)` and `styled (fun s -> s.List)`): a closure has one signature, so
/// each instance is a binding of its own, and every use names the one it asks for.
let private bindingPerInstance (ctx: Ctx) (ident: Ident) (value: Fable.Expr) (body: Fable.Expr) (instances: (Map<string, Fable.Type> * Fable.Type) list)
    : (Ident * Fable.Expr * Ctx) list * Fable.Expr =
    let binders =
        instances |> List.mapi (fun i (subst, at) -> { ident with Name = ident.Name + "~" + string i; Type = at }, subst)
    let rec rename (e: Fable.Expr) : Fable.Expr =
        e
        |> Fable.Transforms.AST.visitFromOutsideIn (fun e ->
            match lambdaUse ident.Name e with
            | Some(applied, rebuilt) ->
                let found = instanceAt ctx ident applied
                let binder, _ = binders |> List.tryFind (fun (_, subst) -> agree found subst) |> Option.defaultValue binders.Head
                Some(rebuilt binder rename)
            | None -> None)
    [ for binder, subst in binders -> binder, value, instantiated ctx subst ], rename body

/// A let-bound value of a generic type — `let items = presets` where the binder is `'a list` because the local generic function it came from
/// (`let pairs (items: 'a list) = …`, used once and inlined) kept its declared parameter type — is as concrete as the value it is bound to.
/// Without this the binder maps through an unresolved type parameter to `i32` and the list is cast to the wrong cons struct.
let private valueInstantiation (ctx: Ctx) (ident: Ident) (value: Fable.Expr) : Ctx =
    match value with
    | Fable.Expr.Lambda _ | Fable.Expr.Delegate _ -> ctx
    | _ when ident.IsMutable || not (hasGenericParam ident.Type) || hasGenericParam value.Type -> ctx
    | _ ->
        let known (t: Fable.Type) = t <> Fable.Type.Any && genericParamNames t |> List.forall ctx.TypeSubst.ContainsKey
        let fresh =
            unify ident.Type value.Type Map.empty
            |> Map.filter (fun name t -> not (ctx.TypeSubst.ContainsKey name) && known t)
        if fresh.IsEmpty then ctx
        else instantiated ctx (fresh |> Map.map (fun _ t -> substitute ctx.FableSubst t))

/// The index of the field `name` in the struct of the declared type `typeIdx` (an entity applied to `genericArgs`).  A subtype repeats the fields of its parent
/// first, so its own fields start after them: counted in the parent's struct, because the parent entity's F# fields leave out what a library class keeps in
/// its constructor (`System.Exception`'s message), and an exception of the program, a subtype of it, has its payload after that.  A field of type `unit` has no
/// slot in the struct, so the fields before `name` count only when they hold a value.
let private structFieldIndex (ctx: Ctx) (typeIdx: int) (ent: Fable.Entity) (genericArgs: Fable.Type list) (name: string) : int =
    let parentFieldCount = inheritedFieldCount ctx typeIdx
    let before = fieldTypesOf ctx ent genericArgs (instanceFields ent) |> List.takeWhile (fun (f, _) -> f.Name <> name)
    let unlisted = before.Length = (instanceFields ent).Length
    // the `Message` of an F# exception is the field it inherits, the first of all
    if unlisted && ent.IsFSharpExceptionDeclaration && (name = "message" || name = "Message") then 0
    else
        // another name the entity does not list (a field of a library class) keeps the first slot after the parent's, as it always did
        let own = if unlisted then 0 else before |> List.filter (fun (_, t) -> t <> WType.Void) |> List.length
        parentFieldCount + own

let rec transformExpr (ctx: Ctx) (expr: Fable.Expr) : WExpr =
    let result = transformExprCore ctx expr
    match result, expr.Type with
    // (a type parameter that this instantiation binds to `unit` maps to void: nothing is what it is)
    | WExpr.Nop, ty when ty <> Fable.Type.Unit && mapTypeKnown ctx ty <> WType.Void ->
        WasmGc.Core.Diagnostics.nonVoidNop
            ctx.Diagnostics (sprintf "%A" expr) ctx.CurrentFunc expr.Range
    | _ -> ()
    result

and private transformExprCore (ctx: Ctx) (expr: Fable.Expr) : WExpr =
    match expr with
    // ── Emit: integer width casts (byte / sbyte / int16 / uint16 / uint32) ──
    | Fable.Expr.Emit(info, _, _)
          when (match info.CallInfo.Args with
                | [ _ ] -> (NumericCasts.integerCast info.Macro (WExpr.Nop)).IsSome
                | _ -> false) ->
        match info.CallInfo.Args with
        | [ arg ] -> (NumericCasts.integerCast info.Macro (transformExpr ctx arg)).Value
        | _ -> WExpr.Nop
    // ── Emit: `String(chars)` and `String(chars, start, count)` — Fable's JS replacement is chars.join('') (.substr(start, count)) ──
    | Fable.Expr.Emit(info, _, _)
          when (info.Macro = "$0.join('')" || info.Macro = "$0.join('').substr($1, $2)")
               && (match info.CallInfo.Args with
                   | [ a ] | [ a; _; _ ] -> (match a.Type with Fable.Type.Array(Fable.Type.Char, _) -> true | _ -> false)
                   | _ -> false) ->
        let strRef = WType.Ref(StringTypeIdx, false)
        match info.CallInfo.Args |> List.map (transformExpr ctx) with
        | [ chars ] -> WExpr.Call(ctx.UseHelper "$strFromChars", [ chars; i32Const 0; i32Const -1 ], strRef)
        | [ chars; start; count ] -> WExpr.Call(ctx.UseHelper "$strFromChars", [ chars; start; count ], strRef)
        | _ -> WExpr.Nop
    // ── Emit: `String(c, count)` — Fable's JS replacement is Array(count + 1).join(c): the character `count` times ──
    | Fable.Expr.Emit(info, _, _)
          when info.Macro = "Array($1 + 1).join($0)"
               && (match info.CallInfo.Args with
                   | [ c; _ ] -> c.Type = Fable.Type.Char
                   | _ -> false) ->
        match info.CallInfo.Args |> List.map (transformExpr ctx) with
        | [ c; count ] -> WExpr.Call(ctx.UseHelper "$strRepeat", [ charToString c; count ], WType.Ref(StringTypeIdx, false))
        | _ -> WExpr.Nop
    // ── Emit: ResizeArray.Add(x) emits "void ($0)" wrapping a .push() InstanceCall ──
    | Fable.Expr.Emit(info, _, _)
          when info.Macro = "void ($0)" ->
        match info.CallInfo.Args with
        | [Fable.Expr.Call(Fable.Expr.Get(ar, GetKind.FieldGet fi, _, _), pushInfo, _, _)]
              when fi.Name = "push" &&
                   (match ar.Type with | Fable.Type.Array(_, Fable.ArrayKind.ResizeArray) -> true | _ -> false) ->
            match pushInfo.Args with
            | [arg] ->
                let elemFableType = match ar.Type with | Fable.Type.Array(t, _) -> t | _ -> Fable.Type.Any
                let elemWT = mapTypeKnown ctx elemFableType
                let (arrTypeIdx, ravTypeIdx) = getOrAddResizeArrayTypeFor ctx elemFableType elemWT
                resizeArrayPushInline ctx elemWT arrTypeIdx ravTypeIdx (transformExpr ctx ar) (transformExpr ctx arg)
            | _ -> WExpr.Nop
        | _ -> WExpr.Nop

    // ── Constants ──
    | Value(kind, _) ->
        transformValue ctx kind transformExpr

    // ── Identifier references ─────────────────────────────
    | IdentExpr ident when ctx.BoxedLocals.ContainsKey ident.Name ->
        let inner = ctx.BoxedLocals[ident.Name]
        cellGet (WExpr.LocalGet(ident.Name, WType.Ref(getOrAddRefCellType ctx inner, false))) inner

    | IdentExpr ident ->
        let res = Scope.resolve ctx ctx.CurrentFunc ident.Name
        match res with
        // a local of type void is a `unit` value (a type parameter bound to unit in this instantiation): it has no local, and reads as nothing
        | Scope.Resolution.Local(_, WType.Void)     -> WExpr.Nop
        | Scope.Resolution.Local(name, ty)          -> WExpr.LocalGet(name, ty)
        | Scope.Resolution.CapturedVar(name, ty)    -> WExpr.LocalGet(name, ty)
        | Scope.Resolution.Global(qn, ty)           -> readGlobal qn ty
        | Scope.Resolution.ModuleValue(qn, retTy)   ->
            // `let f () = …` is registered WITHOUT parameters (unit params are dropped), i.e. exactly
            // like a module value `let x = …`.  A reference whose Fable type is `unit -> R` is a
            // first-class FUNCTION: wrap it in a closure.  Calling it here ran it eagerly and, for
            // `unit -> unit`, produced no value at all (binding skipped → "uninitialized local").
            match ident.Type with
            | Fable.Type.LambdaType(Fable.Type.Unit, resT) when mapTypeKnown ctx resT = retTy ->
                ClosureBuilder.buildKnownFuncClosure ctx qn [] retTy
            | _ -> WExpr.Call(qn, [], retTy)
        | Scope.Resolution.KnownFunc(qn, ps, retTy) ->
            // First-class function reference.  `ref.func qn` cannot be stored in a closure directly:
            // closure code pointers take `$self` as an extra first parameter, a module function
            // does not.  ClosureBuilder generates a `$self`-taking wrapper (once per function).
            ClosureBuilder.buildKnownFuncClosure ctx qn ps retTy
        | Scope.Resolution.ExternFunc(key, retTy)   -> WExpr.Call(key, [], retTy)
        | Scope.Resolution.Unknown name             ->
            // ── Type-safe unknown-ident fallback ─────────────────────────────────
            // JS typed array names (Int32Array, Float64Array, etc.) are injected by
            // Fable's standard replacements. They have no WasmGC representation.
            // Emit Nop so the CurriedApply Nop-guard suppresses the whole apply.
            // For all other unknowns, use the declared Fable type (not I32 blindly)
            // so the type stack stays consistent if the code is somehow live.
            match jsTypedArrayElemType name with
            | Some _ ->
                // Handled: CurriedApply intercept turns this into ArrayNew.
                // As a bare IdentExpr it should be unreachable, but emit Nop just in case.
                WExpr.Nop
            | None ->
                let declaredTy = mapTypeKnown ctx ident.Type
                WasmGc.Core.Diagnostics.unresolvedIdent
                    ctx.Diagnostics name ctx.CurrentFunc ident.Range
                WExpr.LocalGet(name, declaredTy)

    // ── `let rec f = fun … f …` ──
    // Fable folds a single recursive binding into a plain Let; inside the lambda its own name must be the closure.
    | Let(ident, (Fable.Expr.Lambda _ | Fable.Expr.Delegate _ as value), body)
        when not ident.IsMutable && (WasmGc.Runtime.FreeVars.collectFreeVars Set.empty value).Contains ident.Name ->
        buildLetRecLambdas ctx transformExpr [ ident, value ] body

    // ── Let bindings ──
    | Let(ident, value, body) ->
        let ctx = valueInstantiation ctx ident value
        match lambdaInstances ctx ident value body with
        | _ :: _ :: _ as instances ->
            let bindings, body = bindingPerInstance ctx ident value body instances
            let rec bind (ctx: Ctx) (rest: (Ident * Fable.Expr * Ctx) list) : WExpr =
                match rest with
                | [] -> transformExpr ctx body
                | (binder, value, own) :: more ->
                    let wValue = transformExpr { ctx with TypeSubst = own.TypeSubst; FableSubst = own.FableSubst } value
                    let ty = mapTypeKnown own binder.Type
                    WExpr.Let(binder.Name, wValue, bind (ctx.WithLocal(binder.Name, ty)) more)
            bind ctx bindings
        | instances ->
        let wValue =
            let own = match instances with [ subst, _ ] -> instantiated ctx subst | _ -> ctx
            transformExpr own value
        // A non-unit binding whose value produced nothing keeps the local's default and later fails
        // validation as "uninitialized local".  (A plain Nop is already reported by transformExpr.)
        // (A binding whose declared type is a type parameter that this instantiation binds to `unit` — `let result = run ()` in a generic
        // `around (run: unit -> 'T) : 'T` instantiated at `unit` — is a unit binding like any other: the type maps to void.)
        if wValue <> WExpr.Nop && exprWType wValue = WType.Void
           && ident.Type <> Fable.Type.Unit && value.Type <> Fable.Type.Unit
           && mapTypeKnown ctx ident.Type <> WType.Void then
            WasmGc.Core.Diagnostics.valuelessBinding
                ctx.Diagnostics ident.Name (sprintf "%A" value) ctx.CurrentFunc value.Range
        let declaredTy = mapTypeKnown ctx ident.Type
        // Prefer the actual WExpr type (from the value) over the declared type;
        // this correctly handles Let-bound record/DU values.
        let ty =
            if declaredTy = WType.I32 then
                // Fall back to the inferred type from the value expression;
                // this handles the case where mapTypeKnown doesn't know the type yet.
                let inferredTy = exprWType wValue
                if inferredTy <> WType.I32 && inferredTy <> WType.Void then inferredTy else declaredTy
            else declaredTy
        if ident.IsMutable && FableNormalize.capturedAndAssigned ident.Name body then
            // a mutable local that a closure captures and something assigns lives in a shared cell
            let cellIdx = getOrAddRefCellType ctx ty
            let ctx' = { ctx.WithLocal(ident.Name, WType.Ref(cellIdx, false)) with BoxedLocals = Map.add ident.Name ty ctx.BoxedLocals }
            WExpr.Let(ident.Name, WExpr.StructNew(cellIdx, [ wValue ], WType.Ref(cellIdx, false)), transformExpr ctx' body)
        else
        let ctx' = ctx.WithLocal(ident.Name, ty)
        let wBody = transformExpr ctx' body
        if ident.IsMutable then
            WExpr.LetMut(ident.Name, wValue, wBody)
        else
            WExpr.Let(ident.Name, wValue, wBody)

    // ── Let rec bindings ──────────────────────────────────
    | LetRec(bindings, body) ->
        // Detect mutual-closure pattern: ALL bindings are lambdas/delegates.
        // Sequential lets can't handle mutual calls (dispatch ↔ render in Elmish).
        // We use a ref-cell strategy: allocate a mutable AnyFn slot per binding,
        // build each closure capturing sibling slots, fill slots after closure creation.
        let allAreLambdas =
            bindings |> List.forall (fun (_, v) ->
                match v with Fable.Expr.Lambda _ | Fable.Expr.Delegate _ -> true | _ -> false)

        // One binding is included: a self-recursive local function (`let rec loop i = … loop (i+1)`)
        // previously went down the sequential-let path below, where its own name is not yet in scope
        // inside the lambda body → unbound local → invalid module.
        if allAreLambdas && not bindings.IsEmpty then
            // Delegation to TransformClosures
            buildLetRecLambdas ctx transformExpr bindings body
        else
        // Non-lambda LetRec (e.g. value-level or module-level)  — sequential lets as before.
        let folder (ctx: Ctx) (ident: Ident, value: Fable.Expr) =
            let wValue = transformExpr ctx value
            let ty = mapTypeKnown ctx ident.Type
            ctx.WithLocal(ident.Name, ty), (ident.Name, wValue, ty)

        let ctx', binds =
            ((ctx, []), bindings)
            ||> List.fold (fun (ctx, acc) binding ->
                let ctx', b = folder ctx binding
                ctx', b :: acc
            )
        let binds = List.rev binds
        let wBody = transformExpr ctx' body
        // Chain let bindings
        (binds, wBody)
        ||> List.foldBack (fun (name, value, _ty) acc ->
            WExpr.Let(name, value, acc)
        )

    // ── Sequential (statement list) ───────────────────────
    | Sequential exprs ->
        let wExprs = exprs |> List.map (transformExpr ctx)
        WExpr.Sequence wExprs

    // ── Operations ────────────────────────────────────────
    | Operation(kind, _tags, typ, _range) ->
        // TODO: for better diagnostics, we could match on the operation kind and print more info about it here
        // (match kind with
        //  | Unary(op, _) -> eprintfn "[WasmGc] Unary op=%A mapType=%A in func=%A" op (mapType typ) ctx.CurrentFunc
        //  | _ -> ())
        transformOperation ctx transformExpr kind typ

    // ── Set (mutation) ────────────────────────────────────
    | Fable.Expr.Set(_expr, kind, _typ, value, _range) ->
        match kind with
        | ValueSet ->
            match _expr with
            | Fable.Expr.IdentExpr ident ->
                let wValue = transformExpr ctx value
                match Map.tryFind ident.Name ctx.BoxedLocals with
                | Some inner -> WExpr.StructSet(WExpr.LocalGet(ident.Name, WType.Ref(getOrAddRefCellType ctx inner, false)), 0, wValue)
                | None ->
                match Scope.resolve ctx ctx.CurrentFunc ident.Name with
                | Scope.Resolution.Global(qn, _) -> WExpr.GlobalSet(qn, wValue)
                | _ -> WExpr.Assign(ident.Name, wValue)
            // `A.Kind <- 1` on a mutable module value of ANOTHER file: that value lives in a wasm global named by (file, selector)
            | Fable.Expr.Import(info, _, _) when ctx.MutableGlobals.ContainsKey(importedName ctx info) ->
                WExpr.GlobalSet(importedName ctx info, transformExpr ctx value)
            | _ ->
                // never drop an assignment silently: the program would run, and compute something else
                WasmGc.Core.Diagnostics.unsupported ctx.Diagnostics "assignment to this kind of value"
                    "Assign to a local `let mutable`, a mutable module value, a record field or an array element."
                WExpr.Nop
        | FieldSet fieldName ->
            // Mutable record field assignment (Phase 3)
            match _expr.Type with
            // the `this` of `type C() as this` is kept in a reference cell, which the constructor fills
            | Fable.Type.DeclaredType(entRef, _) when fieldName = "contents" && isRefCellEntity entRef.FullName ->
                WExpr.StructSet(transformExpr ctx _expr, 0, transformExpr ctx value)
            | Fable.Type.DeclaredType(entRef, genArgs) ->
                match declaredStructIdx ctx _expr.Type with
                | Some typeIdx ->
                    let wObj = transformExpr ctx _expr
                    let wVal = transformExpr ctx value
                    let ent = ctx.Compiler.GetEntity(entRef)
                    // a `unit` field is not kept: the object and the value are evaluated for what they may do
                    if exprWType wVal = WType.Void then WExpr.Sequence [ wObj; wVal; WExpr.Nop ]
                    else WExpr.StructSet(wObj, structFieldIndex ctx typeIdx ent genArgs fieldName, wVal)
                | None -> WExpr.Nop
            | _ -> WExpr.Nop
        // FSharpRef.set_Value → ExprSet(StringConst "contents")
        // Replacements.setRefCell uses setExpr which emits ExprSet(StringConst "contents")
        | ExprSet(Fable.Expr.Value(Fable.ValueKind.StringConstant "contents", _))
              when (match _expr.Type with
                    | Fable.Type.DeclaredType(e, _) -> isRefCellEntity e.FullName
                    | _ -> false) ->
            let wObj = transformExpr ctx _expr
            let wVal = transformExpr ctx value
            let innerWType = exprWType wVal
            let refTypeIdx = getOrAddRefCellType ctx innerWType
            WExpr.StructSet(wObj, 0, wVal)
        // F# array element assignment: arr.[i] <- v
        // ResizeArray element assignment: rav.[i] <- v → array.set on data field
        | ExprSet idxExpr
              when (match _expr.Type with | Fable.Type.Array _ -> true | _ -> false) ->
            let isResizeArr = match _expr.Type with | Fable.Type.Array(_, Fable.ArrayKind.ResizeArray) -> true | _ -> false
            if isResizeArr then
                let elemFableType = match _expr.Type with | Fable.Type.Array(t, _) -> t | _ -> Fable.Type.Any
                let elemT = mapTypeKnown ctx elemFableType
                let (arrTypeIdx, _) = getOrAddResizeArrayTypeFor ctx elemFableType elemT
                let wRav = transformExpr ctx _expr
                let wIdx = transformExpr ctx idxExpr
                let wVal = transformExpr ctx value
                atElement arrTypeIdx wRav wIdx (fun data i -> WExpr.ArraySet(data, i, wVal))
            else
                let wArr = transformExpr ctx _expr
                let wIdx = transformExpr ctx idxExpr
                let wVal = transformExpr ctx value
                WExpr.ArraySet(wArr, wIdx, wVal)
        | _ -> WExpr.Nop // TODO: expr set

    // ── a property of an interface value (`shape.Bounds`): the getter slot of its vtable ──────────────
    | Fable.Expr.Get(receiver, GetKind.FieldGet fi, typ, _)
          when (match receiver.Type with
                | Fable.Type.DeclaredType(e, args) -> (VT.tryFindMemberSlot ctx (interfaceKeyOf ctx e args) [ "get_" + fi.Name; fi.Name ]).IsSome
                | _ -> false) ->
        let ifaceName = match receiver.Type with Fable.Type.DeclaredType(e, args) -> interfaceKeyOf ctx e args | _ -> ""
        let slot = (VT.tryFindMemberSlot ctx ifaceName [ "get_" + fi.Name; fi.Name ]).Value
        let vtableTypeIdx, boxTypeIdx, funcTypeIndices, _ = ctx.VTableRegistry.[ifaceName]
        VT.emitCallVirtual ifaceName vtableTypeIdx boxTypeIdx funcTypeIndices slot (transformExpr ctx receiver) [] (mapTypeKnown ctx typ)

    // JS number constants Fable emits for `nan`, `infinity`, `Double.MaxValue`, …
    | Fable.Expr.Get(Fable.Expr.IdentExpr { Name = "Number" }, GetKind.FieldGet fi, typ, _)
        when (match fi.Name with "NaN" | "POSITIVE_INFINITY" | "NEGATIVE_INFINITY" | "MAX_VALUE" | "MIN_VALUE" | "EPSILON" -> true | _ -> false) ->
        let value =
            match fi.Name with
            | "NaN" -> nan
            | "POSITIVE_INFINITY" -> infinity
            | "NEGATIVE_INFINITY" -> -infinity
            | "MAX_VALUE" -> System.Double.MaxValue
            | "MIN_VALUE" -> System.Double.Epsilon
            | _ -> System.Math.Pow(2.0, -52.0)
        match mapTypeKnown ctx typ with
        | WType.F32 -> WExpr.Const(WConst.F32(float32 value))
        | _ -> WExpr.Const(WConst.F64 value)

    // anonymous record field: the struct is the tuple of the fields in name order
    | Fable.Expr.Get(expr, GetKind.FieldGet fi, typ, _)
        when (match expr.Type with Fable.Type.AnonymousRecordType(names, _, _) -> Array.contains fi.Name names | _ -> false) ->
        let names = match expr.Type with Fable.Type.AnonymousRecordType(names, _, _) -> names | _ -> [||]
        WExpr.StructGet(transformExpr ctx expr, Array.findIndex ((=) fi.Name) names, mapTypeKnown ctx typ)

    // ── ResizeArray<T> — length and element access ────────────────────────
    | Fable.Expr.Get(expr, GetKind.FieldGet fi, _, _)
          when (fi.Name = "Length" || fi.Name = "length" || fi.Name = "Count" || fi.Name = "count")
            && (match expr.Type with | Fable.Type.Array(_, Fable.ArrayKind.ResizeArray) -> true | _ -> false) ->
        // ResizeArray.Count / .Length → struct field 1 (len)
        let elemFableType = match expr.Type with | Fable.Type.Array(t, _) -> t | _ -> Fable.Type.Any
        let elemWT = mapTypeKnown ctx elemFableType
        let (_, ravTypeIdx) = getOrAddResizeArrayTypeFor ctx elemFableType elemWT
        WExpr.StructGet(transformExpr ctx expr, 1, WType.I32)

    | Fable.Expr.Get(expr, GetKind.ExprGet idxExpr, typ, _)
          when (match expr.Type with | Fable.Type.Array(_, Fable.ArrayKind.ResizeArray) -> true | _ -> false) ->
        // ResizeArray.[i] → array.get on the struct's data field
        let elemFableType = match expr.Type with | Fable.Type.Array(t, _) -> t | _ -> Fable.Type.Any
        let elemWT = mapTypeKnown ctx elemFableType
        let (arrTypeIdx, _) = getOrAddResizeArrayTypeFor ctx elemFableType elemWT
        let elemT = mapTypeKnown ctx typ
        atElement arrTypeIdx (transformExpr ctx expr) (transformExpr ctx idxExpr) (fun data i -> arrayGet data i elemT)

    // ── Array length and indexing ──────────────────────────
    | Fable.Expr.Get(expr, GetKind.FieldGet fi, _, _)
          when (fi.Name = "Length" || fi.Name = "length")
            && (match expr.Type with | Fable.Type.Array _ -> true | _ -> false) ->
        arrayLen(transformExpr ctx expr)

    | Fable.Expr.Get(expr, GetKind.ExprGet idxExpr, typ, _)
          when (match expr.Type with | Fable.Type.Array _ -> true | _ -> false) ->
        let wArr = transformExpr ctx expr
        let wIdx = transformExpr ctx idxExpr
        let elemT = mapTypeKnown ctx typ
        arrayGet wArr wIdx elemT

    // ── String operations (length, char indexing) ─────────
    | Fable.Expr.Get(expr, GetKind.FieldGet fi, _, _)
          when expr.Type = Fable.Type.String && (fi.Name = "length" || fi.Name = "Length") ->
        arrayLen(transformExpr ctx expr)

    | Fable.Expr.Get(expr, GetKind.ExprGet idxExpr, _, _)
          when expr.Type = Fable.Type.String ->
        let wArr = transformExpr ctx expr
        let wIdx = transformExpr ctx idxExpr
        // array.get $WasmStr — returns i32 UTF-16 code unit
        WExpr.ArrayGet(wArr, wIdx, WType.I32)

    // ── FSharpRef.Value getter (get_Value → FieldGet "contents" on FSharpRef type) ─
    | Fable.Expr.Get(expr, GetKind.FieldGet fi, typ, _)
          when fi.Name = "contents"
            && (match expr.Type with
                | Fable.Type.DeclaredType(e, _) -> isRefCellEntity e.FullName
                | _ -> false) ->
        let wObj = transformExpr ctx expr
        let innerWType = mapTypeKnown ctx typ
        let _refTypeIdx = getOrAddRefCellType ctx innerWType  // ensure registered
        cellGet wObj innerWType

    // ── lazy values: `.Value`, `.Force()` and `.IsValueCreated` come as field reads ──
    | Fable.Expr.Get(expr, GetKind.FieldGet fi, _, _)
          when (match expr.Type with
                | Fable.Type.DeclaredType(e, _) -> isLazyEntity e.FullName
                | _ -> false) ->
        let wObj = transformExpr ctx expr
        match expr.Type with
        | Fable.Type.DeclaredType(_, [ valueType ]) when fi.Name = "Value" -> LazyValues.force ctx wObj valueType
        | _ -> LazyValues.isValueCreated wObj

    // ── Record/struct field access (Phase 3) ────────────
    | Fable.Expr.Get(expr, GetKind.FieldGet fieldInfo, typ, _) ->
        let wExpr = transformExpr ctx expr
        match expr.Type with
        | Fable.Type.DeclaredType(entRef, genArgs) ->
            match declaredStructIdx ctx expr.Type with
            | Some _ when mapTypeKnown ctx typ = WType.Void ->
                // a `unit` field is not kept in the struct: the object is evaluated, for what it may do, and the field is nothing
                WExpr.Sequence [ wExpr; WExpr.Nop ]
            | Some typeIdx ->
                let ent = ctx.Compiler.GetEntity(entRef)
                let fieldIdx = structFieldIndex ctx typeIdx ent genArgs fieldInfo.Name
                // Cast if the object is typed as anyref/eqref (e.g., a catch variable) —
                // struct.get requires the concrete ref type on the stack.
                let targetRefTy = WType.Ref(typeIdx, false)
                let wSelf =
                    match exprWType wExpr with
                    | WType.Ref(idx, _) when idx = typeIdx -> wExpr
                    | _ -> WExpr.Cast(wExpr, targetRefTy)
                let mapped = mapTypeKnown ctx typ
                // a field stored nullable (a class field) is read back as the non-null type the program declared
                match ctx.TypeDefs.[typeIdx].Def with
                | WTypeDef.Struct(fields, _) when fieldIdx < fields.Length ->
                    match fields.[fieldIdx].Type, mapped with
                    | WType.Ref(i, true), WType.Ref(j, false) when i = j ->
                        WExpr.Cast(WExpr.StructGet(wSelf, fieldIdx, fields.[fieldIdx].Type), mapped)
                    | _ -> WExpr.StructGet(wSelf, fieldIdx, mapped)
                | _ -> WExpr.StructGet(wSelf, fieldIdx, mapped)
            | None -> FSharpCoreReplacements.tryExceptionMessage ctx expr.Type fieldInfo.Name wExpr |> Option.defaultValue i32Zero
        | _ -> i32Zero

    | Fable.Expr.Get(expr, GetKind.TupleIndex i, typ, _) ->
        // Tuples are GC structs.  An element without a value (unit) has no field, so the field of element `i` is the number of elements with a value before it,
        // and the element itself, if it is unit, is nothing (the tuple is evaluated and dropped, for what it may do).
        let wObj = transformExpr ctx expr
        let fieldTy = mapTypeKnown ctx typ
        match fieldTy with
        | WType.Void -> WExpr.Sequence [ wObj; WExpr.Nop ]
        | _ ->
            let fieldIdx =
                match expr.Type with
                | Fable.Type.Tuple(elems, _) -> elems |> List.truncate i |> List.filter (fun t -> mapTypeKnown ctx t <> WType.Void) |> List.length
                | _ -> i
            WExpr.StructGet(wObj, fieldIdx, fieldTy)

    // ── DU field access (Phase 4) ─────────────────────────
    | Fable.Expr.Get(expr, GetKind.UnionField info, typ, _) ->
        let wObj = transformExpr ctx expr
        // Build the instance key: use genArgs if this is a generic DU (e.g., Result<T,E>)
        let instKey =
            if info.GenericArgs.IsEmpty then info.Entity.FullName
            else
                let argKeys = info.GenericArgs |> List.map (fun t -> wTypeKey (mapTypeKnown ctx t)) |> String.concat ","
                $"{info.Entity.FullName}<{argKeys}>"
        let caseKey = $"{instKey}#{info.CaseIndex}"
        // Check both GenericDuRegistry (for on-demand types) and TypeRegistry (for class-declared types).
        let caseTypeIdxOpt =
            match ctx.GenericDuRegistry.TryGetValue(caseKey) with
            | true, idx -> Some idx
            | false, _ -> Map.tryFind caseKey ctx.TypeRegistry
        match caseTypeIdxOpt with
        | Some caseTypeIdx ->
            // Cast from base ref to the concrete case subtype, then get the field.
            // Field 0 in the case struct is always the tag; data fields start at 1.
            match mapTypeKnown ctx typ with
            | WType.Void -> WExpr.Sequence [ wObj; WExpr.Nop ]      // a `unit` field has no slot: the case is evaluated and the field is nothing
            | fieldTy ->
                // the slots after the tag hold the fields that have a value, so the fields before this one count only when they do
                let ent = ctx.Compiler.GetEntity(info.Entity)
                let before =
                    fieldTypesOf ctx ent info.GenericArgs ent.UnionCases.[info.CaseIndex].UnionCaseFields
                    |> List.truncate info.FieldIndex
                    |> List.filter (fun (_, t) -> t <> WType.Void)
                    |> List.length
                WExpr.StructGet(WExpr.Cast(wObj, WType.Ref(caseTypeIdx, false)), 1 + before, fieldTy)
        | None ->
            i32Zero

    | Fable.Expr.Get(expr, GetKind.UnionTag, _, _) ->
        let wObj = transformExpr ctx expr
        WExpr.TagOf(wObj)

    | Fable.Expr.Get(expr, GetKind.OptionValue, typ, _) ->
        // Option<T>.Value: extract the inner value from a Some.
        // For non-null ref inners (direct-ref option): cast nullable → non-null inner ref.
        // For primitives / nullable-ref inners (wrapper struct): cast + StructGet field 0.
        let wObj = transformExpr ctx expr
        let innerType = mapTypeKnown ctx typ
        match innerType with
        | WType.Void ->
            // `unit option` (a generic function instantiated with unit): the wrapper struct has no field, the payload is nothing.
            // The option itself is still evaluated and dropped, for what it may do.
            WExpr.Sequence [ wObj; WExpr.Nop ]
        | WType.Ref(innerIdx, false) ->
            // Direct-ref option: the option IS the inner ref, just cast to non-null.
            WExpr.Cast(wObj, WType.Ref(innerIdx, false))
        | _ ->
            // Wrapper-struct option: cast to non-null struct, then read field 0.
            match exprWType wObj with
            | WType.Ref(optTypeIdx, _) ->
                WExpr.StructGet(WExpr.Cast(wObj, WType.Ref(optTypeIdx, false)), 0, innerType)
            | _ -> wObj

    | Fable.Expr.Get(listExpr, GetKind.ListHead, typ, _) ->
        // xs.Head: cast (ref null $ListBase) → (ref $ListCons_T), then StructGet field 0 (head).
        let wList = transformExpr ctx listExpr
        let elemWType = mapTypeKnown ctx typ
        let elemKey = wTypeKey elemWType
        match ctx.ListRegistry.TryGetValue(elemKey) with
        | true, listConsIdx ->
            let castedList = WExpr.Cast(wList, WType.Ref(listConsIdx, false))
            WExpr.StructGet(castedList, 0, elemWType)
        | _ -> WExpr.Nop

    | Fable.Expr.Get(listExpr, GetKind.ListTail, _typ, _) ->
        // xs.Tail: cast (ref null $ListBase) → (ref $ListCons_T), StructGet field 1 → (ref null $ListBase).
        // No second cast needed — tail field type IS (ref null $ListBase).
        let wList = transformExpr ctx listExpr
        // Get element type from the INNER list expression's type
        let innerElemFableType =
            match listExpr.Type with
            | Fable.Type.List(t) -> t
            | _ -> Fable.Type.Any
        let innerElemWType = mapTypeKnown ctx innerElemFableType
        let elemKey = wTypeKey innerElemWType
        let listBaseRefT = WType.Ref(ListBaseTypeIdx, true)
        match ctx.ListRegistry.TryGetValue(elemKey) with
        | true, listConsIdx ->
            let castedList = WExpr.Cast(wList, WType.Ref(listConsIdx, false))
            WExpr.StructGet(castedList, 1, listBaseRefT)
        | _ -> WExpr.Nop

    | Fable.Expr.Test(expr, kind, _range) ->
        transformTest ctx transformExpr expr kind

    // ── Decision tree (pattern matching) ──────────────────
    | Fable.Expr.DecisionTree(matchExpr, targets) ->
        transformDecisionTree ctx transformExpr matchExpr targets

    | Fable.Expr.DecisionTreeSuccess(targetIdx, boundValues, typ) ->
        // This should be handled within transformDecisionTree
        let label = $"$target_{!ctx.TargetBase + targetIdx}"
        let paramTypes = match ctx.JoinParamTypes.TryGetValue label with | true, tys -> tys | _ -> []
        let wArgs =
            boundValues
            |> List.map (transformExpr ctx)
            |> List.mapi (fun i w ->
                // an anyref (the caught exception) handed to a target that declares a struct type is cast to it
                match exprWType w, List.tryItem i paramTypes with
                | WType.AnyRef, Some(WType.Ref(idx, _)) -> WExpr.Cast(w, WType.Ref(idx, false))
                | _ -> w)
        let ty = mapTypeKnown ctx typ
        WExpr.JoinApply(label, wArgs, ty)

    // ── If/Then/Else ──────────────────────────────────────
    | IfThenElse(guard, thenExpr, elseExpr, _) ->
        let wGuard = transformExpr ctx guard
        let wThen = transformExpr ctx thenExpr
        let wElse = transformExpr ctx elseExpr
        let ty = mapTypeKnown ctx thenExpr.Type
        buildIf wGuard wThen wElse ty

    // ── Loops ──
    // ── While loop ────────────────────────────────────────
    | WhileLoop(guard, body, _) ->
        buildWhile (transformExpr ctx guard) (transformExpr ctx body)

    // ── For loop ────────────────────────────────────────
    | ForLoop(ident, start, limit, body, isUp, _range) ->
        let wStart = transformExpr ctx start
        let wLimit = transformExpr ctx limit
        let ctx'   = ctx.WithLocal(ident.Name, WType.I32)
        let wBody  = transformExpr ctx' body
        buildFor ctx ident wStart wLimit wBody isUp

    // ── Function calls ────────────────────────────────────
    // ── JS Typed Array constructors in Call expressions ────
    // Handles: Call(IdentExpr "Int32Array", [size], typ)
    // These are JS typed array constructors with no WasmGC equivalent.
    // We translate to ArrayNew(elemTypeIdx, size, zeroVal, arrRefTy).
    | Call(Fable.Expr.IdentExpr ctorIdent, info, typ, _) 
        when jsTypedArrayElemType ctorIdent.Name |> Option.isSome ->
        let elemWTy, zeroVal =
            match jsTypedArrayElemType ctorIdent.Name with
            | Some (et, zv) -> et, zv
            | None -> WType.I32, i32Zero // unreachable
        let wSize =
            info.Args |> List.tryHead
            |> Option.map (transformExpr ctx)
            |> Option.defaultValue i32Zero
        let arrTypeIdx = if packedBytes && ctorIdent.Name = "Uint8Array" then getOrAddArrayType ctx WType.I8 else getOrAddArrayType ctx elemWTy
        WExpr.ArrayNew(arrTypeIdx, wSize, zeroVal, WType.Ref(arrTypeIdx, false))

    | Call(callee, info, typ, _) ->
        // Delegation to TransformDispatch
        transformCall ctx transformExpr callee info typ

    // ── CurriedApply (closure call) ───────────────────────

    // ── JS Typed Array constructors (must run BEFORE general CurriedApply) ──
    // Fable's standard Replacements.fs rewrites Array.map/init/scan/append/map2
    // on int/float arrays into: CurriedApply(IdentExpr "Int32Array", [size])
    // These are JS typed array constructors with no WasmGC equivalent.
    // We translate to ArrayNew(elemTypeIdx, size, zeroVal, arrRefTy).
    //
    // Affected: any op that allocates a fixed-size result array before filling it.
    // This case MUST precede the general CurriedApply path — otherwise the
    // Unknown ident fallback emits LocalGet("Int32Array", I32) as the closure,
    // causing "expected ref $type, found i32" at WASM binary validation time.
    | Fable.Expr.CurriedApply(Fable.Expr.IdentExpr ctorIdent, ctorArgs, _, _)
        when jsTypedArrayElemType ctorIdent.Name |> Option.isSome ->
        let elemWTy, zeroVal =
            match jsTypedArrayElemType ctorIdent.Name with
            | Some (et, zv) -> et, zv
            | None -> WType.I32, i32Zero // unreachable
        let wSize =
            ctorArgs |> List.tryHead
            |> Option.map (transformExpr ctx)
            |> Option.defaultValue (i32Zero)
        let arrTypeIdx = if packedBytes && ctorIdent.Name = "Uint8Array" then getOrAddArrayType ctx WType.I8 else getOrAddArrayType ctx elemWTy
        WExpr.ArrayNew(arrTypeIdx, wSize, zeroVal, WType.Ref(arrTypeIdx, false))

    // Special case: sprintf/printfn — Fable emits:
    //   CurriedApply(Call(Import("toText"|"toConsole"), [TypeCast(Call(Import("printf"), [StringConst fmt]))]), formatArgs)
    // We intercept this and expand the format string inline.
    | Fable.Expr.CurriedApply(callee, args, typ, _) ->
        let sprintfFmt, args =
            match callee with
            | Q.PrintfApply(sel, fmt, applied) -> Some(sel, fmt), applied @ args
            | _ -> None, args
        match sprintfFmt with
        | Some(sel, fmt) ->
            let strRef = WType.Ref(StringTypeIdx, false)
            let emitLit (s: string) =
                WExpr.ArrayNewFixed(StringTypeIdx,
                    s |> Seq.map (fun c -> WExpr.Const(WConst.I32(int c))) |> Seq.toList, strRef)
            let partsList, specsList = parseFormatSpecs fmt
            let nSpecs = List.length specsList
            let holeParts =
                [ for k in 0 .. nSpecs - 1 do
                    yield emitLit partsList.[k]
                    if k < args.Length then
                        yield formatField ctx specsList.[k] (unboxed args.[k]).Type (transformExpr ctx (unboxed args.[k])) ]
            let lastPart = if List.isEmpty partsList then "" else List.last partsList
            let segments = holeParts @ [emitLit lastPart]
            let formattedStr =
                match segments with
                | [] -> emitLit ""
                | [single] -> single
                | head :: tail ->
                    tail |> List.fold (fun acc s ->
                        WExpr.Call(ctx.UseHelper("$strConcat"), [acc; s], strRef)) head
            match sel with
            | "toConsole" ->
                WExpr.Sequence([
                    WExpr.Call("consolePrint", [formattedStr], WType.Void)
                    WExpr.Nop
                ])
            // failwithf: the formatted string is the message of the exception that `failwith` would throw
            | "toFail" -> FSharpCoreReplacements.throwMessage ctx formattedStr
            | _ -> formattedStr
        | None ->
        let ty = mapTypeKnown ctx typ
        let wClosure = transformExpr ctx callee
        // Guard: if callee compiled to Nop (unimplemented import), skip the whole apply
        if wClosure = WExpr.Nop then WExpr.Nop else

        // Transform ALL args first to preserve evaluation order / side-effects.
        // Then filter void-typed results: they produce no stack value.
        // funcTypeIdx and wArgs must agree on count — both drop voids.
        let wArgsAll = args |> List.map (transformExpr ctx)

        // The apply node (func type + ClosureBase) is built by ClosureBuilder.applyClosure:
        //  * the func type comes from the callee's DECLARED function type — the same source the
        //    lifted lambda's signature was built from — not from the types of the argument
        //    expressions (a closure struct passed where `ref $AnyFn` is declared produced a
        //    different func type and an invalid call_ref);
        //  * void (unit) arguments are dropped consistently on both sides;
        //  * the ClosureBase is created on demand, so closureTypeIdx is never 0.
        ClosureBuilder.applyClosure ctx callee.Type wClosure (args |> List.map (fun a -> a.Type)) wArgsAll ty

    // ── Lambda ──
    | Lambda(arg, body, name) ->
        // Delegation to TransformClosures
        buildClosure ctx transformExpr [arg] body name
        
    | Delegate(args, body, name, _) ->
        buildClosure ctx transformExpr args body name

    // ── Try/Catch ─────────────────────────────────────────
    | Fable.Expr.TryCatch(body, catch, finalizer, _range) ->
        let wBody = transformExpr ctx body
        let wCatch = catch |> Option.map (fun (ident, handler) ->
            // The thrown object is in $fsharp_exn_carrier.  The handler's ident gets the type the program gives it, `exn`, so that it goes
            // wherever an exception goes: everything the program throws is one.  A JavaScript error leaves no object there: it arrives as an
            // exception of its own.  Without the base library `exn` has no struct, and the value stays untyped.
            let carrier = globalGet "$fsharp_exn_carrier" WType.AnyRef
            let caughtType, caught =
                match Map.tryFind Net.Exception ctx.TypeRegistry with
                | Some idx ->
                    let typed = WType.Ref(idx, false)
                    let fromHost = FSharpCoreReplacements.exceptionObject ctx Net.Exception (stringLiteral "A host error was thrown.")
                    typed, WExpr.If(WExpr.RefIsNull carrier, fromHost, WExpr.Cast(carrier, typed), typed)
                | None -> WType.AnyRef, carrier
            ident.Name, WExpr.Let(ident.Name, caught, transformExpr (ctx.WithLocal(ident.Name, caughtType)) handler))
        let wFinally = finalizer |> Option.map (transformExpr ctx)
        // `mapTypeKnown`, not `mapType`: a `try … with` that yields a record or union is typed as that struct, not as an i32
        let ty = mapTypeKnown ctx body.Type
        WExpr.TryCatch(wBody, wCatch, wFinally, ty)

    // | Fable.Extended(Fable.Curry(expr, arity), typeInfo) ->
    //     // 1. Transform the underlying function expression
    //     let transformedInner = transformExpr ctx expr
        
    //     // 2. Generate a WasmGC closure allocation (struct.new) 
    //     // wrapping the function reference with an initial environment payload
    //     emitWasmClosureCreation ctx transformedInner arity typeInfo

    // | Fable.CurriedApply(applied, args, typeInfo) ->
    //     // 1. Transform the closure identifier/expression
    //     let transformedApplied = transformExpr ctx applied
        
    //     // 2. Transform the arguments being applied
    //     let transformedArgs = args |> List.map (transformExpr ctx)
        
    //     // 3. Emit a closure invocation sequence instead of falling back to Nop
    //     emitWasmClosureCall ctx transformedApplied transformedArgs typeInfo

    // ── Extended expressions ──────────────────────────────
    | Fable.Expr.Extended(kind, _range) ->
        match kind with
        | Fable.ExtendedSet.Throw(Some expr, _) -> FSharpCoreReplacements.throwObject (transformExpr ctx expr)
        | _ -> WExpr.Nop

    // ── ObjectExpr: IComparer-like interface objects ───────
    // Fable emits makeComparer as ObjectExpr { Compare = fun x y -> compare x y }.
    // We extract the Compare (or Equals/GetHashCode) member body and translate it.
    // For IComparer, the body is a Delegate — buildClosure handles it and returns
    // a (ref $AnyFn) closure that can be stored as MapHandle/SetHandle.Cmp.
    | Fable.Expr.ObjectExpr(members, typ, baseCall) ->
        // an object expression implementing an interface of the vtable system (`{ new IFoo with … }`)
        match ObjectExprBuilder.tryBuild ctx transformExpr members typ baseCall with
        | Some boxed -> boxed
        | None ->
            // Prefer "Compare" for IComparer, fall back to first member for other objects
            let target =
                members |> List.tryFind (fun m -> m.Name = "Compare")
                |> Option.orElse (List.tryHead members)
            match target with
            | Some m -> transformExpr ctx m.Body
            | None -> WExpr.Nop

    // ── Type cast ─────────────────────────────────────────
    | TypeCast(innerExpr, targetTy) ->
        let w = transformExpr ctx innerExpr
        match innerExpr.Type, targetTy with
        // uint32 → float / int64: zero-extend through i64.  A signed conversion would read bit 31 as a sign.
        | Fable.Type.Number(NumberKind.UInt32, _), Fable.Type.Number((NumberKind.Float32 | NumberKind.Float64), _)
            when exprWType w = WType.I32 ->
            WExpr.Unary(WUnaryOp.ConvertI64S, WExpr.Unary(WUnaryOp.ExtendI32U, w, WType.I64), mapTypeKnown ctx targetTy)
        | Fable.Type.Number(NumberKind.UInt32, _), Fable.Type.Number((NumberKind.Int64 | NumberKind.UInt64), _)
            when exprWType w = WType.I32 ->
            WExpr.Unary(WUnaryOp.ExtendI32U, w, WType.I64)
        // char → string
        | Fable.Type.Char, Fable.Type.String when exprWType w = WType.I32 -> charToString w
        // `arr :> seq<_>` and `s :> seq<char>`: a seq is a list
        | (Fable.Type.Array _ | Fable.Type.String), target when isSeqType target -> coerceToSeq ctx innerExpr.Type w
        // `d :> seq<_>` of a portable collection (Dictionary, HashSet, Stack, Queue): its `ToSeqList()` member builds the list
        | Fable.Type.DeclaredType(e, _), target when isSeqType target && e.FullName.StartsWith "System.Collections.Generic." ->
            let selector = e.FullName.Substring(e.FullName.LastIndexOf '.' + 1).Replace('`', '$') + "__ToSeqList"
            match trySpecializeCall ctx transformExpr selector None (Fable.CallInfo.Create(thisArg = innerExpr, args = [ Fable.Expr.Value(Fable.ValueKind.UnitConstant, None) ])) targetTy with
            | Some call -> call
            | None -> w
        // `s :> seq<_>` of a `Set` or a `Map`: the list of its bindings; a seq is a list here
        | Fable.Type.DeclaredType(e, _), target when isSeqType target && libraryTypeName e.FullName <> e.FullName ->
            collectionBindings ctx transformExpr w |> Option.defaultValue w
        | _, target when isSeqType target -> w
        | _ -> buildTypeCast ctx w targetTy

    // ── Import as value ─────────────────────────────────────────
    | Fable.Expr.Import(info, typ, _) ->
        let ty = mapTypeKnown ctx typ
        if Q.isHostImport info then
            let callName = ctx.RegisterExternFunc(info.Path, info.Selector, [], ty) 
            WExpr.FuncRef callName
        else
            let actualName = importedName ctx info
            // a module VALUE of another file (`let nil = El 0`) is a nullary function here: reading it is a call;
            // only a value of function type (`let f () = …` passed along) is a function reference
            let isFunctionValue = (match typ with Fable.Type.LambdaType _ | Fable.Type.DelegateType _ -> true | _ -> false)
            match ctx.MutableGlobals.TryGetValue actualName, Map.tryFind actualName ctx.KnownFuncs with
            | (true, globalTy), _ -> readGlobal actualName globalTy          // a value that lives in a global
            | _, Some([], retTy) when not isFunctionValue -> WExpr.Call(actualName, [], retTy)
            | _ -> WExpr.FuncRef actualName

    | _ -> 
        eprintfn "[WasmGc] FATAL/WARNING: Unhandled Fable AST expression: %A" expr
        WExpr.Nop // for Set, Get, Test etc


