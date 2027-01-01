module WasmGc.Transforms.TransformDispatch

open Fable.AST
open Fable.AST.Fable
open WasmGc.Core.AST

open WasmGc.Builder.Core
open WasmGc.Runtime.Locals // TODO: should they be renamed to Builder
open WasmGc.Runtime.Types
open WasmGc.Runtime.Equality
open WasmGc.Transforms.ArrayReplacements
open WasmGc.Transforms.BigIntMap
open WasmGc.Transforms.OptionResultTransforms
open WasmGc.Transforms.ListTransforms
open WasmGc.Transforms.SeqFusion
open WasmGc.Transforms.ListOps
open WasmGc.Transforms.MathMap

open WasmGc.Transforms.TransformHelpers
open WasmGc.Transforms.Show

module RT = WasmGc.Runtime.Runtime
module VT = WasmGc.Runtime.VTable

// ─────────────────────────────────────────────────────────────────
// Sprint 5: Monomorphization — demand-driven generic specialization
// ─────────────────────────────────────────────────────────────────

/// The argument of a base constructor that `inherit` leaves out (`inherit Exception()`, `inherit ArgumentException(message)`): .NET's message for an exception,
/// an empty text for another string, zero for a number.
let private missingBaseArg (baseName: string) (derived: string) (position: int) (ty: WType) : WExpr =
    match ty with
    | WType.Ref(idx, _) when idx = StringTypeIdx ->
        let text =
            if position > 0 || not (baseName.StartsWith "System.") then ""
            else netMessages |> Map.tryFind baseName |> Option.defaultWith (fun () -> $"Exception of type '{derived}' was thrown.")
        stringLiteral text
    | WType.Ref(_, false) -> WExpr.Cast(WExpr.Const(WConst.Null ty), ty)
    | WType.Ref(_, true) | WType.AnyRef -> WExpr.Const(WConst.Null ty)
    | _ -> makeNumericZero ty

/// `inherit Base(args)`: the base class initialises its part of the object.  An argument that does not fit its parameter (the inner exception where
/// .NET has another overload) is left out.
let private initBase (eval: Ctx -> Expr -> WExpr) (ctx: Ctx) (baseName: string) (derived: string) (baseCall: Expr) (self: WExpr) : WExpr option =
    match baseCall, ctx.ClassInits.TryGetValue baseName with
    | Call(_, info, _, _), (true, (init, paramTys)) ->
        let args = info.Args |> List.map (eval ctx) |> List.filter (fun a -> exprWType a <> WType.Void)
        // .NET's one-argument form of these two takes the name of the parameter, not the message
        let args =
            match baseName, args with
            | ("System.ArgumentNullException" | "System.ArgumentOutOfRangeException"), [ name ] -> [ missingBaseArg baseName derived 0 paramTys.Head; name ]
            | _ -> args
        let argument i (ty: WType) =
            match List.tryItem i args with
            | Some a ->
                match exprWType a, ty with
                | have, want when have = want -> a
                | WType.Ref(x, false), WType.Ref(y, true) when x = y -> a
                | WType.Ref(x, true), WType.Ref(y, false) when x = y -> WExpr.Cast(a, ty)
                | (WType.Ref _), WType.AnyRef -> a
                | _ -> missingBaseArg baseName derived i ty
            | None -> missingBaseArg baseName derived i ty
        // the front end names the primary constructor of the base only: a class of the program that inherits another of its constructors is refused, not guessed
        if not (baseName.StartsWith "System.") && (args.Length <> paramTys.Length || (args |> List.exists (fun a -> List.contains (exprWType a) paramTys |> not))) then
            WasmGc.Core.Diagnostics.unsupported ctx.Diagnostics $"'inherit' of a secondary constructor of '{baseName}'"
                "Inherit its primary constructor (pass the values the secondary one would)."
        Some(WExpr.Call(init, self :: List.mapi argument paramTys, WType.Void))
    | _ -> None

/// The two functions of a class's primary constructor: `name` allocates the object and initialises it, `name$init` initialises an object that
/// exists, which is what a subclass calls (`inherit Base(args)`) for its base part.
let buildClassCtor
        (eval: Ctx -> Expr -> WExpr)
        (ctx: Ctx)
        (classFullName: string)
        (baseClass: (string * Expr) option)
        (ctorDecl: MemberDecl)
        (instTy: WType)
        (ctorParams: (string * WType) list)
        (name: string)
        : WFuncDecl list =
    let typeIdx = match instTy with WType.Ref(i, _) -> i | _ -> 0
    let fieldDefs = match ctx.TypeDefs.[typeIdx].Def with WTypeDef.Struct(fs, _) -> fs | _ -> []
    let inherited = inheritedFieldCount ctx typeIdx
    // Fable renames a parameter that shadows another name of the module (`label` → `label_1`); the field it is kept in still has the plain name
    let isRenamedParam (field: string) (param: string) =
        param.Length > field.Length + 1 && param.StartsWith(field + "_") && param.Substring(field.Length + 1) |> Seq.forall System.Char.IsDigit
    // a parameter the class keeps in a field of its own (the inherited fields are the base constructor's)
    let kept =
        fieldDefs |> List.indexed |> List.skip inherited
        |> List.choose (fun (i, fd) ->
            ctorParams |> List.tryFind (fun (n, _) -> n = fd.Name)
            |> Option.orElse (ctorParams |> List.tryFind (fun (n, _) -> isRenamedParam fd.Name n && not (fieldDefs |> List.exists (fun f -> f.Name = n))))
            |> Option.map (fun (n, t) -> i, WExpr.LocalGet(n, t)))
        |> Map.ofList
    let fieldValues =
        fieldDefs |> List.mapi (fun i fd ->
            match Map.tryFind i kept with
            | Some value -> value
            | None ->
                match fd.Type with
                | WType.Ref(_, _) -> WExpr.Const(WConst.Null fd.Type)
                | WType.AnyRef -> WExpr.Const(WConst.Null WType.AnyRef)
                | WType.I64 -> WExpr.Const(WConst.I64 0L)
                | WType.F64 -> WExpr.Const(WConst.F64 0.0)
                | WType.F32 -> WExpr.Const(WConst.F32 0.0f)
                | _ -> WExpr.Const(WConst.I32 0))
    let self = WExpr.LocalGet("$this", instTy)
    let bodyCtx = ctorParams |> List.fold (fun (c: Ctx) (n, t) -> c.WithLocal(n, t)) (ctx.WithLocal("$this", instTy))
    let baseInit = baseClass |> Option.bind (fun (baseName, call) -> initBase eval bodyCtx baseName classFullName call self)
    // the object expression at the head of the body is the call of `obj`'s constructor, which does nothing; `as this` puts the binding of the reference around it
    let rec withoutObjectCtor (e: Expr) =
        match e with
        | Sequential(ObjectExpr _ :: rest) -> Fable.Expr.Sequential rest
        | Let(ident, value, rest) -> Fable.Expr.Let(ident, value, withoutObjectCtor rest)
        | e -> e
    let body = eval bodyCtx (withoutObjectCtor ctorDecl.Body)
    let steps =
        [ for KeyValue(i, value) in kept do yield WExpr.StructSet(self, i, value)
          yield! Option.toList baseInit
          if body <> WExpr.Nop then yield body ]
    let init = name + "$init"
    let initialise = WExpr.Call(init, self :: [ for n, t in ctorParams -> WExpr.LocalGet(n, t) ], WType.Void)
    let allocate = WExpr.StructNew(typeIdx, fieldValues, instTy)
    ctx.ClassInits.[classFullName] <- (init, List.map snd ctorParams)
    [ { Name = name; Params = ctorParams; Result = instTy; Locals = []
        Body = (if baseInit.IsNone && body = WExpr.Nop then allocate else WExpr.Let("$this", allocate, WExpr.Sequence [ initialise; self ]))
        Exported = false }
      { Name = init; Params = ("$this", instTy) :: ctorParams; Result = WType.Void; Locals = []; Body = WExpr.Sequence steps; Exported = false } ]

/// Bind the type parameters of `declared` against the types `actual` of a call site (`'T` against `string`, …).
/// Structural; a shape that does not match binds nothing.  The first binding of a name wins.
let rec unify (declared: Type) (actual: Type) (acc: Map<string, Type>) : Map<string, Type> =
    match declared, actual with
    | Type.GenericParam(name, _, _), _ -> if Map.containsKey name acc then acc else Map.add name actual acc
    | Type.List d, Type.List a -> unify d a acc
    | Type.Option(d, _), Type.Option(a, _) -> unify d a acc
    | Type.Array(d, _), Type.Array(a, _) -> unify d a acc
    | Type.Tuple(ds, _), Type.Tuple(xs, _) when ds.Length = xs.Length -> List.fold2 (fun m d a -> unify d a m) acc ds xs
    | Type.LambdaType(d1, d2), Type.LambdaType(a1, a2) -> unify d2 a2 (unify d1 a1 acc)
    | Type.DelegateType(ds, dr), Type.DelegateType(xs, ar) when ds.Length = xs.Length ->
        unify dr ar (List.fold2 (fun m d a -> unify d a m) acc ds xs)
    | Type.DeclaredType(de, dargs), Type.DeclaredType(ae, aargs) when libraryTypeName de.FullName = libraryTypeName ae.FullName && dargs.Length = aargs.Length ->
        List.fold2 (fun m d a -> unify d a m) acc dargs aargs
    | _ -> acc

/// A function type with its arguments one by one: a delegate of two arguments and a function of two curried arguments are the same type to a caller,
/// and `unify` compares structure.
let rec curriedType (t: Type) : Type =
    match t with
    | Type.DelegateType(ts, r) -> List.foldBack (fun a acc -> Type.LambdaType(a, acc)) ts (curriedType r)
    | Type.LambdaType(a, r) -> Type.LambdaType(a, curriedType r)
    | _ -> t

/// The names of the type parameters a type mentions.
let rec genericParamNames (t: Type) : string list =
    match t with
    | Type.GenericParam(name, _, _) -> [ name ]
    | Type.List e | Type.Option(e, _) | Type.Array(e, _) -> genericParamNames e
    | Type.Tuple(ts, _) -> List.collect genericParamNames ts
    | Type.LambdaType(a, r) -> genericParamNames a @ genericParamNames r
    | Type.DelegateType(ts, r) -> List.collect genericParamNames ts @ genericParamNames r
    | Type.DeclaredType(_, ts) -> List.collect genericParamNames ts
    | _ -> []

/// The type arguments of a call to a generic function that the call does not state: read them off the types at the call
/// site.  A member of a generic class (`Stack<'T>.Push`) has no type arguments of its own — `'T` is the class's — so
/// the receiver and arguments are what say it.  `[]` when nothing generic is bound.
let private inferTypeArgs (memberDecl: MemberDecl) (info: CallInfo) (resultFableType: Type) : (string * Type) list =
    let actuals = (info.ThisArg |> Option.toList |> List.map (fun t -> t.Type)) @ (info.Args |> List.map (fun a -> a.Type))
    let declared = memberDecl.Args |> List.map (fun a -> a.Type)
    // a declared `unit` parameter (`ToSeqList()`) has no actual: the leading pairs line up
    let n = min actuals.Length declared.Length
    let fromArgs = List.fold2 (fun m d a -> unify d a m) Map.empty (List.truncate n declared) (List.truncate n actuals)
    unify memberDecl.Body.Type resultFableType fromArgs |> Map.toList

/// Try to specialize a call to a generic function (or a member / constructor of a generic class).
/// Returns Some(WExpr.Call to the specialized version) or None if not applicable.
/// None means: fall through to the regular (unspecialized) call handling.
let private specializeCore
    (ctx: Ctx)
    (eval: Ctx -> Expr -> WExpr)
    (funcName: string)
    (declFile: string option)
    (info: CallInfo)
    (resultFableType: Type)
    (explicit: ((string * WType) list * WExpr list) option)
    : WExpr option =

    // 1. Is this function body registered (i.e., defined in-module)?
    // The plain name is not unique (a private `show` in two files): where the call says which file declares the function, that file's declaration is the one.
    let byFile =
        match declFile with
        | Some f -> (match ctx.GenericDeclsByFile.TryGetValue((FileKeys.keyOf ctx f, funcName)) with | true, e -> Some e | _ -> None)
        | None -> None
    let isCtor, registered =
        match ctx.GenericCtors.TryGetValue funcName with
        | true, (declCom, classDecl) -> true, Some(declCom, classDecl.Constructor.Value :> obj)
        | _ ->
            match byFile with
            | Some (declCom, decl, _) -> false, Some(declCom, decl)
            | None ->
                match ctx.GenericFuncRegistry.TryGetValue funcName with
                | true, entry -> false, Some entry
                | _ -> false, None
    // …and when another declaration took the plain name, this one's specialisations are named with its file too (the cache is keyed by name)
    let clashes =
        match byFile, ctx.GenericFuncRegistry.TryGetValue funcName with
        | Some (_, decl, _), (true, (_, plain)) -> not (obj.ReferenceEquals(decl, plain))
        | _ -> false
    let uniqueName =
        match declFile with
        | Some f when clashes -> FileKeys.keyOf ctx f + "_" + funcName
        | _ -> funcName
    if System.Environment.GetEnvironmentVariable "WASMGC_TRACE_SPEC" = "1" then
        eprintfn "[spec] %s registered=%b ctor=%b ctors=%d funcs=%d" funcName registered.IsSome isCtor ctx.GenericCtors.Count ctx.GenericFuncRegistry.Count
    match registered with
    | None -> None
    | Some(declCom, regObj) ->
        let memberDecl = regObj :?> MemberDecl

        // 2. The type arguments: stated by the call, or read off its types.
        //    A generic class's constructor takes them from the instance type it returns.
        let stated : (string * WType) list option =
            if explicit.IsSome then explicit |> Option.map fst     // the caller has the types already (`specializeNamed`)
            elif info.GenericArgs.IsEmpty then None
            else
                // 3. The call states them: names in declaration order via the declaring compiler.
                match memberDecl.MemberRef with
                | MemberRef(entityRef, memberRefInfo) ->
                    match declCom.TryGetEntity(entityRef) with
                    | Some entity ->
                        match entity.TryFindMember(memberRefInfo) with
                        | Some mfv ->
                            let names = mfv.GenericParameters |> List.map (fun p -> p.Name)
                            let wTypeArgs = info.GenericArgs |> List.map (mapTypeKnown ctx)
                            if names.Length = wTypeArgs.Length then Some(List.zip names wTypeArgs) else None
                        | None -> None
                    | None -> None
                | GeneratedMemberRef _ -> None
        let statedTypes =
            match stated with
            | Some named when explicit.IsNone && named.Length = info.GenericArgs.Length -> List.zip (List.map fst named) info.GenericArgs
            | _ -> []
        // … or, when it does not (or states a class's arguments, which the member's own parameter list does not name),
        // the types at the call site say them
        let mutable fableTypes : (string * Type) list = statedTypes
        let named : (string * WType) list option =
            match stated with
            | Some _ -> stated
            | None ->
                let isGeneric =
                    isCtor
                    || (memberDecl.Args |> List.exists (fun a -> hasGenericParam a.Type) || hasGenericParam memberDecl.Body.Type)
                if not isGeneric then None
                else
                    let declType =
                        if isCtor then
                            let _, classDecl = ctx.GenericCtors.[funcName]
                            let ent = (declCom.TryGetEntity classDecl.Entity).Value
                            Type.DeclaredType(classDecl.Entity, ent.GenericParameters |> List.map (fun p -> Type.GenericParam(p.Name, false, [])))
                        else memberDecl.Body.Type
                    let inferred =
                        if isCtor then unify declType resultFableType Map.empty |> Map.toList
                        else inferTypeArgs memberDecl info resultFableType
                    // a binding to a type parameter that nothing here resolves (`'K` for `'K` outside any specialisation) says nothing;
                    // inside a specialisation (one member of a generic class calling another) TypeSubst resolves it
                    let known = inferred |> List.filter (fun (_, t) -> match t with Type.GenericParam(n, _, _) -> ctx.TypeSubst.ContainsKey n | _ -> true)
                    fableTypes <- known
                    if known.IsEmpty then None
                    else Some(known |> List.map (fun (n, t) -> n, mapTypeKnown ctx t))
        if System.Environment.GetEnvironmentVariable "WASMGC_TRACE_SPEC" = "1" then
            eprintfn "[spec]   → %s named=%A resultType=%A" funcName (named |> Option.map (List.map fst)) resultFableType
        match named with
        | None -> None
        | Some named ->
        let paramNames, wTypeArgs = List.unzip named

        // 4. Compute the mangled name for this specialization.
        // the registry of plain names grows file by file, so a name that was unique when it was given out may be asked for again by another declaration
        // (`contains` of a Set, then of a Seq): a specialisation belongs to the declaration it was made from
        // the F# types it is made for, the caller's own type parameters bound
        let fableSubst = fableTypes |> List.map (fun (n, t) -> n, substitute ctx.FableSubst t) |> Map.ofList
        let fableKey = fableSubst |> Map.toList |> List.map (fun (n, t) -> n + "=" + typeKey t) |> String.concat ";"
        let mangledName =
            let plain = mangleGenericName uniqueName wTypeArgs
            let owned =
                match ctx.MonoCache.TryGetValue plain with
                | true, owner when not (obj.ReferenceEquals(owner, regObj)) -> mangleGenericName (FileKeys.keyOf ctx declCom.CurrentFile + "_" + funcName) wTypeArgs
                | _ -> plain
            // a specialisation that shows values of its type parameters is for those F# types only: others with the same WebAssembly types get their own
            let madeFor name = match ctx.FableSpecs.TryGetValue name with | true, key -> key = fableKey | _ -> true
            Seq.initInfinite (fun i -> if i = 0 then owned else $"{owned}~{i}") |> Seq.find madeFor

        // 5. Pre-evaluate call arguments under the OUTER (non-specialized) ctx.
        //    An instance member's receiver comes in `ThisArg`; the compiled function takes it as its first parameter.
        let wArgs =
            match explicit with
            | Some(_, given) -> given
            | None ->
            let receiver =
                match info.ThisArg with
                | Some t when memberDecl.Args.Length = info.Args.Length + 1 -> [ eval ctx t ]
                | _ -> []
            // A lambda written in the argument (`within at (fun items i -> … None) roots`) can have a type variable of its own that nothing in
            // the lambda fixes: the `None` above is `'b option`, and the callee's parameter type says what `'b` is.  Left alone it would be compiled
            // as an `int`, and the closure would build another option than the callee takes.  The parameter type, in the callee's terms and with
            // the callee's type arguments, gives it.
            let calleeCtx = { ctx with TypeSubst = List.zip paramNames wTypeArgs |> Map.ofList }
            let argCtx (i: int) (arg: Expr) : Ctx =
                match arg, List.tryItem (i + receiver.Length) memberDecl.Args with
                | (Expr.Lambda _ | Expr.Delegate _), Some declared when hasGenericParam arg.Type ->
                    let own =
                        unify (curriedType arg.Type) (curriedType declared.Type) Map.empty
                        |> Map.filter (fun n t ->
                            not (ctx.TypeSubst.ContainsKey n) && genericParamNames t |> List.forall calleeCtx.TypeSubst.ContainsKey)
                    if own.IsEmpty then ctx
                    else
                        { ctx with
                            TypeSubst = own |> Map.fold (fun m n t -> Map.add n (mapTypeKnown calleeCtx t) m) ctx.TypeSubst
                            FableSubst = own |> Map.fold (fun m n t -> Map.add n (substitute ctx.FableSubst t) m) ctx.FableSubst }
                | _ -> ctx
            receiver
            @ (info.Args
               |> List.mapi (fun i a ->
                   match a, List.tryItem (i + receiver.Length) memberDecl.Args with
                   // a `None` for a parameter that mentions the callee's type variables (an omitted optional argument, written back by FableNormalize, says them in the
                   // callee's terms): the null of the type the callee takes
                   | Value(NewOption(None, _, _), _), Some declared when hasGenericParam declared.Type -> WExpr.Const(WConst.Null(mapTypeKnown calleeCtx declared.Type))
                   | _ -> eval (argCtx i a) a))
        let retTy =
            if explicit.IsSome then mapResultTypeKnown { ctx with TypeSubst = List.zip paramNames wTypeArgs |> Map.ofList } memberDecl.Body.Type
            else mapTypeKnown ctx resultFableType

        // 6. Already emitted? Just emit a call — body is already in ctx.Functions.
        if ctx.MonoCache.ContainsKey(mangledName) then
            if ctx.FableSpecs.ContainsKey mangledName then ctx.UsedFableTypes.Value <- true
            Some(WExpr.Call(mangledName, wArgs, retTy))
        else
            // 7. Register sentinel early to handle recursive specializations.
            ctx.MonoCache.[mangledName] <- regObj

            // 8. Build TypeSubst: generic param name → concrete WType.
            let subst = List.zip paramNames wTypeArgs |> Map.ofList

            // 9. Build specialized context: set substitution + populate arg locals.
            //    Override Compiler with the declaring file's compiler so entity lookups
            //    within the body resolve against the right compilation unit.
            //    The body names the functions of the declaring file: the names of that file (a library file prefixes its functions).
            let declAlias =
                match byFile with
                | Some (_, _, a) -> a
                | None -> (match ctx.GenericFuncAliases.TryGetValue funcName with | true, a -> a | _ -> ctx.FuncNameAlias)
            // The caller's locals, plain and boxed, are names of the caller's scope: a function the body names must not be taken for a local of the caller that has its name, and a
            // parameter of the specialised function that is called `m` is no cell because the caller has a captured `m`.
            let ctx' =
                { ctx with TypeSubst = subst; FableSubst = fableSubst; UsedFableTypes = ref false
                           CurrentFunc = Some mangledName; Compiler = declCom; FuncNameAlias = declAlias; Locals = Map.empty; BoxedLocals = Map.empty }
            let ctx' =
                (ctx', memberDecl.Args)
                ||> List.fold (fun c a -> c.WithLocal(a.Name, mapTypeKnown c a.Type))

            if isCtor then
                // the constructor of one instantiation: allocate its struct, run the field initialisers
                let _, classDecl = ctx.GenericCtors.[funcName]
                let ent = (declCom.TryGetEntity classDecl.Entity).Value
                let instType = Type.DeclaredType(classDecl.Entity, ent.GenericParameters |> List.map (fun p -> Type.GenericParam(p.Name, false, [])))
                let instTy = mapTypeKnown ctx' instType
                let ctorParams =
                    memberDecl.Args |> List.choose (fun a ->
                        let ty = mapTypeKnown ctx' a.Type
                        if ty = WType.Void then None else Some(a.Name, ty))
                for func in buildClassCtor eval ctx' mangledName None memberDecl instTy ctorParams mangledName do
                    ctx.Functions.Add(func |> resolveLocals)
                Some(WExpr.Call(mangledName, wArgs, instTy))
            else
            // 10. Translate the specialized function body.
            let retTy' = mapResultTypeKnown ctx' memberDecl.Body.Type
            let wBody = eval ctx' memberDecl.Body
            if ctx'.UsedFableTypes.Value then
                ctx.FableSpecs.[mangledName] <- fableKey
                ctx.UsedFableTypes.Value <- true

            // 11. Build params list (filter out unit/void).
            let funcParams =
                memberDecl.Args
                |> List.choose (fun a ->
                    let ty = mapTypeKnown ctx' a.Type
                    if ty = WType.Void then None else Some(a.Name, ty))

            // 12. Emit the specialized WFuncDecl.
            let func : WFuncDecl =
                {   Name = mangledName
                    Params = funcParams
                    Result = retTy'
                    Locals = []
                    Body = wBody
                    Exported = false }
            ctx.Functions.Add(func |> resolveLocals)
            Some(WExpr.Call(mangledName, wArgs, retTy'))

/// Try to specialize a call to a generic function (or a member / constructor of a generic class): the type arguments are the call's, or read off the types of its arguments.
let trySpecializeCall (ctx: Ctx) (eval: Ctx -> Expr -> WExpr) (funcName: string) (declFile: string option) (info: CallInfo) (resultFableType: Type) : WExpr option =
    specializeCore ctx eval funcName declFile info resultFableType None

/// The same for a call whose arguments are compiled already and whose type arguments are known as WebAssembly types (what a Set or a Map of a given instantiation is):
/// `specializeNamed ctx eval "toList" file [ "K", string; "V", int ] [ map ]`.
let specializeNamed (ctx: Ctx) (eval: Ctx -> Expr -> WExpr) (funcName: string) (declFile: string option) (named: (string * WType) list) (wArgs: WExpr list) : WExpr option =
    specializeCore ctx eval funcName declFile (CallInfo.Create()) Type.Unit (Some(named, wArgs))

/// The runtime helper of a function of `Char` that takes the character.
let private charFunctions =
    dict [ "isDigit", "$charIsDigit"; "isLetter", "$charIsLetter"; "isLetterOrDigit", "$charIsLetterOrDigit"
           "isUpper", "$charIsUpper"; "isLower", "$charIsLower"; "isWhiteSpace", "$charIsWhitespace"; "isControl", "$charIsControl"
           "isSurrogate", "$charIsSurrogate"; "isHighSurrogate", "$charIsHighSurrogate"; "isLowSurrogate", "$charIsLowSurrogate"
           "toLower", "$charToLower"; "toUpper", "$charToUpper" ]

let private (|CharFunction|_|) (name: string) =
    match charFunctions.TryGetValue name with
    | true, helper -> Some helper
    | _ -> None

/// The same function called on a unit of a string (`Char.IsDigit(s, i)`): Fable names it with a 2.
let private (|CharFunctionAt|_|) (name: string) =
    if name.StartsWith "is" && name.EndsWith "2" then (|CharFunction|_|) (name.Substring(0, name.Length - 1)) else None

/// `Split` of a string: `args` are what stands behind the string, as written and as translated: the separators (chars or strings), then a count and the options.
let private splitString (ctx: Ctx) (str: WExpr) (args: (Fable.Expr * WExpr) list) : WExpr =
    let strArrTypeIdx = getOrAddArrayType ctx (WType.Ref(StringTypeIdx, false))
    let arrRef = WType.Ref(strArrTypeIdx, false)
    let words (items: WExpr list) = WExpr.ArrayNewFixed(strArrTypeIdx, items, arrRef)
    let separators =
        match List.tryHead args with
        // none given, or `null`: white space separates
        | None | Some(_, WExpr.Const(WConst.Null _)) -> words []
        // written out: a char is the text of one (a single char that is no constant comes in an array the front end types as one of strings)
        | Some(Fable.Expr.Value(Fable.ValueKind.NewArray(Fable.NewArrayKind.ArrayValues xs, _, _), _), WExpr.ArrayNewFixed(_, items, _)) ->
            words (List.map2 (fun (x: Fable.Expr) item -> if x.Type = Fable.Type.Char then charToString item else item) xs items)
        | Some(e, array) ->
            match e.Type with
            | Fable.Type.Array(Fable.Type.Char, _) ->
                let asText = WExpr.Call(ctx.UseHelper "$strFromChars", [ array; i32Const 0; i32Const -1 ], WType.Ref(StringTypeIdx, false))
                WExpr.Call(ctx.UseHelper "$strEachChar", [ asText ], arrRef)
            | _ -> array
    // behind them: a count (a number) and the options (an enum); the front end writes `None` for a count that is not there
    let numbers = args |> List.skip (min 1 args.Length) |> List.choose (fun (e, w) -> match e.Type with Fable.Type.Number(_, info) -> Some(info, w) | _ -> None)
    let options = numbers |> List.tryPick (function Fable.NumberInfo.IsEnum _, w -> Some w | _ -> None) |> Option.defaultValue i32Zero
    let count = numbers |> List.tryPick (function Fable.NumberInfo.IsEnum _, _ -> None | _, w -> Some w)
    let split (s: WExpr) (sep: WExpr) (n: WExpr) (o: WExpr) = WExpr.Call(ctx.UseHelper "$strSplitBy", [ s; sep; n; o ], arrRef)
    match count with
    | None -> split str separators (i32Const System.Int32.MaxValue) options
    | Some count ->
        wasm {
            let! s = str
            let! sep = separators
            let! n = count
            do! wasmWhen (WExpr.Compare(WCompareOp.LtS, n, i32Zero)) (raiseNet Net.ArgumentOutOfRange)
            return split s sep n options
        }

/// `PadLeft` and `PadRight`, with the fill character when one is given (a space without); a width below zero raises, as in .NET.
let private padString (ctx: Ctx) (str: WExpr) (width: WExpr) (fill: WExpr option) (left: bool) : WExpr =
    let fill = fill |> Option.filter (fun c -> exprWType c = WType.I32) |> Option.defaultValue (WExpr.Const(WConst.I32 32))
    wasm {
        let! s = str
        let! w = width
        do! wasmWhen (WExpr.Compare(WCompareOp.LtS, w, WExpr.Const(WConst.I32 0))) (raiseNet Net.ArgumentOutOfRange)
        return WExpr.Call(ctx.UseHelper "$strPad", [ s; w; fill; WExpr.Const(WConst.I32(if left then 1 else 0)) ], WType.Ref(StringTypeIdx, false))
    }

/// `Math.Round` / `MathF.Round` of a float with digits, a `MidpointRounding` mode or both.  A constant number of digits and the default mode are inline
/// arithmetic; anything else is the runtime helper, which has the ranges and the exceptions of .NET.
let private roundTo (ctx: Ctx) (args: Fable.Expr list) (wArgs: WExpr list) : WExpr option =
    let isMode (e: Fable.Expr) =
        match e.Type with
        | Fable.Type.Number(_, Fable.NumberInfo.IsEnum ent) -> ent.FullName = "System.MidpointRounding"
        | _ -> false
    let parts =
        match args, wArgs with
        | [ _; m ], [ x; mode ] when isMode m -> Some(x, i32Const 0, mode)
        | [ _; _ ], [ x; digits ] -> Some(x, digits, i32Const 0)
        | [ _; _; _ ], [ x; digits; mode ] -> Some(x, digits, mode)
        | _ -> None
    parts |> Option.bind (fun (x, digits, mode) ->
        match exprWType x, digits, mode with
        | WType.F64, WExpr.Const(WConst.I32 d), WExpr.Const(WConst.I32 0) when d >= 0 && d <= 15 -> Some(dispatchMathCall "round" [ x; digits ] WType.F64 false)
        | WType.F64, _, _ -> Some(WExpr.Call(ctx.UseHelper("$roundF64"), [ x; digits; mode ], WType.F64))
        | WType.F32, _, _ -> Some(WExpr.Call(ctx.UseHelper("$roundF32"), [ x; digits; mode ], WType.F32))
        | _ -> None)

/// `String.Join(sep, xs)` with non-string elements: each element is converted first (`string x`).
let private stringifyItems (ctx: Ctx) (itemsType: Fable.Type) (items: WExpr) : WExpr =
    let isString (t: Fable.Type) = (t = Fable.Type.String)
    // `String.Join(sep, xs)` types its argument as seq<'T>; the value itself is a list or an array
    let itemsType =
        match itemsType, exprWType items with
        | Fable.Type.DeclaredType(_, [ et ]), WType.Ref(idx, _) when idx = ListBaseTypeIdx -> Fable.Type.List et
        | t, _ -> t
    match itemsType with
    | Fable.Type.List et when not (isString et) ->
        match WasmGc.Runtime.LoopHelpers.tryListTypeInfoFromElemType ctx et, WasmGc.Runtime.LoopHelpers.tryListTypeInfoFromElemType ctx Fable.Type.String with
        | Some(elemWT, elemCons), Some(strWT, strCons) ->
            WasmGc.Patterns.ListPatterns.listMap (LabelGen "jn") (WasmGc.Patterns.ListShape.mkListShape elemWT elemCons) (WasmGc.Patterns.ListShape.mkListShape strWT strCons) items (valueToString ctx et)
        | _ -> items
    | Fable.Type.Array(et, _) when not (isString et) ->
        let elemWT, strWT = mapTypeKnown ctx et, mapTypeKnown ctx Fable.Type.String
        let a = WasmGc.Patterns.ArrayOps.mkArrayShape elemWT (getOrAddArrayType ctx elemWT)
        let ra = WasmGc.Patterns.ArrayOps.mkArrayShape strWT (getOrAddArrayType ctx strWT)
        WasmGc.Patterns.ArrayOps.arrayMap (LabelGen "jn") a ra items (valueToString ctx et)
    | _ -> items

/// Does an import path point into the core library?  The path is relative to the importing file ("./Set.fs" inside the
/// library, "../core/FSharp.Wasm.Core/Collections/Set.fs" from the program), so it is resolved first.
let private resolveImportPath (ctx: Ctx) (path: string) : string =
    try System.IO.Path.GetFullPath(System.IO.Path.Combine(System.IO.Path.GetDirectoryName ctx.Compiler.CurrentFile, path))
    with _ -> path

let private isCoreLibraryPath (ctx: Ctx) (path: string) : bool =
    isCoreLibraryFile ctx.Compiler (resolveImportPath ctx path)

/// The core library proper (FSharp.Wasm.Core), not the sources of a package: those are the program's libraries (a runtime, a GUI layer), and what they call `append` is theirs.
let private isInCoreLibraryDir (ctx: Ctx) (path: string) : bool =
    isInLibraryDir ctx.Compiler (resolveImportPath ctx path)

/// Behandelt String, Math und Import Calls
/// `Dispose` of an object: the slot of the `IDisposable` vtable of its class, called on it boxed as that interface (an object that is the interface
/// already is its box).  Nothing for null (`use` of null disposes nothing), and nothing when no class of the program implements the interface
/// or the object's type is not one that does.
let private disposeCall (ctx: Ctx) (wObj: WExpr) : WExpr =
    let iface = "System.IDisposable"
    // `use` hands over `(c :> IDisposable)`, a cast of the object to the box type that is only right for an object that is a box: the object itself
    // is what is wanted, its class says which vtable it has
    let wObj =
        match wObj, ctx.VTableRegistry.TryGetValue iface with
        | WExpr.Cast(inner, WType.Ref(i, _)), (true, (_, boxIdx, _, _)) when i = boxIdx -> inner
        | _ -> wObj
    match ctx.VTableRegistry.TryGetValue iface, VT.tryFindMemberSlot ctx iface [ "Dispose" ], exprWType wObj with
    | (true, (vtableTypeIdx, boxTypeIdx, funcTypeIndices, _)), Some slot, (WType.Ref(objIdx, _) as objTy) ->
        let name = freshName ()
        let o = WExpr.LocalGet(name, objTy)
        let call (box: WExpr) = VT.emitCallVirtual iface vtableTypeIdx boxTypeIdx funcTypeIndices slot box [] WType.Void
        let body =
            if objIdx = boxTypeIdx then Some (call o)
            else
                match ctx.TypeRegistry |> Map.tryFindKey (fun _ i -> i = objIdx) with
                | Some implTypeName when ctx.VTableImplRegistry.ContainsKey((implTypeName, iface)) ->
                    Some (call (VT.emitBox ctx o implTypeName iface boxTypeIdx))
                | _ -> None
        match body with
        | Some c -> WExpr.Let(name, wObj, WExpr.If(WExpr.RefIsNull o, WExpr.Nop, c, WType.Void))
        | None -> WExpr.Nop
    | _ -> WExpr.Nop

/// The record such a call makes: its fields' defaults.  A field whose default is null (a union or a class: .NET zeroes it as well) cannot be put into a record whose
/// fields are not nullable, so the default of the whole is null then — what a cell (the `out` variable) holds until it is assigned.
let private recordDefault (ctx: Ctx) (typ: Type) (fields: WExpr list) : WExpr =
    match mapTypeKnown ctx typ with
    | WType.Ref(idx, _) ->
        if fields |> List.exists (function WExpr.Const(WConst.Null _) -> true | _ -> false) then WExpr.Const(WConst.Null(WType.Ref(idx, true)))
        else WExpr.StructNew(idx, fields, WType.Ref(idx, false))
    | _ -> WExpr.Nop

/// `Outer(0, "", Inner(0))`: the default of a struct record or struct (the `out` variable of `TryGetValue`, a `let mutable v = Unchecked.defaultof<…>`) is written by the
/// front end as a call of the record's own name with the default of each field, and that of a struct union as a call of its name with nothing; not as expressions.
/// None when the call is not one of these.
let private structDefault (ctx: Ctx) (name: string) (info: CallInfo) (typ: Type) (args: Lazy<WExpr list>) : WExpr option =
    match typ with
    | Fable.Type.DeclaredType(entRef, genArgs) when info.ThisArg.IsNone ->
        match ctx.Compiler.TryGetEntity entRef with
        | Some ent when name = ent.CompiledName ->
            if ent.IsFSharpUnion then
                if ent.IsValueType && info.Args.IsEmpty then Some(TransformConstruct.unionDefault ctx typ entRef genArgs) else None
            // (`S()` of a struct that is no record is written the same way)
            elif (ent.IsFSharpRecord || ent.IsValueType) && (instanceFields ent).Length = info.Args.Length then Some(recordDefault ctx typ args.Value)
            else None
        | _ -> None
    | _ -> None

/// A `char` argument of a string method that works on strings (`s.Replace('a', 'b')`) is the text of that one character.
let private charAsText (value: WExpr) : WExpr =
    match exprWType value with
    | WType.I32 -> WExpr.ArrayNewFixed(StringTypeIdx, [ value ], WType.Ref(StringTypeIdx, false))
    | _ -> value

/// What an index outside a string or a buffer throws.
let private throwOutsideBounds (ctx: Ctx) : WExpr =
    let message = "Index was outside the bounds of the array."
    FSharpCoreReplacements.throwMessage ctx (stringLiteral message)

// ── StringBuilder: what every operation on one is made of ───────────────────
let private sbAppend (ctx: Ctx) (sb: WExpr) (text: WExpr) : WExpr =
    WExpr.Call(ctx.UseHelper("$sbAppend"), [ sb; text ], WType.Ref(StringBuilderTypeIdx, false))

/// What is put into a StringBuilder, as a text: a char is a text of one character, an integer its decimal text.
let private sbText (ctx: Ctx) (source: Fable.Type option) (value: WExpr) : WExpr =
    let strT = WType.Ref(StringTypeIdx, false)
    match source with
    | Some Fable.Type.Char -> WExpr.ArrayNew(StringTypeIdx, i32Const 1, value, strT)
    | Some(Fable.Type.Number _) when exprWType value = WType.I32 -> WExpr.Call(ctx.UseHelper("$intToStr"), [ value ], strT)
    | _ -> value

/// The text of a StringBuilder from `index` to its end.
let private sbTail (ctx: Ctx) (sb: WExpr) (index: WExpr) : WExpr =
    let strT = WType.Ref(StringTypeIdx, false)
    let length = WExpr.Binary(WBinaryOp.Sub, WExpr.StructGet(sb, 1, WType.I32), index, WType.I32)
    WExpr.Call(ctx.UseHelper("$strSubstring"), [ WExpr.Call(ctx.UseHelper("$sbToString"), [ sb ], strT); index; length ], strT)

/// `s.IndexOf` / `LastIndexOf` (from an index, optionally), `StartsWith`, `EndsWith` of a text: one place for the arguments of every form, whether the frontend
/// emitted them as an instance call on the string or as `String.indexOf` with a StringComparison.
let private searchString (ctx: Ctx) (op: string) (wStr: WExpr) (needle: WExpr) (fromIdx: WExpr option) : WExpr option =
    let call helper (args: WExpr list) = WExpr.Call(ctx.UseHelper helper, args, WType.I32)
    // a search from an index: the index is within the string, as .NET has it
    let searchFrom helper (from: WExpr) =
        wasm {
            let! s = wStr
            let! n = needle
            let! f = from
            return WExpr.If(WExpr.Compare(WCompareOp.GtU, f, arrayLen s), throwOutsideBounds ctx, call helper [ s; n; f ], WType.I32)
        }
    match op, fromIdx with
    | "indexOf", None -> Some(call "$strIndexOf" [ wStr; needle ])
    | "indexOf", Some from -> Some(searchFrom "$strIndexOfFrom" from)
    | "lastIndexOf", None -> Some(call "$strLastIndexOf" [ wStr; needle ])
    | "lastIndexOf", Some from -> Some(searchFrom "$strLastIndexOfUpTo" from)
    | "startsWith", None -> Some(call "$strMatchesAt" [ wStr; needle; i32Zero ])
    | "endsWith", None ->
        Some(
            wasm {
                let! s = wStr
                let! n = needle
                return call "$strMatchesAt" [ s; n; WExpr.Binary(WBinaryOp.Sub, arrayLen s, arrayLen n, WType.I32) ]
            })
    | _ -> None

/// Whether an argument of a String call is a `StringComparison` (a constant, or whatever expression computes one): its position among the arguments.
let private stringComparisonArg (args: Fable.Expr list) : int option =
    args
    |> List.tryFindIndex (fun a ->
        match a.Type with
        | Fable.Type.Number(_, NumberInfo.IsEnum e) -> e.FullName = "System.StringComparison"
        | _ -> false)

/// The bindings of a `Set` or a `Map` in key order, as a list (the library's `toList`, instantiated for the type of the collection); `None` for any other value.  The type is read off
/// the WebAssembly type of `collection` (`CollectionTypes`, which `mapTypeKnown` fills), so this works where the F# type is a type parameter (`Expect.equal a b` of two Maps) and where the
/// collection is a field of a record that is compared.  A seq is a list for this target, and two collections are equal when their bindings are.
let collectionBindings (ctx: Ctx) (eval: Ctx -> Expr -> WExpr) (collection: WExpr) : WExpr option =
    match exprWType collection with
    | WType.Ref(idx, _) ->
        match ctx.CollectionTypes.TryGetValue idx with
        | true, (libName, args) ->
            let declaredIn =
                match ctx.DeclaredTypes.TryGetValue libName with
                | true, { Path = SourcePath file } -> Some file
                | _ -> None
            let names = if libName = libraryTypeName "Microsoft.FSharp.Collections.FSharpMap" then [ "K"; "V" ] else [ "T" ]
            specializeNamed ctx eval "toList" declaredIn (List.zip names args) [ collection ]
        | _ -> None
    | _ -> None

/// The files of the base library that are a module of F#'s collections.
let private collectionModules = set [ "Map"; "Set"; "List"; "Array"; "Seq"; "Seq2" ]

/// The functions that the base library defines for a module of F# (FSharp.Wasm.Core/Collections: Map.fs, Set.fs, List.fs, Array.fs, and Seq.fs, and Seq2.fs, where the front end keeps `except`): a call of `Map.find`, `Set.contains`, `List.zip3`, a member of
/// `Map<_,_>` or `Set<_>` (`m.Count`, `m.[k]`, `s.Contains x`, `s1 + s2`) is a call of the library's function, instantiated for the types of the call as any generic function.  The file a call's
/// import names is the file that defines the function: a function the library does not declare is none of this one's business (the inline handlers after it, or an error).  Fable appends the
/// comparison to the calls that make a collection (`ofList`, `empty`, `singleton`) and the library takes it first; two names of the Map differ (`Map.map` is `mapValues` there, `iterate` is `iter`).
let private tryLibraryCall (ctx: Ctx) (eval: Ctx -> Expr -> WExpr) (importInfo: ImportInfo) (info: CallInfo) (typ: Type) : WExpr option =
    let stem = FileKeys.keyOfImport ctx importInfo.Path
    // "./Set.fs" and "./Map.fs" are the paths of the calls the normalisation makes itself (a `for x in set`), which name the library by its file
    let isLibrary = isCoreLibraryPath ctx importInfo.Path || importInfo.Path = "./Set.fs" || importInfo.Path = "./Map.fs"
    // only these files: the others (the portable System.Collections.Generic classes among them) are instantiated by the rules of their own
    if not isLibrary || not (collectionModules.Contains stem) then None
    else
        let name, args =
            match stem, importInfo.Selector, info.Args with
            | ("Map" | "Set"), ("ofList" | "ofArray" | "ofSeq" | "singleton" as sel), [ x; comparer ] -> sel, [ comparer; x ]
            | ("Map" | "Set"), "empty", [ comparer ] -> "empty", [ comparer ]
            | "Map", "map", _ -> "mapValues", info.Args
            | ("Map" | "Set"), "iterate", _ -> "iter", info.Args
            // `except`, `Seq.contains` and `Seq.distinctBy` are handed the equality of a type as a third argument: the library's use `=`, which is the structural one
            | _, ("List_except" | "Array_except" | "except" as sel), [ excluded; xs; _equality ] -> sel, [ excluded; xs ]
            | "Seq2", "distinctBy", [ projection; xs; _equality ] -> "distinctBy", [ projection; xs ]
            | "Seq", "contains", [ value; xs; _equality ] -> "contains", [ value; xs ]
            | _, sel, _ -> sel, info.Args
        if not (ctx.GenericDeclsByFile.ContainsKey((stem, name))) then None
        else
            // the call of a getter or a method without arguments (`m.Count`, `s.IsEmpty`) carries a `()`, which the library's function does not declare
            let args = if info.ThisArg.IsSome then args |> List.filter (fun a -> match a with Value(UnitConstant, _) -> false | _ -> true) else args
            // the type arguments the call states are those of F#'s own function (`Map.fold<'Key,'T,'State>`), in its order: the library's say theirs by the types of the arguments instead
            trySpecializeCall ctx eval name (Some(resolveImportPath ctx importInfo.Path)) { info with Args = args; GenericArgs = [] } typ

let private isLazyType (t: Type) =
    match t with
    | DeclaredType(entity, _) -> isLazyEntity entity.FullName
    | _ -> false

let dispatchImportCall (ctx: Ctx) (eval: Ctx -> Expr -> WExpr) (importInfo: ImportInfo) (info: CallInfo) (typ: Type) (wArgs: Lazy<WExpr list>) : WExpr =
    match structDefault ctx importInfo.Selector info typ wArgs with
    | Some zero -> zero
    | None ->
    let ty = mapTypeKnown ctx typ
    let path = importInfo.Path
    // ── External Wasm FFI — [<Import("name","module")>] on nativeOnly, before anything that matches by name ──
    if WasmGc.Util.FableQuery.isHostImport importInfo then HostInterop.call ctx path importInfo.Selector info wArgs.Value typ ty else
    let importStem = FileKeys.keyOfImport ctx importInfo.Path
    // A function of the compiled program (or of a referenced library such as a runtime) that happens to be named like
    // an F# core function — `append`, `iter`, `clear`, … — is that function, not the core one: the replacements below
    // are matched on the selector alone, so a user function must not reach them.
    let isUserFunc =
        path.ToLowerInvariant().EndsWith ".fs" && not (isInCoreLibraryDir ctx path)
        && (Map.containsKey importInfo.Selector ctx.KnownFuncs || ctx.GenericFuncRegistry.ContainsKey importInfo.Selector
            // a function of a library file (a referenced project, a package) is known by its module-qualified name, and by (file, selector) for a call from another file
            || Map.containsKey (importStem, importInfo.Selector) ctx.KnownFuncsByPath)
    let sel = if isUserFunc then "$user" else importInfo.Selector
    let r =
        tryFirst [
            // ── Map/Set module: must come first to prevent List combinators matching Set/Map DeclaredTypes ──
            // String.replicate must not fall into the List.replicate handler below
            fun () ->
                match importStem, sel with
                | "String", "replicate" ->
                    match wArgs.Value with
                    | [ count; str ] -> Some(WExpr.Call(ctx.UseHelper "$strRepeat", [ str; count ], WType.Ref(StringTypeIdx, false)))
                    | _ -> None
                | _ -> None
            fun () -> tryBigIntInline ctx importStem sel wArgs (info.Args |> List.exists (fun a -> WasmGc.Util.FableQuery.isUnsignedInt a.Type) || WasmGc.Util.FableQuery.isUnsignedInt typ)
            fun () -> ResizeArrayOps.tryImport   eval ctx importStem sel info.Args typ
            fun () -> Array2DOps.tryImport       eval ctx sel info.Args typ
            fun () -> ParseOps.tryImport         ctx importStem sel info.Args wArgs ty
            fun () -> CheckedOps.tryImport       importStem sel info.Args wArgs typ
            fun () -> tryLibraryCall             ctx eval importInfo info typ
            // ── List combinators ────────────────────────────────────────────────────
            fun () -> tryListFoldInline           eval ctx sel info.Args
            fun () -> tryListFoldBackInline       eval ctx sel info.Args typ
            fun () -> tryListMapInline            eval ctx sel info.Args typ
            fun () -> tryListIndexedInline        eval ctx sel info.Args typ
            fun () -> tryListCollectInline        eval ctx sel info.Args typ
            fun () -> tryListChooseInline         eval ctx sel info.Args typ
            fun () -> tryListInitReplicateInline  eval ctx sel info.Args typ
            fun () -> tryListTakeSkipSortInline   eval ctx sel info.Args typ
            fun () -> tryListSumByInline          eval ctx sel info.Args typ
            fun () -> tryListMinMaxByInline       eval ctx sel info.Args
            fun () -> tryListFilterInline         eval ctx sel info.Args
            fun () -> tryListIterInline           eval ctx sel info.Args
            fun () -> tryListExistsForAllInline   eval ctx sel info.Args
            fun () -> tryListUnzipInline          eval ctx sel info.Args typ
            fun () -> tryListPairwiseInline       eval ctx sel info.Args typ
            fun () -> tryListWindowedInline       eval ctx sel info.Args
            fun () -> tryListPiecesInline           eval ctx sel info.Args
            fun () -> tryListCountByInline        eval ctx sel info.Args typ
            fun () -> tryListGroupByInline        eval ctx sel info.Args typ
            fun () -> tryListDistinctInline       eval ctx sel info.Args typ
            fun () -> tryListDistinctByInline     eval ctx sel info.Args typ
            fun () -> tryOptionInline             eval ctx sel info.Args ty
            fun () -> tryResultInline             eval ctx sel info.Args ty
            // ── Array module primitives ────────────────────────────────────────────
            fun () -> tryArrayInline              eval ctx sel info.Args wArgs typ
            fun () -> tryListFindIndexInline      eval ctx sel info.Args ty
            // ── List/Option primitives: they translate every argument, so they come after the inliners of the lambdas ──
            fun () -> tryListPrimitiveInline      ctx sel wArgs.Value ty info.Args
            fun () -> tryListTryHeadInline        eval ctx sel wArgs.Value ty info.Args
        ]
    match r with
    | Some result -> result
    | None ->
    // `=`, `compare` and `hash` of a Set or a Map are those of their bindings in key order: the tree has a shape of its own, which two equal collections need not share
    let wArgs =
        match sel with
        | "equals" | "op_Equality" | "equalArrays" | "equalsWith" | "compare" | "compareArrays" | "numberHash" | "safeHash" | "structuralHash" | "arrayHash" | "fastStructuralHash" ->
            wArgs.Value |> List.map (fun w -> collectionBindings ctx eval w |> Option.defaultValue w)
        | _ -> wArgs.Value
    match sel, wArgs, ty with
    // ── lazy values: the front end hands them to its library's `Util` ──
    | "Lazy", factory :: _, _ when isLazyType typ -> LazyValues.create ctx ty factory
    | "lazyFromValue", [ value ], _ when isLazyType typ -> LazyValues.ofValue ty value
    // ── `string` of a list (or an array, which Fable hands the same call): "[1; 2; 3]", each element as `string` gives it ──
    | "seqToString", [ items ], WType.Ref(si, _) when si = StringTypeIdx && not info.Args.IsEmpty
        && (match (List.last info.Args).Type with Fable.Type.List _ -> hasLibrary ctx | _ -> false) ->
        valueToString ctx (List.last info.Args).Type items
    | "seqToString", [ items ], WType.Ref(si, _) when si = StringTypeIdx && not info.Args.IsEmpty ->
        let strRef = WType.Ref(StringTypeIdx, false)
        let lit (text: string) = WExpr.ArrayNewFixed(StringTypeIdx, text |> Seq.map (fun c -> WExpr.Const(WConst.I32(int c))) |> Seq.toList, strRef)
        let concat a b = WExpr.Call(ctx.UseHelper "$strConcat", [ a; b ], strRef)
        concat (concat (lit "[") (strJoin ctx (lit "; ") (stringifyItems ctx (List.last info.Args).Type items))) (lit "]")
    // ── Structural equality: Fable compiles record/DU/tuple `=` as Util.equals/equalArrays ──
    // `a = b` of two objects of a class: the same object (a record, a union or a tuple is compared by its content)
    | ("equals" | "op_Equality" | "equalArrays"), [a; b], WType.I32
        when (match info.Args with x :: _ -> isClassInstance ctx x | [] -> false)
             && (match exprWType a with WType.Ref(idx, _) -> not (ctx.EqualityOverrides.ContainsKey idx) | _ -> true) ->
        WExpr.Compare(WCompareOp.RefEq, a, b)
    | ("equals" | "op_Equality" | "equalArrays"), [a; b], WType.I32
    | "equalsWith", [_; a; b], WType.I32 ->
        structuralEquals ctx a b
    // ── out / byref argument of a mutable local (`d.TryGetValue(k, &v)`): Fable passes `FSharpRef(fun () -> v, fun x -> v <- x)`.
    //    `v` is captured and assigned, so it already lives in a cell (BoxedLocals) — and the cell is the byref ──
    | "FSharpRef", [ _; _ ], _
        when (match info.Args with
              | [ (Fable.Lambda(_, Fable.IdentExpr id, _) | Fable.Delegate(_, Fable.IdentExpr id, _, _)); _ ] -> ctx.BoxedLocals.ContainsKey id.Name
              | _ -> false) ->
        match info.Args with
        | (Fable.Lambda(_, Fable.IdentExpr id, _) | Fable.Delegate(_, Fable.IdentExpr id, _, _)) :: _ ->
            WExpr.LocalGet(id.Name, WType.Ref(getOrAddRefCellType ctx ctx.BoxedLocals[id.Name], false))
        | _ -> WExpr.Nop
    // ── hashing: `hash x` and the Dictionary / HashSet key hash; by the value's WType, whichever Fable helper it came through ──
    | ("numberHash" | "stringHash" | "safeHash" | "structuralHash" | "arrayHash" | "fastStructuralHash" | "bigintHash"), [x], WType.I32 ->
        structuralHash ctx x
    // Unary negation: 0 - x  (covers all int8/int16/int32/uint variants → all map to I32)
    | ("op_UnaryNegation_Int8"    | "op_UnaryNegation_UInt8"
    |  "op_UnaryNegation_Int16"   | "op_UnaryNegation_UInt16"
    |  "op_UnaryNegation_Int32"   | "op_UnaryNegation_UInt32"
    |  "op_UnaryNegation"), [arg], WType.I32 ->
        WExpr.Binary(WBinaryOp.Sub, i32Zero, arg, WType.I32)
    | ("op_UnaryNegation_Int64"   | "op_UnaryNegation"), [arg], WType.I64 ->
        WExpr.Binary(WBinaryOp.Sub, i64Const 0L, arg, WType.I64)
    | ("op_UnaryNegation_Float32"), [arg], WType.F32 ->
        WExpr.Unary(WUnaryOp.Neg, arg, WType.F32)
    | ("op_UnaryNegation_Float64" | "op_UnaryNegation"), [arg], WType.F64 ->
        WExpr.Unary(WUnaryOp.Neg, arg, WType.F64)

    | "round", (x :: _ :: _), _ when (match exprWType x with WType.F64 | WType.F32 -> true | _ -> false) ->
        match roundTo ctx info.Args wArgs with
        | Some rounded -> rounded
        | None -> failwithf "round with %d arguments" wArgs.Length

    // `min` / `max` of what is not a number (strings, tuples, records, unions, options): F#'s definition on the structural ordering, which is what the comparer Fable
    // passes first would call
    | ("min" | "max"), [_comparer; a; b], _ ->
        let t = exprWType a
        wasm {
            let! x = a
            let! y = b
            let first, second = if sel = "min" then x, y else y, x
            return WExpr.If(lessThan ctx t false x y, first, second, t)
        }
    // Math helpers imported from fable-library/Double.js, Util.js etc.
    // Route these through dispatchMathCall so they get proper WasmIR.
    | ("abs" | "min" | "max" | "clamp" | "round" | "sign" | "sqrt" | "floor" | "ceiling" | "ceil" | "trunc" | "truncate" | "nearest" | "isInfinity" | "isPositiveInfinity" | "isNegativeInfinity"), _, _ ->
        // Fable's `sign` library function is int-typed, so it wraps a float argument in a cast to int32; a float
        // must keep its value (sign 0.5 = 1)
        let wArgs =
            match sel, info.Args with
            | "sign", [ Fable.Expr.TypeCast(inner, _) ]
                when (match inner.Type with Fable.Type.Number((NumberKind.Float32 | NumberKind.Float64), _) -> true | _ -> false) ->
                [ eval ctx inner ]
            | _ -> wArgs
        dispatchMathCall importInfo.Selector wArgs ty (info.Args |> List.exists (fun a -> WasmGc.Util.FableQuery.isUnsignedInt a.Type))
    // ---------------------------------------------------
    // Maths
    // Trig / transcendental — software polynomial (no native WASM trig ops).
    // For float32 args: promote to f64, call helper, demote back.
    | "exp", [arg], WType.F32 ->
        WExpr.Unary(WUnaryOp.DemoteF64, WExpr.Call(ctx.UseHelper("$mathExp"), [WExpr.Unary(WUnaryOp.PromoteF32, arg, WType.F64)], WType.F64), WType.F32)
    | "exp", [arg], _ -> WExpr.Call(ctx.UseHelper("$mathExp"), [arg], WType.F64)
    | "log", [arg], WType.F32 ->
        WExpr.Unary(WUnaryOp.DemoteF64, WExpr.Call(ctx.UseHelper("$mathLog"),  [WExpr.Unary(WUnaryOp.PromoteF32, arg, WType.F64)], WType.F64), WType.F32)
    | "log", [arg], _ -> WExpr.Call(ctx.UseHelper("$mathLog"), [arg], WType.F64)
    | "sin", [arg], WType.F32 ->
        WExpr.Unary(WUnaryOp.DemoteF64, WExpr.Call(ctx.UseHelper("$mathSin"),  [WExpr.Unary(WUnaryOp.PromoteF32, arg, WType.F64)], WType.F64), WType.F32)
    | "sin",  [arg], _ -> WExpr.Call(ctx.UseHelper("$mathSin"),  [arg], WType.F64)
    | "cos", [arg], WType.F32 ->
        WExpr.Unary(WUnaryOp.DemoteF64, WExpr.Call(ctx.UseHelper("$mathCos"),  [WExpr.Unary(WUnaryOp.PromoteF32, arg, WType.F64)], WType.F64), WType.F32)
    | "cos",  [arg], _ -> WExpr.Call(ctx.UseHelper("$mathCos"),  [arg], WType.F64)
    | "tan", [arg], WType.F32 ->
        WExpr.Unary(WUnaryOp.DemoteF64, WExpr.Call(ctx.UseHelper("$mathTan"),  [WExpr.Unary(WUnaryOp.PromoteF32, arg, WType.F64)], WType.F64), WType.F32)
    | "tan",  [arg], _ -> WExpr.Call(ctx.UseHelper("$mathTan"),  [arg], WType.F64)
    | "atan2", [y; x], WType.F32 ->
        let yD = WExpr.Unary(WUnaryOp.PromoteF32, y, WType.F64)
        let xD = WExpr.Unary(WUnaryOp.PromoteF32, x, WType.F64)
        WExpr.Unary(WUnaryOp.DemoteF64, WExpr.Call(ctx.UseHelper("$mathAtan2"), [yD; xD], WType.F64), WType.F32)
    | "atan2", [y; x], _ -> WExpr.Call(ctx.UseHelper("$mathAtan2"), [y; x], WType.F64)
    
    // BitOperations: LeadingZeroCount → Math.clz32 (intercepted here); TrailingZeroCount/PopCount come as LibCall
    | "trailingZeroCount", [arg], _ -> bitCount WUnaryOp.Ctz arg
    | "popCount",          [arg], _ -> bitCount WUnaryOp.Popcnt arg
    
    // ── System.Text.Encoding: an encoding is its code page; its two calls are with the instance calls ──
    | ("get_UTF8" | "get_Unicode"), [], _ when importInfo.Path.EndsWith "Encoding.fs" ->
        i32Const (if sel = "get_UTF8" then 65001 else 1200)
    // BitConverter reinterpret-cast helpers (no memory access, pure bit rewriting)
    | "int32BitsToSingle",  [arg], _ -> WExpr.Unary(WUnaryOp.ReinterpretI32ToF32, arg, WType.F32)
    | "singleToInt32Bits",  [arg], _ -> WExpr.Unary(WUnaryOp.ReinterpretF32ToI32, arg, WType.I32)
    | "int64BitsToDouble",  [arg], _ -> WExpr.Unary(WUnaryOp.ReinterpretI64ToF64, arg, WType.F64)
    | "doubleToInt64Bits",  [arg], _ -> WExpr.Unary(WUnaryOp.ReinterpretF64ToI64, arg, WType.I64)
    | "uint32BitsToSingle", [arg], _ -> WExpr.Unary(WUnaryOp.ReinterpretI32ToF32, arg, WType.F32)
    | "singleToUInt32Bits", [arg], _ -> WExpr.Unary(WUnaryOp.ReinterpretF32ToI32, arg, WType.I32)
    // ---------------------------------------------------
    // ── StringBuilder — calls from ./System.Text.fs ───────────────────────────
    | sel, _, _ when sel.StartsWith("StringBuilder_$ctor") ->
        // new StringBuilder() / new StringBuilder(capacity) / new StringBuilder(initialText)
        let sbT = WType.Ref(StringBuilderTypeIdx, false)
        match wArgs, info.Args |> List.tryHead |> Option.map (fun a -> a.Type) with
        | [ text ], Some Fable.Type.String ->
            wasm {
                let! t = text
                return WExpr.Call(ctx.UseHelper("$sbAppend"), [ WExpr.Call(ctx.UseHelper("$sbCreate"), [ add (arrayLen t) (i32Const 16) ], sbT); t ], sbT)
            }
        | [ c ], _ -> WExpr.Call(ctx.UseHelper("$sbCreate"), [ c ], sbT)
        | _ -> WExpr.Call(ctx.UseHelper("$sbCreate"), [ i32Const 16 ], sbT)
    // sb.AppendFormat("x={0}, y={1}", a, b) with a literal format: the literal pieces and the arguments, appended in order
    | sel, sb :: _, _ when sel.StartsWith("StringBuilder__AppendFormat") ->
        let strT = WType.Ref(StringTypeIdx, false)
        let sbT = WType.Ref(StringBuilderTypeIdx, false)
        let append (b: WExpr) (s: WExpr) = WExpr.Call(ctx.UseHelper("$sbAppend"), [b; s], sbT)
        let rec unwrap (e: Fable.Expr) = match e with Fable.Expr.TypeCast(inner, _) -> unwrap inner | _ -> e
        let lit (text: string) = WExpr.ArrayNewFixed(StringTypeIdx, text |> Seq.map (fun c -> i32Const (int c)) |> Seq.toList, strT)
        match info.Args with
        | _ :: Fable.Expr.Value(Fable.ValueKind.StringConstant format, _) :: args ->
            let argText (i: int) =
                match List.tryItem i args |> Option.map unwrap with
                | Some a -> Some(valueToString ctx a.Type (eval ctx a))
                | None -> None
            // pieces: literal text and {n} holes ({{ and }} are the braces themselves)
            let parts = System.Collections.Generic.List<Choice<string, int>>()
            let text = System.Text.StringBuilder()
            let mutable i = 0
            let mutable ok = true
            while ok && i < format.Length do
                match format.[i] with
                | '{' when i + 1 < format.Length && format.[i + 1] = '{' -> text.Append('{') |> ignore; i <- i + 2
                | '}' when i + 1 < format.Length && format.[i + 1] = '}' -> text.Append('}') |> ignore; i <- i + 2
                | '{' ->
                    let close = format.IndexOf('}', i)
                    match (if close > i then System.Int32.TryParse(format.Substring(i + 1, close - i - 1)) else (false, 0)) with
                    | true, n ->
                        if text.Length > 0 then parts.Add(Choice1Of2(text.ToString())); text.Clear() |> ignore
                        parts.Add(Choice2Of2 n)
                        i <- close + 1
                    | _ -> ok <- false
                | c -> text.Append(c) |> ignore; i <- i + 1
            if text.Length > 0 then parts.Add(Choice1Of2(text.ToString()))
            let texts = parts |> Seq.map (function Choice1Of2 t -> Some(lit t) | Choice2Of2 n -> argText n) |> Seq.toList
            if ok && texts |> List.forall Option.isSome then
                texts |> List.fold (fun acc t -> append acc t.Value) sb
            else
                WasmGc.Core.Diagnostics.unsupported ctx.Diagnostics "StringBuilder.AppendFormat with this format"
                    "Use a literal format with {0}, {1}, … holes (no format specifiers), or Append / sprintf."
                WExpr.Nop
        | _ ->
            WasmGc.Core.Diagnostics.unsupported ctx.Diagnostics "StringBuilder.AppendFormat with a format that is not a literal"
                "Use a literal format string, or Append / sprintf."
            WExpr.Nop
    | sel, sb :: value :: _, _ when sel.StartsWith("StringBuilder__Append_") ->
        // sb.Append(x) — returns sb (unit in F# use, but typed as ref $StringBuilder)
        sbAppend ctx sb (sbText ctx (info.Args |> List.tryLast |> Option.map (fun a -> a.Type)) value)
    // sb.AppendLine() / sb.AppendLine(s): the text, then "\n" (what Environment.NewLine is on Linux and in a browser)
    | sel, sb :: rest, _ when sel.StartsWith("StringBuilder__AppendLine") ->
        let newline = WExpr.ArrayNewFixed(StringTypeIdx, [ i32Const 10 ], WType.Ref(StringTypeIdx, false))
        match rest with
        | [] -> sbAppend ctx sb newline
        | value :: _ -> sbAppend ctx (sbAppend ctx sb (sbText ctx (info.Args |> List.tryLast |> Option.map (fun a -> a.Type)) value)) newline
    // sb.Insert(i, x) and sb.Remove(i, n): the tail is taken aside, the text cut at `i`, and what stays is put back
    | sel, [sb; index; value], _ when sel.StartsWith("StringBuilder__Insert_") ->
        let text = sbText ctx (info.Args |> List.tryLast |> Option.map (fun a -> a.Type)) value
        wasm {
            let! b = sb
            let! i = index
            let! t = text
            let length = WExpr.StructGet(b, 1, WType.I32)
            do! WExpr.If(WExpr.Compare(WCompareOp.GtU, i, length), throwOutsideBounds ctx, WExpr.Nop, WType.Void)
            let! tail = sbTail ctx b i
            do! WExpr.StructSet(b, 1, i)
            return sbAppend ctx (sbAppend ctx b t) tail
        }
    | sel, [sb; index; count], _ when sel.StartsWith("StringBuilder__Remove_") ->
        wasm {
            let! b = sb
            let! i = index
            let! n = count
            let length = WExpr.StructGet(b, 1, WType.I32)
            let outside a limit = WExpr.Compare(WCompareOp.GtU, a, limit)
            do! WExpr.If(outside i length, throwOutsideBounds ctx, WExpr.Nop, WType.Void)
            do! WExpr.If(outside n (WExpr.Binary(WBinaryOp.Sub, length, i, WType.I32)), throwOutsideBounds ctx, WExpr.Nop, WType.Void)
            let! tail = sbTail ctx b (WExpr.Binary(WBinaryOp.Add, i, n, WType.I32))
            do! WExpr.StructSet(b, 1, i)
            return sbAppend ctx b tail
        }
    // sb.Replace(old, new), of texts or of characters: replaced in the whole text
    | sel, [sb; oldValue; newValue], _ when sel.StartsWith("StringBuilder__Replace_") ->
        let strT = WType.Ref(StringTypeIdx, false)
        let types = info.Args |> List.map (fun a -> a.Type)
        let text (n: int) (value: WExpr) = sbText ctx (List.tryItem (types.Length - n) types) value
        wasm {
            let! b = sb
            let! was = text 2 oldValue
            let! becomes = text 1 newValue
            let! replaced = WExpr.Call(ctx.UseHelper("$strReplace"), [ WExpr.Call(ctx.UseHelper("$sbToString"), [ b ], strT); was; becomes ], strT)
            do! WExpr.StructSet(b, 1, i32Const 0)
            return sbAppend ctx b replaced
        }
    // `sb.Length <- n`: a shorter text is cut off, a longer one is filled with '\000', as .NET has it
    | sel, [sb; length], _ when sel.StartsWith("StringBuilder__set_Length") ->
        wasm {
            let! b = sb
            let! n = length
            let current = WExpr.StructGet(b, 1, WType.I32)
            do! WExpr.If(WExpr.Compare(WCompareOp.LtS, n, i32Const 0), throwOutsideBounds ctx, WExpr.Nop, WType.Void)
            let zeros = WExpr.ArrayNew(StringTypeIdx, WExpr.Binary(WBinaryOp.Sub, n, current, WType.I32), i32Const 0, WType.Ref(StringTypeIdx, false))
            let! grown = WExpr.If(WExpr.Compare(WCompareOp.GtS, n, current), sbAppend ctx b zeros, b, WType.Ref(StringBuilderTypeIdx, false))
            do! WExpr.StructSet(grown, 1, n)
            return WExpr.Nop
        }
    // `isNull x` / `isNotNull x` of a reference: the base library's RuntimeHelpers.GetHashCode uses it
    | "Operators_IsNull", [x], _ -> WExpr.RefIsNull x
    | "Operators_IsNotNull", [x], _ -> WExpr.Compare(WCompareOp.Eq, WExpr.RefIsNull x, i32Zero)
    | "StringBuilder__Clear", [sb], _ ->
        // sb.Clear() — length back to 0, returns sb
        wasm {
            let! b = sb
            do! WExpr.StructSet(b, 1, i32Const 0)
            return b
        }
    | "StringBuilder__get_Length", [sb], _ ->
        // sb.Length → struct.get field 1 (length)
        WExpr.StructGet(sb, 1, WType.I32)
    | sel, [sb], _ when sel.StartsWith("StringBuilder__ToString") ->
        // sb.ToString() → $sbToString
        WExpr.Call(ctx.UseHelper("$sbToString"), [sb], WType.Ref(StringTypeIdx, false))
    // `sb.[i]`, read and written: the buffer is longer than the text, so the length is what bounds the index (unsigned, so a negative one is out too)
    | sel, (sb :: index :: value), _ when sel.StartsWith "StringBuilder__get_Chars" || sel.StartsWith "StringBuilder__set_Chars" ->
        wasm {
            let! b = sb
            let! i = index
            let buffer = WExpr.StructGet(b, 0, WType.Ref(StringTypeIdx, false))
            let outside = WExpr.Compare(WCompareOp.GeU, i, WExpr.StructGet(b, 1, WType.I32))
            let access, result =
                match value with
                | [ v ] -> WExpr.ArraySet(buffer, i, v), WType.Void
                | _ -> WExpr.ArrayGet(buffer, i, WType.I32), WType.I32
            return WExpr.If(outside, throwOutsideBounds ctx, access, result)
        }
    // String char access: String.getCharAtIndex(str, idx) → array.get $WasmStr
    | "getCharAtIndex", [str; idx], _ ->
        WExpr.ArrayGet(str, idx, WType.I32)
    // s.IndexOf / LastIndexOf / StartsWith / EndsWith (text, StringComparison [, start]): Fable passes (this, text, comparison [, start]) — the comparison
    // before the start index.  Strings are compared by code unit here, so Ordinal and the culture comparisons are one.  The comparison is a constant most of
    // the time but may be any expression, so it is read at run time: StringComparison is 0 CurrentCulture, 1 CurrentCultureIgnoreCase, 2 InvariantCulture,
    // 3 InvariantCultureIgnoreCase, 4 Ordinal, 5 OrdinalIgnoreCase — the ones that ignore case are the odd ones, and compare lowercased copies.
    | ("indexOf" | "lastIndexOf" | "startsWith" | "endsWith" as op), (str :: needle :: comparison :: rest), _
        when wArgs.Length = info.Args.Length + 1 && stringComparisonArg info.Args = Some 1 ->
        let strT = WType.Ref(StringTypeIdx, false)
        wasm {
            let! s = str
            let! n = needle
            let! c = comparison
            let ignoreCase = WExpr.Binary(WBinaryOp.And, c, i32One, WType.I32)
            let fold (e: WExpr) = WExpr.If(ignoreCase, WExpr.Call(ctx.UseHelper "$strToUpper", [ e ], strT), e, strT)
            return searchString ctx op (fold s) (fold n) (List.tryHead rest) |> Option.defaultValue WExpr.Nop
        }
    // String.indexOf(str, needle) → $strIndexOf, startsWith, endsWith
    | ("indexOf" | "startsWith" | "endsWith" as op), [str; needle], _ when (op <> "indexOf" || ty = WType.I32) && (searchString ctx op str needle None).IsSome ->
        (searchString ctx op str needle None).Value
    // s.IndexOfAny(chars [, start [, count]]): what .NET refuses (a start outside the text, a count past its end) throws here too
    | "indexOfAny", (str :: chars :: range), WType.I32 when range.Length <= 2 ->
        wasm {
            let! s = str
            let! set = chars
            let! from = List.tryHead range |> Option.defaultValue i32Zero
            let rest = WExpr.Binary(WBinaryOp.Sub, arrayLen s, from, WType.I32)
            let! count = List.tryItem 1 range |> Option.defaultValue rest
            // a char[] is not a string: the helper takes its characters as one
            let asText = WExpr.Call(ctx.UseHelper "$strFromChars", [ set; i32Const 0; i32Const -1 ], WType.Ref(StringTypeIdx, false))
            let found = WExpr.Call(ctx.UseHelper "$strIndexOfAny", [ s; asText; from; count ], WType.I32)
            // unsigned, so a negative start or count is past the end too
            return
                WExpr.If(WExpr.Compare(WCompareOp.GtU, from, arrayLen s), throwOutsideBounds ctx,
                         WExpr.If(WExpr.Compare(WCompareOp.GtU, count, rest), throwOutsideBounds ctx, found, WType.I32), WType.I32)
        }
    // String.substring(str, start, len) → $strSubstring
    | "substring", [str; start; len], _ ->
        WExpr.Call(ctx.UseHelper("$strSubstring"), [str; start; len], WType.Ref(StringTypeIdx, false))
    | "substring", [str; start], _ ->
        let len = WExpr.Binary(WBinaryOp.Sub, arrayLen str, start, WType.I32)
        WExpr.Call(ctx.UseHelper("$strSubstring"), [str; start; len], WType.Ref(StringTypeIdx, false))
    // ── Char predicates and conversions — delegated to Runtime helpers ──
    // `Char.IsX(c)` and its overload `Char.IsX(s, i)`, which Fable names `isX2`
    | CharFunction helper, [c], WType.I32 -> WExpr.Call(ctx.UseHelper(helper), [c], WType.I32)
    | CharFunctionAt helper, [s; i], WType.I32 when exprWType s <> WType.I32 ->
        WExpr.Call(ctx.UseHelper(helper), [WExpr.ArrayGet(s, i, WType.I32)], WType.I32)
    | "isSurrogatePair", [high; low], WType.I32 when exprWType high = WType.I32 ->
        WExpr.Binary(WBinaryOp.And,
                     WExpr.Call(ctx.UseHelper "$charIsHighSurrogate", [high], WType.I32),
                     WExpr.Call(ctx.UseHelper "$charIsLowSurrogate", [low], WType.I32), WType.I32)
    // String.toLower / toUpper / trim
    | ("toLower" | "toLowerInvariant"), [str], _ ->
        WExpr.Call(ctx.UseHelper("$strToLower"), [str], WType.Ref(StringTypeIdx, false))
    | ("toUpper" | "toUpperInvariant"), [str], _ ->
        WExpr.Call(ctx.UseHelper("$strToUpper"), [str], WType.Ref(StringTypeIdx, false))
    | "trim", [str], _ ->
        WExpr.Call(ctx.UseHelper("$strTrim"), [str], WType.Ref(StringTypeIdx, false))
    | ("trimStart" | "trimLeft"), [str], _ ->
        WExpr.Call(ctx.UseHelper("$strTrimStart"), [str], WType.Ref(StringTypeIdx, false))
    | ("trimEnd" | "trimRight"), [str], _ ->
        WExpr.Call(ctx.UseHelper("$strTrimEnd"), [str], WType.Ref(StringTypeIdx, false))
    // s.Trim('x'), s.TrimStart('x'), s.TrimEnd('x'): one character to strip
    | "trim", [str; ch], _ when exprWType ch = WType.I32 ->
        WExpr.Call(ctx.UseHelper("$strTrimChar"), [str; ch], WType.Ref(StringTypeIdx, false))
    | ("trimStart" | "trimLeft"), [str; ch], _ when exprWType ch = WType.I32 ->
        WExpr.Call(ctx.UseHelper("$strTrimStartChar"), [str; ch], WType.Ref(StringTypeIdx, false))
    | ("trimEnd" | "trimRight"), [str; ch], _ when exprWType ch = WType.I32 ->
        WExpr.Call(ctx.UseHelper("$strTrimEndChar"), [str; ch], WType.Ref(StringTypeIdx, false))
    // s.Trim('a', 'b'), s.TrimStart(chars), s.TrimEnd(chars): a set of characters, as the char[] of the `params` parameter
    | ("trim" | "trimStart" | "trimLeft" | "trimEnd" | "trimRight" as side), [str; set], _
        when (match exprWType set with WType.Ref(idx, _) -> idx = getOrAddArrayType ctx WType.I32 | _ -> false) ->
        let strRef = WType.Ref(StringTypeIdx, false)
        let chars = WExpr.Call(ctx.UseHelper("$strFromChars"), [set; i32Const 0; i32Const -1], strRef)
        let atStart = i32Const (if side = "trimEnd" || side = "trimRight" then 0 else 1)
        let atEnd = i32Const (if side = "trimStart" || side = "trimLeft" then 0 else 1)
        WExpr.Call(ctx.UseHelper("$strTrimSet"), [str; chars; atStart; atEnd], strRef)
    // String.contains(str, needle) → $strIndexOf >= 0
    | "contains", [str; needle], _ ->
        WExpr.Compare(WCompareOp.GeS, WExpr.Call(ctx.UseHelper("$strIndexOf"), [str; needle], WType.I32), i32Zero)
    // String.IsNullOrEmpty(str) → array.len = 0 (our strings are never null in WasmGC)
    | "isNullOrEmpty", [str], _ ->
        WExpr.Compare(WCompareOp.Eq, arrayLen(str), i32Zero)
    // String.IsNullOrWhiteSpace(str) → trim then check length = 0
    | "isNullOrWhiteSpace", [str], _ ->
        WExpr.Compare(WCompareOp.Eq,
            arrayLen(WExpr.Call(ctx.UseHelper("$strTrim"), [str], WType.Ref(StringTypeIdx, false))),
            i32Zero)
    // `compare` on tuples: Fable passes them to Util.compareArrays; they are structs here, so use the structural ordering
    | "compareArrays", [a; b], WType.I32 when isStructuralRef (exprWType a) ->
        compareValues ctx (exprWType a) a b
    // String.compare(a, b) / String.Compare(a, b) → $strCompare → i32 (-1 | 0 | 1)
    // Also handles generic "compare" calls with non-string args (e.g. int64 via Long module)
    | ("compare" | "compareOrdinal" | "compareCurrentCulture"), [a; b], WType.I32 ->
        let argTy = exprWType a
        match argTy with
        | WType.Ref(si, _) when si = StringTypeIdx ->
            WExpr.Call(ctx.UseHelper("$strCompare"), [a; b], WType.I32)
        | WType.I32 | WType.I64 when info.Args |> List.exists (fun x -> WasmGc.Util.FableQuery.isUnsignedInt x.Type) ->
            numericCompareBy true a b argTy
        | _ ->
            // Numeric compare → -1 / 0 / 1 (floats: F# ordering, NaN lowest)
            compareValues ctx argTy a b
    // String.Compare(a, b, comparison) and String.Compare(a, b, ignoreCase): the odd StringComparison values ignore case and so does a `true`, so one test reads both at run time (the argument
    // may be any expression).  What ignores case is compared by upper-cased copies, as .NET's OrdinalIgnoreCase does: the punctuation between 'Z' and 'a' (`_`, `[`) sorts after the letters.
    | "compare", [ a; b; comparison ], WType.I32 when (match exprWType a with WType.Ref(si, _) -> si = StringTypeIdx | _ -> false) ->
        let strT = WType.Ref(StringTypeIdx, false)
        wasm {
            let! x = a
            let! y = b
            let! c = comparison
            let ignoreCase = WExpr.Binary(WBinaryOp.And, c, i32One, WType.I32)
            let fold (e: WExpr) = WExpr.If(ignoreCase, WExpr.Call(ctx.UseHelper "$strToUpper", [ e ], strT), e, strT)
            return WExpr.Call(ctx.UseHelper "$strCompare", [ fold x; fold y ], WType.I32)
        }
    // comparePrimitives(a, b) — Fable's generic primitive compare (Util.fs import).
    // Result: -1 / 0 / 1.  Dispatches on runtime arg type.
    | "comparePrimitives", [a; b], WType.I32 ->
        let argTy = exprWType a
        match argTy with
        | WType.Ref(si, _) when si = StringTypeIdx ->
            WExpr.Call(ctx.UseHelper("$strCompare"), [a; b], WType.I32)
        | WType.I32 | WType.I64 when info.Args |> List.exists (fun x -> WasmGc.Util.FableQuery.isUnsignedInt x.Type) ->
            numericCompareBy true a b argTy
        | _ ->
            compareValues ctx argTy a b
    // toString for numbers (via LibCall path)
    | "toString", [arg], _ -> valueToString ctx (match info.Args with a :: _ -> a.Type | [] -> Fable.Type.Any) arg
    // int32ToString / int64ToString (Util module LibCall path)
    | "int32ToString", [arg], _ ->
        WExpr.Call(ctx.UseHelper("$intToStr"), [arg], WType.Ref(StringTypeIdx, false))
    | "int64ToString", [arg], _ -> int64ToString ctx arg false
    | "uint64ToString", [arg], _ -> int64ToString ctx arg true
    // String.padLeft / padRight
    | ("padLeft" | "padRight" as side), str :: width :: fill, _ ->
        padString ctx str width (List.tryHead fill) (side = "padLeft")
    // String.replace (all occurrences)
    | "replace", [str; oldSub; newSub], _ ->
        WExpr.Call(ctx.UseHelper("$strReplace"), [str; charAsText oldSub; charAsText newSub], WType.Ref(StringTypeIdx, false))
    // `s.Split(…)` in the forms .NET has: the separators as the array they are, a count and the options (one literal separator alone is `split` of the instance, below)
    | "split", str :: rest, _ when importStem = "String" ->
        let exprs = Option.toList info.ThisArg @ info.Args |> List.tail
        splitString ctx str (List.zip exprs rest)
    // ── printf-style format strings: "interpolate" (printfn/%d/%s/%f) ─────────
    // Fable emits: LibCall(String, "interpolate", [StringConst fmt; NewArray(ArrayValues vals)])
    // We intercept info.Args (raw Fable AST) before transformation to parse the format.
    // Handles %d %i %s %f %g %e %b %o %x specifiers.
    | "interpolate", _, _ ->
        let strRef = WType.Ref(StringTypeIdx, false)
        let emitLit (s: string) =
            WExpr.ArrayNewFixed(StringTypeIdx,
                s |> Seq.map (fun c -> WExpr.Const(WConst.I32(int c))) |> Seq.toList, strRef)
        // Extract raw Fable args (before transformation) to get format string + value exprs
        let fmtStrOpt, valExprs =
            match info.Args with
            | Fable.Expr.Value(Fable.ValueKind.StringConstant fmt, _)
                :: Fable.Expr.Value(Fable.ValueKind.NewArray(Fable.NewArrayKind.ArrayValues vals, _, _), _) :: _ ->
                Some fmt, vals
            | Fable.Expr.Value(Fable.ValueKind.StringConstant fmt, _) :: _ ->
                Some fmt, []
            | _ -> None, []
        match fmtStrOpt with
        | None ->
            eprintfn "[WasmGc] interpolate: unexpected arg shape — falling back to Nop"
            WExpr.Nop
        | Some fmt ->
            let parts, specs = parseFormatSpecs (holeFormats fmt)
            let nSpecs = List.length specs
            let holeParts =
                [ for k in 0 .. nSpecs - 1 do
                    yield emitLit parts.[k]
                    if k < valExprs.Length then
                        yield formatField ctx specs.[k] (unboxed valExprs.[k]).Type (eval ctx (unboxed valExprs.[k])) ]
            let lastPart = if List.isEmpty parts then "" else List.last parts
            let segments = holeParts @ [emitLit lastPart]
            match segments with
            | [] -> emitLit ""
            | [single] -> single
            | head :: tail ->
                tail |> List.fold (fun acc s ->
                    WExpr.Call(ctx.UseHelper("$strConcat"), [acc; s], strRef)) head
    // toText: the result of sprintf — already a string, just pass it through
    | "toText", [str], _ -> str
    // toFail: `failwithf "text"` with no hole to fill — the string is the message
    | "toFail", [str], _ -> FSharpCoreReplacements.throwMessage ctx str
    // printf(str) — process %% → % in format string, pass through
    | "printf", [str], _ ->
        match info.Args with
        | Fable.Expr.Value(Fable.ValueKind.StringConstant fmt, _) :: _ when fmt.Contains("%%") ->
            let strRef = WType.Ref(StringTypeIdx, false)
            let processed = fmt.Replace("%%", "%")
            WExpr.ArrayNewFixed(StringTypeIdx,
                processed |> Seq.map (fun c -> WExpr.Const(WConst.I32(int c))) |> Seq.toList, strRef)
        | _ -> str
    | "printf", (str :: _), _ -> str  // with format holes, best-effort pass-through
    | "toConsoleError", [str], _ ->
        WExpr.Call("consolePrint", [str], WType.Void)
    // String concat: fold any N strings via $strConcat
    // hasSpread=true causes Fable to wrap args into ArrayNewFixed; handle both forms.
    | "concat", [WExpr.ArrayNewFixed(_, items, _)], _ ->
        let strRef = WType.Ref(StringTypeIdx, false)
        let foldConcat ss =
            match ss with
            | [] -> WExpr.ArrayNewFixed(StringTypeIdx, [], strRef)
            | [s] -> s
            | h :: t -> t |> List.fold (fun acc s -> WExpr.Call(ctx.UseHelper("$strConcat"), [acc; s], strRef)) h
        foldConcat items
    | "concat", args, _ when not (List.isEmpty args) ->
        let strRef = WType.Ref(StringTypeIdx, false)
        match args with
        | [s] -> s
        | h :: t -> t |> List.fold (fun acc s -> WExpr.Call(ctx.UseHelper("$strConcat"), [acc; s], strRef)) h
        | [] -> WExpr.ArrayNewFixed(StringTypeIdx, [], strRef)
    // ── BigInt/Int64 conversion helpers ─────────────────────────────────────
    // In WasmGC, I64 is native, so BigInt intermediaries become no-ops or simple converts.
    // fromInt32(x : I32) → I64   →  i64.extend_i32_s
    | "fromInt32", [arg], WType.I64 ->
        WExpr.Unary(WUnaryOp.ExtendI32S, arg, WType.I64)
    // toInt64_unchecked(x : I64) → I64  → passthrough (BigInt→I64 already done by mapType)
    | "toInt64_unchecked", [arg], WType.I64 ->
        arg
    // toInt32_unchecked(x : I64) → I32  → i32.wrap_i64
    | "toInt32_unchecked", [arg], WType.I32 ->
        WExpr.Unary(WUnaryOp.WrapI64, arg, WType.I32)
    // BigInt op_Addition / op_Subtraction / op_Multiply for I64
    | "op_Addition", [a; b], WType.I64 ->
        WExpr.Binary(WBinaryOp.Add, a, b, WType.I64)
    | "op_Subtraction", [a; b], WType.I64 ->
        WExpr.Binary(WBinaryOp.Sub, a, b, WType.I64)
    | "op_Multiply", [a; b], WType.I64 ->
        WExpr.Binary(WBinaryOp.Mul, a, b, WType.I64)
    // ── FSharpRef constructor: FSharpRef(initVal) → StructNew of mutable 1-field box ──
    | "FSharpRef", [initVal], _ ->
        let innerWType = exprWType initVal
        let refTypeIdx = getOrAddRefCellType ctx innerWType
        WExpr.StructNew(refTypeIdx, [initVal], WType.Ref(refTypeIdx, false))
    // ── Unchecked.defaultof<'T> — zero-like value for type T ──────────────────────
    | "defaultOf", [], _ -> FSharpCoreReplacements.tryHandleDefaultOf ctx [] ty |> Option.defaultValue WExpr.Nop
    // ── IDisposable.Dispose: `use`, an explicit `x.Dispose()`, a builder's `Using` — Fable calls them all `disposeSafe` ─────
    | "disposeSafe", [wObj], _ ->
        disposeCall ctx wObj
    // ── Seq.empty → null list ────────────────────────────────────────────────────────
    | "empty", [], _ ->
        WExpr.Const(WConst.Null ty)
    // ── Seq.singleton(x) → single-element list Cons(x, null) ──────────────────────────
    | "singleton", [elem], _ ->
        // TODO: Implement via ctx.ListRegistry like ListOps.fs does
        // For now: stub with Nop to unblock wasmecto
        WExpr.Nop
    // ── Object.GetHashCode without a structural hash of its own: values by value, references 0 ──
    | "identityHash", [x], WType.I32 ->
        identityHash ctx x
    // ── toConsole (printfn final stage): calls $consolePrint(str) ─────────────
    // Emits a call to the JS-imported $consolePrint function.
    // String.toConsole is called with the final formatted string.
    | "toConsole", [str], _ ->
        WExpr.Call("consolePrint", [str], WType.Void)
    // String.join(sep, items) → $strJoin — Fable emits LibCall(String, "join", [sep; items]); items of any element type
    | "join", sep :: rest, WType.Ref(si, _) when si = StringTypeIdx ->
        let strArrTypeIdx = getOrAddArrayType ctx (WType.Ref(StringTypeIdx, false))
        let arrRef = WType.Ref(strArrTypeIdx, false)
        match rest with
        | [arrExpr] -> strJoin ctx sep (stringifyItems ctx (List.last info.Args).Type arrExpr)
        | _ ->
            // joinWithIndices or other overload — not yet supported, emit Nop
            eprintfn "[WasmGc] WARNING: unhandled String.join variant with %d args" rest.Length
            WExpr.Nop
    // String.join with no sep (sep = "")
    | "join", [arrExpr], _ ->
        let strRef = WType.Ref(StringTypeIdx, false)
        let emptyStr = WExpr.ArrayNewFixed(StringTypeIdx, [], strRef)
        strJoin ctx emptyStr (stringifyItems ctx (List.last info.Args).Type arrExpr)
    // ── downcast: runtime-safe cast used in `:? T as e` pattern bindings ──────
    // Fable emits `Call(Import("downcast","./Util.fs"), [obj])` when narrowing
    // an anyref/base-type catch variable to a concrete exception/DU type.
    // We emit ref.cast to the target struct type (inferred from the return type).
    | "downcast", [arg], WType.Ref(typeIdx, _) -> VT.castTo ctx typeIdx arg
    | "downcast", [arg], _ ->
        // ty was computed via mapTypeKnown from the call's Fable return type.
        // If it resolved to a non-struct type (e.g. I32 for unregistered DeclaredType),
        // pass through the argument unchanged — the caller will handle the type mismatch.
        arg
        
    // TODO: Wasm Memory was handled before in fallback branch below. Check if this is working here
    // Wasm Memory
    | "i32.load", [addr], _ when path = "wasm:memory" ->
        ctx.HasLinearMemory := true
        WExpr.MemLoad(WMemKind.I32, 0, addr)

    // Fallback: if the selector names a function compiled from a library
    // file earlier in this project (in ctx.KnownFuncs), emit a direct call.
    // This handles same-project cross-file calls (e.g. Map.add → Map_add).
    | _, _, _ ->
        let selector = importInfo.Selector
        // a generic function of ANOTHER file (`onClick<'msg>` called from the app): the call site knows the type
        // arguments, so it gets its own specialised copy instead of the unresolved (i32-typed) original
        // (library functions are resolved by module-qualified name below; their short names are not unique)
        // (a function of a file of a referenced PROJECT or of a PACKAGE is also known by its file's name, but is specialised like any other:
        // a generic module value such as `Cmd.none` is a global, and only its specialisation is something a call can name)
        let isLibraryFunc =
            isCoreLibraryPath ctx importInfo.Path
            && not (isPackageFile ctx.Compiler (resolveImportPath ctx importInfo.Path))
            && Map.containsKey (FileKeys.keyOfImport ctx importInfo.Path, selector) ctx.KnownFuncsByPath
        // a member or constructor of a generic CLASS (`Queue$1__Enqueue_…`, `Queue$1_$ctor`) is instantiated even when it
        // lives in the core library: its name is the class's, there is no plain-name collision to fear
        let isClassMember = selector.Contains "$"
        // the collection modules name their functions alike (`mapFoldBack` of List, Array and Seq): a call of one is its own file's function or none, never a
        // function of the same name from another file
        let isNamesake =
            let stem = FileKeys.keyOfImport ctx importInfo.Path
            isCoreLibraryPath ctx importInfo.Path && collectionModules.Contains stem && not (isClassMember || selector.Contains "__")
            && not (ctx.GenericDeclsByFile.ContainsKey((stem, selector)))
        match (if isNamesake || (isLibraryFunc && not isClassMember) then None else trySpecializeCall ctx eval selector (Some (resolveImportPath ctx importInfo.Path)) info typ) with
        | Some specialised -> specialised
        | None ->
        // Use the import path to find the module-qualified function name.
        // importInfo.Path = e.g. "../core/FSharp.Wasm.Core/Collections/Map.fs" → stem = "Map"
        let stem = FileKeys.keyOfImport ctx importInfo.Path
        let actualName =
            match Map.tryFind (stem, selector) ctx.KnownFuncsByPath with
            | Some qualName -> qualName
            | None -> selector  // fallback to short name (handles non-library or unknown)
        // a core-library import is resolved through its own (file, name) entry only: the plain name is the namespace of
        // the program's functions, and a program function called `append` must not capture `List.append`
        let isLibraryImport = isCoreLibraryPath ctx importInfo.Path
        let knownEntry =
            if isLibraryImport && not (Map.containsKey (stem, selector) ctx.KnownFuncsByPath) then None
            else Map.tryFind actualName ctx.KnownFuncs
        match knownEntry with
        | Some (_, retTy) ->
            // Use the actual compiled return type (retTy) rather than the Fable-annotated
            // type (ty). This is critical for generic collection types like Map<int,int>
            // whose Fable type maps to I32 (unknown DeclaredType) but whose WasmGC
            // return type is Ref(MapBaseTypeIdx, false). Using the wrong type here causes
            // local variables to be typed incorrectly, breaking downstream lookups.
            let effectiveTy = if retTy = WType.Void then ty else retTy
            WExpr.Call(actualName, wArgs, effectiveTy)
        | None ->
        // ── wasm:memory intrinsics — lower to WASM linear memory instructions ─────
        // Functions declared as [<Import("f32.store","wasm:memory")>] are lowered here
        // instead of emitting a JS import. The module must declare a linear memory section.
        let path = importInfo.Path
        if path = "wasm:memory" then
            ctx.HasLinearMemory := true   // mark module as needing (memory 1)
            match selector, wArgs with
            | "i32.store8",   [addr; v]  -> WExpr.MemStore(WMemKind.Byte, 0, addr, v)
            | "i32.store",    [addr; v]  -> WExpr.MemStore(WMemKind.I32,  0, addr, v)
            | "i64.store",    [addr; v]  -> WExpr.MemStore(WMemKind.I64,  0, addr, v)
            | "f32.store",    [addr; v]  -> WExpr.MemStore(WMemKind.F32,  0, addr, v)
            | "f64.store",    [addr; v]  -> WExpr.MemStore(WMemKind.F64,  0, addr, v)
            | "i32.load8_u",  [addr]     -> WExpr.MemLoad(WMemKind.Byte, 0, addr)
            | "i32.load",     [addr]     -> WExpr.MemLoad(WMemKind.I32,  0, addr)
            | "i64.load",     [addr]     -> WExpr.MemLoad(WMemKind.I64,  0, addr)
            | "f32.load",     [addr]     -> WExpr.MemLoad(WMemKind.F32,  0, addr)
            | "f64.load",     [addr]     -> WExpr.MemLoad(WMemKind.F64,  0, addr)
            | "memory.size",  []         -> WExpr.MemorySize
            | "memory.grow",  [pages]    -> WExpr.MemoryGrow pages
            | unknown, _ ->
                eprintfn "[WasmGc] WARNING: unknown wasm:memory intrinsic '%s'" unknown
                WExpr.Nop
        else
        // Try stdlib import replacements before giving up
        match FSharpCoreReplacements.tryHandleStdlibImport ctx selector wArgs ty with
        | Some result -> result
        | None ->
            WasmGc.Core.Diagnostics.unhandledImport ctx.Diagnostics selector path ctx.CurrentFunc
            WExpr.Nop

    // TODO: already handled above in the more specific match arm for wasm:memory imports, but we need to check if there are any other cases that might be missed by the current patterns.
    // | _ ->
    //     eprintfn "[WasmGc] WARNING: unhandled import call '%s' from '%s'" sel path
    //     WExpr.Nop

// ─────────────────────────────────────────────────────────────────
// Call translation
// ─────────────────────────────────────────────────────────────────

/// What a callee is, in a line: `member 'ContainsKey' of Dictionary` rather than the AST dumped with %A (which the
/// diagnostic cuts off before the member's name).
let private describeCallee (callee: Expr) : string =
    let typeName (t: Fable.Type) =
        match t with
        | Fable.Type.DeclaredType(e, _) -> e.FullName
        | Fable.Type.Array(elem, kind) -> sprintf "%A array of %A" kind elem
        | Fable.Type.List _ -> "list"
        | Fable.Type.Option _ -> "option"
        | Fable.Type.String -> "string"
        | Fable.Type.Tuple _ -> "tuple"
        | Fable.Type.LambdaType _ | Fable.Type.DelegateType _ -> "function"
        | other -> (sprintf "%A" other).Replace("\n", " ").Replace("  ", " ")
    match callee with
    | Fable.Expr.Get(target, Fable.GetKind.FieldGet fi, _, _) -> sprintf "member '%s' of %s" fi.Name (typeName target.Type)
    | Fable.Expr.Get(target, Fable.GetKind.ExprGet _, _, _) -> sprintf "indexed value of %s" (typeName target.Type)
    | Fable.Expr.Get(target, kind, _, _) -> sprintf "%A of %s" kind (typeName target.Type)
    | Fable.Expr.IdentExpr i -> sprintf "value '%s' of %s" i.Name (typeName i.Type)
    | other -> (sprintf "%A" other).Replace("\n", " ").Replace("  ", " ")

/// A member call on an array receiver: a ResizeArray's members first (ToArray, Sort, Insert, RemoveAt, …), then the
/// native array methods.
let private tryArrayMember (eval: Ctx -> Expr -> WExpr) (ctx: Ctx) (name: string) (receiver: Expr) (args: Expr list) (typ: Type) : WExpr option =
    ResizeArrayOps.tryInstance eval ctx name receiver args
    |> Option.orElseWith (fun () -> tryArrayInstanceCall eval ctx name receiver args typ)

/// Call through a computed callee — a record/class field holding a closure, the result of another
/// call, … Function-typed callees are applied as closures (same path as a closure-typed local);
/// anything else is a compiler gap: it is reported (WGC009) instead of emitting an ill-typed `call_ref`.
let private indirectCall
        (ctx: Ctx)
        (eval: Ctx -> Expr -> WExpr)
        (callee: Expr)
        (info: CallInfo)
        (wArgs: WExpr list)
        (ty: WType)
        : WExpr =
    let wCallee = eval ctx callee

    let isClosure =
        match callee.Type, exprWType wCallee with
        | (Fable.Type.LambdaType _ | Fable.Type.DelegateType _), _ -> true
        | _, WType.Ref(idx, _) -> idx = AnyFnTypeIdx
        | _ -> false

    if isClosure then
        ClosureBuilder.applyClosure ctx callee.Type wCallee (info.Args |> List.map (fun a -> a.Type)) wArgs ty
    else
        WasmGc.Core.Diagnostics.unhandledCallee ctx.Diagnostics (describeCallee callee) ctx.CurrentFunc callee.Range
        WExpr.Nop

/// Main-Dispatcher for all C
// ── Builder/Locals.fs (~line 61) — FS0026 rule never matched ─────────────
// Same issue.  The Locals.fs collectLocals has a catch-all that shadows a
// specific case below it.  Find the duplicate and remove the shadowed arm.

let private transformCallCore
    (ctx: Ctx)
    (eval: Ctx -> Expr -> WExpr)
    (callee: Expr)
    (info: CallInfo)
    (typ: Type) : WExpr =

    // TODO: for better diagnostics, we could match on the callee expression and print more info about it here
    // eprintfn "[WasmGc] Call callee=%A in func=%A" callee ctx.CurrentFunc
    let ty = mapTypeKnown ctx typ
    // Translated when something first asks, and then once: an inliner or the instantiation of a generic translates the arguments (a lambda's body) itself,
    // and a translation made here as well doubles the work at every level of nesting (`a @ b @ …`, a `List.collect` inside a `List.collect`)
    let wArgs =
        lazy
            (let evaluated = info.Args |> List.map (eval ctx)
             // an array passed where the signature says `seq<'T>` (F# coerces silently) becomes the list a seq is
             if info.SignatureArgTypes.Length = evaluated.Length then
                 List.zip3 info.SignatureArgTypes (info.Args |> List.map (fun a -> a.Type)) evaluated
                 |> List.map (fun (declared, actual, w) -> if isSeqType declared then coerceToSeq ctx actual w else w)
             else evaluated)

    // ── Interface vtable dispatch ─────────────────────────────────────────────
    // Detect `iface.Method(args)` where the receiver is a known vtable-boxed interface.
    // MemberRef points to the interface's own method declaration; thisArg is the box.
    let ifaceDispatch =
        match info.MemberRef, info.ThisArg with
        | Some(MemberRef(ifaceEntityRef, ifaceMemberInfo)), Some thisArg ->
            // a generic interface is registered per instantiation: the receiver's type says which one
            let ifaceName =
                match thisArg.Type with
                | Fable.Type.DeclaredType(r, args) when r.FullName = ifaceEntityRef.FullName -> interfaceKeyOf ctx r args
                | _ -> ifaceEntityRef.FullName
            match ctx.VTableRegistry.TryGetValue(ifaceName) with
            | true, (vtableTypeIdx, boxTypeIdx, funcTypeIndices, methodNames) ->
                let methodName = ifaceMemberInfo.CompiledName
                match methodNames |> List.tryFindIndex (fun n -> n = methodName) with
                | Some methodIdx ->
                    let boxExpr = eval ctx thisArg
                    let wArgsFilt  = wArgs.Value |> List.filter (fun a -> exprWType a <> WType.Void)
                    Some (VT.emitCallVirtual ifaceName vtableTypeIdx boxTypeIdx funcTypeIndices methodIdx boxExpr wArgsFilt ty)
                | None -> None
            | false, _ -> None
        | _ -> None

    // `e.Message` where the static type is the exception that overrides it: the override has filled the field when the exception was made
    let messageRead =
        match info.MemberRef with
        | Some(MemberRef(owner, memberInfo))
            when memberInfo.CompiledName = "get_Message" && (owner.FullName = Net.Exception || (messageOverride ctx owner.FullName).IsSome) ->
            // (the field of a class is stored nullable and read back as declared)
            let read (target: Expr) (idx: int) =
                let stored = WExpr.StructGet(WExpr.Cast(eval ctx target, WType.Ref(idx, false)), 0, WType.Ref(StringTypeIdx, true))
                WExpr.Cast(stored, WType.Ref(StringTypeIdx, false))
            Option.map2 read
                // (the object is the `this` of the call, or the receiver of the member that is applied to nothing)
                (info.ThisArg |> Option.orElse (match callee with Get(receiver, _, _, _) -> Some receiver | _ -> None))
                (Map.tryFind Net.Exception ctx.TypeRegistry)
        | _ -> None

    match messageRead |> Option.orElse ifaceDispatch with
    | Some result -> result
    | None ->
        match callee with
        // `String(x)`: what Fable emits for `x.ToString()` on a float / bool / …
        | IdentExpr { Name = "String" } when info.Args.Length = 1 ->
            valueToString ctx info.Args.Head.Type wArgs.Value.Head
        | IdentExpr ident ->
            // A local variable typed as a closure (ref $AnyFn) is a higher-order call: ClosureApply, not a direct Call.
            // It comes first: a local `add` or `append` shadows a module function of the same name, and the generic
            // function registry is keyed by the short name, so specialization would otherwise take the local's call.
            match Map.tryFind ident.Name ctx.Locals with
            | Some(WType.Ref(idx, _)) when idx = AnyFnTypeIdx ->
                // Self-parameter convention (Sprint 25b): prepend ref $AnyFn as first param.
                let wClosure = WExpr.LocalGet(ident.Name, WType.Ref(AnyFnTypeIdx, false))
                // Func type from the callee's declared type (see ClosureBuilder.applyClosure);
                // the ClosureBase is created on demand so closureTypeIdx is never 0.
                ClosureBuilder.applyClosure ctx ident.Type wClosure (info.Args |> List.map (fun a -> a.Type)) wArgs.Value ty
            | _ ->
            // the default of a struct of this file, written as a call of its name (see structDefault)
            match structDefault ctx ident.Name info typ wArgs with
            | Some zero -> zero
            | None ->
            // Sprint 5: demand-driven generic specialization.
            match trySpecializeCall ctx eval ident.Name (Some ctx.Compiler.CurrentFile) info typ with
            | Some specialized -> specialized
            | None ->
                // Direct function call (non-generic or unregistered generic).  An instance member called on an
                // expression (`Counter(5).Next()`) carries its receiver in `ThisArg`; the function takes it first.
                let actualName = ctx.FuncNameAlias |> Map.tryFind ident.Name |> Option.defaultValue ident.Name
                let receiver = match info.ThisArg with Some t -> [ eval ctx t ] | None -> []
                WExpr.Call(actualName, receiver @ wArgs.Value, ty)

        | Import(importInfo, _, _) ->
            // For string instance methods (IndexOf, Substring, etc.), Fable puts the
            // receiver in info.ThisArg rather than info.Args. Prepend it so our dispatch
            // patterns see [receiver; arg1; ...] like module-level functions do.
            let fullWArgs =
                lazy
                    (let args = wArgs.Value
                     match info.ThisArg with
                     | Some t -> eval ctx t :: args
                     | None -> args)
            dispatchImportCall ctx eval importInfo info typ fullWArgs

        // ── console.log/info/warn/error/debug ────────────────────────────────────
        // Fable's `printfn "literal"` shortcut (no format arguments) is `console.log(str)`.
        // Formatted printfn goes through String.toConsole → $consolePrint; route this one the same way.
        | Fable.Expr.Get(Fable.Expr.IdentExpr { Name = "console" }, GetKind.FieldGet fi, _, _)
            when (match fi.Name with
                  | "log" | "info" | "warn" | "error" | "debug" -> true
                  | _ -> false) ->
            match wArgs.Value with
            | [ str ] when (match exprWType str with
                            | WType.Ref(si, _) -> si = StringTypeIdx
                            | _ -> false) ->
                WExpr.Call("consolePrint", [ str ], WType.Void)
            | _ -> indirectCall ctx eval callee info wArgs.Value ty
        // ── `x.Equals y`, `x.GetHashCode()`, `x.ToString()` of a type that overrides it: the override ───────────
        | Fable.Expr.Get(recv, GetKind.FieldGet fi, _, _)
            when (fi.Name = "Equals" || fi.Name = "GetHashCode" || fi.Name = "ToString")
                 && (match recv.Type with
                     | Fable.Type.DeclaredType(e, _) -> ctx.Functions.Exists(fun f -> f.Name = e.FullName + "_" + fi.Name)
                     | _ -> false) ->
            let (Fable.Type.DeclaredType(e, _)) = recv.Type
            let fn = ctx.Functions |> Seq.findBack (fun f -> f.Name = e.FullName + "_" + fi.Name)
            WExpr.Call(fn.Name, eval ctx recv :: wArgs.Value, fn.Result)
        // ── `a.Equals b` of two Sets or two Maps (what `=` is for them): their bindings are equal ───────────────
        | Fable.Expr.Get(a, GetKind.FieldGet fi, _, _)
            when fi.Name = "Equals" && info.Args.Length = 1
                 && (match a.Type with Type.DeclaredType(e, _) -> libraryTypeName e.FullName <> e.FullName | _ -> false) ->
            match collectionBindings ctx eval (eval ctx a), collectionBindings ctx eval (eval ctx info.Args.Head) with
            | Some left, Some right -> structuralEquals ctx left right
            | _ -> indirectCall ctx eval callee info wArgs.Value ty
        // ── Encoding.GetBytes(string) / GetString(bytes) / GetString(bytes, index, count) ──
        // the instance is the code page (see `get_UTF8` above), so an encoding kept in a value works as the property does
        | Fable.Expr.Get(encoding, GetKind.FieldGet fi, _, _)
            when (fi.Name = "getBytes" || fi.Name = "getString")
                 && (match encoding.Type with
                     | Fable.Type.DeclaredType(entRef, _) -> entRef.FullName = "System.Text.Encoding"
                     | _ -> false) ->
            let byCodePage (utf8: string) (utf16: string) (args: WExpr list) (result: WType) =
                WExpr.If(
                    WExpr.Compare(WCompareOp.Eq, eval ctx encoding, i32Const 1200),
                    WExpr.Call(ctx.UseHelper utf16, args, result),
                    WExpr.Call(ctx.UseHelper utf8, args, result), result)
            let text = WType.Ref(StringTypeIdx, false)
            match fi.Name, info.Args |> List.map (fun a -> a.Type), wArgs.Value with
            | "getBytes", [ Fable.Type.String ], [ s ] ->
                byCodePage "$utf8Encode" "$utf16Encode" wArgs.Value (mapTypeKnown ctx (Fable.Type.Array(Fable.Type.Number(NumberKind.UInt8, NumberInfo.Empty), ArrayKind.MutableArray)))
            | "getString", [ _ ], [ bytes ] ->
                let name = freshName ()
                let held = WExpr.LocalGet(name, exprWType bytes)
                WExpr.Let(name, bytes, byCodePage "$utf8Decode" "$utf16Decode" [ held; i32Const 0; WExpr.ArrayLen held ] text)
            | "getString", [ _; _; _ ], _ -> byCodePage "$utf8Decode" "$utf16Decode" wArgs.Value text
            | _ ->
                WasmGc.Core.Diagnostics.unsupported ctx.Diagnostics ("Encoding." + fi.Name + " with these arguments (a string, or a byte[] with an optional range, is what there is)")
                WExpr.Nop
        // ── StringBuilder.ToString() ─────────────────────────────────────────────
        // Fable's generic Object.ToString replacement yields `sb.toString()` (a FieldGet callee on
        // the instance), not the `StringBuilder__ToString` import handled in dispatchImportCall.
        | Fable.Expr.Get(sbExpr, GetKind.FieldGet fi, _, _)
            when (fi.Name = "toString" || fi.Name = "ToString")
                 && (match sbExpr.Type with
                     | Fable.Type.DeclaredType(entRef, _) -> entRef.FullName = "System.Text.StringBuilder"
                     | _ -> false) ->
            WExpr.Call(ctx.UseHelper("$sbToString"), [ eval ctx sbExpr ], WType.Ref(StringTypeIdx, false))
        // TODO: why is this part skippd? till the default match `| _ -> let wCallee`
        // ── Numeric .toString() — for string(n), n.ToString(), sprintf, etc. ────
        | Fable.Expr.Get(numExpr, GetKind.FieldGet fi, _, _)
            when fi.Name = "toString"
            && (match numExpr.Type with
                | Fable.Type.Number _ | Fable.Type.Boolean -> true | _ -> false) ->
            valueToString ctx numExpr.Type (eval ctx numExpr)
        // ── char.charCodeAt(0) — Fable JS replacement for int(char) conversion ──
        // In WasmGC, chars are already i32 code points; charCodeAt(0) is a no-op.
        | Fable.Expr.Get(thisExpr, GetKind.FieldGet fi, _, _) when fi.Name = "charCodeAt" ->
            eval ctx thisExpr   // discard the '0' arg; just return the char i32 value
        // ── Char instance methods (Fable emits .toLocaleLowerCase() etc. on char values) ──
        | Fable.Expr.Get(charExpr, GetKind.FieldGet fi, _, _)
            when (match charExpr.Type with | Fable.Type.Char -> true | _ -> false) ->
            let wChar = eval ctx charExpr
            match fi.Name with
            | ("toLocaleLowerCase" | "toLower" | "toLowerCase") -> WExpr.Call(ctx.UseHelper "$charToLower", [ wChar ], WType.I32)
            | ("toLocaleUpperCase" | "toUpper" | "toUpperCase") -> WExpr.Call(ctx.UseHelper "$charToUpper", [ wChar ], WType.I32)
            | _ ->
                eprintfn "[WasmGc] WARNING: unhandled char method '%s' — returning char unchanged" fi.Name
                wChar
        // ── Math.* (JS GlobalCall("Math", ...) from replacements) ─────
        // ── Math.pow → $pown (i32) or $powF64 (f64 repeated-squaring) ────────
        | Fable.Expr.Get(Fable.Expr.IdentExpr { Name = "Math" }, GetKind.FieldGet fi, _, _)
            when fi.Name = "pow" && ty = WType.I32 ->
            WExpr.Call(ctx.UseHelper("$pown"), wArgs.Value, WType.I32)
        | Fable.Expr.Get(Fable.Expr.IdentExpr { Name = "Math" }, GetKind.FieldGet fi, _, _)
            when fi.Name = "pow" && ty = WType.F32 ->
            let up e = WExpr.Unary(WUnaryOp.PromoteF32, e, WType.F64)
            WExpr.Unary(WUnaryOp.DemoteF64, WExpr.Call(ctx.UseHelper("$powF64"), List.map up wArgs.Value, WType.F64), WType.F32)
        | Fable.Expr.Get(Fable.Expr.IdentExpr { Name = "Math" }, GetKind.FieldGet fi, _, _)
            when fi.Name = "pow" && ty = WType.F64 ->
            WExpr.Call(ctx.UseHelper("$powF64"), wArgs.Value, WType.F64)
        | Fable.Expr.Get(Fable.Expr.IdentExpr { Name = "Math" }, GetKind.FieldGet fi, _, _)
            when fi.Name = "exp" ->
            match ty, wArgs.Value with
            | WType.F32, [a] -> WExpr.Unary(WUnaryOp.DemoteF64, WExpr.Call(ctx.UseHelper("$mathExp"),  [WExpr.Unary(WUnaryOp.PromoteF32, a, WType.F64)], WType.F64), WType.F32)
            | _,         _   -> WExpr.Call(ctx.UseHelper("$mathExp"), wArgs.Value, WType.F64)
        | Fable.Expr.Get(Fable.Expr.IdentExpr { Name = "Math" }, GetKind.FieldGet fi, _, _)
            when fi.Name = "log" ->
            match ty, wArgs.Value with
            | WType.F32, [a] -> WExpr.Unary(WUnaryOp.DemoteF64, WExpr.Call(ctx.UseHelper("$mathLog"),  [WExpr.Unary(WUnaryOp.PromoteF32, a, WType.F64)], WType.F64), WType.F32)
            | _,         _   -> WExpr.Call(ctx.UseHelper("$mathLog"), wArgs.Value, WType.F64)
        | Fable.Expr.Get(Fable.Expr.IdentExpr { Name = "Math" }, GetKind.FieldGet fi, _, _)
            when fi.Name = "log10" ->
            match wArgs.Value with
            | [a] -> WExpr.Binary(WBinaryOp.DivS, WExpr.Call(ctx.UseHelper("$mathLog"), [a], WType.F64), WExpr.Const(WConst.F64 2.302585092994046), WType.F64)
            | _ -> f64Const 0.0
        | Fable.Expr.Get(Fable.Expr.IdentExpr { Name = "Math" }, GetKind.FieldGet fi, _, _)
            when fi.Name = "log2" ->
            match wArgs.Value with
            | [a] -> WExpr.Binary(WBinaryOp.DivS, WExpr.Call(ctx.UseHelper("$mathLog"), [a], WType.F64), WExpr.Const(WConst.F64 0.6931471805599453), WType.F64)
            | _ -> f64Const 0.0
        | Fable.Expr.Get(Fable.Expr.IdentExpr { Name = "Math" }, GetKind.FieldGet fi, _, _)
            when fi.Name = "sin" ->
            match ty, wArgs.Value with
            | WType.F32, [a] -> WExpr.Unary(WUnaryOp.DemoteF64, WExpr.Call(ctx.UseHelper("$mathSin"),  [WExpr.Unary(WUnaryOp.PromoteF32, a, WType.F64)], WType.F64), WType.F32)
            | _,         _   -> WExpr.Call(ctx.UseHelper("$mathSin"), wArgs.Value, WType.F64)
        | Fable.Expr.Get(Fable.Expr.IdentExpr { Name = "Math" }, GetKind.FieldGet fi, _, _)
            when fi.Name = "cos" ->
            match ty, wArgs.Value with
            | WType.F32, [a] -> WExpr.Unary(WUnaryOp.DemoteF64, WExpr.Call(ctx.UseHelper("$mathCos"),  [WExpr.Unary(WUnaryOp.PromoteF32, a, WType.F64)], WType.F64), WType.F32)
            | _,         _   -> WExpr.Call(ctx.UseHelper("$mathCos"), wArgs.Value, WType.F64)
        | Fable.Expr.Get(Fable.Expr.IdentExpr { Name = "Math" }, GetKind.FieldGet fi, _, _)
            when fi.Name = "tan" ->
            match ty, wArgs.Value with
            | WType.F32, [a] -> WExpr.Unary(WUnaryOp.DemoteF64, WExpr.Call(ctx.UseHelper("$mathTan"),  [WExpr.Unary(WUnaryOp.PromoteF32, a, WType.F64)], WType.F64), WType.F32)
            | _,         _   -> WExpr.Call(ctx.UseHelper("$mathTan"), wArgs.Value, WType.F64)
        | Fable.Expr.Get(Fable.Expr.IdentExpr { Name = "Math" }, GetKind.FieldGet fi, _, _)
            when fi.Name = "atan2" ->
            match ty, wArgs.Value with
            | WType.F32, [y; x] ->
                let yD = WExpr.Unary(WUnaryOp.PromoteF32, y, WType.F64)
                let xD = WExpr.Unary(WUnaryOp.PromoteF32, x, WType.F64)
                WExpr.Unary(WUnaryOp.DemoteF64, WExpr.Call(ctx.UseHelper("$mathAtan2"), [yD; xD], WType.F64), WType.F32)
            | _,         _      -> WExpr.Call(ctx.UseHelper("$mathAtan2"), wArgs.Value, WType.F64)
        // BitOperations.LeadingZeroCount → Math.clz32 (GlobalCall "Math" route)
        // `char n` / `string.fromCharCode` : chars already ARE i32 code points
        | Fable.Expr.Get(Fable.Expr.IdentExpr { Name = "String" }, GetKind.FieldGet fi, _, _)
            when (fi.Name = "fromCharCode" || fi.Name = "fromCodePoint") && wArgs.Value.Length = 1 ->
            List.head wArgs.Value
        | Fable.Expr.Get(Fable.Expr.IdentExpr { Name = "Math" }, GetKind.FieldGet fi, _, _)
            when fi.Name = "clz32" ->
            bitCount WUnaryOp.Clz (List.head wArgs.Value)
        | Fable.Expr.Get(Fable.Expr.IdentExpr { Name = "Math" }, GetKind.FieldGet fi, _, _) ->
            dispatchMathCall fi.Name wArgs.Value ty (info.Args |> List.exists (fun a -> WasmGc.Util.FableQuery.isUnsignedInt a.Type))
        // Double.IsNaN is `Number.isNaN` in Fable's output
        | Fable.Expr.Get(Fable.Expr.IdentExpr { Name = "Number" }, GetKind.FieldGet fi, _, _) when fi.Name = "isNaN" ->
            dispatchMathCall fi.Name wArgs.Value ty false
        // ── String instance methods: indexOf, startsWith, endsWith, substring ──────
        // These come as Get(strExpr, FieldGet "indexOf") callee with args=[needle].
        // We intercept before the general FieldGet handler.
        | Fable.Expr.Get(strExpr, GetKind.FieldGet fi, _, _)
            when (match strExpr.Type with | Fable.Type.String -> true | _ -> false) ->
            let wStr = eval ctx strExpr
            // `s.IndexOf('c')`, `s.Contains('c')` … pass a char where the helpers search for a string
            let needsString = [ "indexOf"; "lastIndexOf"; "startsWith"; "endsWith"; "includes"; "contains" ] |> List.contains fi.Name
            let mArgs =
                info.Args
                |> List.map (fun a ->
                    let w = eval ctx a
                    if needsString && a.Type = Fable.Type.Char then charToString w else w)
            let strRef = WType.Ref(StringTypeIdx, false)
            match fi.Name, mArgs with
            | ("indexOf" | "lastIndexOf" | "startsWith" | "endsWith" as op), (needle :: rest)
                when rest.Length <= 1 && (op = "indexOf" || op = "lastIndexOf" || rest.IsEmpty) ->
                (searchString ctx op wStr needle (List.tryHead rest)).Value
            | "substring", [start] ->
                let len = WExpr.Binary(WBinaryOp.Sub, arrayLen wStr, start, WType.I32)
                WExpr.Call(ctx.UseHelper("$strSubstring"), [wStr; start; len], strRef)
            | "substring", [start; len] ->
                WExpr.Call(ctx.UseHelper("$strSubstring"), [wStr; start; len], strRef)
            // `s.[lo..hi]`: bounds clamped like an array's (see ArrayReplacements.slice)
            | "slice", [ _; _ ] when isSliceBound info.Args.Head ->
                wasm {
                    let! str = wStr
                    return slice eval ctx (arrayLen str) info.Args.[0] info.Args.[1]
                                 (fun lo n -> WExpr.Call(ctx.UseHelper("$strSubstring"), [str; lo; n], strRef))
                }
            | "slice", [start] ->
                let len = WExpr.Binary(WBinaryOp.Sub, arrayLen wStr, start, WType.I32)
                WExpr.Call(ctx.UseHelper("$strSubstring"), [wStr; start; len], strRef)
            | "slice", [start; endIdx] ->
                let len = WExpr.Binary(WBinaryOp.Sub, endIdx, start, WType.I32)
                WExpr.Call(ctx.UseHelper("$strSubstring"), [wStr; start; len], strRef)
            | "concat", [other] ->
                WExpr.Call(ctx.UseHelper("$strConcat"), [wStr; other], strRef)
            | ("toLowerCase" | "toLocaleLowerCase" | "toLowerInvariant"), [] ->
                WExpr.Call(ctx.UseHelper("$strToLower"), [wStr], strRef)
            | ("toUpperCase" | "toLocaleUpperCase" | "toUpperInvariant"), [] ->
                WExpr.Call(ctx.UseHelper("$strToUpper"), [wStr], strRef)
            | "trim", [] ->
                WExpr.Call(ctx.UseHelper("$strTrim"), [wStr], strRef)
            | ("trimStart" | "trimLeft"), [] ->
                WExpr.Call(ctx.UseHelper("$strTrimStart"), [wStr], strRef)
            | ("trimEnd" | "trimRight"), [] ->
                WExpr.Call(ctx.UseHelper("$strTrimEnd"), [wStr], strRef)
            | ("includes" | "contains"), [needle] ->
                WExpr.Compare(WCompareOp.GeS, WExpr.Call(ctx.UseHelper("$strIndexOf"), [wStr; needle], WType.I32), i32Zero)
            | "replace", [oldSub; newSub] ->
                WExpr.Call(ctx.UseHelper("$strReplace"), [wStr; charAsText oldSub; charAsText newSub], strRef)
            | "split", [_] when (match typ with Fable.Type.Array(Fable.Type.Char, _) -> true | _ -> false) ->
                // `for c in s` and `s.ToCharArray()`: Fable asks for s.split("") and types the result char[] — characters
                // (i32), not the one-character strings $strSplit makes
                let charArrTypeIdx = getOrAddArrayType ctx WType.I32
                WExpr.Call(ctx.UseHelper("$strToChars"), [wStr], WType.Ref(charArrTypeIdx, false))
            | "split", [sep] ->
                // str.split(sep) → $strSplit(str, sep); returns array of strings
                let strArrTypeIdx = getOrAddArrayType ctx (WType.Ref(StringTypeIdx, false))
                WExpr.Call(ctx.UseHelper("$strSplit"), [wStr; sep], WType.Ref(strArrTypeIdx, false))
            | ("padStart" | "padEnd" as side), width :: fill ->
                padString ctx wStr width (List.tryHead fill) (side = "padStart")
            | _ ->
                eprintfn "[WasmGc] WARNING: unhandled string method '%s' — emitting Nop" fi.Name
                WExpr.Nop
        // ── Native JS array HOF instance calls — delegated to WasmGcReplacements ──
        // Fable maps Array.Filter/Exists/ForAll/Iterate to JS native: .filter/.some/.every/.forEach
        | Fable.Expr.Get(arrExpr, GetKind.FieldGet fi, typ2, _) ->
            // ── vtable dispatch: `iface.Method(args)` where iface is a box-typed value ──
            let wReceiver = eval ctx arrExpr
            match exprWType wReceiver with
            | WType.Ref(boxTypeIdx, false) ->
                // Check if boxTypeIdx corresponds to a known vtable box struct.
                let ifaceNameOpt =
                    ctx.VTableRegistry |> Seq.tryFind (fun kv ->
                        let _, bti, _, _ = kv.Value
                        bti = boxTypeIdx)
                    |> Option.map (fun kv -> kv.Key)
                match ifaceNameOpt with
                | Some ifaceName ->
                    let vtableTypeIdx, _, funcTypeIndices, methodNames = ctx.VTableRegistry.[ifaceName]
                    match methodNames |> List.tryFindIndex (fun n -> n = fi.Name) with
                    | Some methodIdx ->
                        VT.emitCallVirtual ifaceName vtableTypeIdx boxTypeIdx funcTypeIndices methodIdx wReceiver wArgs.Value ty
                    | None ->
                        // Method not in vtable — fall through to array instance/indirect
                        match tryArrayMember eval ctx fi.Name arrExpr info.Args typ with
                        | Some result -> result
                        | None ->
                            indirectCall ctx eval callee info wArgs.Value ty
                | None ->
                    match tryArrayMember eval ctx fi.Name arrExpr info.Args typ with
                    | Some result -> result
                    | None ->
                        indirectCall ctx eval callee info wArgs.Value ty
            | _ ->
                match tryArrayMember eval ctx fi.Name arrExpr info.Args typ with
                | Some result -> result
                | None ->
                    indirectCall ctx eval callee info wArgs.Value ty

        | _ ->
            indirectCall ctx eval callee info wArgs.Value ty

/// Entry point for every Fable call.  A seq pipeline that is consumed eagerly (`[ for … ]`, `[a .. b]`, `Seq.toArray …`)
/// is fused into loops BEFORE its lazy, closure-based arguments are compiled; everything else takes the normal route.
let transformCall (ctx: Ctx) (eval: Ctx -> Expr -> WExpr) (callee: Expr) (info: CallInfo) (typ: Type) : WExpr =
    let call = Call(callee, info, typ, None)
    // a function argument that is neither a lambda nor a name is bound first, so that the handlers below, which look for a lambda, find a name
    match WasmGc.Util.FableQuery.tryBindOpaqueFunctionArg (fun () -> (LabelGen "fn").Tmp.TrimStart '$') call with
    | Some bound -> eval ctx bound
    | None ->
    match callee with
    | Import _ when info.ThisArg.IsNone -> trySeqFusionInline eval ctx call
    // `ResizeArray<T>(source)` with a source that is not a literal (a variable, a call, another ResizeArray): the frontend emits the JS `Array.from(source)`.  It is what the
    // `NewArray ArrayFrom` node already is (a copy of a list, seq, array or ResizeArray), so it is compiled as that, and the source is compiled once.
    | Fable.Expr.Get(Fable.Expr.IdentExpr { Name = "Array" }, GetKind.FieldGet fi, _, _) when fi.Name = "from" && info.ThisArg.IsNone ->
        match typ, info.Args with
        | Type.Array(elemType, ArrayKind.ResizeArray), [ source ] ->
            Some(eval ctx (Fable.Expr.Value(Fable.ValueKind.NewArray(Fable.NewArrayKind.ArrayFrom source, elemType, ArrayKind.ResizeArray), None)))
        | _ -> None
    | _ -> None
    |> Option.defaultWith (fun () -> transformCallCore ctx eval callee info typ)
