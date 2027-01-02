/// Fable AST → WasmGc IR translation.
module WasmGc.Transforms.Fable2Wasm

open Fable
open Fable.AST
open Fable.AST.Fable
open WasmGc.Core.AST
open WasmGc.Builder.Core

open WasmGc.Runtime.Locals

open WasmGc.Runtime.Types
open WasmGc.Transforms.Show
module RT = WasmGc.Runtime.Runtime
module VT = WasmGc.Runtime.VTable
module Val = WasmGc.Pipeline.Validator
module BclReg = WasmGc.Bcl.Registry

open TransformMemberDecl
open TransformExpr

// ─────────────────────────────────────────────────────────────────
// Top-Level Declarations
// Declaration processing — top-level so it can be shared across files
// ─────────────────────────────────────────────────────────────────

/// Pre-scan all declarations and register MemberDecl bodies in ctx.GenericFuncRegistry.
/// Enables demand-driven specialization in trySpecializeCall without a two-pass pipeline.
let private preScanGenerics (ctx: Ctx) (decls: Declaration list) : unit =
    let rec scan decl =
        match decl with
        | MemberDeclaration m ->
            ctx.GenericFuncRegistry.[m.Name] <- (ctx.Compiler, m :> obj)
            ctx.GenericFuncAliases.[m.Name] <- ctx.FuncNameAlias
            ctx.GenericDeclsByFile.[(FileKeys.keyOf ctx ctx.Compiler.CurrentFile, m.Name)] <- (ctx.Compiler, m :> obj, ctx.FuncNameAlias)
        | ModuleDeclaration md ->
            md.Members |> List.iter scan
        | ClassDeclaration cd ->
            ctx.DeclaredTypes.[cd.Entity.FullName] <- cd.Entity
            cd.AttachedMembers |> List.iter (fun m ->
                ctx.GenericFuncRegistry.[m.Name] <- (ctx.Compiler, m :> obj)
                ctx.GenericFuncAliases.[m.Name] <- ctx.FuncNameAlias)
            // the constructor of a generic class is instantiated per type-argument list (see trySpecializeCall)
            match cd.Constructor with
            | Some ctor when (match ctx.Compiler.TryGetEntity cd.Entity with Some e -> e.GenericParameters.Length > 0 | None -> false) ->
                ctx.GenericCtors.[ctor.Name] <- (ctx.Compiler, cd)
                ctx.GenericFuncAliases.[ctor.Name] <- ctx.FuncNameAlias
            | _ -> ()
        | ActionDeclaration _ -> ()
    decls |> List.iter scan


/// The vtable slots of a NON-generic interface at its declaration (see `interfaceSlotsKnown`).  A generic interface is registered per
/// instantiation, when its type is first mapped (`registerGenericInterface`).
let private interfaceSlots (ctx: Ctx) (ent: Fable.Entity) : (string * WType list * WType) list option =
    if ent.GenericParameters |> List.forall (fun p -> p.IsMeasure) then interfaceSlotsKnown ctx ent else None

/// Wire the interfaces a class, record or union implements to its compiled members (see VT.wireImplementation).  A generic interface
/// is wired under the key of the instantiation the class declares (`interface IEqualityComparer<string>`); a class that implements
/// two instantiations of one interface gives each member to the instantiation whose slot it fits.
let private wireInterfaces (ctx: Ctx) (classDecl: Fable.ClassDecl) (typeIdx: int) : unit =
    let declared =
        try ctx.Compiler.GetEntity classDecl.Entity |> fun e -> e.DeclaredInterfaces |> List.ofSeq
        with _ -> []
    let keyFor (ifaceEntityRef: Fable.EntityRef) (memberName: string) (ps: WType list) (ret: WType) : string =
        let candidates =
            declared |> List.filter (fun d -> d.Entity.FullName = ifaceEntityRef.FullName && not d.GenericArgs.IsEmpty)
        let fits (key: string) =
            match ctx.VTableRegistry.TryGetValue key with
            | true, (_, _, funcTypes, names) ->
                match List.tryFindIndex ((=) memberName) names with
                | Some i -> ctx.GetOrAddFuncType(WType.EqRef :: (match ps with _ :: rest -> rest | [] -> []), ret) = funcTypes.[i]
                | None -> false
            | _ -> false
        match candidates with
        | [] -> ifaceEntityRef.FullName
        | [ d ] -> interfaceKeyOf ctx d.Entity d.GenericArgs
        | several ->
            let keys = several |> List.map (fun d -> interfaceKeyOf ctx d.Entity d.GenericArgs)
            keys |> List.tryFind fits |> Option.defaultValue keys.Head
    let members =
        classDecl.AttachedMembers
        |> List.choose (fun m ->
            match m.ImplementedSignatureRef with
            // `System.Exception` is a class, not an interface: its `Message` is the field, which an override fills when the exception is made
            | Some(MemberRef(owner, _)) when owner.FullName = Net.Exception -> None
            | Some(MemberRef(ifaceEntityRef, ifaceMemberInfo)) ->
                // the compiled function was qualified: TypeFullName_MethodName
                let qualName = $"{classDecl.Entity.FullName}_{m.Name}"
                ctx.Functions
                |> Seq.tryFindBack (fun f -> f.Name = qualName)
                |> Option.map (fun func ->
                    let ps = List.map snd func.Params
                    keyFor ifaceEntityRef ifaceMemberInfo.CompiledName ps func.Result, ifaceMemberInfo.CompiledName, qualName, ps, func.Result)
            | _ -> None)
    // A type that overrides Equals and GetHashCode is compared and hashed by them (`=`, `hash`, a Dictionary key, `List.contains`, the field of a record that is compared).
    let entityName = classDecl.Entity.FullName
    let compiled (name: string) = ctx.Functions |> Seq.tryFindBack (fun f -> f.Name = $"{entityName}_{name}")
    let equalsFn = compiled "Equals" |> Option.filter (fun f -> f.Params.Length = 2 && snd f.Params.[1] = WType.EqRef && f.Result = WType.I32) |> Option.map (fun f -> f.Name)
    let hashFn = compiled "GetHashCode" |> Option.filter (fun f -> f.Params.Length = 1 && f.Result = WType.I32) |> Option.map (fun f -> f.Name)
    if equalsFn.IsSome || hashFn.IsSome then ctx.EqualityOverrides.[typeIdx] <- (equalsFn, hashFn)
    // The vtable of `System.Object` has its three slots (Equals, GetHashCode, ToString) for every type that overrides one of them: the others are the defaults of the object (the same
    // object, the hash of the structure, the name of the type).
    let members =
        if not (members |> List.exists (fun (iface, _, _, _, _) -> iface = "System.Object")) then members
        else
            let self = WType.Ref(typeIdx, false)
            let strRef = WType.Ref(StringTypeIdx, false)
            let has (m: string) = members |> List.exists (fun (iface, name, _, _, _) -> iface = "System.Object" && name = m)
            let add (m: string) (ps: (string * WType) list) (ret: WType) (body: WExpr) =
                let fname = $"{entityName}$default_{m}"
                ctx.Functions.Add { Name = fname; Params = ps; Result = ret; Locals = []; Body = body; Exported = false }
                ("System.Object", m, fname, ps |> List.map snd, ret)
            let me = WExpr.LocalGet("self", self)
            members
            @ [ if not (has "Equals") then
                    add "Equals" [ "self", self; "other", WType.EqRef ] WType.I32 (WExpr.Compare(WCompareOp.RefEq, me, WExpr.LocalGet("other", WType.EqRef)))
                if not (has "GetHashCode") then
                    // a record or a union is hashed by its structure; any other object has no address to read here, so its hash is the same for all (correct, only slow: `identityHash`)
                    let structural = (match ctx.Compiler.TryGetEntity classDecl.Entity with Some e -> e.IsFSharpRecord || e.IsFSharpUnion | None -> false)
                    add "GetHashCode" [ "self", self ] WType.I32 (if structural then WasmGc.Runtime.Equality.structuralHash ctx me else WExpr.Const(WConst.I32 0))
                if not (has "ToString") then
                    add "ToString" [ "self", self ] strRef (WExpr.ArrayNewFixed(StringTypeIdx, entityName |> Seq.map (fun c -> WExpr.Const(WConst.I32(int c))) |> Seq.toList, strRef)) ]
    VT.wireImplementation ctx entityName typeIdx members

/// A module-level value whose initialiser is not a scalar literal: it is computed once and kept, not recomputed (a
/// literal is as cheap to repeat as to read).
let private isComputedValue (m: MemberDecl) =
    match m.Body with
    | Value((UnitConstant | BoolConstant _ | CharConstant _ | StringConstant _ | NumberConstant _ | Null _), _) -> false
    | _ -> true

/// `let v<'T> = …`: a type function. It has no value of its own to keep — like a function, it is evaluated where it is used.
let private isTypeFunction (ctx: Ctx) (m: MemberDecl) =
    ctx.Compiler.TryGetMember m.MemberRef |> Option.exists (fun info -> info.GenericParameters |> List.exists (fun p -> not p.IsMeasure))

/// In a file linked from outside the project, `[<CompiledName("…")>]` is how a function says that the host calls it.
let private isNamedForHost (ctx: Ctx) (m: MemberDecl) =
    ctx.ExportNamed
    && ctx.Compiler.TryGetMember m.MemberRef
       |> Option.exists (fun info -> info.Attributes |> Seq.exists (fun a -> a.Entity.FullName = Fable.Transforms.Atts.compiledName))

/// The slot a record or a union already has in the registry, if `fullName` was reserved by `reserveTypes` (the slot still carries its name).
let private reservedSlot (ctx: Ctx) (fullName: string) : int option =
    match Map.tryFind fullName ctx.TypeRegistry with
    | Some idx when idx < ctx.TypeDefs.Count && ctx.TypeDefs.[idx].Name = fullName -> Some idx
    | _ -> None

/// A record or a union may mention a type that is declared after it in the same `type … and …` group (`type Expr = { Kind: ExprKind } and ExprKind = …`).
/// Its fields are mapped when its own declaration is processed, and a type that is not in the registry yet maps to i32 — so the slots of every record and
/// union of a declaration list are reserved first, and each declaration fills the slot it was given.
let private reserveTypes (ctx: Ctx) (decls: Declaration list) : Ctx =
    (ctx, decls)
    ||> List.fold (fun c decl ->
        match decl with
        | ClassDeclaration classDecl when (reservedSlot c classDecl.Entity.FullName).IsNone && not (Map.containsKey classDecl.Entity.FullName c.TypeRegistry) ->
            let ent = c.Compiler.GetEntity classDecl.Entity
            let name = classDecl.Entity.FullName
            if ent.IsFSharpRecord then
                let idx = c.TypeDefs.Count
                c.TypeDefs.Add({ Name = name; Def = WTypeDef.Struct([], None) })
                c.WithTypeEntry(name, idx)
            elif ent.IsFSharpUnion && not (ent.UnionCases |> List.forall (fun u -> u.UnionCaseFields.IsEmpty)) then
                // the base and one subtype per case, at consecutive indices
                let baseIdx = c.TypeDefs.Count
                addUnionBase c name
                ent.UnionCases |> List.iteri (fun i _ -> c.TypeDefs.Add({ Name = $"{name}#{i}"; Def = WTypeDef.Struct([], Some baseIdx) }))
                (c.WithTypeEntry(name, baseIdx), ent.UnionCases |> List.indexed)
                ||> List.fold (fun c' (i, _) -> c'.WithTypeEntry($"{name}#{i}", baseIdx + 1 + i))
            else c
        | _ -> c)

/// A wasm global for a value of type `typ`: zero or null until the start function has run the initialiser.
let private declareGlobal (ctx: Ctx) (name: string) (typ: WType) : unit =
    let stored = match typ with WType.Ref(idx, _) -> WType.Ref(idx, true) | t -> t
    ctx.MutableGlobals.[name] <- typ
    ctx.GlobalDecls.Add { Name = name; Type = stored; Init = WasmGc.Builder.Core.makeNumericZero stored; Mutable = true; Exported = false }

/// The globals of a type's static fields.  Declared as soon as the type has its index (a field may be of the type itself),
/// and before its members and constructor are compiled, which read them.
let private declareStatics (ctx: Ctx) (owner: ClassDecl) : unit =
    match ctx.StaticFields.TryGetValue owner.Name with
    | true, fields -> for name, typ in fields do declareGlobal ctx name (mapTypeKnown ctx typ)
    | _ -> ()

/// Process one Fable declaration into the shared ctx (mutates ctx.TypeDefs/Functions).
/// Returns the updated immutable record (KnownFuncs accumulates across declarations).
let rec processDecl (ctx: Ctx) (decl: Declaration) : Ctx =
    match decl with
    // module-level `let mutable x = init`, and every module-level value that is more than a literal (`let host = Host()`,
    // `let table = [| … |]`): a wasm global, and `init` runs once, in the start function — as in F#, where a module value
    // is evaluated at start-up and shared, not recomputed at every reference
    | MemberDeclaration memberDecl when memberDecl.Args.IsEmpty && (ctx.AssignedIdents.Contains memberDecl.Name || isComputedValue memberDecl && not (isTypeFunction ctx memberDecl)) ->
        let func = transformMemberDecl ctx transformExpr memberDecl |> resolveLocals
        let qualified = ctx.FuncNameAlias |> Map.tryFind func.Name |> Option.defaultValue func.Name
        let initName = qualified + "$init"
        ctx.Functions.Add { func with Name = initName; Exported = false }
        declareGlobal ctx qualified func.Result
        ctx.InitSteps.Add(WExpr.GlobalSet(qualified, WExpr.Call(initName, [], func.Result)))
        // known like any function of this file — a reference from another file finds it by (file, name) — but as a value
        let byPath =
            if qualified <> func.Name then
                ctx.KnownFuncsByPath |> Map.add (ctx.CurrentFileStem, func.Name) qualified |> Map.add (ctx.CurrentFileStem, qualified) qualified
            else ctx.KnownFuncsByPath
        { ctx with KnownFuncs = Map.add qualified ([], func.Result) ctx.KnownFuncs; KnownFuncsByPath = byPath }
    | MemberDeclaration memberDecl ->
        let func = transformMemberDecl ctx transformExpr memberDecl |> resolveLocals
        let shortName = func.Name
        // In library context, use module-qualified name (e.g. MapModule_add).
        // FuncNameAlias was pre-populated in ModuleDeclaration so recursive calls resolve correctly.
        let qualifiedName = ctx.FuncNameAlias |> Map.tryFind shortName |> Option.defaultValue shortName
        let isLibFunc = qualifiedName <> shortName
        let rec hasGeneric (t: Fable.Type) =
            match t with
            | Fable.Type.GenericParam _ -> true
            | Fable.Type.List e | Fable.Type.Option(e, _) | Fable.Type.Array(e, _) -> hasGeneric e
            | Fable.Type.Tuple(ts, _) -> List.exists hasGeneric ts
            | Fable.Type.LambdaType(a, r) -> hasGeneric a || hasGeneric r
            | Fable.Type.DelegateType(ts, r) -> List.exists hasGeneric ts || hasGeneric r
            | Fable.Type.DeclaredType(_, ts) -> List.exists hasGeneric ts
            | _ -> false
        // a generic function can only be compiled with its type parameters unresolved; it is not an export, and it
        // stays in the module only if something calls it unspecialised (see dropUnreferenced)
        let isGenericOriginal = memberDecl.Args |> List.exists (fun a -> hasGeneric a.Type) || hasGeneric memberDecl.Body.Type
        let func = { func with
                        Name = qualifiedName
                        // Library functions are internal; exports are the entry project's, and what a file linked into it names for the host.
                        Exported = not (isLibFunc || isGenericOriginal) && (func.Exported || isNamedForHost ctx memberDecl) }
        ctx.Functions.Add(func)
        let paramTypes = func.Params |> List.map snd
        let kf = ctx.KnownFuncs |> Map.add qualifiedName (paramTypes, func.Result)
        // Register for cross-file import dispatch: (fileStem, shortSelector) → qualifiedName
        // Also register (fileStem, qualifiedName) → qualifiedName to handle cases where Fable
        // uses the fully-qualified name as the import selector (e.g. class constructors:
        // "ArgumentException_$ctor_Z384F8060" rather than "$ctor_Z384F8060").
        let kfByPath =
            if isLibFunc then
                ctx.KnownFuncsByPath
                |> Map.add (ctx.CurrentFileStem, shortName) qualifiedName
                |> Map.add (ctx.CurrentFileStem, qualifiedName) qualifiedName
            else
                ctx.KnownFuncsByPath
        { ctx with KnownFuncs = kf; KnownFuncsByPath = kfByPath }
    // a module-level `do …` (`do register [ … ]`): runs once at start-up, in declaration order, like the module's values
    | ActionDeclaration action ->
        let wBody = transformExpr ctx action.Body
        let name = $"$action_{ctx.InitSteps.Count}"
        let func : WFuncDecl =
            { Name = name; Params = []; Result = WType.Void; Locals = []; Body = wBody; Exported = false }
        ctx.Functions.Add(func |> resolveLocals)
        ctx.InitSteps.Add(WExpr.Call(name, [], WType.Void))
        ctx
    | ModuleDeclaration modDecl ->
        // Recurse into nested module declarations (library pre-scan is done in processFileIntoCtx).
        (reserveTypes ctx modDecl.Members, modDecl.Members) ||> List.fold processDecl
    | ClassDeclaration classDecl ->
        let ent = ctx.Compiler.GetEntity(classDecl.Entity)
        if ent.IsFSharpRecord then
            // reserve the slot first (unless `reserveTypes` did): mapping a field type can register further types (the list of this record's
            // element type, …), and those must not take the index the registry already hands out
            let typeIdx =
                match reservedSlot ctx classDecl.Entity.FullName with
                | Some idx -> idx
                | None ->
                    ctx.TypeDefs.Add({ Name = classDecl.Entity.FullName; Def = WTypeDef.Struct([], None) })
                    ctx.TypeDefs.Count - 1
            let ctx' = ctx.WithTypeEntry(classDecl.Entity.FullName, typeIdx)
            // A field of a class type may be null (`{ Next = null }`, a collection that is made later): it is stored nullable, as the fields of a class are, and read back as the type the program
            // declared.  Records, unions, structs and interfaces cannot be null, so their fields stay as they are.
            let admitsNull (t: Fable.Type) =
                match t with
                | Fable.Type.DeclaredType(entRef, _) ->
                    let e = ctx'.Compiler.GetEntity(entRef)
                    not (e.IsFSharpRecord || e.IsFSharpUnion || e.IsFSharpExceptionDeclaration || e.IsValueType || e.IsInterface || e.IsMeasure || e.IsFSharpAbbreviation || e.IsFSharpModule)
                | Fable.Type.Array _ -> true      // arrays and ResizeArray<T>
                | _ -> false
            let fields =
                (instanceFields ent)
                |> List.map (fun f ->
                    let ty = match mapTypeKnown ctx' f.FieldType with WType.Ref(i, false) when admitsNull f.FieldType -> WType.Ref(i, true) | t -> t
                    { Name = f.Name; Type = ty; Mutable = f.IsMutable })
                |> List.filter (fun f -> f.Type <> WType.Void)      // a `unit` field has no value to keep
            ctx.TypeDefs.[typeIdx] <- { Name = classDecl.Entity.FullName; Def = WTypeDef.Struct(fields, None) }
            declareStatics ctx' classDecl
            let ctx'' =
                (ctx', classDecl.AttachedMembers)
                ||> List.fold (fun c m ->
                    let func = transformMemberDecl c transformExpr m |> resolveLocals
                    // Interface implementations are internals — accessed via vtable wrappers.
                    // Qualify the name with the declaring type to avoid duplicate Wasm function
                    // names when multiple types implement the same interface method name.
                    let func =
                        if m.ImplementedSignatureRef.IsSome then
                            let qualName = $"{classDecl.Entity.FullName}_{m.Name}"
                            { func with Name = qualName; Exported = false }
                        else func
                    c.Functions.Add(func); c)
            wireInterfaces ctx'' classDecl typeIdx
            ctx''
        elif ent.IsFSharpUnion then
            let cases = ent.UnionCases
            let isEnumLike = cases |> List.forall (fun c -> c.UnionCaseFields.IsEmpty)
            if isEnumLike then
                declareStatics ctx classDecl
                ctx
            else
                let reserved = reservedSlot ctx classDecl.Entity.FullName
                let baseIdx = reserved |> Option.defaultValue ctx.TypeDefs.Count
                let ctx' = ctx.WithTypeEntry(classDecl.Entity.FullName, baseIdx)
                let ctx'' =
                    [ 0 .. cases.Length - 1 ]
                    |> List.fold (fun (c: Ctx) i ->
                        c.WithTypeEntry($"{classDecl.Entity.FullName}#{i}", baseIdx + 1 + i)) ctx'
                // reserve every case slot before mapping any field (a field's type may register new types), unless `reserveTypes` did
                if reserved.IsNone then
                    addUnionBase ctx classDecl.Entity.FullName
                    cases |> List.iteri (fun i _ ->
                        ctx.TypeDefs.Add({ Name = $"{classDecl.Entity.FullName}#{i}"; Def = WTypeDef.Struct([], Some baseIdx) }))
                declareStatics ctx'' classDecl
                cases |> List.iteri (fun i case ->
                    let dataFields =
                        case.UnionCaseFields
                        |> List.map (fun f ->
                            { Name = f.Name; Type = mapTypeKnown ctx'' f.FieldType; Mutable = false })
                        |> List.filter (fun f -> f.Type <> WType.Void)
                    ctx.TypeDefs.[baseIdx + 1 + i] <-
                        { Name = $"{classDecl.Entity.FullName}#{i}"
                          Def = WTypeDef.Struct(
                                { Name = "tag"; Type = WType.I32; Mutable = false } :: dataFields,
                                Some baseIdx) })
                (ctx'', classDecl.AttachedMembers)
                ||> List.fold (fun c m ->
                    let func = transformMemberDecl c transformExpr m |> resolveLocals
                    let func =
                        if m.ImplementedSignatureRef.IsSome then
                            let qualName = $"{classDecl.Entity.FullName}_{m.Name}"
                            { func with Name = qualName; Exported = false }
                        else func
                    c.Functions.Add(func); c)
                |> (fun ctx3 ->
                    wireInterfaces ctx3 classDecl baseIdx
                    ctx3)
        else
            // Regular class, abstract class, or interface declaration.
            // Interface declarations have no fields or implementations to emit.
            if ent.IsInterface then
                // register the vtable at the declaration: a value of the interface type (a parameter, a field) is the box,
                // and a call dispatches, wherever it comes in the compile order relative to any implementation
                declareStatics ctx classDecl
                interfaceSlots ctx ent |> Option.iter (fun slots -> VT.getOrRegisterInterface ctx classDecl.Entity.FullName slots |> ignore)
                ctx
            else
                if not ent.IsFSharpExceptionDeclaration && classDecl.AttachedMembers |> List.exists (fun m -> m.Name = "System.Exception.get_Message") then
                    WasmGc.Core.Diagnostics.unsupported ctx.Diagnostics $"`override Message` in a class ({ent.FullName})"
                        "Pass the message to the base constructor, or declare an F# `exception`."
                if ent.IsValueType && instanceFields ent |> List.exists (fun f -> f.IsMutable) then
                    WasmGc.Core.Diagnostics.unsupported ctx.Diagnostics $"a [<Struct>] type with a mutable field ({ent.FullName})"
                        "A copy of it would share the field here: use a class, or fields that are not mutable."
                // ── Resolve parent type for struct subtyping ─────────────────────────────
                // WasmGC requires ALL fields (including inherited) to be declared in the
                // subtype, with the parent's fields appearing first (prefix layout).
                // `inherit Box<int>(…)`: the parent is that instantiation, which the inherited members take — registered
                // before this class takes its index, as a supertype comes first
                let parentIdx =
                    ent.BaseType
                    |> Option.bind (fun baseT ->
                        let instance =
                            if baseT.GenericArgs.IsEmpty || List.exists hasGenericParam baseT.GenericArgs then None
                            else
                                match mapTypeKnown ctx (Fable.Type.DeclaredType(baseT.Entity, baseT.GenericArgs)) with
                                | WType.Ref(i, _) -> Some i
                                | _ -> None
                        instance |> Option.orElseWith (fun () -> Map.tryFind baseT.Entity.FullName ctx.TypeRegistry))
                let typeIdx = ctx.TypeDefs.Count
                ctx.TypeDefs.Add({ Name = classDecl.Entity.FullName; Def = WTypeDef.Struct([], None) })    // reserved, see above
                let ctx' = ctx.WithTypeEntry(classDecl.Entity.FullName, typeIdx)

                // Look up parent struct (skip System.Object / System.Exception from BCL)
                let parentStructInfo =
                    parentIdx
                    |> Option.bind (fun idx ->
                        match ctx.TypeDefs.[idx].Def with
                        | WTypeDef.Struct(parentFields, _) -> Some(idx, parentFields)
                        | _ -> None)

                // Child's own fields declared in this class body
                // A class field of reference type is stored nullable: the instance exists before its constructor has
                // initialised the fields (`let items = Array.zeroCreate 4`), and reads cast back to the declared type.
                let ownFields =
                    (instanceFields ent)
                    |> List.map (fun f ->
                        let ty = match mapTypeKnown ctx' f.FieldType with WType.Ref(i, _) -> WType.Ref(i, true) | t -> t
                        // mutable in the struct whatever F# says: the constructor body assigns every field once
                        { Name = f.Name; Type = ty; Mutable = true })
                    |> List.filter (fun f -> f.Type <> WType.Void)      // a `unit` field has no value to keep

                // Flattened layout: parent prefix fields + own new fields
                let allFields, superTypeOpt =
                    match parentStructInfo with
                    | Some(parentIdx, parentFields) -> parentFields @ ownFields, Some parentIdx
                    | None -> ownFields, None

                ctx.TypeDefs.[typeIdx] <- { Name = classDecl.Entity.FullName; Def = WTypeDef.Struct(allFields, superTypeOpt) }
                declareStatics ctx' classDecl
                // ── Synthesize constructor: takes field values, returns struct.new ──
                // Fable's constructor body is OOP/JS-style (field sets); we replace
                // it with a direct struct.new that matches the struct field layout.
                let ctx'' =
                    match classDecl.Constructor with
                    | None -> ctx'
                    | Some ctorDecl ->
                        let ctorParams =
                            ctorDecl.Args
                            |> List.choose (fun a ->
                                let ty = mapTypeKnown ctx' a.Type
                                if ty = WType.Void then None else Some(a.Name, ty))
                        let retTy = WType.Ref(typeIdx, false)
                        let baseClass = Option.map2 (fun (b: Fable.DeclaredType) call -> b.Entity.FullName, call) ent.BaseType classDecl.BaseCall
                        let funcs =
                            TransformDispatch.buildClassCtor transformExpr ctx' classDecl.Entity.FullName baseClass ctorDecl retTy ctorParams ctorDecl.Name
                            |> List.map resolveLocals
                        funcs |> List.iter ctx'.Functions.Add
                        let ctorFunc = funcs.Head
                        // Register synthesized constructor for cross-file import dispatch.
                        // Fable uses the full qualified name (e.g. "ArgumentException_$ctor_Z...") as
                        // the import selector when calling from a different file.
                        let kf = ctx'.KnownFuncs |> Map.add ctorFunc.Name (List.map snd ctorParams, retTy)
                        let kfByPath = ctx'.KnownFuncsByPath |> Map.add (ctx'.CurrentFileStem, ctorFunc.Name) ctorFunc.Name
                        { ctx' with KnownFuncs = kf; KnownFuncsByPath = kfByPath }
                // The members of a generic class are compiled per instantiation, when a call asks for them (trySpecializeCall);
                // compiled here, without type arguments, they would be dead code that still reports its diagnostics.
                let isGenericClass = ent.GenericParameters |> List.exists (fun p -> not p.IsMeasure)
                let ctx'' =
                    (ctx'', if isGenericClass then [] else classDecl.AttachedMembers)
                    ||> List.fold (fun c m ->
                        let func = transformMemberDecl c transformExpr m |> resolveLocals
                        let func =
                            if m.ImplementedSignatureRef.IsSome then
                                let qualName = $"{classDecl.Entity.FullName}_{m.Name}"
                                { func with Name = qualName; Exported = false }
                            else func
                        c.Functions.Add(func); c)
                wireInterfaces ctx'' classDecl typeIdx
                ctx''


/// Remove every function nothing refers to: not exported, not the start function, and not called / referenced
/// (`call`, `ref.func`, closure creation, vtable globals) from a function that is kept.  The generic original of a
/// function that is only ever used specialised (`el<'msg>` → `el|…`) is the typical victim: it can only be compiled
/// with its type parameters unresolved, so it must not be emitted unless something really needs it.
let private dropUnreferenced (ctx: Ctx) (funcs: WFuncDecl list) : WFuncDecl list =
    let byName = funcs |> List.map (fun f -> f.Name, f) |> dict
    let kept = System.Collections.Generic.HashSet<string>()
    let rec visit (e: WExpr) =
        (match e with
         | WExpr.Call(n, _, _) | WExpr.TailCall(n, _, _) | WExpr.FuncRef n | WExpr.Closure(n, _, _) -> keep n
         | _ -> ())
        WasmGc.Core.Traverse.children e |> List.iter visit
    and keep (name: string) =
        if kept.Add name then
            match byName.TryGetValue name with
            | true, f -> visit f.Body
            | _ -> ()
    for f in funcs do
        if f.Exported then keep f.Name
    if ctx.InitSteps.Count > 0 then
        keep "$__init"
        ctx.InitSteps |> Seq.iter visit
    for g in Seq.append ctx.VTableGlobals ctx.GlobalDecls do visit g.Init
    // anything the kept bodies reach through the helpers is already named in a call; helper functions (`$…`) that
    // are added later by the BCL registry are not in `funcs`
    funcs |> List.filter (fun f -> kept.Contains f.Name)

/// `$raise:T` for every class the kept code raises itself (`Builder.raiseNet`): what `raise (T message)` does.
let private raiseHelpers (ctx: Ctx) (called: System.Collections.Generic.HashSet<string>) : WFuncDecl list =
    [ for name in called |> Seq.filter (fun n -> n.StartsWith(RaisePrefix, System.StringComparison.Ordinal)) |> Seq.sort ->
        let error = name.Substring RaisePrefix.Length
        let message = netMessages |> Map.tryFind error |> Option.defaultValue "Exception of type was thrown."
        { Name = name; Params = []; Result = WType.Void; Locals = []
          Body = FSharpCoreReplacements.throwObject (FSharpCoreReplacements.exceptionObject ctx error (stringLiteral message))
          Exported = false } ]

/// Build the final WModule from accumulated ctx state.
/// Call this once, on the last file in the project.
let buildWModule (ctx: Ctx) : WModule =
    // the start function: initialisers of module-level mutable variables, in declaration order
    if ctx.InitSteps.Count > 0 && not (ctx.Functions.Exists(fun f -> f.Name = "$__init")) then
        ctx.Functions.Add { Name = "$__init"; Params = []; Result = WType.Void; Locals = []; Body = WExpr.Sequence(List.ofSeq ctx.InitSteps); Exported = false }
    let assemble () =
        ctx.Functions |> Seq.toList
        |> WasmGc.Runtime.ArraySort.specialize ctx      // per-array-type Array.sortWith helpers
        |> RT.fixClosureApply ctx.TypeDefs              // must run last: creates missing ClosureBase types
        |> dropUnreferenced ctx
    let fixedFunctions =
        let kept = assemble ()
        // the host-facing exports depend on what survives; adding them changes what is reachable
        if HostInterop.finalize ctx kept then assemble () else kept

    // TODO: obsolete when pipeline is in place
    // Validate the functions after closure transformations are applied

    // TODO:  should we validate only in debug? not sures
    // if opts.ValidateBeforeEmit then
    Val.validate true ctx.TypeDefs fixedFunctions |> ignore

    // TODO: Refactor buildWModule into a modular pipeline (e.g., separate modules for RuntimeHelpers, 
    // Validation, and ExportResolution) to avoid this becoming a "God Function."
    // Currently, buildWModule is doing "The Grand Setup": resolving dependencies, filtering helpers, handling errors (BUG-05), and building the record. As this grows, it becomes a "God Function."
    // Splitting these into distinct passes (e.g., Discovery -> Optimization -> Validation -> Emission) makes it much easier to test and debug.

    // Use the BCL Registry to build all required helpers with dependency resolution.
    // BclRegistry.emitUsed handles:
    // 1. Building only the helpers in ctx.UsedHelpers
    // 2. Resolving transitive dependencies (e.g., $floatToStr → $intToStr + $strConcat)
    // 3. Returning them as WFuncDecl ready for emission
    let emitted = BclReg.emitUsed ctx @ fixedFunctions

    // an extern (`[<Import>] … = nativeOnly`) is imported only if a function that is kept calls it — a runtime
    // library declares hundreds, an app uses a few
    let called =
        let names = System.Collections.Generic.HashSet<string>()
        let rec visit (e: WExpr) =
            (match e with
             | WExpr.Call(n, _, _) | WExpr.TailCall(n, _, _) | WExpr.FuncRef n -> names.Add n |> ignore
             | _ -> ())
            WasmGc.Core.Traverse.children e |> List.iter visit
        emitted |> List.iter (fun f -> visit f.Body)
        for g in Seq.append ctx.VTableGlobals ctx.GlobalDecls do visit g.Init
        names

    let allFunctions = raiseHelpers ctx called @ emitted

    {
        Types = ctx.TypeDefs |> Seq.toList
        Imports =
            [   // User-declared external Wasm imports (via [<Import("name","module")>] on nativeOnly)
                yield! ctx.ExternImports.Values |> Seq.filter (fun i -> called.Contains i.CallName)
                // Built-in: consolePrint for printfn
                if called.Contains "consolePrint" then
                    yield { ModuleName = "env"; Name = "consolePrint"; CallName = ""
                            Desc = ImportFunc([WType.Ref(StringTypeIdx, false)], WType.Void) } ]
        Functions = allFunctions
        Globals =
            // $fsharp_exn_carrier: mutable anyref global used to pass exception objects
            // between throw and catch_all (WasmGC exception proposal has zero-payload tags).
            let carrierGlobal =
                { Name = "$fsharp_exn_carrier"
                  Type = WType.AnyRef
                  Init = WExpr.Const(WConst.Null WType.AnyRef)
                  Mutable = true
                  Exported = false }
            [ yield carrierGlobal
              yield! BclReg.globals ctx
              yield! ctx.VTableGlobals
              yield! ctx.GlobalDecls ]
        Exports =
            // Collect all exported functions
            let exportedFuncs =
                fixedFunctions
                |> List.filter (fun f -> f.Exported)
                |> List.map (fun f -> (f.Name, f))

            // BUG-05: Detect duplicate export names at compile time
            let duplicates =
                exportedFuncs
                |> List.groupBy fst
                |> List.choose (fun (name, items) ->
                    if items.Length > 1 then
                        Some(name, items |> List.map snd)
                    else None)

            // Emit warnings for duplicates
            if duplicates.Length > 0 then
                let dupNames = duplicates |> List.map fst |> String.concat ", "
                eprintfn "[WasmGc] WARNING BUG-05: Duplicate Wasm export names: %s. Use [<CompiledName(\"...\")>] to disambiguate or apply module qualification." dupNames

            [   // Linear memory export (index 0) must appear before function exports in the list
                if !ctx.HasLinearMemory then
                    yield { InternalName = "0"; ExportName = "memory"; Kind = ExportMemory }
                yield! exportedFuncs
                       |> List.map (fun (_, f) -> { InternalName = f.Name; ExportName = f.Name; Kind = ExportFunc }) ]
        DataSegments = []
        Tags = [ { Name = "$fsharp_exn"; ParamTypes = [] } ]
        Start = if ctx.InitSteps.Count > 0 then Some "$__init" else None
        HasLinearMemory = !ctx.HasLinearMemory
    }

/// Compile one Fable file INTO an existing ctx (multi-file accumulation).
/// Returns the updated ctx (KnownFuncs may grow; TypeDefs/Functions mutated in-place).
/// The com argument ensures GetEntity lookups use the current file's type-checker.
/// isLastFile controls whether functions keep their names (the entry project's files) or get the file name as prefix (every other file).
let processFileIntoCtx (ctx: Ctx) (com: ICompilerCore) (file: Fable.File) (isLastFile: bool) : Ctx =
    // Interop.fs is a Fable.Core stub that exists only for FCS type resolution.
    // Skip it entirely — our backend must never emit WasmGC code for it.
    let fileName = System.IO.Path.GetFileName(com.CurrentFile)
    if fileName = "Interop.fs" then
        { ctx with Compiler = com }
    else
    let stem = FileKeys.keyOf ctx com.CurrentFile
    // Update Compiler reference, and set library-context flags for the current file.
    let baseCtx = { ctx with
                        Compiler = com
                        CurrentFileStem = stem
                        IsLibraryContext = not isLastFile
                        NamePrefix = ""
                        FuncNameAlias = Map.empty }
    let ctx =
        // Fable puts file-level module functions at the top level (NOT inside ModuleDeclaration), so they are collected here
        // and prefixed with the file stem to avoid name collisions.
        let rec collectMembers (prefixed: MemberDecl -> bool) acc decls =
            (acc, decls) ||> List.fold (fun a d ->
                match d with
                | MemberDeclaration m when prefixed m -> Map.add m.Name (stem + "_" + m.Name) a
                | ModuleDeclaration md -> collectMembers prefixed a md.Members
                | _ -> a)
        let taken (name: string) = baseCtx.KnownFuncs.ContainsKey name || baseCtx.MutableGlobals.ContainsKey name
        if not isLastFile then
            // a library file: every function is internal and prefixed with the file stem, but for the ones a linked file names for the host
            let prefixed (m: MemberDecl) = taken m.Name || not (isNamedForHost baseCtx m)
            { baseCtx with FuncNameAlias = collectMembers prefixed Map.empty file.Declarations }
        else
            // a file of the entry project keeps its names (they are the exports), except where a file before it has the same
            // name already — `let tests` in several test modules is legal F#; the later ones are prefixed like library functions
            { baseCtx with FuncNameAlias = collectMembers (fun m -> taken m.Name) Map.empty file.Declarations }
    let declarations, genericOwners =
        let isGeneric (e: EntityRef) = com.GetEntity(e).GenericParameters |> List.exists (fun p -> not p.IsMeasure)
        let declarations, fields, generic = FableNormalize.staticFields stem isGeneric file.Declarations
        ctx.StaticFields.Clear()
        for KeyValue(owner, ofType) in fields do ctx.StaticFields.[owner] <- ofType
        let isStruct (e: EntityRef) = com.TryGetEntity(e) |> Option.exists (fun ent -> ent.IsValueType)
        let copied (t: Type) =
            match t with
            | Type.DeclaredType(entity, args) ->
                com.TryGetEntity(entity)
                |> Option.filter (fun ent -> ent.IsValueType && ent.IsFSharpRecord && ent.FSharpFields |> List.exists (fun f -> f.IsMutable))
                |> Option.map (fun ent ->
                    let bound = Map.ofList (List.zip (ent.GenericParameters |> List.map (fun p -> p.Name)) args)
                    entity, args, [ for f in ent.FSharpFields -> f.Name, substitute bound f.FieldType ])
            | _ -> None
        let structs: FableNormalize.Structs =
            { IsStruct = isStruct
              Copied = copied
              Refuse =
                fun name ->
                    WasmGc.Core.Diagnostics.unsupported ctx.Diagnostics $"a write to a [<Struct>] that cannot reach its holder ({name})"
                        "Assign the whole value where it is held (a mutable binding, a field, an array element), or return the new value." }
        FableNormalize.structValues structs (FableNormalize.structThis isStruct declarations), generic
    for owner in genericOwners do
        WasmGc.Core.Diagnostics.unsupported ctx.Diagnostics $"`static let` / `static member val` in the generic type {owner}"
            "Keep the value in a module, or in a type without type parameters."
    preScanGenerics ctx declarations
    // the builder of the structural `=`, `compare` and `hash` asks the dispatch for the bindings of a Set or a Map it meets as a field or an element
    collectionBindingsHook <- fun c w -> TransformDispatch.collectionBindings c transformExpr w
    for decl in declarations do
        for name in FableNormalize.assignedIdents decl do
            ctx.AssignedIdents.Add name |> ignore

    // ── Phase 1: Scope analysis ───────────────────────────────────────────────
    // Build ScopeMaps for all member functions so Scope.resolve can distinguish
    // LocalGet vs CapturedVar correctly in Phase 3.
    // Must run BEFORE processDecl so ctx.ScopeMaps is populated on first use.
    let scopeMaps = WasmGc.Pipeline.ScopeAnalyzer.analyzeModuleScope ctx declarations
    let ctx = { ctx with ScopeMaps = Map.fold (fun m k v -> Map.add k v m) ctx.ScopeMaps scopeMaps }

    (reserveTypes ctx declarations, declarations) ||> List.fold processDecl


/// Compile one file from scratch, producing a WModule. Used for single-file projects
/// and as the fallback; Pipeline.fs uses processFileIntoCtx for multi-file projects.
let transformFile (com: ICompilerCore) (file: Fable.File) : WModule =
    let ctx = Ctx.Create(com)
    let finalCtx = processFileIntoCtx ctx com file true  // single-file = always the "last" file
    // ── Flush diagnostics before emit ────────────────────────────────────────
    // Warnings are printed but don't abort; errors fail fast here before any
    // WASM binary is produced. This replaces the old scattered eprintfn calls.
    finalCtx.Diagnostics.FailOnErrors("Fable → WExpr")
    // (Errors abort here; WASMGC_ALLOW_ERRORS=1 to emit anyway.) Formerly: not called here — the validator in
    // buildWModule will catch structural errors more precisely. Use strict
    // validate flag instead for hard failures.
    buildWModule finalCtx

