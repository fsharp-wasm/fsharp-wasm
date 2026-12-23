/// WasmGC vtable infrastructure for F# interface dispatch.
///
/// Design:
///   For each interface IFoo with methods M1, M2, ...:
///     - $IFoo_Mi_func  = WTypeDef.Func([EqRef; argi...], Ti)   -- method function type
///     - $IFoo_vtable   = WTypeDef.Struct([{m1: ref $IFoo_M1_func}; ...])
///     - $IFoo_box      = WTypeDef.Struct([{vtable: ref $vtable}; {self: EqRef}])
///
///   For each implementing type ConcreteT:
///     - $ConcreteT_IFoo_Mi_wrap(self: eqref, args...) → Ti   -- wrapper: cast + delegate
///     - $ConcreteT_IFoo_vtable : (ref $IFoo_vtable) = struct.new [ref.func $wrap1, ...]
///
///   TypeCast (obj :> IFoo):
///     struct.new $IFoo_box (global.get $ConcreteT_IFoo_vtable, obj)
///
///   CallVirtual(box, boxTypeIdx, vtableTypeIdx, methodIdx, funcTypeIdx, args, retTy)
///     → vtable dispatch using struct.get + call_ref
module WasmGc.Runtime.VTable

open WasmGc.Core.AST
open WasmGc.Runtime.Types

// ─────────────────────────────────────────────────────────────────
// Interface registration
// ─────────────────────────────────────────────────────────────────

/// Register an interface in the vtable system.
/// Creates vtable struct type and box struct type (idempotent — safe to call multiple times).
/// Returns (vtableTypeIdx, boxTypeIdx).
///
/// methodSigs = list of (methodName, paramTypes_without_self, returnType).
/// EqRef is automatically prepended to paramTypes to form the vtable functype.
let getOrRegisterInterface
        (ctx: Ctx)
        (ifaceName: string)
        (methodSigs: (string * WType list * WType) list) : int * int =
    registerInterfaceVTable ctx ifaceName methodSigs

// ─────────────────────────────────────────────────────────────────
// Implementation registration
// ─────────────────────────────────────────────────────────────────

/// Register an interface implementation for a concrete record/struct type.
/// Generates wrapper functions and a vtable global.
///
/// implTypeName:  the F# type full name (for registry key, e.g. "MyNS.Dog")
/// concreteTypeIdx: the WasmGC struct type index of the concrete type
/// ifaceName:     the interface full name
/// methodImpls:   list of (methodName, compiledFuncName, compiledParamTypes, compiledRetType)
///                compiledParamTypes INCLUDES the concrete-type self parameter as first element.
///
/// Generates:
///   $ImplType_IFoo_methodName_wrap(self: eqref, args...) → result
///     { ref.cast (ref $concreteType) (local.get $self); ... call $compiledFuncName }
///   $ImplType_IFoo_vtable global
let registerVTableImpl
        (ctx: Ctx)
        (implTypeName: string)
        (concreteTypeIdx: int)
        (ifaceName: string)
        (vtableTypeIdx: int)
        (boxTypeIdx: int)
        (funcTypeIndices: int list)
        (methodImpls: (string * string * WType list * WType) list) : unit =
    let key = (implTypeName, ifaceName)
    if ctx.VTableImplRegistry.ContainsKey(key) then ()  // already registered
    else

    // the key of a generic interface carries its instantiation (`I<i32,ref12>`): a name made of it must stay a valid identifier
    let safeIface = ifaceName |> String.map (fun c -> if System.Char.IsLetterOrDigit c || c = '_' || c = '.' || c = '`' then c else '_')

    let wrapperNames =
        methodImpls |> List.mapi (fun i (methodName, compiledFunc, compiledParams, compiledRet) ->
            let wrapperName = $"${implTypeName}_{safeIface}_{methodName}_wrap"
            let funcTypeIdx = funcTypeIndices.[i]

            // Wrapper params: (self: eqref, non-self args from compiled signature).
            // compiledParams[0] is the concrete self type; skip it and use EqRef instead.
            let wrapperArgs, bodyArgs =
                match compiledParams with
                | _ :: rest ->
                    // Wrapper takes eqref self + the rest positionally
                    let wrapperParams = ("$self", WType.EqRef) :: List.mapi (fun i ty -> $"$arg_{i}", ty) rest
                    let bodyArgExprs =
                        // First arg: cast eqref self to concrete type, then pass rest
                        WExpr.Cast(WExpr.LocalGet("$self", WType.EqRef), WType.Ref(concreteTypeIdx, false))
                        :: (rest |> List.mapi (fun i ty -> WExpr.LocalGet($"$arg_{i}", ty)))
                    wrapperParams, bodyArgExprs
                | [] ->
                    // No self param (unusual for interface methods, but handle gracefully)
                    [ "$self", WType.EqRef ], []

            let wrapperBody = WExpr.Call(compiledFunc, bodyArgs, compiledRet)
            let wrapperFunc : WFuncDecl =
                { Name = wrapperName
                  Params = wrapperArgs
                  Result = compiledRet
                  Locals = []
                  Body = wrapperBody
                  Exported = false }
            ctx.Functions.Add(wrapperFunc)
            wrapperName)

    // Vtable global: struct.new $vtable_type (ref.func wrap1, ref.func wrap2, ...)
    let vtableGlobalName = $"${implTypeName}_{safeIface}_vtable"
    let funcRefs = wrapperNames |> List.map WExpr.FuncRef
    let vtableInit = WExpr.StructNew(vtableTypeIdx, funcRefs, WType.Ref(vtableTypeIdx, false))
    let vtableGlobal : WGlobalDecl =
        { Name = vtableGlobalName
          Type = WType.Ref(vtableTypeIdx, false)
          Init = vtableInit
          Mutable = false
          Exported = false }
    ctx.VTableGlobals.Add(vtableGlobal)
    ctx.VTableImplRegistry.[key] <- vtableGlobalName

/// Wire a concrete type to the interfaces it implements: register each interface (a no-op when its declaration
/// already did) and give the type a vtable whose slots are filled by member name, in whatever order the type
/// implements them.  `members` are (interface, member name, compiled function, compiled parameters with the concrete
/// self first, result type).  A type that does not implement exactly the members of an interface, or whose compiled
/// signature differs from the slot's, is reported as unsupported instead of producing an invalid module.
let wireImplementation
        (ctx: Ctx)
        (implTypeName: string)
        (concreteTypeIdx: int)
        (members: (string * string * string * WType list * WType) list) : unit =
    let nonSelf (ps: WType list) = match ps with _ :: rest -> rest | [] -> []
    for (ifaceName, methods) in members |> List.groupBy (fun (iface, _, _, _, _) -> iface) do
        let methodSigs = methods |> List.map (fun (_, name, _, ps, ret) -> name, nonSelf ps, ret)
        let vtableTypeIdx, boxTypeIdx = getOrRegisterInterface ctx ifaceName methodSigs
        let _, _, funcTypeIndices, methodNames = ctx.VTableRegistry.[ifaceName]
        let byName = methods |> List.map (fun (_, name, func, ps, ret) -> name, (name, func, ps, ret)) |> Map.ofList
        let slots = methodNames |> List.map (fun n -> Map.tryFind n byName)
        if methods.Length <> methodNames.Length || not (slots |> List.forall Option.isSome) then
            WasmGc.Core.Diagnostics.unsupported ctx.Diagnostics
                $"'{implTypeName}' implements {methods.Length} member(s) of '{ifaceName}', which has {methodNames.Length} slot(s)"
                "Virtual dispatch needs every member of an abstract class / interface implemented by every implementor (a default member inherited from the base is not supported yet)."
        else
            let impls = slots |> List.choose id
            // a slot is (eqref, args) -> result: an implementation compiled to another signature cannot sit in it
            let mismatch =
                List.zip funcTypeIndices impls
                |> List.tryFind (fun (slotType, (_, _, ps, ret)) -> ctx.GetOrAddFuncType(WType.EqRef :: nonSelf ps, ret) <> slotType)
            match mismatch with
            | None -> registerVTableImpl ctx implTypeName concreteTypeIdx ifaceName vtableTypeIdx boxTypeIdx funcTypeIndices impls
            | Some(_, (name, _, _, _)) ->
                WasmGc.Core.Diagnostics.unsupported ctx.Diagnostics
                    $"'{implTypeName}.{name}' is compiled to a different signature than the slot '{name}' of '{ifaceName}'"
                    "Every implementation of an interface member must take and return the same types as the interface declares."

/// The vtable slot of the interface `ifaceName` that one of `names` selects (a property `Bounds` is the slot `get_Bounds`).
let tryFindMemberSlot (ctx: Ctx) (ifaceName: string) (names: string list) : int option =
    match ctx.VTableRegistry.TryGetValue ifaceName with
    | true, (_, _, _, methodNames) -> names |> List.tryPick (fun n -> List.tryFindIndex ((=) n) methodNames)
    | _ -> None

// ─────────────────────────────────────────────────────────────────
// Unboxing: `match o with :? Square` of an interface value
// ─────────────────────────────────────────────────────────────────

/// Is this the type of an interface value, the box of its vtable and the object?
let isBox (ctx: Ctx) (ty: WType) =
    match ty with
    | WType.Ref(idx, _) -> ctx.VTableRegistry.Values |> Seq.exists (fun (_, box, _, _) -> box = idx)
    | _ -> false

/// The object an interface value holds: what a type test and a cast are about.
let boxedSelf (box: WExpr) : WExpr = WExpr.StructGet(box, 1, WType.EqRef)

// ─────────────────────────────────────────────────────────────────
// Boxing: (obj :> IFoo)
// ─────────────────────────────────────────────────────────────────

/// Emit a box struct that wraps a concrete object as an interface value.
/// Returns: struct.new $box_type (global.get $vtable_global, obj)
///
/// obj must already be typed as the concrete struct ref (WType.Ref(concreteTypeIdx, false)).
let emitBox
        (ctx: Ctx)
        (obj: WExpr)
        (implTypeName: string)
        (ifaceName: string)
        (boxTypeIdx: int) : WExpr =
    let key = (implTypeName, ifaceName)
    match ctx.VTableImplRegistry.TryGetValue(key) with
    | true, vtableGlobalName ->
        let vtableTypeIdx, _, _, _ = ctx.VTableRegistry.[ifaceName]
        let vtableGet = WExpr.GlobalGet(vtableGlobalName, WType.Ref(vtableTypeIdx, false))
        WExpr.StructNew(boxTypeIdx, [vtableGet; obj], WType.Ref(boxTypeIdx, false))
    | false, _ ->
        // the reason (usually a "Not supported" error for the implementation itself) is in the diagnostics; the
        // compile stops after this phase, so the placeholder never reaches the validator
        WasmGc.Core.Diagnostics.unsupported ctx.Diagnostics
            $"'{implTypeName}' used as '{ifaceName}', but it has no vtable"
            "See the earlier errors for this type: its members could not be matched to the slots of the interface / abstract class."
        obj

// ─────────────────────────────────────────────────────────────────
// Downcasts: `:? T as x`, `o :?> T`
// ─────────────────────────────────────────────────────────────────

let private castCounter = ref 0

/// The interface whose box is the struct `typeIdx`
let private interfaceOfBox (ctx: Ctx) (typeIdx: int) =
    ctx.VTableRegistry
    |> Seq.tryPick (fun (KeyValue(ifaceName, (_, boxTypeIdx, _, _))) -> if boxTypeIdx = typeIdx then Some ifaceName else None)

/// The classes of the program that implement an interface; a derived class is declared after its base and a test for the base
/// holds for both, so it comes first
let private classesOf (ctx: Ctx) (ifaceName: string) =
    [ for (implTypeName, iface) in ctx.VTableImplRegistry.Keys do
          if iface = ifaceName then
              match Map.tryFind implTypeName ctx.TypeRegistry with
              | Some idx -> yield implTypeName, idx
              | None -> () ]
    |> List.sortByDescending snd

/// An interface value as another interface: the object boxed anew, with the vtable of the class it turns out to be.
/// `otherwise` says what an object of no such class is, given the box and the object
let private rebox (ctx: Ctx) (ifaceName: string) (boxTypeIdx: int) (otherwise: WExpr -> WExpr -> WExpr) (box: WExpr) : WExpr =
    let boxTy = WType.Ref(boxTypeIdx, false)
    let name = sprintf "$rebox%d" (System.Threading.Interlocked.Increment castCounter)
    let original = WExpr.LocalGet(name, exprWType box)
    let self = WExpr.LocalGet(name + "self", WType.EqRef)

    let boxed =
        List.foldBack
            (fun (implTypeName, idx) rest ->
                let classTy = WType.Ref(idx, false)
                let asIface = emitBox ctx (WExpr.Cast(self, classTy)) implTypeName ifaceName boxTypeIdx
                WExpr.If(WExpr.RefTest(self, classTy), asIface, rest, boxTy))
            (classesOf ctx ifaceName)
            (WExpr.Cast(otherwise original self, boxTy))

    WExpr.Let(name, box, WExpr.Let(name + "self", boxedSelf original, boxed))

/// `value` downcast to the struct `typeIdx`.  Of an interface value the object inside is meant: cast to a class, or boxed
/// anew where the target is another interface; an object that is not that fails the cast
let castTo (ctx: Ctx) (typeIdx: int) (value: WExpr) : WExpr =
    let target = WType.Ref(typeIdx, false)

    match exprWType value with
    | WType.Ref(source, _) as ty when source <> typeIdx && isBox ctx ty ->
        match interfaceOfBox ctx typeIdx with
        | Some ifaceName -> rebox ctx ifaceName typeIdx (fun _ self -> self) value
        | None -> WExpr.Cast(boxedSelf value, target)
    | _ -> WExpr.Cast(value, target)

/// An interface value as an interface it inherits (`x :> IBase`): the vtable is another one.  An object of no class the
/// program knows keeps its box, which is right where the two interfaces have the same slots
let upcastBox (ctx: Ctx) (typeIdx: int) (value: WExpr) : WExpr =
    match exprWType value, interfaceOfBox ctx typeIdx with
    | WType.Ref(source, false), Some ifaceName when source <> typeIdx && not (List.isEmpty (classesOf ctx ifaceName)) ->
        rebox ctx ifaceName typeIdx (fun box _ -> box) value
    | _ -> value

// ─────────────────────────────────────────────────────────────────
// Dispatch: call interface method on a box
// ─────────────────────────────────────────────────────────────────

/// Emit a vtable dispatch call.
/// Returns CallVirtual(box, boxTypeIdx, vtableTypeIdx, methodIdx, funcTypeIdx, args, retTy).
let emitCallVirtual
        (ifaceName: string)
        (vtableTypeIdx: int)
        (boxTypeIdx: int)
        (funcTypeIndices: int list)
        (methodIdx: int)
        (box: WExpr)
        (args: WExpr list)
        (retTy: WType) : WExpr =
    let funcTypeIdx = funcTypeIndices.[methodIdx]
    WExpr.CallVirtual(box, boxTypeIdx, vtableTypeIdx, methodIdx, funcTypeIdx, args, retTy)
