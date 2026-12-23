module WasmGc.Transforms.TransformTest

open Fable
open Fable.AST
open Fable.AST.Fable
open WasmGc.Core.AST
open WasmGc.Runtime.Types
open WasmGc.Builder.Core
module VT = WasmGc.Runtime.VTable

let private typeTestCounter = ref 0

// ─────────────────────────────────────────────────────────────────
// Test translation
// ─────────────────────────────────────────────────────────────────

let transformTest
    (ctx: Ctx)
    (eval: Ctx -> Fable.Expr -> WExpr)
    (expr: Fable.Expr)
    (kind: TestKind) : WExpr =
    let wExpr = eval ctx expr // TODO: do this before we call it !
    match kind with
    | UnionCaseTest tag ->
        match exprWType wExpr with
        | WType.Ref(_, _) ->
            // Data-carrying DU: compare the stored tag field (field 0) against the expected tag.
            // NOTE: ref.test cannot be used here because WASM GC uses isorecursive type
            // equivalence — two subtypes with identical field structures (e.g. Result<int,int>
            // where both Ok(int) and Error(int) produce the same struct layout) are considered
            // the same type, so ref.test would incorrectly return 1 for the wrong case.
            WExpr.Compare(WCompareOp.Eq, WExpr.TagOf(wExpr), WExpr.Const(WConst.I32 tag))
        | _ ->
            // Enum-like DU: the i32 value IS the tag.
            WExpr.Compare(WCompareOp.Eq, wExpr, WExpr.Const(WConst.I32 tag))
    | OptionTest isSome ->
        // Use ref.is_null when the option is encoded as a nullable GC ref,
        // fall back to i32 == 0 / != 0 for the unresolved (mapType) fallback.
        match exprWType wExpr with
        | WType.Ref(_, _) ->
            if isSome then
                // Some → not null: i32.eqz(ref.is_null(...))
                refIsNotNull wExpr
            else
                // None → null: ref.is_null(...) → i32
                WExpr.RefIsNull(wExpr)
        | _ ->
            if isSome then
                WExpr.Compare(WCompareOp.Ne, wExpr, WExpr.Const(WConst.I32 0))
            else
                WExpr.Compare(WCompareOp.Eq, wExpr, WExpr.Const(WConst.I32 0))
    | ListTest isCons ->
        // Use ref.is_null for GC-encoded lists (null = empty, non-null = cons).
        // Fall back to i32 comparison if the list is i32-encoded (shouldn't happen now).
        match exprWType wExpr with
        | WType.Ref(_, _) ->
            if isCons then
                refIsNotNull wExpr
            else
                WExpr.RefIsNull(wExpr)
        | _ ->
            if isCons then
                WExpr.Compare(WCompareOp.Ne, wExpr, WExpr.Const(WConst.I32 0))
            else
                WExpr.Compare(WCompareOp.Eq, wExpr, WExpr.Const(WConst.I32 0))
    | TypeTest typ ->
        // Runtime type test: ref.test (ref $TypeIdx) against the typed exception/object.
        // Used for `:? SomeType` and `with :? SomeException as e` patterns.
        let local (value: WExpr) (body: WExpr -> WExpr) =
            let name = sprintf "$tt%d" (System.Threading.Interlocked.Increment typeTestCounter)
            WExpr.Let(name, value, body (WExpr.LocalGet(name, exprWType value)))
        let test (value: WExpr) =
            match typ with
            | Fable.Type.DeclaredType(entRef, _) ->
                match Map.tryFind entRef.FullName ctx.TypeRegistry with
                | Some typeIdx ->
                    WExpr.RefTest(value, WType.Ref(typeIdx, false))
                | None ->
                    // Type not (yet) registered — check GenericDuRegistry too
                    match ctx.GenericDuRegistry.TryGetValue(entRef.FullName) with
                    | true, typeIdx -> WExpr.RefTest(value, WType.Ref(typeIdx, false))
                    | false, _ ->
                        // An interface (`x :? IDisposable`, which F# writes for every `use` of a type that is not sealed): the value is an
                        // instance of one of the classes that implement it, or a box of the interface.
                        match ctx.VTableRegistry.TryGetValue entRef.FullName with
                        | true, (_, boxTypeIdx, _, _) ->
                            let implementors =
                                ctx.VTableImplRegistry.Keys
                                |> Seq.choose (fun (impl, iface) -> if iface = entRef.FullName then Map.tryFind impl ctx.TypeRegistry else None)
                                |> Seq.toList
                            local value (fun v ->
                                (boxTypeIdx :: implementors)
                                |> List.map (fun idx -> WExpr.RefTest(v, WType.Ref(idx, false)))
                                |> List.reduce (fun a b -> WExpr.Binary(WBinaryOp.Or, a, b, WType.I32)))
                        | false, _ -> WExpr.Const(WConst.I32 0)  // unknown type: test fails
            | _ ->
                // Primitive / other types can't be runtime-tested via ref.test
                WExpr.Const(WConst.I32 0)
        match exprWType wExpr, typ with
        // an interface value is a box: the test is about the object inside, not about the box
        | (WType.Ref(_, nullable) as boxTy), Fable.Type.DeclaredType(entRef, _) when VT.isBox ctx boxTy ->
            match ctx.VTableRegistry.TryGetValue entRef.FullName with
            // the interface the value already has: every object in such a box implements it
            | true, (_, boxTypeIdx, _, _) when boxTy = WType.Ref(boxTypeIdx, nullable) -> refIsNotNull wExpr
            | _ when nullable ->
                local wExpr (fun box -> WExpr.If(WExpr.RefIsNull box, WExpr.Const(WConst.I32 0), test (VT.boxedSelf box), WType.I32))
            | _ -> test (VT.boxedSelf wExpr)
        | _ -> test wExpr
