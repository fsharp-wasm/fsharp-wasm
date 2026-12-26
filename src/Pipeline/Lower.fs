/// Phase 4b: WExpr Lowering — HIR → LIR
///
/// Makes compiler-managed temporaries explicit Let-bound variables so that Emit is a
/// pure 1:1 WExpr→Instr serializer:
///
///   ClosureApply / TailCallRef  → Let($lo_clo_N, cast, CallRef(…))      (explicit calling convention)
///   SwitchInt                   → Let($lo_sw_N, scrut, if-chain)        (no br_table nesting subtleties)
///   TryCatch(_, _, Some fin)    → try/catch + explicit finalizer paths  (Emit never saw `fin`)
///   TryCatch with a reference result → the value goes through a local (V8 12.4 mis-runs a `try_table` with a ref result)
///
/// Pipeline position: AFTER Phase 4 (Normalize), BEFORE Phase 5 (Locals).
///
/// The traversal is `Traverse.rewrite`, i.e. it is exhaustive by construction.  The
/// previous hand-written recursion skipped `Return`, `Continue` and `CallRef` children, so
/// ClosureApply nodes below them reached the emitter un-lowered.
module WasmGc.Pipeline.Lower

open WasmGc.Core.AST
open WasmGc.Core.Traverse

// ─────────────────────────────────────────────────────────────────
// Fresh name generation
// ─────────────────────────────────────────────────────────────────

let private lowerCounter = ref 0
let private freshLow (tag: string) =
    let n = System.Threading.Interlocked.Increment(lowerCounter)
    sprintf "$lo_%s_%d" tag n

let private exnCarrier = "$fsharp_exn_carrier"

// ─────────────────────────────────────────────────────────────────
// Node lowering
// ─────────────────────────────────────────────────────────────────

/// ClosureApply / TailCallRef → Let(tmp, Cast(clo, ClosureBase), call_ref(code))
///
/// ABI: call_ref $fti (self :: args) (struct.get $ClosureBase 0 self).
/// `cti` MUST be a ClosureBase struct: index 0 is the field-less `$AnyFn`, where
/// `struct.get 0` cannot validate.  `Runtime.fixClosureApply` guarantees cti > 0 for
/// every node before this phase runs; a violation is a compiler bug, so fail loudly.
let private lowerClosureCall (tag: string) (mk: int * WExpr list * WExpr * WType -> WExpr)
                             (clo: WExpr) (args: WExpr list) (fti: int) (cti: int) (retTy: WType) =
    if cti <= 0 then
        failwithf "Lower: closure call (func type %d) has no ClosureBase type — Runtime.fixClosureApply was not applied" fti
    let tmp     = freshLow tag
    let baseTy  = WType.Ref(cti, false)
    let self    = WExpr.LocalGet(tmp, baseTy)
    let codePtr = WExpr.StructGet(self, 0, WType.Ref(fti, false))
    let realArgs = args |> List.filter (fun a -> exprWType a <> WType.Void)
    WExpr.Let(tmp, WExpr.Cast(clo, baseTy), mk (fti, self :: realArgs, codePtr, retTy))

/// SwitchInt → Let(tmp, scrut, if tmp == k0 then e0 else if tmp == k1 …  else default)
let private lowerSwitch (scrut: WExpr) (cases: (int * WExpr) list) (def: WExpr) (retTy: WType) =
    let tmp = freshLow "sw"
    let get = WExpr.LocalGet(tmp, WType.I32)
    let chain =
        List.foldBack
            (fun (k, body) rest ->
                WExpr.If(WExpr.Compare(WCompareOp.Eq, get, WExpr.Const(WConst.I32 k)), body, rest, retTy))
            cases def
    WExpr.Let(tmp, scrut, chain)

/// `try body with h` of type `ty`.  V8 12.4 (Node 22) runs a `try_table` whose result is a reference wrongly (the module traps
/// with `unreachable`; Node 24 is fine), so a try/with that yields a reference keeps its value in a local instead:
///
///   let mutable r = null in (try r <- body with h -> r <- h'); r
let private mkTry (body: WExpr) (catch: (string * WExpr) option) (ty: WType) : WExpr =
    match ty with
    | WType.Ref(idx, nullable) ->
        let tmp = freshLow "tr"
        let slotTy = WType.Ref(idx, true)
        let store e = WExpr.Assign(tmp, e)
        let guarded = WExpr.TryCatch(store body, catch |> Option.map (fun (name, h) -> name, store h), None, WType.Void)
        let value = WExpr.LocalGet(tmp, slotTy)
        WExpr.LetMut(tmp, WExpr.Const(WConst.Null slotTy), WExpr.Sequence [ guarded; (if nullable then value else WExpr.Cast(value, ty)) ])
    | _ -> WExpr.TryCatch(body, catch, None, ty)

/// try body [with h] finally fin
///
///   let r = try (try body with h) with _ -> { let e = carrier; fin; carrier <- e; rethrow }
///   fin; r
///
/// The exception payload lives in a global, so it is saved around the finalizer (which may
/// itself throw and catch) and restored before rethrowing.
let private lowerTryFinally (body: WExpr) (catch: (string * WExpr) option) (fin: WExpr) (ty: WType) =
    let inner = match catch with Some _ -> mkTry body catch ty | None -> body
    let saved = freshLow "exn"
    let onExn =
        WExpr.Let(saved, WExpr.GlobalGet(exnCarrier, WType.AnyRef),
            WExpr.Sequence
                [ fin
                  WExpr.GlobalSet(exnCarrier, WExpr.LocalGet(saved, WType.AnyRef))
                  WExpr.Throw WExpr.Nop ])
    let guarded = mkTry inner (Some("$lo_exn", onExn)) ty
    match ty with
    | WType.Void -> WExpr.Sequence [ guarded; fin ]
    | _ ->
        let res = freshLow "try"
        WExpr.Let(res, guarded, WExpr.Sequence [ fin; WExpr.LocalGet(res, ty) ])

let private lowerNode (e: WExpr) : WExpr option =
    match e with
    | WExpr.ClosureApply(clo, args, fti, cti, _, ret) ->
        Some(lowerClosureCall "clo" WExpr.CallRef clo args fti cti ret)
    | WExpr.TailCallRef(clo, args, fti, cti, _, ret) ->
        Some(lowerClosureCall "tail" WExpr.ReturnCallRef clo args fti cti ret)
    | WExpr.SwitchInt(s, cases, def, ret) -> Some(lowerSwitch s cases def ret)
    | WExpr.TryCatch(body, catch, Some fin, ty) -> Some(lowerTryFinally body catch fin ty)
    | WExpr.TryCatch(body, catch, None, (WType.Ref _ as ty)) -> Some(mkTry body catch ty)
    | _ -> None

let lowerExpr (e: WExpr) : WExpr = rewrite lowerNode e

let lowerFunc   (f: WFuncDecl) : WFuncDecl = { f with Body = lowerExpr f.Body }
// ─────────────────────────────────────────────────────────────────
// Fields and elements of type unit
// ─────────────────────────────────────────────────────────────────

/// A record, tuple or union leaves a `unit` field out.  Where a struct still has one (the head of a `unit list`, whose tail has to stay field 1; a generic struct instantiated with unit),
/// and in a `unit[]`, it is an i32 nobody reads: the type says so, a write puts 0 there after the expression was run, and a read of it is dropped.  (The encoders would write no
/// field or element type at all: a struct with every later index wrong, an array that does not validate.)
let private unitSlotType (td: WTypeDeclEntry) : WTypeDeclEntry =
    match td.Def with
    | WTypeDef.Struct(fields, super) when fields |> List.exists (fun f -> f.Type = WType.Void) ->
        { td with Def = WTypeDef.Struct(fields |> List.map (fun f -> if f.Type = WType.Void then { f with Type = WType.I32 } else f), super) }
    | WTypeDef.Array(WType.Void, isMutable) -> { td with Def = WTypeDef.Array(WType.I32, isMutable) }
    | _ -> td

let private isUnit (e: WExpr) = exprWType e = WType.Void

/// The value of a unit slot: the expression for its effect, then 0.
let private slot (e: WExpr) = if isUnit e then WExpr.Sequence [ e; WExpr.Const(WConst.I32 0) ] else e

let private fillUnitSlots (fieldCounts: Map<int, int>) (unitArrays: Set<int>) (expr: WExpr) : WExpr option =
    match expr with
    | WExpr.StructNew(typeIdx, args, ty) when args |> List.exists isUnit && Map.tryFind typeIdx fieldCounts = Some args.Length ->
        Some(WExpr.StructNew(typeIdx, List.map slot args, ty))
    | WExpr.StructGet(obj, fieldIdx, WType.Void) -> Some(WExpr.Sequence [ WExpr.StructGet(obj, fieldIdx, WType.I32); WExpr.Nop ])
    | WExpr.ArrayNewFixed(typeIdx, elems, ty) when unitArrays.Contains typeIdx && List.exists isUnit elems ->
        Some(WExpr.ArrayNewFixed(typeIdx, List.map slot elems, ty))
    | WExpr.ArrayNew(typeIdx, size, init, ty) when unitArrays.Contains typeIdx && isUnit init -> Some(WExpr.ArrayNew(typeIdx, size, slot init, ty))
    | WExpr.ArraySet(arr, index, value) when isUnit value -> Some(WExpr.ArraySet(arr, index, slot value))
    | WExpr.ArrayGet(arr, index, WType.Void) -> Some(WExpr.Sequence [ WExpr.ArrayGet(arr, index, WType.I32); WExpr.Nop ])
    | _ -> None

// ─────────────────────────────────────────────────────────────────
// Long array literals
// ─────────────────────────────────────────────────────────────────

/// An engine takes no `array.new_fixed` of more elements than this (V8: kV8MaxWasmArrayNewFixedLength; the module validates and then does not instantiate).
[<Literal>]
let MaxFixedElements = 10000

/// The little-endian bytes of a literal whose elements are all numbers known here; None when one of them is not.
let private constantBytes (elem: WType) (values: WExpr list) : byte array option =
    let bytes (value: WExpr) : byte array option =
        match elem, value with
        | WType.I8, WExpr.Const(WConst.I32 v) -> Some [| byte v |]
        | WType.I16, WExpr.Const(WConst.I32 v) -> Some(System.BitConverter.GetBytes(uint16 v))
        | WType.I32, WExpr.Const(WConst.I32 v) -> Some(System.BitConverter.GetBytes v)
        | WType.I64, WExpr.Const(WConst.I64 v) -> Some(System.BitConverter.GetBytes v)
        | WType.F32, WExpr.Const(WConst.F32 v) -> Some(System.BitConverter.GetBytes v)
        | WType.F64, WExpr.Const(WConst.F64 v) -> Some(System.BitConverter.GetBytes v)
        | _ -> None
    let out = ResizeArray<byte>()
    let known =
        values |> List.forall (fun v ->
            match bytes v with
            | Some b -> out.AddRange b; true
            | None -> false)
    if known then Some(out.ToArray()) else None

/// Constants come from a data segment; a literal with computed elements is allocated with its first one and filled element by element (the order of evaluation is kept).
let private lowerLongLiteral (elements: Map<int, WType>) (fresh: unit -> string) (expr: WExpr) : WExpr option =
    match expr with
    | WExpr.ArrayNewFixed(typeIdx, values, ty) when values.Length > MaxFixedElements ->
        match constantBytes elements.[typeIdx] values with
        | Some bytes -> Some(WExpr.ArrayNewData(typeIdx, bytes, values.Length, ty))
        | None ->
            let name = fresh ()
            let array = WExpr.LocalGet(name, ty)
            let sets = values.Tail |> List.mapi (fun i v -> WExpr.ArraySet(array, WExpr.Const(WConst.I32(i + 1)), v))
            Some(WExpr.Let(name, WExpr.ArrayNew(typeIdx, WExpr.Const(WConst.I32 values.Length), values.Head, ty), WExpr.Sequence(sets @ [ array ])))
    | _ -> None

let lowerModule (wmod: WModule) : WModule =
    let types = List.map unitSlotType wmod.Types
    let elements =
        types
        |> List.mapi (fun i td -> match td.Def with WTypeDef.Array(elem, _) -> Some(i, elem) | _ -> None)
        |> List.choose id
        |> Map.ofList
    let literals = ref 0
    let fresh () =
        literals.Value <- literals.Value + 1
        "$long" + string literals.Value
    let fieldCounts =
        wmod.Types
        |> List.mapi (fun i td -> match td.Def with WTypeDef.Struct(fields, _) -> Some(i, fields.Length) | _ -> None)
        |> List.choose id
        |> Map.ofList
    let unitArrays =
        wmod.Types |> List.indexed |> List.choose (fun (i, td) -> match td.Def with WTypeDef.Array(WType.Void, _) -> Some i | _ -> None) |> Set.ofList
    let lower (f: WFuncDecl) =
        let low = lowerFunc f
        { low with Body = low.Body |> rewrite (fillUnitSlots fieldCounts unitArrays) |> rewrite (lowerLongLiteral elements fresh) }
    { wmod with Types = types; Functions = List.map lower wmod.Functions }
