/// Phase 4b: WExpr Lowering — HIR → LIR
///
/// Makes compiler-managed temporaries explicit Let-bound variables so that Emit is a
/// pure 1:1 WExpr→Instr serializer:
///
///   ClosureApply / TailCallRef  → Let($lo_clo_N, cast, CallRef(…))      (explicit calling convention)
///   SwitchInt                   → Let($lo_sw_N, scrut, if-chain)        (no br_table nesting subtleties)
///   TryCatch(_, _, Some fin)    → try/catch + explicit finalizer paths  (Emit never saw `fin`)
///   TryCatch with a reference result → the value goes through a local (V8 12.4 mis-runs a `try_table` with a ref result)
///   the cons cell of a `unit list`   → one field, the tail (a `unit` has no slot)
///
/// Pipeline position: AFTER Phase 4 (Normalize), BEFORE Phase 5 (Locals).
///
/// The traversal is `Traverse.rewrite`, i.e. it is exhaustive by construction.  The
/// previous hand-written recursion skipped `Return`, `Continue` and `CallRef` children, so
/// ClosureApply nodes below them reached the emitter un-lowered.
module WasmGc.Pipeline.Lower

open WasmGc.Core.AST
open WasmGc.Core.Traverse
open WasmGc.Runtime.Types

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

// ── A list of `unit` ──────────────────────────────────────────────────────────

/// A struct has no slot for a field of type `unit`.  Records, tuples, options and union cases leave such a field out where their struct is
/// registered and count their indices accordingly; the cons cell of a `unit list` keeps head and tail in its definition, so that every list
/// operation is written once.  These are those cells.
let private unitCells (types: WTypeDeclEntry list) : Set<int> =
    types
    |> List.indexed
    |> List.choose (fun (index, t) ->
        match t.Def with
        | WTypeDef.Struct([ head; _ ], Some parent) when parent = ListBaseTypeIdx && head.Type = WType.Void -> Some index
        | _ -> None)
    |> Set.ofList

/// For such a cell the tail is field 0, the head is nothing (the cell is still evaluated) and a new cell is made of its tail alone.
let private lowerUnitCell (cells: Set<int>) (e: WExpr) : WExpr option =
    let isCell o = match exprWType o with WType.Ref(index, _) -> cells.Contains index | _ -> false
    match e with
    | WExpr.StructGet(o, 0, _) when isCell o -> Some(WExpr.Sequence [ o; WExpr.Nop ])
    | WExpr.StructGet(o, 1, ty) when isCell o -> Some(WExpr.StructGet(o, 0, ty))
    | WExpr.StructSet(o, 1, value) when isCell o -> Some(WExpr.StructSet(o, 0, value))
    | WExpr.StructNew(index, [ head; tail ], ty) when cells.Contains index -> Some(WExpr.Sequence [ head; WExpr.StructNew(index, [ tail ], ty) ])
    | _ -> None

let lowerExpr (e: WExpr) : WExpr = rewrite lowerNode e

let lowerModule (wmod: WModule) : WModule =
    let cells = unitCells wmod.Types
    let lower = lowerExpr >> if cells.IsEmpty then id else rewrite (lowerUnitCell cells)
    { wmod with Functions = wmod.Functions |> List.map (fun f -> { f with Body = lower f.Body }) }
