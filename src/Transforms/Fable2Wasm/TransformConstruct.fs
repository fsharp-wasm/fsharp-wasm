module WasmGc.Transforms.TransformConstruct

open Fable
open Fable.AST
open Fable.AST.Fable
open WasmGc.Core.AST
open WasmGc.Runtime.Types
open WasmGc.Builder.Core
open WasmGc.Transforms.Show

module VT = WasmGc.Runtime.VTable

/// Baut eine If-Then-Else Wasm-Expression
let buildIf (wGuard: WExpr) (wThen: WExpr) (wElse: WExpr) (ty: WType) =
    WExpr.If(wGuard, wThen, wElse, ty)

/// Baut eine Wasm While-Schleife
let buildWhile (wGuard: WExpr) (wBody: WExpr) =
    let label = "$while"
    let loopBody =
        WExpr.If(
            wGuard,
            WExpr.Sequence [wBody; WExpr.Continue(label, [])],
            WExpr.Nop,
            WType.Void
        )
    WExpr.Loop(label, loopBody, WType.Void)

let buildFor
    (ctx: Ctx)
    (ident: Ident)
    (wStart: WExpr)
    (wLimit: WExpr)
    (wBody: WExpr)
    isUp =
    let label = "$for"

    let cmpOp = if isUp then WCompareOp.LeS else WCompareOp.GeS
    let stepOp = if isUp then WBinaryOp.Add else WBinaryOp.Sub
    // let i = start
    // loop $for {
    //   if (i <= limit) { body; i = i + 1; continue $for }
    // }
    let loopBody =
        WExpr.If(
            WExpr.Compare(cmpOp, WExpr.LocalGet(ident.Name, WType.I32), localGet "$limit" WType.I32),
            WExpr.Sequence [
                wBody
                WExpr.Assign(ident.Name, WExpr.Binary(stepOp, WExpr.LocalGet(ident.Name, WType.I32), i32One, WType.I32))
                WExpr.Continue(label, [])
            ],
            WExpr.Nop,
            WType.Void
        )
    WExpr.Let(ident.Name, wStart,
        WExpr.Let("$limit", wLimit,
            WExpr.Loop(label, loopBody, WType.Void)))

/// Whether the struct type `typeIdx` is declared below `ancestor`.
let rec private descendsFrom (ctx: Ctx) (typeIdx: int) (ancestor: int) : bool =
    match ctx.TypeDefs.[typeIdx].Def with
    | WTypeDef.Struct(_, Some parent) -> parent = ancestor || descendsFrom ctx parent ancestor
    | _ -> false

// ── Type cast ─────────────────────────────────────────
/// Baut einen TypeCast
let buildTypeCast (ctx: Ctx) (wExpr: WExpr) (targetFableType: Fable.Type) : WExpr =
    let srcTy = exprWType wExpr
    // Use mapTypeKnown so DeclaredType → Ref(typeIdx) when registered (vs. mapType → I32).
    let dstTyKnown = mapTypeKnown ctx targetFableType
    let dstTy = mapType targetFableType
    // `ignore x` arrives as a cast to unit: evaluate for effect and discard the value.  Test the Fable type —
    // unit may map to i32 as a value, in which case the types below would look equal and the value would stay
    // on the stack (e.g. when it is the whole body of a unit lambda).
    if targetFableType = Fable.Type.Unit && srcTy <> WType.Void then WExpr.Sequence [wExpr; WExpr.Nop]
    elif srcTy = dstTyKnown then wExpr
    else
        match srcTy, dstTyKnown with
        // ── Interface box → the class inside (`:? Square as s`, `o :?> Square`) ─
        | WType.Ref(_, _), WType.Ref(typeIdx, _) when VT.isBox ctx srcTy && not (VT.isBox ctx dstTyKnown) -> VT.castTo ctx typeIdx wExpr
        // ── Interface box → an interface it inherits ─
        | WType.Ref(_, _), WType.Ref(typeIdx, _) when VT.isBox ctx srcTy -> VT.upcastBox ctx typeIdx wExpr
        // ── Down a class hierarchy (`:? Square as s`, `o :?> Square`, the exception a handler caught as `exn`) ─
        | WType.Ref(source, _), WType.Ref(typeIdx, _) when source <> typeIdx && descendsFrom ctx typeIdx source -> WExpr.Cast(wExpr, WType.Ref(typeIdx, false))
        // ── AnyRef → concrete struct ref: ref.cast (used in exception catch bindings) ─
        | WType.AnyRef, WType.Ref(typeIdx, _) -> WExpr.Cast(wExpr, WType.Ref(typeIdx, false))
        // ── Nullable ref → concrete non-null ref: ref.cast ─
        | WType.Ref(_, true), WType.Ref(typeIdx, false) -> WExpr.Cast(wExpr, WType.Ref(typeIdx, false))
        | _ ->
            match srcTy, dstTy with
            // ── Truncation (float → int): saturating like .NET 9+ (NaN → 0, out of range → MIN / MAX), never traps ───
            | WType.F64, WType.I32 -> WExpr.Unary(WUnaryOp.TruncSatF64S, wExpr, WType.I32)
            | WType.F32, WType.I32 -> WExpr.Unary(WUnaryOp.TruncSatF32S, wExpr, WType.I32)
            | WType.F64, WType.I64 -> WExpr.Unary(WUnaryOp.TruncSatF64S, wExpr, WType.I64)
            | WType.F32, WType.I64 -> WExpr.Unary(WUnaryOp.TruncSatF32S, wExpr, WType.I64)
            // ── Wrap / Extend (int width changes) ─
            | WType.I64, WType.I32 -> WExpr.Unary(WUnaryOp.WrapI64,      wExpr, WType.I32)
            | WType.I32, WType.I64 -> WExpr.Unary(WUnaryOp.ExtendI32S,   wExpr, WType.I64)
            // ── Convert (int → float) ─────
            | WType.I32, WType.F64 -> WExpr.Unary(WUnaryOp.ConvertI32S,  wExpr, WType.F64)
            | WType.I64, WType.F64 -> WExpr.Unary(WUnaryOp.ConvertI64S,  wExpr, WType.F64)
            | WType.I32, WType.F32 -> WExpr.Unary(WUnaryOp.ConvertI32S,  wExpr, WType.F32)
            | WType.I64, WType.F32 -> WExpr.Unary(WUnaryOp.ConvertI64S,  wExpr, WType.F32)
            // ── Float width changes ────────
            | WType.F32, WType.F64 -> WExpr.Unary(WUnaryOp.PromoteF32,   wExpr, WType.F64)
            | WType.F64, WType.F32 -> WExpr.Unary(WUnaryOp.DemoteF64,    wExpr, WType.F32)
            // ── Interface boxing: upcasting a concrete struct ref to an interface type ──
            | WType.Ref(concreteTypeIdx, false), WType.I32 ->
                // Interface types currently map to I32 (not yet registered in TypeRegistry).
                // If the target is a known interface in VTableRegistry, emit a box.
                match targetFableType with
                | Fable.Type.DeclaredType(targetEntRef, targetArgs) ->
                    let ifaceName = interfaceKeyOf ctx targetEntRef targetArgs
                    match ctx.VTableRegistry.TryGetValue(ifaceName) with
                    | true, (_, boxTypeIdx, _, _) ->
                        match ctx.TypeRegistry |> Map.tryFindKey (fun _ idx -> idx = concreteTypeIdx) with
                        | Some implTypeName ->
                            VT.emitBox ctx wExpr implTypeName ifaceName boxTypeIdx
                        | None -> wExpr
                    | false, _ -> wExpr
                | _ -> wExpr
            // ── Unsupported / same ref type → passthrough ─
            | _ -> wExpr

/// convert Fable consts in Wasm consts
let rec transformValue (ctx: Ctx) (kind: ValueKind) (eval: Ctx -> Fable.Expr -> WExpr) : WExpr =
    match kind with
    | UnitConstant -> WExpr.Nop
    // `this` inside a constructor body: the instance the constructor is initialising (see Fable2Wasm, class constructors)
    | ThisValue _ ->
        match Map.tryFind "$this" ctx.Locals with
        | Some t -> WExpr.LocalGet("$this", t)
        | None -> WExpr.Nop
    | BoolConstant b -> WExpr.Const(WConst.I32(if b then 1 else 0))
    | CharConstant c -> WExpr.Const(WConst.I32(int c))
    | StringConstant s ->
        // Encode string as (array i32) — each element is a UTF-16 code unit.
        let strType = WType.Ref(StringTypeIdx, false)
        if s.Length = 0 then
            WExpr.ArrayNewFixed(StringTypeIdx, [], strType)
        else
            let chars = s |> Seq.map (fun c -> WExpr.Const(WConst.I32(int c))) |> Seq.toList
            WExpr.ArrayNewFixed(StringTypeIdx, chars, strType)

    | StringTemplate(_, parts, holes) ->
        // F# interpolated string: "...{hole0}...{hole1}..."
        // parts.Length = holes.Length + 1; interleave them and concatenate.
        let strRef = WType.Ref(StringTypeIdx, false)
        let emitStr (s: string) =
            if s.Length = 0 then WExpr.ArrayNewFixed(StringTypeIdx, [], strRef)
            else WExpr.ArrayNewFixed(StringTypeIdx, s |> Seq.map (fun c -> WExpr.Const(WConst.I32(int c))) |> Seq.toList, strRef)
        let holeToStr (h: Fable.Expr) = valueToString ctx (unboxed h).Type (eval ctx (unboxed h))
        // Build list: [part0; holeStr0; part1; holeStr1; ...; partN]
        let nHoles = List.length holes
        let partsForHoles = if nHoles = 0 then [] else List.take nHoles parts
        let zipped = List.map2 (fun p h -> [emitStr p; holeToStr h]) partsForHoles holes
        let segments =
            (List.collect id zipped)
            @ (match List.tryLast parts with Some last -> [emitStr last] | None -> [])
        // Fold with $strConcat
        match segments with
        | [] -> WExpr.ArrayNewFixed(StringTypeIdx, [], strRef)
        | [single] -> single
        | head :: tail ->
            tail |> List.fold (fun acc s -> WExpr.Call(ctx.UseHelper("$strConcat"), [acc; s], strRef)) head
    | NumberConstant(value, _) ->
        match value with
        | NumberValue.Int8 n -> WExpr.Const(WConst.I32(int n))
        | NumberValue.UInt8 n -> WExpr.Const(WConst.I32(int n))
        | NumberValue.Int16 n -> WExpr.Const(WConst.I32(int n))
        | NumberValue.UInt16 n -> WExpr.Const(WConst.I32(int n))
        | NumberValue.Int32 n -> WExpr.Const(WConst.I32 n)
        | NumberValue.UInt32 n -> WExpr.Const(WConst.I32(int n))
        | NumberValue.Int64 n -> WExpr.Const(WConst.I64 n)
        | NumberValue.UInt64 n -> WExpr.Const(WConst.I64(int64 n))
        | NumberValue.Float32 n -> WExpr.Const(WConst.F32 n)
        | NumberValue.Float64 n -> WExpr.Const(WConst.F64 n)
        | NumberValue.NativeInt n -> WExpr.Const(WConst.I32(int n))
        | NumberValue.UNativeInt n -> WExpr.Const(WConst.I32(int n))
        | _ -> i32Zero // fallback
    | Null _ -> WExpr.Const(WConst.Null(WType.I32))
    // ── Records (Phase 3) ────────────────────────────────
    | NewRecord(values, entRef, genArgs) ->
        let instance =
            match mapTypeKnown ctx (Fable.Type.DeclaredType(entRef, genArgs)) with
            | WType.Ref(idx, _) -> Some idx
            | _ -> None
        match instance with
        | Some typeIdx ->
            let wValues = values |> List.map (eval ctx)
            // An F# `exception E of string` derives from System.Exception when the base library is part of the program: its struct
            // then starts with the base's fields (the message), which the declaration's own values do not cover — those are null
            let fieldTypes =
                match (ctx.TypeDefs :> System.Collections.Generic.IList<_>).[typeIdx].Def with
                | WTypeDef.Struct(fields, _) -> fields |> List.map (fun f -> f.Type)
                | _ -> []
            // (a `unit` value has no field in the struct)
            let kept = wValues |> List.filter (fun w -> exprWType w <> WType.Void)
            let padding = fieldTypes |> List.truncate (max 0 (fieldTypes.Length - kept.Length)) |> List.map makeNumericZero
            let make (inherited: WExpr list) (own: WExpr list) = WExpr.StructNew(typeIdx, inherited @ own, WType.Ref(typeIdx, false))
            let ent = ctx.Compiler.GetEntity(entRef)
            match padding with
            | [ _ ] when ent.IsFSharpExceptionDeclaration ->
                // the inherited field is the message, which is made of the exception's own values: each is bound, to be read twice
                let finish (bound: WExpr list) =
                    let own = List.rev bound
                    make [ exceptionMessage ctx ent own (fun () -> make [ stringLiteral "" ] own) ] own
                List.foldBack (fun w next bound -> Wasm.bind w (fun v -> next (v :: bound))) wValues finish []
            | _ -> make padding wValues
        | None ->
            // Record type not registered yet — emit stub
            i32Zero
    // ── Discriminated unions (Phase 4) ─────────────────
    | NewUnion(values, tag, entRef, genArgs) ->
        let ent = ctx.Compiler.GetEntity(entRef)
        let isEnumLike = ent.UnionCases |> List.forall (fun c -> c.UnionCaseFields.IsEmpty)
        if isEnumLike then
            // Enum-like: the tag IS the value
            WExpr.Const(WConst.I32 tag)
        else
            // Data-carrying: construct the case struct, result type is the base ref.
            // On-demand registration for generic types (Result<T,E>, Choice2, etc.) not
            // registered via ClassDeclaration. Uses GenericDuRegistry (mutable dictionary).
            let instKey =
                if genArgs.IsEmpty then entRef.FullName
                else
                    let argKeys = genArgs |> List.map (fun t -> wTypeKey (mapTypeKnown ctx t)) |> String.concat ","
                    $"{entRef.FullName}<{argKeys}>"
            // Find or register the base type + case structs of this instantiation (Types.registerGenericUnion).
            let baseIdx =
                match registerGenericUnion ctx entRef genArgs instKey with
                | Some idx -> idx
                | None -> failwithf "union '%s' cannot be registered" instKey
            // Build the case key and look up in both registries.
            let caseKey = $"{instKey}#{tag}"
            let caseTypeIdxOpt =
                match ctx.GenericDuRegistry.TryGetValue(caseKey) with
                | true, idx -> Some idx
                | false, _ -> Map.tryFind caseKey ctx.TypeRegistry
            match caseTypeIdxOpt with
            | Some caseTypeIdx ->
                let wTag = WExpr.Const(WConst.I32 tag)
                let wFields = values |> List.map (eval ctx)
                WExpr.StructNew(caseTypeIdx, wTag :: wFields, WType.Ref(baseIdx, false))
            | None ->
                // Still not found (shouldn't happen after registration) — fall back
                eprintfn "[WasmGc] WARNING: DU case '%s' not found after registration" caseKey
                WExpr.Const(WConst.I32 tag)
    // ── Tuples (Phase 5-ish) ────────────────────────────────
    | NewTuple(values, _isStruct) ->
        // The struct type of the tuple is the one of its DECLARED element types — the same `mapTypeKnown` gives a pattern
        // or a signature — not of the values in hand: `Some arr` is a non-null array, but an `option<array>` element is
        // a nullable one, and `("a", None)` and `("b", Some arr)` must be the same tuple.  A declared type that says
        // nothing (an unresolved generic) yields to the value's own.
        let wValues = values |> List.map (eval ctx)
        let wTypes =
            List.map2 (fun (v: Fable.Expr) w ->
                match mapTypeKnown ctx v.Type, exprWType w with
                | WType.I32, actual when actual <> WType.Void -> actual
                | declared, _ -> declared) values wValues
        let typeIdx = getOrAddTupleType ctx wTypes
        WExpr.StructNew(typeIdx, wValues, WType.Ref(typeIdx, false))
    // ── Anonymous records: the tuple struct of the DECLARED field types (a field holding a lambda is typed ──
    // `ref AnyFn`, whatever concrete closure struct the value is) ─────────────────────────────────────────
    | NewAnonymousRecord(values, names, fieldTypes, isStruct) ->
        let wValues = values |> List.map (eval ctx)
        match mapTypeKnown ctx (Fable.Type.AnonymousRecordType(names, fieldTypes, isStruct)) with
        | WType.Ref(typeIdx, _) as ty -> WExpr.StructNew(typeIdx, wValues, ty)
        | _ -> WExpr.Nop
    // ── Option<T> ───────────────────────────────────────────
    | NewOption(value, innerType, _) ->
        // Use mapTypeKnown to check the inner type's representation.
        // If inner is a non-null ref (records, tuples, arrays, DUs, strings),
        // we use a nullable ref directly: null=None, non-null=Some.
        // If inner is a primitive (I32/F64) or already-nullable ref (lists, nested options),
        // we fall back to a wrapper struct $Option_N { value }.
        let _, some, none = optionRepr ctx (mapTypeKnown ctx innerType)
        match value with
        | Some expr -> some (eval ctx expr)
        | None -> none
    // ── List<T> ─────────────────────────────────────────────
    // ── F# arrays [|...|] and Array.create / Array.zeroCreate ────────────
    // ResizeArray<T> grows: a mutable struct { data: $Arr_T; len: i32 } (see ResizeArrayOps).
    | NewArray(Fable.NewArrayKind.ArrayValues exprs, elemType, Fable.ArrayKind.ResizeArray) ->
        ResizeArrayOps.ofValues ctx elemType (exprs |> List.map (eval ctx))
    | NewArray(Fable.NewArrayKind.ArrayAlloc _, elemType, Fable.ArrayKind.ResizeArray) ->
        ResizeArrayOps.emptyOf ctx elemType
    | NewArray(Fable.NewArrayKind.ArrayFrom srcExpr, elemType, Fable.ArrayKind.ResizeArray) ->
        match ResizeArrayOps.ofSource eval ctx elemType srcExpr with
        | Some copied -> copied
        | None -> eval ctx srcExpr
    | NewArray(Fable.NewArrayKind.ArrayValues exprs, elemType, _) ->
        let elemT = mapTypeKnown ctx elemType
        let arrTypeIdx = getOrAddArrayTypeFor ctx elemType elemT
        let wVals = exprs |> List.map (eval ctx)
        WExpr.ArrayNewFixed(arrTypeIdx, wVals, WType.Ref(arrTypeIdx, false))
    | NewArray(Fable.NewArrayKind.ArrayAlloc sizeExpr, elemType, _) ->
        let elemT = mapTypeKnown ctx elemType
        let arrTypeIdx = getOrAddArrayTypeFor ctx elemType elemT
        let wSize = eval ctx sizeExpr
        let zero =
            match elemT with
            | WType.I64 -> i64Const 0L
            | WType.F32 -> f32Const 0.0f
            | WType.F64 -> f64Const 0.0
            | _ -> i32Zero
        WExpr.ArrayNew(arrTypeIdx, wSize, zero, WType.Ref(arrTypeIdx, false))
    | NewArray(Fable.NewArrayKind.ArrayFrom srcExpr, elemType, _) ->
        // `Array.ofSeq s`: a new array with the elements of an array (a copy), a seq (a list here), a list or a ResizeArray
        let w = eval ctx srcExpr
        match ArrayReplacements.arrayFrom ctx elemType srcExpr.Type w with
        | Some arr -> arr
        | None -> w
    | NewList(value, elementType) ->
        // Ensure the $ListCons_T type is registered. mapTypeKnown always returns Ref(ListBaseTypeIdx).
        let _ = mapTypeKnown ctx (Fable.Type.List(elementType))
        let elemWType = mapTypeKnown ctx elementType
        let elemKey = wTypeKey elemWType
        let listBaseRefT = WType.Ref(ListBaseTypeIdx, true)
        match value with
        | None ->
            // Empty list: ref.null $ListBase (the unified list base type)
            WExpr.Const(WConst.Null(listBaseRefT))
        | Some(headExpr, tailExpr) ->
            // Cons: struct.new $ListCons_T { head = h; tail = t }
            // Type annotation is $ListBase (nullable) — all list vars use this type.
            let wHead = eval ctx headExpr
            let wTail = eval ctx tailExpr
            match ctx.ListRegistry.TryGetValue(elemKey) with
            | true, listConsIdx ->
                WExpr.StructNew(listConsIdx, [wHead; wTail], listBaseRefT)
            | _ -> WExpr.Nop
    | _ -> WExpr.Nop // TODO: other values

/// The default of a struct union (the `out` variable of `TryGetValue`, `Unchecked.defaultof<…>`): .NET zeroes it, which is its first case with the default of each field.  As for a struct record,
/// a case with a field that cannot be null (its default would be) leaves the whole default null — what a cell holds until it is assigned.
let unionDefault (ctx: Ctx) (typ: Fable.Type) (entRef: Fable.EntityRef) (genArgs: Fable.Type list) : WExpr =
    let union (values: Fable.Expr list) (eval: Ctx -> Fable.Expr -> WExpr) = transformValue ctx (NewUnion(values, 0, entRef, genArgs)) eval
    // the case's struct says what its fields are: build it with no values, which registers the type, then fill its fields with zeros
    match union [] (fun _ _ -> WExpr.Nop) with
    | WExpr.StructNew(caseIdx, [ tag ], (WType.Ref(baseIdx, _) as ty)) ->
        let zeros =
            match (ctx.TypeDefs :> System.Collections.Generic.IList<_>).[caseIdx].Def with
            | WTypeDef.Struct(_ :: fields, _) -> fields |> List.map (fun f -> f.Type, makeNumericZero f.Type)
            | _ -> []
        let impossible = zeros |> List.exists (function WType.Ref(_, false), _ -> true | _ -> false)
        if impossible then WExpr.Const(WConst.Null(WType.Ref(baseIdx, true)))
        else WExpr.StructNew(caseIdx, tag :: List.map snd zeros, ty)
    // a union without data: its tag is its value
    | other -> other
