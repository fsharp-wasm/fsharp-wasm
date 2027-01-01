/// `Microsoft.FSharp.Core.Operators.Checked`: `+ - *`, negation and the conversions of the integer types raise OverflowException where the result does not fit.
/// The front end keeps them as calls of the module `Checked` for this target (`checkedOperators` in `Replacements.fs` of the Fable fork), with the operands' and the result's F# types.
/// Up to 32 bits an operation is done in 64 bits, where it is exact (a product of two `uint32` as an unsigned number), and the result must fit the type; 64 bits are told by the operands.
module WasmGc.Transforms.CheckedOps

open Fable.AST
open WasmGc.Core.AST
open WasmGc.Builder
open WasmGc.Builder.Core

/// Width and signedness of an integer type.
let private shape (t: Fable.Type) : (int * bool) option =
    match t with
    | Fable.Type.Number(kind, _) ->
        match kind with
        | NumberKind.Int8 -> Some(8, true)
        | NumberKind.UInt8 -> Some(8, false)
        | NumberKind.Int16 -> Some(16, true)
        | NumberKind.UInt16 -> Some(16, false)
        | NumberKind.Int32 -> Some(32, true)
        | NumberKind.UInt32 -> Some(32, false)
        | NumberKind.Int64 -> Some(64, true)
        | NumberKind.UInt64 -> Some(64, false)
        | _ -> None
    | Fable.Type.Char -> Some(16, false)
    | _ -> None

let private i64 (v: int64) = WExpr.Const(WConst.I64 v)
let private f64 (v: float) = WExpr.Const(WConst.F64 v)
let private bin op a b ty = WExpr.Binary(op, a, b, ty)
let private cmp op a b = WExpr.Compare(op, a, b)
let private unary op a ty = WExpr.Unary(op, a, ty)
let private either a b = bin WBinaryOp.Or a b WType.I32
let private both a b = bin WBinaryOp.And a b WType.I32
let private widen (signed: bool) (v: WExpr) = unary (if signed then WUnaryOp.ExtendI32S else WUnaryOp.ExtendI32U) v WType.I64
let private narrow (width: int) (v: WExpr) = if width = 64 then v else unary WUnaryOp.WrapI64 v WType.I32

let private minOf (width: int) (signed: bool) = if not signed then 0L elif width = 64 then System.Int64.MinValue else -(1L <<< (width - 1))
/// The largest value as the bits of an i64 (all ones for `uint64`).
let private maxOf (width: int) (signed: bool) =
    match width, signed with
    | 64, true -> System.Int64.MaxValue
    | 64, false -> -1L
    | w, true -> (1L <<< (w - 1)) - 1L
    | w, false -> (1L <<< w) - 1L

/// `value`, unless `overflows`.
let private guarded (overflows: WExpr) (value: WExpr) = WExpr.Sequence [ wasmWhen overflows (raiseNet Net.Overflow); value ]

/// `+`, `-` and `*` of two values of one integer type.
let private arithmetic (op: string) (width: int, signed: bool) (x: WExpr) (y: WExpr) : WExpr option =
    let wop = match op with "op_Addition" -> WBinaryOp.Add | "op_Subtraction" -> WBinaryOp.Sub | _ -> WBinaryOp.Mul
    if width < 64 then
        Some(
            wasm {
                let! r = bin wop (widen signed x) (widen signed y) WType.I64
                let overflows =
                    if signed then either (cmp WCompareOp.LtS r (i64 (minOf width true))) (cmp WCompareOp.GtS r (i64 (maxOf width true)))
                    else cmp WCompareOp.GtU r (i64 (maxOf width false))
                return guarded overflows (narrow width r)
            })
    else
        Some(
            wasm {
                let! a = x
                let! b = y
                let! r = bin wop a b WType.I64
                let xor l r' = bin WBinaryOp.Xor l r' WType.I64
                let negativeSign (v: WExpr) = cmp WCompareOp.LtS v (i64 0L)
                let overflows =
                    match wop, signed with
                    // both operands have a sign the result does not
                    | WBinaryOp.Add, true -> negativeSign (bin WBinaryOp.And (xor a r) (xor b r) WType.I64)
                    | WBinaryOp.Add, false -> cmp WCompareOp.LtU r a
                    | WBinaryOp.Sub, true -> negativeSign (bin WBinaryOp.And (xor a b) (xor a r) WType.I64)
                    | WBinaryOp.Sub, false -> cmp WCompareOp.LtU a b
                    // r / a gives b back unless the product wrapped; a = -1 is asked apart (MinValue / -1 would trap)
                    | _, true ->
                        WExpr.If(cmp WCompareOp.Eq a (i64 -1L), cmp WCompareOp.Eq b (i64 System.Int64.MinValue),
                            WExpr.If(cmp WCompareOp.Eq a (i64 0L), i32Const 0, cmp WCompareOp.Ne (bin WBinaryOp.DivS r a WType.I64) b, WType.I32), WType.I32)
                    | _, false ->
                        WExpr.If(cmp WCompareOp.Eq a (i64 0L), i32Const 0, cmp WCompareOp.Ne (bin WBinaryOp.DivU r a WType.I64) b, WType.I32)
                return guarded overflows r
            })

/// Negation raises for `int` and `int64` only: F#'s checked negation of `sbyte` and `int16` wraps (-(-128y) is -128y, read on .NET 10;
/// the CLR keeps 32768 on its stack for a direct `uint64 (-x)` of `int16`, here the value is always one of its type).
let private negation (width: int) (x: WExpr) : WExpr =
    let ty = if width = 64 then WType.I64 else WType.I32
    let zero = if width = 64 then i64 0L else i32Const 0
    let negated v = bin WBinaryOp.Sub zero v ty
    if width < 32 then
        // back to the width of the type, with its sign
        let shift = i32Const (32 - width)
        bin WBinaryOp.ShrS (bin WBinaryOp.Shl (negated x) shift WType.I32) shift WType.I32
    else
        wasm {
            let! v = x
            let smallest = if width = 64 then i64 System.Int64.MinValue else i32Const System.Int32.MinValue
            return guarded (cmp WCompareOp.Eq v smallest) (negated v)
        }

/// A conversion of an integer to the integer type (`width`, `signed`).
let private fromInteger (width: int, signed: bool) (srcWidth: int, srcSigned: bool) (x: WExpr) : WExpr =
    wasm {
        let! v = if srcWidth = 64 then x else widen srcSigned x
        let overflows =
            if srcWidth = 64 && not srcSigned then cmp WCompareOp.GtU v (i64 (maxOf width signed))
            else
                let below = cmp WCompareOp.LtS v (i64 (minOf width signed))
                if width = 64 then below else either below (cmp WCompareOp.GtS v (i64 (maxOf width signed)))
        return guarded overflows (narrow width v)
    }

/// A conversion of a float: the number truncated toward zero must fit, NaN does not.
let private fromFloat (width: int, signed: bool) (x: WExpr) : WExpr =
    let two63 = 9223372036854775808.0
    wasm {
        let! v = x
        let atLeast =
            match width, signed with
            | 64, true -> cmp WCompareOp.GeS v (f64 -two63)        // -2^63 - 1 is no double
            | _, true -> cmp WCompareOp.GtS v (f64 (float (minOf width true) - 1.0))
            | _, false -> cmp WCompareOp.GtS v (f64 -1.0)
        let below = cmp WCompareOp.LtS v (f64 (System.Math.Pow(2.0, float (if signed then width - 1 else width))))
        let truncated (value: WExpr) = unary WUnaryOp.TruncSatF64S value WType.I64
        let whole =
            if width < 64 || signed then truncated v
            else
                // there is no unsigned truncation here: from 2^63 up, take 2^63 off first and set the top bit again
                WExpr.If(cmp WCompareOp.LtS v (f64 two63), truncated v,
                    bin WBinaryOp.Xor (truncated (bin WBinaryOp.Sub v (f64 two63) WType.F64)) (i64 System.Int64.MinValue) WType.I64, WType.I64)
        return guarded (unary WUnaryOp.Eqz (both atLeast below) WType.I32) (narrow width whole)
    }

let tryImport (importStem: string) (sel: string) (args: Fable.Expr list) (wArgs: Lazy<WExpr list>) (result: Fable.Type) : WExpr option =
    match importStem, shape result with
    | "Checked", Some target ->
        match sel, args, wArgs.Value with
        | ("op_Addition" | "op_Subtraction" | "op_Multiply"), _, [ x; y ] -> arithmetic sel target x y
        | "op_UnaryNegation", _, [ x ] -> Some(negation (fst target) x)
        | _, [ source ], [ x ] ->
            match source.Type, shape source.Type with
            | _, Some from -> Some(fromInteger target from x)
            | Fable.Type.Number(NumberKind.Float64, _), _ -> Some(fromFloat target x)
            | Fable.Type.Number(NumberKind.Float32, _), _ -> Some(fromFloat target (unary WUnaryOp.PromoteF32 x WType.F64))
            | _ -> None
        | _ -> None
    | _ -> None
