/// `Int32.TryParse`, `Int64.TryParse`, `UInt64.TryParse`, `Double.TryParse` and the other numbers' (every form: `match Int32.TryParse s with | true, n`, `let ok, n = …`, `Int32.TryParse(s, &n)`).
/// The front end hands them over as `Int32.tryParse(text, style, unsigned, bitsize, out)` for the integers up to 32 bits, `Long.tryParse` for 64 bits and `Double.tryParse(text, out)` for the floats,
/// where `out` is the cell of the out variable.  This is what they become: a call of `ParseHelpers_isWhole` or `ParseHelpers_isNumber` of the base library (fsharp-wasm-core, `Math/ParseHelpers.fs`,
/// pure F#), and when that says yes, a call of `ParseHelpers_wholeValue` or `ParseHelpers_numberValue` stored into the cell, narrowed to the width of the variable.  The names are the contract, as for MathHelpers.
/// What the base library accepts is what .NET accepts for the plain overload; the `NumberStyles` and the culture of the other overloads are ignored (the front end warns), except that the hexadecimal
/// style is not taken: that call stays unmapped (WGC008) rather than answer something else.
module WasmGc.Transforms.ParseOps

open Fable
open Fable.AST
open Fable.AST.Fable
open WasmGc.Core.AST
open WasmGc.Runtime.Types
open WasmGc.Builder
open WasmGc.Builder.Core

/// `NumberStyles.HexNumber` (AllowLeadingWhite | AllowTrailingWhite | AllowHexSpecifier).
let private hexNumber = 515

/// The type of the out variable, from the type of the cell the front end passed (`FSharpRef<T>`).
let private outType (ctx: Ctx) (args: Expr list) : WType option =
    match args with
    | [] -> None
    | _ ->
        match (List.last args).Type with
        | Fable.Type.DeclaredType(_, [ inner ]) -> Some(mapTypeKnown ctx inner)
        | _ -> None

/// `isOk` over the text (and the format of an integer), and when it says yes the value into the cell; the result is `isOk`.
let private store (isOk: WExpr list -> WExpr) (value: WExpr -> WExpr) (text: WExpr) (cell: WExpr) (format: WExpr list) : WExpr =
    wasm {
        let! t = text
        let! c = cell
        let! ok = isOk (t :: format)
        do! wasmWhen ok (WExpr.StructSet(c, 0, value t))
        return ok
    }

let tryImport (ctx: Ctx) (importStem: string) (sel: string) (args: Expr list) (wArgs: WExpr list) : WExpr option =
    let call name (a: WExpr list) ty = WExpr.Call("ParseHelpers_" + name, a, ty)
    match importStem, sel, wArgs, outType ctx args with
    // 8 to 32 bits (module Int32) and 64 bits (module Long): text, style, unsigned, bit size, out
    | ("Int32" | "Long"), "tryParse", [ text; WExpr.Const(WConst.I32 style); unsigned; bits; cell ], Some target when style <> hexNumber ->
        let whole t = call "wholeValue" [ t ] WType.I64
        let value t =
            match target with
            | WType.I64 -> whole t
            | _ -> WExpr.Unary(WUnaryOp.WrapI64, whole t, WType.I32)
        Some(store (fun a -> call "isWhole" a WType.I32) value text cell [ unsigned; bits ])
    // Float32 and Float64 (module Double): text, out
    | "Double", "tryParse", [ text; cell ], Some target ->
        let number t = call "numberValue" [ t ] WType.F64
        let value t = if target = WType.F32 then WExpr.Unary(WUnaryOp.DemoteF64, number t, WType.F32) else number t
        Some(store (fun a -> call "isNumber" a WType.I32) value text cell [])
    | _ -> None
