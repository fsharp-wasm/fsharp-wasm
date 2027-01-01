/// `Parse` and `TryParse` of the numbers: `Int32`, `Int64`, `UInt64`, `Double` and the others, `int "…"` and `float "…"` (every form of TryParse: `match Int32.TryParse s with | true, n`, `let ok, n = …`, `Int32.TryParse(s, &n)`).
/// The front end hands them over as `Int32.tryParse(text, style, unsigned, bitsize, out)` / `Int32.parse(text, style, unsigned, bitsize)` for the integers up to 32 bits, `Long.tryParse` for 64 bits and `Double.tryParse(text, out)` / `Double.parse(text)` for the floats,
/// where `out` is the cell of the out variable.  This is what they become, all of it in the base library (fsharp-wasm-core, `Math/ParseHelpers.fs`, pure F#):
/// TryParse is a call of `ParseHelpers_isWhole` or `ParseHelpers_isNumber` and, when that says yes, of `ParseHelpers_wholeValue` or `ParseHelpers_numberValue` stored into the cell;
/// Parse is a call of `ParseHelpers_parseWhole` or `ParseHelpers_parseNumber`, which raise FormatException or OverflowException as .NET does.
/// The value is narrowed to the width of the variable.  The names are the contract, as for MathHelpers.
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

/// `Parse` in a program whose base library has no `parseWhole` (pinned before 2026-12-25, or ParseHelpers.fs left out): the digits are read without any check, as they
/// were for every program before 2026-12-25, and the compiler says so.  Goes when no program that is compiled here lacks the helpers.
let private unverified (ctx: Ctx) (result: WType) (text: WExpr) : WExpr =
    let msg = "`Parse` reads any text here (no FormatException or OverflowException): this program's FSharp.Wasm.Core has no ParseHelpers.parseWhole"
    if not (ctx.Diagnostics.All |> Seq.exists (fun d -> d.Message = msg)) then
        ctx.Diagnostics.Warn(WasmGc.Core.Diagnostics.Code.MissingLibrary, WasmGc.Core.Diagnostics.SourceLoc.Unknown, func = "<declaration>", msg = msg,
                             hint = "Take a newer FSharp.Wasm.Core: its props list Math/ParseHelpers.fs for every selection of groups.")
    let read name ty = WExpr.Call(ctx.UseHelper name, [ text ], ty)
    match result with
    | WType.F64 -> read "$parseFloat" WType.F64
    | WType.F32 -> WExpr.Unary(WUnaryOp.DemoteF64, read "$parseFloat" WType.F64, WType.F32)
    | WType.I64 -> WExpr.Unary(WUnaryOp.ExtendI32S, read "$parseInt" WType.I32, WType.I64)
    | _ -> read "$parseInt" WType.I32

let tryImport (ctx: Ctx) (importStem: string) (sel: string) (args: Expr list) (wArgs: Lazy<WExpr list>) (result: WType) : WExpr option =
    let call name (a: WExpr list) ty = WExpr.Call("ParseHelpers_" + name, a, ty)
    let isWhole a = call "isWhole" a WType.I32
    let isNumber a = call "isNumber" a WType.I32
    let narrowWhole (target: WType) v = if target = WType.I64 then v else WExpr.Unary(WUnaryOp.WrapI64, v, WType.I32)
    let narrowNumber (target: WType) v = if target = WType.F32 then WExpr.Unary(WUnaryOp.DemoteF64, v, WType.F32) else v
    let whole (target: WType) t = narrowWhole target (call "wholeValue" [ t ] WType.I64)
    let number (target: WType) t = narrowNumber target (call "numberValue" [ t ] WType.F64)
    let checkedParse = ctx.Functions.Exists(fun f -> f.Name = "ParseHelpers_parseWhole")
    match importStem, sel, (match sel with "parse" | "tryParse" -> wArgs.Value | _ -> []) with
    | ("Int32" | "Long" | "Double"), "parse", text :: _ when not checkedParse -> Some(unverified ctx result text)
    // 8 to 32 bits (module Int32) and 64 bits (module Long): text, style, unsigned, bit size, and the out cell of TryParse
    | ("Int32" | "Long"), "tryParse", [ text; WExpr.Const(WConst.I32 style); unsigned; bits; cell ] when style <> hexNumber ->
        outType ctx args |> Option.map (fun target -> store isWhole (whole target) text cell [ unsigned; bits ])
    | ("Int32" | "Long"), "parse", [ text; WExpr.Const(WConst.I32 style); unsigned; bits ] when style <> hexNumber ->
        Some(narrowWhole result (call "parseWhole" [ text; unsigned; bits ] WType.I64))
    // Float32 and Float64 (module Double): text, and the out cell of TryParse
    | "Double", "tryParse", [ text; cell ] ->
        outType ctx args |> Option.map (fun target -> store isNumber (number target) text cell [])
    | "Double", "parse", [ text ] -> Some(narrowNumber result (call "parseNumber" [ text ] WType.F64))
    | _ -> None
