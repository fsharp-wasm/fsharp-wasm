module WasmGc.Transforms.TransformHelpers

open WasmGc.Core.AST
open WasmGc.Runtime.Types

/// One printf conversion: `%[flags][width][.precision]conv`.  Flags: 1 = `-` (left), 2 = `0` (zero pad), 4 = `+`, 8 = space.
type FormatSpec = { Conv: char; Precision: int option; Width: int; Flags: int }

/// Parse a printf-style format string into prefix parts and conversions.
/// e.g. "Hello %s, you are %d!" → (["Hello "; ", you are "; "!"], [s; d])
/// %% is treated as a literal '%'.
let parseFormatSpecs (fmt: string) : string list * FormatSpec list =
    let parts = System.Collections.Generic.List<string>()
    let specs = System.Collections.Generic.List<FormatSpec>()
    let sb = System.Text.StringBuilder()
    let widthOf (flags: string) =
        let body = (match flags.IndexOf '.' with -1 -> flags | k -> flags.Substring(0, k)).TrimStart('-', '+', ' ', '0')
        if body = "" || not (System.Char.IsDigit body.[0]) then 0 else int body
    let flagsOf (flags: string) =
        let lead = flags |> Seq.takeWhile (fun c -> c = '-' || c = '+' || c = ' ' || c = '0') |> Seq.toList
        (if List.contains '-' lead then 1 else 0) ||| (if List.contains '0' lead then 2 else 0)
        ||| (if List.contains '+' lead then 4 else 0) ||| (if List.contains ' ' lead then 8 else 0)
    let precisionOf (flags: string) =
        match flags.IndexOf '.' with
        | -1 -> None
        | k ->
            let digits = flags.Substring(k + 1) |> Seq.takeWhile System.Char.IsDigit |> Seq.toArray |> System.String
            Some(if digits = "" then 0 else int digits)
    let mutable i = 0
    while i < fmt.Length do
        if fmt.[i] = '%' && i + 1 < fmt.Length then
            let mutable j = i + 1
            while j < fmt.Length && (System.Char.IsDigit(fmt.[j]) || fmt.[j] = '.' || fmt.[j] = '-' || fmt.[j] = '+' || fmt.[j] = ' ') do
                j <- j + 1
            if j < fmt.Length && fmt.[j] = '%' then
                sb.Append('%') |> ignore
                i <- j + 1
            elif j < fmt.Length then
                parts.Add(sb.ToString())
                sb.Clear() |> ignore
                let flags = fmt.Substring(i + 1, j - i - 1)
                specs.Add { Conv = fmt.[j]; Precision = precisionOf flags; Width = widthOf flags; Flags = flagsOf flags }
                i <- j + 1
            else
                i <- j
        else
            sb.Append(fmt.[i]) |> ignore
            i <- i + 1
    parts.Add(sb.ToString())
    List.ofSeq parts, List.ofSeq specs

/// An interpolated string with formats marks every hole `%P()`, after the format of the hole where it has one (`%d%P()`): one conversion per hole is what is left.
/// (A .NET format in the parentheses, `{x:N2}`, is not read: it stays in the text.)
let holeFormats (fmt: string) : string =
    System.Text.RegularExpressions.Regex.Replace(
        fmt, @"(?<spec>%[-+ 0]*\d*(\.\d+)?[a-zA-OQ-Z])?%P\(\)",
        fun m -> if m.Groups.["spec"].Success then m.Groups.["spec"].Value else "%P")

/// `String.concat sep items` / `String.Join`: the items are a string ARRAY or an F# LIST.
let strJoin (ctx: Ctx) (sep: WExpr) (items: WExpr) : WExpr =
    let helper =
        match exprWType items with
        | WType.Ref(idx, _) when idx = ListBaseTypeIdx -> "$strJoinList"
        | _ -> "$strJoin"
    WExpr.Call(ctx.UseHelper helper, [ sep; items ], WType.Ref(StringTypeIdx, false))

/// `x ** y` and `pown x n`: integers by repeated squaring in 64 bits ($pown), floats by $powF64.  The exponent of `pown` is an int whatever
/// the base is, the one of `**` has the base's type.  A float32 power goes through the f64 helper and back, as exp and log do.
let power (ctx: Ctx) (ty: WType) (x: WExpr) (n: WExpr) : WExpr =
    let unary op t e = WExpr.Unary(op, e, t)
    let whole x = WExpr.Call(ctx.UseHelper "$pown", [ x; n ], WType.I64)
    match ty with
    | WType.I64 -> whole x
    | WType.I32 -> x |> unary WUnaryOp.ExtendI32S WType.I64 |> whole |> unary WUnaryOp.WrapI64 WType.I32
    | _ ->
        let toF64 e =
            match exprWType e with
            | WType.F32 -> unary WUnaryOp.PromoteF32 WType.F64 e
            | WType.I32 -> unary WUnaryOp.ConvertI32S WType.F64 e
            | _ -> e
        let result = WExpr.Call(ctx.UseHelper "$powF64", [ toF64 x; toF64 n ], WType.F64)
        if ty = WType.F32 then unary WUnaryOp.DemoteF64 WType.F32 result else result

/// `string (x: int64)` / `%d` of an int64 — the whole 64 bits (a 32-bit conversion truncated them).
let int64ToString (ctx: Ctx) (x: WExpr) (unsigned: bool) : WExpr =
    WExpr.Call(ctx.UseHelper "$int64ToStr", [ x; WExpr.Const(WConst.I32(if unsigned then 1 else 0)) ], WType.Ref(StringTypeIdx, false))

/// `string c` for a char: a one-element string (chars are i32 code points here).
let charToString (c: WExpr) : WExpr =
    WExpr.ArrayNewFixed(StringTypeIdx, [ c ], WType.Ref(StringTypeIdx, false))

/// Is this an instance of a class (not a record, a union, an exception, a struct or an interface)?  Such objects are equal when they are the same object (F# `=` of a class that does not
/// override Equals, and `obj.ReferenceEquals`, which Fable compiles to the same node as `=` of two numbers).  What is under an upcast to `obj` counts, since that is how `ReferenceEquals` is called.
let isClassInstance (ctx: Ctx) (e: Fable.AST.Fable.Expr) : bool =
    let rec uncast (x: Fable.AST.Fable.Expr) = match x with Fable.AST.Fable.TypeCast(inner, _) -> uncast inner | _ -> x
    match (uncast e).Type with
    | Fable.AST.Fable.Type.DeclaredType(entRef, _) when Map.containsKey entRef.FullName ctx.TypeRegistry ->
        match ctx.Compiler.TryGetEntity entRef with
        | Some ent -> not (ent.IsFSharpRecord || ent.IsFSharpUnion || ent.IsFSharpExceptionDeclaration || ent.IsValueType || ent.IsInterface || ent.IsMeasure || ent.IsFSharpAbbreviation || ent.IsFSharpModule)
        | None -> false
    | _ -> false
