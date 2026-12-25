module WasmGc.Bcl.CharHelpers

open WasmGc.Core.AST
open WasmGc.Runtime.Types

open WasmGc.Runtime.QuotationWalker
open WasmGc.Bcl.Helpers
open WasmGc.Builder

// ─────────────────────────────────────────────────────────────────
// Tier 1 — char helpers
// ─────────────────────────────────────────────────────────────────

/// Runtime helper: $charIsDigit(c) → 1 if '0'..'9' else 0.
let makeCharIsDigitHelper () : WFuncDecl =
    q "$charIsDigit" <@ fun (c: int) -> if c >= 48 && c <= 57 then 1 else 0 @>

/// Runtime helper: $charIsLetter(c) → 1 if 'A'..'Z' or 'a'..'z' else 0.
let makeCharIsLetterHelper () : WFuncDecl =
    q "$charIsLetter"
        <@ fun (c: int) ->
            if (c >= 65 && c <= 90) || (c >= 97 && c <= 122) then 1 else 0 @>

/// Runtime helper: $charIsUpper(c) → 1 if 'A'..'Z' else 0.
let makeCharIsUpperHelper () : WFuncDecl =
    q "$charIsUpper" <@ fun (c: int) -> if c >= 65 && c <= 90 then 1 else 0 @>

/// Runtime helper: $charIsLower(c) → 1 if 'a'..'z' else 0.
let makeCharIsLowerHelper () : WFuncDecl =
    q "$charIsLower" <@ fun (c: int) -> if c >= 97 && c <= 122 then 1 else 0 @>

/// Runtime helper: $charIsWhitespace(c) → 1 if space or ASCII ctrl (9..13) else 0.
let makeCharIsWhitespaceHelper () : WFuncDecl =
    q "$charIsWhitespace"
        <@ fun (c: int) ->
            if c = 32 || (c >= 9 && c <= 13) then 1 else 0 @>

/// Runtime helper: $charIsControl(c) → 1 for the control characters of Unicode (category Cc: U+0000..U+001F and U+007F..U+009F) else 0.
let makeCharIsControlHelper () : WFuncDecl =
    q "$charIsControl"
        <@ fun (c: int) ->
            if c < 32 || (c >= 127 && c < 160) then 1 else 0 @>

/// Runtime helper: $charIsSurrogate(c) → 1 for the UTF-16 units that are half of a pair (U+D800..U+DFFF) else 0.
let makeCharIsSurrogateHelper () : WFuncDecl =
    q "$charIsSurrogate" <@ fun (c: int) -> if c >= 0xD800 && c <= 0xDFFF then 1 else 0 @>

/// Runtime helper: $charIsHighSurrogate(c) → 1 for the first unit of a pair (U+D800..U+DBFF) else 0.
let makeCharIsHighSurrogateHelper () : WFuncDecl =
    q "$charIsHighSurrogate" <@ fun (c: int) -> if c >= 0xD800 && c <= 0xDBFF then 1 else 0 @>

/// Runtime helper: $charIsLowSurrogate(c) → 1 for the second unit of a pair (U+DC00..U+DFFF) else 0.
let makeCharIsLowSurrogateHelper () : WFuncDecl =
    q "$charIsLowSurrogate" <@ fun (c: int) -> if c >= 0xDC00 && c <= 0xDFFF then 1 else 0 @>

/// Runtime helper: $charToLower(c) → lowercase: A-Z → a-z, others unchanged.
let makeCharToLowerHelper () : WFuncDecl =
    q "$charToLower"
        <@ fun (c: int) ->
            if c >= 65 && c <= 90 then c + 32 else c @>

/// Runtime helper: $charToUpper(c) → uppercase: a-z → A-Z, others unchanged.
let makeCharToUpperHelper () : WFuncDecl =
    q "$charToUpper"
        <@ fun (c: int) ->
            if c >= 97 && c <= 122 then c - 32 else c @>

/// Runtime helper: $charIsLetterOrDigit(c) → 1 if letter or digit else 0.
let makeCharIsLetterOrDigitHelper () : WFuncDecl =
    q "$charIsLetterOrDigit"
        <@ fun (c: int) ->
            if (c >= 65 && c <= 90) || (c >= 97 && c <= 122) || (c >= 48 && c <= 57)
            then 1 else 0 @>
