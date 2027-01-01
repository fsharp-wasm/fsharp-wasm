module WasmGc.Bcl.StringHelpers

open WasmGc.Core.AST
open WasmGc.Runtime.Types

open WasmGc.Runtime.QuotationWalker
open WasmGc.Bcl.Helpers
open WasmGc.Builder.Core
open WasmGc.Builder
open WasmGc.Runtime.Locals

module Locals = WasmGc.Runtime.Locals

// ─── Phantom functions for cross-runtime-helper calls inside quotations ───────
// The QW translates these as WExpr.Call("$" + mi.Name, ...) — never called from F#.
let private intToStr     (_n: int)                               : WasmStr = WasmStr
let private strConcat    (_a: WasmStr) (_b: WasmStr)             : WasmStr = WasmStr
let private strSubstring (_s: WasmStr) (_start: int) (_len: int) : WasmStr = WasmStr
let private strMatchesAt        (_ha: WasmStr) (_ne: WasmStr) (_at: int)   : int = 0
let private strIndexOfFrom      (_ha: WasmStr) (_ne: WasmStr) (_from: int) : int = 0
let private strLastIndexOfUpTo  (_ha: WasmStr) (_ne: WasmStr) (_last: int) : int = 0

// ─────────────────────────────────────────────────────────────────
// Tier 1 — string runtime helpers (QuotationWalker-translated)
// ─────────────────────────────────────────────────────────────────

/// Runtime helper: $strConcat(a, b) → concatenate two strings.
let makeStrConcatHelper () : WFuncDecl =
    q "$strConcat"
        <@ fun (a: WasmStr) (b: WasmStr) ->
            let la = wsLen a
            let lb = wsLen b
            let res = wsCreate (la + lb)
            wsCopy res 0 a 0 la
            wsCopy res la b 0 lb
            res @>

/// Runtime helper: $strEq(a, b) → 1 if equal, 0 if not.
let makeStrEqHelper () : WFuncDecl =
    q "$strEq"
        <@ fun (a: WasmStr) (b: WasmStr) ->
            let la = wsLen a
            let lb = wsLen b
            if la <> lb then 0
            else
                let mutable i = 0
                while i < la && wsGet a i = wsGet b i do i <- i + 1
                if i = la then 1 else 0 @>

/// Runtime helper: $strHash(a) → FNV-1a over the UTF-16 code units.  Equal strings hash equal; Dictionary / HashSet use it.
let makeStrHashHelper () : WFuncDecl =
    q "$strHash"
        <@ fun (a: WasmStr) ->
            let la = wsLen a
            let mutable h = -2128831035   // 0x811C9DC5, the FNV offset basis
            let mutable i = 0
            while i < la do
                h <- (h ^^^ wsGet a i) * 16777619
                i <- i + 1
            h @>

// Searching never copies the string searched: a loop that calls `s.IndexOf(x, from)` over a text is linear in it, and `StartsWith` looks at the start only.
// All of it is one comparison, tried at different places.

/// Runtime helper: $strMatchesAt(haystack, needle, at) → 1 when the needle stands at `at`; 0 when it does not, or does not fit there.
let makeStrMatchesAtHelper () : WFuncDecl =
    q "$strMatchesAt"
        <@ fun (ha: WasmStr) (ne: WasmStr) (at: int) ->
            let lb = wsLen ne
            if at < 0 || at > wsLen ha - lb then 0
            else
                let mutable k = 0
                while k < lb && wsGet ha (at + k) = wsGet ne k do k <- k + 1
                if k = lb then 1 else 0 @>

/// Runtime helper: $strIndexOfFrom(haystack, needle, from) → first position at or after `from`, or -1.  The empty needle stands at `from`.
let makeStrIndexOfFromHelper () : WFuncDecl =
    q "$strIndexOfFrom"
        <@ fun (ha: WasmStr) (ne: WasmStr) (from: int) ->
            let last = wsLen ha - wsLen ne
            let mutable i = from
            while i <= last && strMatchesAt ha ne i = 0 do i <- i + 1
            if i <= last then i else -1 @>

/// Runtime helper: $strIndexOf(haystack, needle) → first position, or -1 if not found.
let makeStrIndexOfHelper () : WFuncDecl =
    q "$strIndexOf"
        <@ fun (ha: WasmStr) (ne: WasmStr) -> strIndexOfFrom ha ne 0 @>

/// Runtime helper: $strLastIndexOfUpTo(haystack, needle, last) → the last position whose match ends at or before `last`, or -1 (`s.LastIndexOf(x, last)`).
let makeStrLastIndexOfUpToHelper () : WFuncDecl =
    q "$strLastIndexOfUpTo"
        <@ fun (ha: WasmStr) (ne: WasmStr) (last: int) ->
            let mutable i = last + 1 - wsLen ne
            while i >= 0 && strMatchesAt ha ne i = 0 do i <- i - 1
            if i >= 0 then i else -1 @>

/// Runtime helper: $strLastIndexOf(haystack, needle) → last position, or -1 if not found.  The empty needle stands at the end.
let makeStrLastIndexOfHelper () : WFuncDecl =
    q "$strLastIndexOf"
        <@ fun (ha: WasmStr) (ne: WasmStr) -> strLastIndexOfUpTo ha ne (wsLen ha - 1) @>

/// Runtime helper: $strIndexOfAny(s, set, from, count) → the first position among the `count` at `from` that holds one of `set`, or -1.
let makeStrIndexOfAnyHelper () : WFuncDecl =
    q "$strIndexOfAny"
        <@ fun (src: WasmStr) (set: WasmStr) (from: int) (count: int) ->
            let n = wsLen set
            let stop = from + count
            let mutable i = from
            let mutable at = -1
            while at < 0 && i < stop do
                let c = wsGet src i
                let mutable k = 0
                while k < n && wsGet set k <> c do k <- k + 1
                if k < n then at <- i
                i <- i + 1
            at @>

/// Runtime helper: $strSubstring(src, start, len) → new string slice.
let makeStrSubstringHelper () : WFuncDecl =
    q "$strSubstring"
        <@ fun (src: WasmStr) (start: int) (len: int) ->
            let res = wsCreate len
            wsCopy res 0 src start len
            res @>

/// Runtime helper: $strTrim(s) → strip leading/trailing whitespace (chars ≤ 32).
let makeStrTrimHelper () : WFuncDecl =
    q "$strTrim"
        <@ fun (src: WasmStr) ->
            let len = wsLen src
            let mutable s = 0
            let mutable e = len
            while s < len && wsGet src s <= 32 do s <- s + 1
            while e > s && wsGet src (e - 1) <= 32 do e <- e - 1
            let resLen = e - s
            let res = wsCreate resLen
            wsCopy res 0 src s resLen
            res @>

/// Runtime helper: $strTrimStart(s) → strip leading whitespace (chars ≤ 32).
let makeStrTrimStartHelper () : WFuncDecl =
    q "$strTrimStart"
        <@ fun (src: WasmStr) ->
            let len = wsLen src
            let mutable s = 0
            while s < len && wsGet src s <= 32 do s <- s + 1
            let res = wsCreate (len - s)
            wsCopy res 0 src s (len - s)
            res @>

/// Runtime helper: $strTrimEnd(s) → strip trailing whitespace (chars ≤ 32).
let makeStrTrimEndHelper () : WFuncDecl =
    q "$strTrimEnd"
        <@ fun (src: WasmStr) ->
            let len = wsLen src
            let mutable e = len
            while e > 0 && wsGet src (e - 1) <= 32 do e <- e - 1
            let res = wsCreate e
            wsCopy res 0 src 0 e
            res @>

/// Runtime helper: $strTrimSet(s, set, atStart, atEnd) → strip the characters of `set` from the ends asked for (`s.Trim('a', 'b')`);
/// an empty set means white space, as .NET has it.
let makeStrTrimSetHelper () : WFuncDecl =
    q "$strTrimSet"
        <@ fun (src: WasmStr) (set: WasmStr) (atStart: int) (atEnd: int) ->
            let len = wsLen src
            let n = wsLen set
            let mutable s = 0
            let mutable e = len
            let mutable go = atStart
            while go = 1 && s < e do
                let c = wsGet src s
                let mutable i = 0
                while i < n && wsGet set i <> c do i <- i + 1
                if i < n || (n = 0 && c <= 32) then s <- s + 1 else go <- 0
            go <- atEnd
            while go = 1 && e > s do
                let c = wsGet src (e - 1)
                let mutable i = 0
                while i < n && wsGet set i <> c do i <- i + 1
                if i < n || (n = 0 && c <= 32) then e <- e - 1 else go <- 0
            let res = wsCreate (e - s)
            wsCopy res 0 src s (e - s)
            res @>

/// Runtime helper: $strTrimChar(s, c) → strip leading and trailing occurrences of the character c (`s.Trim('x')`).
let makeStrTrimCharHelper () : WFuncDecl =
    q "$strTrimChar"
        <@ fun (src: WasmStr) (c: int) ->
            let len = wsLen src
            let mutable s = 0
            let mutable e = len
            while s < len && wsGet src s = c do s <- s + 1
            while e > s && wsGet src (e - 1) = c do e <- e - 1
            let resLen = e - s
            let res = wsCreate resLen
            wsCopy res 0 src s resLen
            res @>

/// Runtime helper: $strTrimStartChar(s, c) → strip leading occurrences of the character c.
let makeStrTrimStartCharHelper () : WFuncDecl =
    q "$strTrimStartChar"
        <@ fun (src: WasmStr) (c: int) ->
            let len = wsLen src
            let mutable s = 0
            while s < len && wsGet src s = c do s <- s + 1
            let res = wsCreate (len - s)
            wsCopy res 0 src s (len - s)
            res @>

/// Runtime helper: $strTrimEndChar(s, c) → strip trailing occurrences of the character c.
let makeStrTrimEndCharHelper () : WFuncDecl =
    q "$strTrimEndChar"
        <@ fun (src: WasmStr) (c: int) ->
            let len = wsLen src
            let mutable e = len
            while e > 0 && wsGet src (e - 1) = c do e <- e - 1
            let res = wsCreate e
            wsCopy res 0 src 0 e
            res @>

/// Runtime helper: $intToStr(n) → decimal string representation of an i32.
let makeIntToStrHelper () : WFuncDecl =
    q "$intToStr"
        <@ fun (n: int) ->
            if n = 0 then wsCreateFill 1 48   // "0"
            elif n = -2147483648 then
                // 0 - MinValue overflows, so the digit loop below cannot handle it
                let s = wsCreate 11
                wsSet s 0 45    // '-'
                wsSet s 1 50    // 2
                wsSet s 2 49    // 1
                wsSet s 3 52    // 4
                wsSet s 4 55    // 7
                wsSet s 5 52    // 4
                wsSet s 6 56    // 8
                wsSet s 7 51    // 3
                wsSet s 8 54    // 6
                wsSet s 9 52    // 4
                wsSet s 10 56   // 8
                s
            else
                let mutable neg = 0
                let mutable v = n
                if n < 0 then
                    neg <- 1
                    v <- 0 - n
                let buf = wsCreate 12
                let mutable len = 0
                while v <> 0 do
                    wsSet buf len (v % 10 + 48)
                    v <- v / 10
                    len <- len + 1
                let res = wsCreate len
                for i = 0 to len - 1 do
                    wsSet res i (wsGet buf (len - i - 1))
                if neg <> 0 then
                    let r2 = wsCreate (len + 1)
                    wsSet r2 0 45   // '-'
                    wsCopy r2 1 res 0 len
                    r2
                else res @>

/// Runtime helper: $uintToStr(n) → decimal string of n read as an UNSIGNED 32-bit integer (0 … 4294967295).
/// From 2³¹ up the last digit is split off in f64 (exact below 2⁵³), so the rest fits a signed i32.
let makeUIntToStrHelper () : WFuncDecl =
    q "$uintToStr"
        <@ fun (n: int) ->
            if n >= 0 then intToStr n
            else
                let fa = intToF64 n + 4294967296.0
                let hi = truncF64 (fa / 10.0)                           // ≤ 429496729
                let lastDigit = truncF64 (fa - intToF64 hi * 10.0)
                let s = intToStr hi
                let la = wsLen s
                let res = wsCreate (la + 1)
                wsCopy res 0 s 0 la
                wsSet res la (lastDigit + 48)
                res @>

/// Runtime helper: $strJoinList(sep, list) → the strings of an F# list joined by `sep`.  This is what
/// String.concat / String.Join / String.replicate over a list need ($strJoin only takes a string array).
/// `consIdx` is the ListCons struct of string elements.
/// The list is walked twice, for the length and then to copy each piece once: appending piece by piece copies the result anew every time (quadratic).
let makeStrJoinListHelper (consIdx: int) () : WFuncDecl =
    let strRef   = WType.Ref(StringTypeIdx, false)
    let listRef  = WType.Ref(ListBaseTypeIdx, true)
    let consRef  = WType.Ref(consIdx, false)
    let sepGet   = localGet "$sjl_sep" strRef
    let listGet  = localGet "$sjl_list" listRef
    let nodeGet  = localGet "$sjl_node" listRef
    let posGet   = localGet "$sjl_pos" WType.I32
    let resGet   = localGet "$sjl_res" strRef
    let cons     = WExpr.Cast(nodeGet, consRef)
    let head     = WExpr.StructGet(cons, 0, strRef)
    let next     = localSet "$sjl_node" (WExpr.StructGet(cons, 1, listRef))
    let more     = WExpr.Unary(WUnaryOp.Eqz, WExpr.RefIsNull nodeGet, WType.I32)
    // one piece at `pos`, a separator before all but the first
    let append (text: WExpr) =
        sequence [
            arrayCopy resGet posGet text (i32Const 0) (arrayLen text)
            localSet "$sjl_pos" (add posGet (arrayLen text))
        ]
    makeFunc "$strJoinList" [("$sjl_sep", strRef); ("$sjl_list", listRef)] strRef (
        WExpr.LetMut("$sjl_node", listGet,
        // `pos` counts the length in the first walk, the place in the second; one separator too many is taken off between them
        WExpr.LetMut("$sjl_pos", i32Const 0,
            sequence [
                whileLoop "$sjl_len" more (sequence [ localSet "$sjl_pos" (add posGet (add (arrayLen head) (arrayLen sepGet))); next ])
                wasmWhen (WExpr.Unary(WUnaryOp.Eqz, WExpr.RefIsNull listGet, WType.I32)) (localSet "$sjl_pos" (sub posGet (arrayLen sepGet)))
                WExpr.LetMut("$sjl_res", arrayNew StringTypeIdx posGet (i32Const 0) strRef,
                    sequence [
                        localSet "$sjl_node" listGet
                        localSet "$sjl_pos" (i32Const 0)
                        whileLoop "$sjl_copy" more
                            (sequence [
                                wasmWhen (WExpr.Unary(WUnaryOp.Eqz, WExpr.Compare(WCompareOp.RefEq, nodeGet, listGet), WType.I32)) (append sepGet)
                                append head
                                next
                            ])
                        resGet
                    ])
            ])))

/// Runtime helper: $int64ToStr(n, unsigned) → decimal string of a 64-bit integer (signed, or read as unsigned).
/// The magnitude is formatted with unsigned i64 division (so Int64.MinValue works) into a 20-char buffer.
let makeInt64ToStrHelper () : WFuncDecl =
    let strRef = WType.Ref(StringTypeIdx, false)
    let i64    = WType.I64
    let zero64 = WExpr.Const(WConst.I64 0L)
    let ten64  = WExpr.Const(WConst.I64 10L)
    let n      = localGet "$l_n" i64
    let uns    = localGet "$l_u" WType.I32
    let neg    = localGet "$l_neg" WType.I32
    let v      = localGet "$l_v" i64
    let len    = localGet "$l_len" WType.I32
    let buf    = localGet "$l_buf" strRef
    let res    = localGet "$l_res" strRef
    let digit  =
        sequence [
            arraySet buf (sub (i32Const 19) len)
                (add (i32Const 48) (WExpr.Unary(WUnaryOp.WrapI64, WExpr.Binary(WBinaryOp.RemU, v, ten64, i64), WType.I32)))
            localSet "$l_v" (WExpr.Binary(WBinaryOp.DivU, v, ten64, i64))
            localSet "$l_len" (add len (i32Const 1))
        ]
    makeFunc "$int64ToStr" [("$l_n", i64); ("$l_u", WType.I32)] strRef (
        // a negative number (signed only): magnitude = 0 - n, which wraps to 2^63 for MinValue
        WExpr.LetMut("$l_neg", WExpr.Binary(WBinaryOp.And, eq uns (i32Const 0), WExpr.Compare(WCompareOp.LtS, n, zero64), WType.I32),
        WExpr.LetMut("$l_v", wasmIf neg (WExpr.Binary(WBinaryOp.Sub, zero64, n, i64)) n,
        WExpr.LetMut("$l_buf", arrayNew StringTypeIdx (i32Const 20) (i32Const 0) strRef,
        WExpr.LetMut("$l_len", i32Const 0,
        WExpr.LetMut("$l_res", arrayNew StringTypeIdx (i32Const 0) (i32Const 0) strRef,
            sequence [
                digit                                                       // at least one digit ("0")
                whileLoop "$l_loop" (WExpr.Compare(WCompareOp.Ne, v, zero64)) digit
                localSet "$l_res" (arrayNew StringTypeIdx (add len neg) (i32Const 0) strRef)
                wasmWhen neg (arraySet res (i32Const 0) (i32Const 45))      // '-'
                arrayCopy res neg buf (sub (i32Const 20) len) len
                res
            ]))))))

/// Runtime helper: $uintToRadix(n, bits, upper) → n read as unsigned 32-bit, written in base 2^bits
/// (4 = hex for %x / %X, 3 = octal for %o).  `upper` = 1 for A-F.  Digits come from shifts and masks, so no
/// unsigned division is needed.
let makeUIntToRadixHelper () : WFuncDecl =
    q "$uintToRadix"
        <@ fun (n: int) (bits: int) (upper: int) ->
            if n = 0 then wsCreateFill 1 48
            else
                let buf = wsCreate 32
                let mutable len = 0
                let mutable i = (32 + bits - 1) / bits - 1
                while i >= 0 do
                    let shift = i * bits
                    let valid = if shift + bits > 32 then 32 - shift else bits
                    let d = (n >>> shift) &&& ((1 <<< valid) - 1)
                    if len > 0 || d <> 0 then
                        wsSet buf len (if d < 10 then 48 + d else (if upper = 1 then 55 else 87) + d)
                        len <- len + 1
                    i <- i - 1
                let res = wsCreate len
                wsCopy res 0 buf 0 len
                res @>

/// Runtime helper: $strRepeat(str, count) → `str` repeated `count` times (String.replicate).
/// A negative count raises, like .NET (ArgumentException).
let makeStrRepeatHelper () : WFuncDecl =
    let strRef   = WType.Ref(StringTypeIdx, false)
    let srcGet   = localGet "$sr_s" strRef
    let nGet     = localGet "$sr_n" WType.I32
    let iGet     = localGet "$sr_i" WType.I32
    let resGet   = localGet "$sr_res" strRef
    makeFunc "$strRepeat" [("$sr_s", strRef); ("$sr_n", WType.I32)] strRef (
        wasmIf (ltS nGet (i32Const 0))
            (raiseNet Net.Argument)
            (WExpr.LetMut("$sr_res", arrayNew StringTypeIdx (WExpr.Binary(WBinaryOp.Mul, nGet, arrayLen srcGet, WType.I32)) (i32Const 0) strRef,
             WExpr.LetMut("$sr_i", i32Const 0,
                sequence [
                    whileLoop "$sr_loop" (ltS iGet nGet)
                        (sequence [
                            arrayCopy resGet (WExpr.Binary(WBinaryOp.Mul, iGet, arrayLen srcGet, WType.I32)) srcGet (i32Const 0) (arrayLen srcGet)
                            localSet "$sr_i" (add iGet (i32Const 1))
                        ])
                    resGet
                ]))))

/// Runtime helper: $fmtPad(s, width, flags) — sign flags and padding of a printf field.
/// flags: 1 `-` left-align · 2 `0` zero pad · 4 `+` · 8 space · 16 the field is numeric (sign flags / zero padding apply).
let makeFmtPadHelper () : WFuncDecl =
    q "$fmtPad"
        <@ fun (src: WasmStr) (width: int) (flags: int) ->
            let numeric = flags / 16 % 2
            let negative = if wsLen src > 0 then (if wsGet src 0 = 45 then 1 else 0) else 0
            let signChar = if numeric = 1 && negative = 0 then (if flags / 4 % 2 = 1 then 43 else (if flags / 8 % 2 = 1 then 32 else 0)) else 0
            let sl = wsLen src
            let total = sl + (if signChar <> 0 then 1 else 0)
            let w = if width > total then width else total
            let res = wsCreateFill w 32
            if flags % 2 = 1 then
                // left-aligned: sign + text, spaces after
                if signChar <> 0 then wsSet res 0 signChar
                wsCopy res (if signChar <> 0 then 1 else 0) src 0 sl
            elif numeric = 1 && flags / 2 % 2 = 1 then
                // zero padded: sign, zeros, digits
                let signLen = if signChar <> 0 then 1 else negative
                let mutable i = signLen
                while i < w - (sl - negative) do
                    wsSet res i 48
                    i <- i + 1
                if signChar <> 0 then wsSet res 0 signChar
                if negative = 1 then wsSet res 0 45
                wsCopy res (w - (sl - negative)) src negative (sl - negative)
            else
                // right-aligned
                let start = w - total
                if signChar <> 0 then wsSet res start signChar
                wsCopy res (start + (if signChar <> 0 then 1 else 0)) src 0 sl
            res @>

/// Runtime helper: $strPad(str, width, fill, left) → `PadLeft` (left <> 0) and `PadRight`.
let makeStrPadHelper () : WFuncDecl =
    q "$strPad"
        <@ fun (src: WasmStr) (width: int) (fill: int) (left: int) ->
            let la = wsLen src
            if la >= width then src
            else
                let res = wsCreateFill width fill
                wsCopy res (if left <> 0 then width - la else 0) src 0 la
                res @>

/// Runtime helper: $strReplace(src, from, repl) → replace all occurrences of `from` with `repl`.
/// Two scans, the matches counted and then the result written once: cutting and appending at every match is quadratic in their number.
let makeStrReplaceHelper () : WFuncDecl =
    q "$strReplace"
        <@ fun (src: WasmStr) (frm: WasmStr) (repl: WasmStr) ->
            let lo = wsLen frm
            let la = wsLen src
            let lr = wsLen repl
            let mutable found = 0
            let mutable i = if lo = 0 then -1 else strIndexOfFrom src frm 0
            while i >= 0 do
                found <- found + 1
                i <- strIndexOfFrom src frm (i + lo)
            if found = 0 then src
            else
                let res = wsCreate (la + found * (lr - lo))
                let mutable from = 0
                let mutable put = 0
                let mutable at = strIndexOfFrom src frm 0
                while at >= 0 do
                    wsCopy res put src from (at - from)
                    put <- put + at - from
                    wsCopy res put repl 0 lr
                    put <- put + lr
                    from <- at + lo
                    at <- strIndexOfFrom src frm from
                wsCopy res put src from (la - from)
                res @>

/// Runtime helper: $strSplit(src, delim) → split src by delim, return array of strings.
/// arrTypeIdx must be the WasmGC array type for (array (ref $WasmStr)).
let makeStrSplitHelper (arrTypeIdx: int) () : WFuncDecl =
    let strRef  = WType.Ref(StringTypeIdx, false)
    let arrRef  = WType.Ref(arrTypeIdx, false)
    let i32     = WType.I32
    let srcGet  = localGet "$ssp_src"  strRef
    let delGet  = localGet "$ssp_del"  strRef
    let delLenG = localGet "$ssp_dl"   i32
    let posGet  = localGet "$ssp_pos"  i32
    let cntGet  = localGet "$ssp_cnt"  i32
    let jGet    = localGet "$ssp_j"    i32
    let arrGet  = localGet "$ssp_arr"  arrRef
    let idxGet  = localGet "$ssp_idx"  i32
    let emptyStr = WExpr.ArrayNewFixed(StringTypeIdx, [], strRef)
    // the next delimiter at or after pos, searched in place
    let nextFrom pos = call "$strIndexOfFrom" [srcGet; delGet; pos] i32
    makeFunc "$strSplit" [("$ssp_src", strRef); ("$ssp_del", strRef)] arrRef (
        WExpr.Let("$ssp_dl", arrayLen delGet,
        // If delim is empty, return [| src |]
        wasmIf (eq delLenG (i32Const 0))
            (arrayNewFixed arrTypeIdx [srcGet] arrRef)
            // Phase 1: count occurrences → number of segments = count + 1
            (WExpr.LetMut("$ssp_pos", i32Const 0,
             WExpr.LetMut("$ssp_cnt", i32Const 1,
                sequence [
                    WExpr.Block("$ssp_cnt_done",
                        WExpr.Loop("$ssp_cnt_loop",
                            WExpr.Let("$ssp_j", nextFrom posGet,
                                wasmIf (ltS jGet (i32Const 0))
                                    (WExpr.Break("$ssp_cnt_done", None))
                                    (sequence [
                                        localSet "$ssp_cnt" (add cntGet (i32Const 1))
                                        localSet "$ssp_pos" (add jGet delLenG)
                                        WExpr.Continue("$ssp_cnt_loop", [])
                                    ])),
                            WType.Void),
                        WType.Void)
                    // Phase 2: allocate result array and fill
                    WExpr.Let("$ssp_arr", arrayNew arrTypeIdx cntGet emptyStr arrRef,
                    WExpr.LetMut("$ssp_pos", i32Const 0,
                    WExpr.LetMut("$ssp_idx", i32Const 0,
                        sequence [
                            WExpr.Block("$ssp_fill_done",
                                WExpr.Loop("$ssp_fill_loop",
                                    WExpr.Let("$ssp_j", nextFrom posGet,
                                        wasmIf (ltS jGet (i32Const 0))
                                            (WExpr.Break("$ssp_fill_done", None))
                                            (sequence [
                                                arraySet arrGet idxGet (call "$strSubstring" [srcGet; posGet; sub jGet posGet] strRef)
                                                localSet "$ssp_idx" (add idxGet (i32Const 1))
                                                localSet "$ssp_pos" (add jGet delLenG)
                                                WExpr.Continue("$ssp_fill_loop", [])
                                            ])),
                                    WType.Void),
                                WType.Void)
                            // Last segment: from pos to end
                            arraySet arrGet idxGet (call "$strSubstring" [srcGet; posGet; sub (arrayLen srcGet) posGet] strRef)
                            arrGet
                        ])))
                ])))))

// ── String.Split with several separators, a count and options ────────────────

/// Phantom of an array of strings in a quoted helper: its type index is a module's own, so it is bound when the helper is built.
type WasmStrs = WasmStrs

[<WasmIntrinsic("$strs_length")>]
let private strsLength (_a: WasmStrs) : int = 0
[<WasmIntrinsic("$strs_get")>]
let private strsGet (_a: WasmStrs) (_i: int) : WasmStr = WasmStr
[<WasmIntrinsic("$strs_set")>]
let private strsSet (_a: WasmStrs) (_i: int) (_v: WasmStr) : unit = ()
[<WasmIntrinsic("$strs_create")>]
let private strsCreate (_n: int) : WasmStrs = WasmStrs

let private charIsWhitespace (_c: int) : bool = false
let private strSepAt     (_s: WasmStr) (_words: WasmStrs) (_at: int) : int = 0
let private strSkipSpace (_s: WasmStr) (_at: int) (_stop: int)       : int = 0
let private strBackSpace (_s: WasmStr) (_start: int) (_at: int)      : int = 0

/// `q` for a helper that also takes or makes arrays of strings.
let private qStrs (arrTypeIdx: int) (name: string) (qexpr: Microsoft.FSharp.Quotations.Expr) : WFuncDecl =
    let strRef = WType.Ref(StringTypeIdx, false)
    let arrRef = WType.Ref(arrTypeIdx, false)
    let intrinsics =
        [ "$strs_length", (function [ a ] -> arrayLen a | args -> failwithf "$strs_length: %d arguments" args.Length)
          "$strs_get",    (function [ a; i ] -> arrayGet a i strRef | args -> failwithf "$strs_get: %d arguments" args.Length)
          "$strs_set",    (function [ a; i; v ] -> arraySet a i v | args -> failwithf "$strs_set: %d arguments" args.Length)
          "$strs_create", (function [ n ] -> arrayNew arrTypeIdx n (WExpr.ArrayNewFixed(StringTypeIdx, [], strRef)) arrRef | args -> failwithf "$strs_create: %d arguments" args.Length) ]
        |> List.fold (fun m (key, build) -> Map.add key build m) (standardIntrinsics StringTypeIdx StringBuilderTypeIdx)
    let types = { runtimeTypeMap () with ResolveCustom = fun t -> if t = typeof<WasmStrs> then Some arrRef else None }
    translateReflected name types intrinsics qexpr |> resolveLocals

/// The length of the separator that starts at `at`: the first word that is not empty and stands there, in the array's order, as .NET tries them; with no words at
/// all, white space separates.  0 where none starts.
let makeStrSepAtHelper (arrTypeIdx: int) () : WFuncDecl =
    qStrs arrTypeIdx "$strSepAt"
        <@ fun (src: WasmStr) (words: WasmStrs) (at: int) ->
            let n = strsLength words
            if n = 0 then (if charIsWhitespace (wsGet src at) then 1 else 0)
            else
                let mutable k = 0
                let mutable size = 0
                while size = 0 && k < n do
                    let word = strsGet words k
                    if wsLen word > 0 && strMatchesAt src word at <> 0 then size <- wsLen word
                    k <- k + 1
                size @>

/// The first index from `at` that is not white space, at most `stop`.
let makeStrSkipSpaceHelper () : WFuncDecl =
    q "$strSkipSpace"
        <@ fun (src: WasmStr) (at: int) (stop: int) ->
            let mutable i = at
            while i < stop && charIsWhitespace (wsGet src i) do i <- i + 1
            i @>

/// The end of `start .. at` without the white space before `at`.
let makeStrBackSpaceHelper () : WFuncDecl =
    q "$strBackSpace"
        <@ fun (src: WasmStr) (start: int) (at: int) ->
            let mutable i = at
            while i > start && charIsWhitespace (wsGet src (i - 1)) do i <- i - 1
            i @>

/// Runtime helper: $strSplitBy(src, words, count, options) → `Split` as .NET does it; options: 1 RemoveEmptyEntries, 2 TrimEntries.
/// The first pass counts the pieces, the second writes them.
let makeStrSplitByHelper (arrTypeIdx: int) () : WFuncDecl =
    qStrs arrTypeIdx "$strSplitBy"
        <@ fun (src: WasmStr) (words: WasmStrs) (count: int) (options: int) ->
            let len = wsLen src
            let removeEmpty = options &&& 1
            let trim = options &&& 2
            let mutable res = strsCreate 0
            let mutable n = 0
            let mutable pass = 0
            while pass < 2 do
                if pass = 1 then res <- strsCreate n
                n <- 0
                let mutable from = 0
                // one piece (or none) is wanted: nothing is looked for
                let mutable i = if count > 1 then 0 else len
                while i < len do
                    let size = strSepAt src words i
                    if size = 0 then i <- i + 1
                    else
                        let first = if trim = 0 then from else strSkipSpace src from i
                        let stop = if trim = 0 then i else strBackSpace src first i
                        let kept = removeEmpty = 0 || stop > first
                        // the last piece that is wanted is all that is left, separators and all
                        if kept && n = count - 1 then i <- len
                        else
                            if kept then
                                if pass = 1 then strsSet res n (strSubstring src first (stop - first))
                                n <- n + 1
                            i <- i + size
                            from <- i
                if count > 0 then
                    let first = if trim = 0 then from else strSkipSpace src from len
                    let stop = if trim = 0 then len else strBackSpace src first len
                    if removeEmpty = 0 || stop > first then
                        if pass = 1 then strsSet res n (strSubstring src first (stop - first))
                        n <- n + 1
                pass <- pass + 1
            res @>

/// Runtime helper: $strEachChar(chars) → each character as a string of its own (the separators of a `char[]`).
let makeStrEachCharHelper (arrTypeIdx: int) () : WFuncDecl =
    qStrs arrTypeIdx "$strEachChar"
        <@ fun (chars: WasmStr) ->
            let n = wsLen chars
            let res = strsCreate n
            let mutable i = 0
            while i < n do
                strsSet res i (strSubstring chars i 1)
                i <- i + 1
            res @>

/// Runtime helper: $strToChars(src) → the characters of src as an array of i32 — what `s.ToCharArray()` and `for c in s` give
/// (Fable asks for `s.split("")` and types the result char[]; the array of one-character strings that $strSplit makes is wrong here).
/// arrTypeIdx must be the WasmGC array type for (array (mut i32)).
let makeStrToCharsHelper (arrTypeIdx: int) () : WFuncDecl =
    let strRef = WType.Ref(StringTypeIdx, false)
    let arrRef = WType.Ref(arrTypeIdx, false)
    let i32    = WType.I32
    let srcGet = localGet "$stc_src" strRef
    let lenGet = localGet "$stc_len" i32
    let iGet   = localGet "$stc_i"   i32
    let arrGet = localGet "$stc_arr" arrRef
    makeFunc "$strToChars" [("$stc_src", strRef)] arrRef (
        WExpr.Let("$stc_len", arrayLen srcGet,
        WExpr.Let("$stc_arr", arrayNew arrTypeIdx lenGet (i32Const 0) arrRef,
        WExpr.LetMut("$stc_i", i32Const 0,
            sequence [
                whileLoop "$stc_loop" (ltS iGet lenGet)
                    (sequence [
                        arraySet arrGet iGet (arrayGet srcGet iGet i32)
                        localSet "$stc_i" (add iGet (i32Const 1))
                    ])
                arrGet
            ]))))

/// Runtime helper: $strFromChars(chars, start, len) → the string of `len` characters of the array from `start` — what `String(chars)` and `String(chars, start, len)` give.
/// A negative `len` means to the end of the array (the one-argument form).  arrTypeIdx must be the WasmGC array type for (array (mut i32)).
let makeStrFromCharsHelper (arrTypeIdx: int) () : WFuncDecl =
    let strRef   = WType.Ref(StringTypeIdx, false)
    let arrRef   = WType.Ref(arrTypeIdx, false)
    let i32      = WType.I32
    let srcGet   = localGet "$sfc_src"   arrRef
    let startGet = localGet "$sfc_start" i32
    let lenGet   = localGet "$sfc_len"   i32
    let nGet     = localGet "$sfc_n"     i32
    let iGet     = localGet "$sfc_i"     i32
    let resGet   = localGet "$sfc_res"   strRef
    makeFunc "$strFromChars" [("$sfc_src", arrRef); ("$sfc_start", i32); ("$sfc_len", i32)] strRef (
        WExpr.Let("$sfc_n", wasmIf (ltS lenGet (i32Const 0)) (sub (arrayLen srcGet) startGet) lenGet,
        WExpr.Let("$sfc_res", arrayNew StringTypeIdx nGet (i32Const 0) strRef,
        WExpr.LetMut("$sfc_i", i32Const 0,
            sequence [
                whileLoop "$sfc_loop" (ltS iGet nGet)
                    (sequence [
                        arraySet resGet iGet (arrayGet srcGet (add startGet iGet) i32)
                        localSet "$sfc_i" (add iGet (i32Const 1))
                    ])
                resGet
            ]))))

/// Runtime helper: $strJoin(sep, arr) → join array of strings with separator.
/// arrTypeIdx must be the WasmGC array type for (array (ref $WasmStr)).
/// The length first, then one copy of every piece (see $strJoinList).
let makeStrJoinHelper (arrTypeIdx: int) () : WFuncDecl =
    let strRef = WType.Ref(StringTypeIdx, false)
    let arrRef = WType.Ref(arrTypeIdx, false)
    let i32    = WType.I32
    let sepGet = localGet "$sj_sep" strRef
    let arrG   = localGet "$sj_arr" arrRef
    let iGet   = localGet "$sj_i"   i32
    let posGet = localGet "$sj_pos" i32
    let resGet = localGet "$sj_res" strRef
    let item   = arrayGet arrG iGet strRef
    let next   = localSet "$sj_i" (add iGet (i32Const 1))
    let append (text: WExpr) =
        sequence [
            arrayCopy resGet posGet text (i32Const 0) (arrayLen text)
            localSet "$sj_pos" (add posGet (arrayLen text))
        ]
    makeFunc "$strJoin" [("$sj_sep", strRef); ("$sj_arr", arrRef)] strRef (
        WExpr.LetMut("$sj_i", i32Const 0,
        WExpr.LetMut("$sj_pos", i32Const 0,
            sequence [
                whileLoop "$sj_len" (ltS iGet (arrayLen arrG)) (sequence [ localSet "$sj_pos" (add posGet (add (arrayLen item) (arrayLen sepGet))); next ])
                wasmWhen (ltS (i32Const 0) (arrayLen arrG)) (localSet "$sj_pos" (sub posGet (arrayLen sepGet)))
                WExpr.LetMut("$sj_res", arrayNew StringTypeIdx posGet (i32Const 0) strRef,
                    sequence [
                        localSet "$sj_i" (i32Const 0)
                        localSet "$sj_pos" (i32Const 0)
                        whileLoop "$sj_copy" (ltS iGet (arrayLen arrG))
                            (sequence [
                                wasmWhen (ltS (i32Const 0) iGet) (append sepGet)
                                append item
                                next
                            ])
                        resGet
                    ])
            ])))

/// Runtime helper: $parseInt(s) → parse decimal string to i32.
/// Handles optional leading '-'. Returns 0 on empty or non-digit input.
/// Runtime helper: $parseInt(s) → parse decimal string to i32.
/// Handles optional leading '-'. Returns 0 on empty or invalid input.
let makeIntParseHelper () : WFuncDecl =
    q "$parseInt"
        <@ fun (s: WasmStr) ->
            let len = wsLen s
            if len = 0 then 0
            else
                let mutable i = 0
                let mutable neg = 0
                let mutable acc = 0
                let mutable valid = 1
                if wsGet s 0 = 45 then   // '-'
                    neg <- 1
                    i <- 1
                while valid = 1 && i < len do
                    let ch = wsGet s i
                    if ch < 48 || ch > 57 then
                        valid <- 0
                    else
                        acc <- acc * 10 + ch - 48
                        i <- i + 1
                if valid = 0 then 0
                elif neg <> 0 then 0 - acc
                else acc @>

/// Runtime helper: $parseFloat(s) → parse decimal string to f64.
/// Handles optional leading '-' and one decimal point. Returns 0.0 on empty or invalid.
let makeFloatParseHelper () : WFuncDecl =
    q "$parseFloat"
        <@ fun (s: WasmStr) ->
            let len = wsLen s
            if len = 0 then 0.0
            else
                let mutable i = 0
                let mutable neg = 0
                let mutable intPart = 0
                let mutable frac = 0.0
                let mutable div = 1.0
                let mutable hasDot = 0
                let mutable valid = 1
                if wsGet s 0 = 45 then   // '-'
                    neg <- 1
                    i <- 1
                while valid = 1 && i < len do
                    let ch = wsGet s i
                    if ch = 46 then   // '.'
                        hasDot <- 1
                        i <- i + 1
                    elif ch < 48 || ch > 57 then
                        valid <- 0
                    elif hasDot = 0 then
                        intPart <- intPart * 10 + ch - 48
                        i <- i + 1
                    else
                        div <- div * 10.0
                        frac <- frac + intToF64 (ch - 48) / div
                        i <- i + 1
                if valid = 0 then 0.0
                else
                    let result = intToF64 intPart + frac
                    if neg <> 0 then negF64 result else result @>

// ─────────────────────────────────────────────────────────────────

// ─────────────────────────────────────────────────────────────────

/// Runtime helper: $strCompare(a, b) → i32  (-1 | 0 | 1)
/// Lexicographic comparison of two WasmStr arrays (char by char, then by length).
let makeStrCompareHelper () : WFuncDecl =
    q "$strCompare"
        <@ fun (a: WasmStr) (b: WasmStr) ->
            let la = wsLen a
            let lb = wsLen b
            let minLen = if la < lb then la else lb
            let mutable i = 0
            while i < minLen && wsGet a i = wsGet b i do i <- i + 1
            if i = minLen then
                if la > lb then 1 elif la < lb then -1 else 0
            else
                if wsGet a i > wsGet b i then 1 else -1 @>
