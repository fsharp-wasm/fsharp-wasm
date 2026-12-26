/// The predicates and case mappings of `Char`, and `String.ToUpper` / `ToLower`: what .NET answers, for every UTF-16 unit of the BMP (the tables are `UnicodeTables.fs`,
/// taken from .NET).  ASCII is inline arithmetic; from 128 up a binary search over the runs of a table, which is a constant array global of the module — written only
/// when a program calls a function that reads it.  A pair of surrogates is two units here: .NET's `(string, index)` overloads see the code point of the pair.
module WasmGc.Bcl.CharHelpers

open WasmGc.Core.AST
open WasmGc.Runtime.Types
open WasmGc.Builder
open WasmGc.Builder.Core
open WasmGc.Runtime.Locals

let private c = localGet "$c" WType.I32
let private bin op a b = WExpr.Binary(op, a, b, WType.I32)
let private cmp op a b = WExpr.Compare(op, a, b)
let private k (n: int) = i32Const n
let private either a b = bin WBinaryOp.Or a b
/// `x - from` is below `count`, unsigned: x is in the range.
let private within (from: int) (count: int) (x: WExpr) = cmp WCompareOp.LtU (bin WBinaryOp.Sub x (k from)) (k count)
let private isAscii = cmp WCompareOp.LtU c (k 128)
let private choose cond a b = WExpr.If(cond, a, b, WType.I32)
let private func (name: string) (result: WType) (body: WExpr) = makeFunc name [ "$c", WType.I32 ] result body

// ── tables ──────────────────────────────────────────────────────────────────

/// The tables, each with the helper whose use asks for it.
let private tables =
    [ "$charKind", "$unicodeKinds", UnicodeTables.categoryRuns
      "$charToUpper", "$unicodeUpper", UnicodeTables.upperRuns
      "$charToLower", "$unicodeLower", UnicodeTables.lowerRuns ]

/// The globals of the tables that the used helpers read (`arr`: the type `(array (mut i32))`).
let globals (arr: int) (used: string -> bool) : WGlobalDecl list =
    let ty = WType.Ref(arr, false)
    [ for helper, name, words in tables do
          if used helper then
              { Name = name; Type = ty; Init = WExpr.ArrayNewFixed(arr, [ for w in words -> k w ], ty); Mutable = false; Exported = false } ]

let private table (arr: int) (name: string) = WExpr.GlobalGet(name, WType.Ref(arr, false))

/// $lastRun(table, key, stride, shift) → the offset of the last run of `stride` words whose first word, shifted right by `shift`, is at or below `key`; negative: none.
let makeLastRunHelper (arr: int) () : WFuncDecl =
    let arrTy = WType.Ref(arr, false)
    let get n = localGet n WType.I32
    let t, key, stride, shift, lo, hi, mid = localGet "$t" arrTy, get "$key", get "$stride", get "$shift", get "$lo", get "$hi", get "$mid"
    let first = bin WBinaryOp.ShrU (arrayGet t (bin WBinaryOp.Mul mid stride) WType.I32) shift
    makeFunc "$lastRun" [ "$t", arrTy; "$key", WType.I32; "$stride", WType.I32; "$shift", WType.I32 ] WType.I32 (
        WExpr.LetMut("$lo", k 0,
            WExpr.LetMut("$hi", bin WBinaryOp.DivU (arrayLen t) stride,
                sequence [
                    whileLoop "$search" (cmp WCompareOp.LtS lo hi)
                        (WExpr.LetMut("$mid", bin WBinaryOp.ShrU (bin WBinaryOp.Add lo hi) (k 1),
                            WExpr.If(cmp WCompareOp.LeU first key, localSet "$lo" (bin WBinaryOp.Add mid (k 1)), localSet "$hi" mid, WType.Void)))
                    bin WBinaryOp.Mul (bin WBinaryOp.Sub lo (k 1)) stride
                ])))

let private lastRun (t: WExpr) (key: WExpr) (stride: int) (shift: int) = WExpr.Call("$lastRun", [ t; key; k stride; k shift ], WType.I32)

/// $charKind(c) → 1 Lu, 2 Ll, 3 another letter, 4 Nd, 0 anything else.
let makeCharKindHelper (arr: int) () : WFuncDecl =
    let t = table arr "$unicodeKinds"
    let kind = localGet "$kind" WType.I32
    let unit = bin WBinaryOp.And c (k 0xFFFF)
    func "$charKind" WType.I32 (
        WExpr.Let("$kind", bin WBinaryOp.And (arrayGet t (lastRun t unit 1 3) WType.I32) (k 7),
            // 5 and 6 are the alternations: Lu at even code points (5) or at odd ones (6), Ll at the others
            choose (cmp WCompareOp.LtU kind (k 5)) kind
                (choose (cmp WCompareOp.Eq (bin WBinaryOp.And c (k 1)) (bin WBinaryOp.Sub kind (k 5))) (k 1) (k 2))))

/// $charMap(table, c) → c moved by the run of the case table it is in.
let makeCharMapHelper (arr: int) () : WFuncDecl =
    let arrTy = WType.Ref(arr, false)
    let t = localGet "$t" arrTy
    let get n = localGet n WType.I32
    let at, first, delta = get "$at", get "$first", get "$delta"
    let unit = get "$u"
    makeFunc "$charMap" [ "$t", arrTy; "$c", WType.I32 ] WType.I32 (
        WExpr.Let("$u", bin WBinaryOp.And c (k 0xFFFF),
            WExpr.Let("$at", lastRun t unit 2 16,
                choose (cmp WCompareOp.LtS at (k 0)) c
                    (WExpr.Let("$first", arrayGet t at WType.I32,
                        WExpr.Let("$delta", arrayGet t (bin WBinaryOp.Add at (k 1)) WType.I32,
                            // inside the run, and on its step (1, or every second one)
                            choose
                                (bin WBinaryOp.And
                                    (cmp WCompareOp.LeU unit (bin WBinaryOp.And first (k 0xFFFF)))
                                    (cmp WCompareOp.Eq (bin WBinaryOp.And (bin WBinaryOp.Sub unit (bin WBinaryOp.ShrU first (k 16))) (bin WBinaryOp.And delta (k 1))) (k 0)))
                                (bin WBinaryOp.Add c (bin WBinaryOp.ShrS delta (k 1)))
                                c))))))

// ── predicates ──────────────────────────────────────────────────────────────

let private kindOf = WExpr.Call("$charKind", [ c ], WType.I32)
/// A predicate of the classes: `ascii` below 128, `ofKind` of the kind above.
let private classed (name: string) (ascii: WExpr) (ofKind: WExpr -> WExpr) () = func name WType.I32 (choose isAscii ascii (ofKind kindOf))

let private lower32 = either c (k 32)
let private isLetterAscii = within 97 26 lower32
let private isDigitAscii = within 48 10 c

let makeCharIsDigitHelper = classed "$charIsDigit" isDigitAscii (fun kind -> cmp WCompareOp.Eq kind (k 4))
let makeCharIsLetterHelper = classed "$charIsLetter" isLetterAscii (within 1 3)
let makeCharIsLetterOrDigitHelper = classed "$charIsLetterOrDigit" (either isLetterAscii isDigitAscii) (within 1 4)
let makeCharIsUpperHelper = classed "$charIsUpper" (within 65 26 c) (fun kind -> cmp WCompareOp.Eq kind (k 1))
let makeCharIsLowerHelper = classed "$charIsLower" (within 97 26 c) (fun kind -> cmp WCompareOp.Eq kind (k 2))

/// $charIsWhitespace(c) → 1 for the white space of .NET: the space separators, the line and paragraph separators, U+0009..U+000D and U+0085.
let makeCharIsWhitespaceHelper () : WFuncDecl =
    let others = [ 0x85; 0xA0; 0x1680; 0x2028; 0x2029; 0x202F; 0x205F; 0x3000 ] |> List.map (fun n -> cmp WCompareOp.Eq c (k n))
    func "$charIsWhitespace" WType.I32 (
        choose isAscii (either (cmp WCompareOp.Eq c (k 32)) (within 9 5 c)) (List.fold either (within 0x2000 11 c) others))

/// $charIsControl(c) → 1 for the control characters of Unicode (category Cc: U+0000..U+001F and U+007F..U+009F).
let makeCharIsControlHelper () : WFuncDecl = func "$charIsControl" WType.I32 (either (cmp WCompareOp.LtU c (k 32)) (within 127 33 c))

/// $charIsSurrogate(c) and its halves.
let makeCharIsSurrogateHelper () : WFuncDecl = func "$charIsSurrogate" WType.I32 (within 0xD800 0x800 c)
let makeCharIsHighSurrogateHelper () : WFuncDecl = func "$charIsHighSurrogate" WType.I32 (within 0xD800 0x400 c)
let makeCharIsLowSurrogateHelper () : WFuncDecl = func "$charIsLowSurrogate" WType.I32 (within 0xDC00 0x400 c)

// ── case ────────────────────────────────────────────────────────────────────

/// Below 128 the letters from `from` move by `delta`; above, the table says.
let private cased (name: string) (tableName: string) (from: int) (delta: int) (arr: int) () =
    func name WType.I32 (
        choose isAscii
            (choose (within from 26 c) (bin WBinaryOp.Add c (k delta)) c)
            (WExpr.Call("$charMap", [ table arr tableName; c ], WType.I32)))

let makeCharToLowerHelper = cased "$charToLower" "$unicodeLower" 65 32
let makeCharToUpperHelper = cased "$charToUpper" "$unicodeUpper" 97 -32

/// $strToUpper(s) / $strToLower(s): a new string, unit by unit.
let makeStringCaseHelper (name: string) (charHelper: string) () : WFuncDecl =
    let strTy = WType.Ref(StringTypeIdx, false)
    let s, res = localGet "$s" strTy, localGet "$res" strTy
    let i, len = localGet "$i" WType.I32, localGet "$len" WType.I32
    makeFunc name [ "$s", strTy ] strTy (
        WExpr.Let("$len", arrayLen s,
            WExpr.Let("$res", arrayNew StringTypeIdx len (k 0) strTy,
                WExpr.LetMut("$i", k 0,
                    sequence [
                        whileLoop "$each" (cmp WCompareOp.LtS i len)
                            (sequence [ arraySet res i (WExpr.Call(charHelper, [ arrayGet s i WType.I32 ], WType.I32))
                                        localSet "$i" (bin WBinaryOp.Add i (k 1)) ])
                        res
                    ]))))
