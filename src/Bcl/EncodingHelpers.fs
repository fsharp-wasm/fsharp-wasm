/// `System.Text.Encoding.UTF8` and `.Unicode`: strings to bytes and back, as .NET does it (no byte order mark, U+FFFD for what is not text).
module WasmGc.Bcl.EncodingHelpers

open WasmGc.Core.AST
open WasmGc.Builder.Core
open WasmGc.Runtime.Types
open WasmGc.Runtime.QuotationWalker
open WasmGc.Runtime.Locals
open WasmGc.Bcl.Helpers

/// A `byte[]` inside the quotations below.
[<Struct>]
type WasmBytes = WasmBytes

[<WasmIntrinsic("$wasmBytes_length")>]
let private wbLen (_b: WasmBytes) : int = failwith "phantom intrinsic"
[<WasmIntrinsic("$wasmBytes_get")>]
let private wbGet (_b: WasmBytes) (_i: int) : int = failwith "phantom intrinsic"
[<WasmIntrinsic("$wasmBytes_set")>]
let private wbSet (_b: WasmBytes) (_i: int) (_v: int) : unit = ()
[<WasmIntrinsic("$wasmBytes_create")>]
let private wbCreate (_n: int) : WasmBytes = WasmBytes

/// `q` for helpers that read or make byte arrays: `bytesIdx` is the array type of `byte[]` in this module.
let private qb (bytesIdx: int) (name: string) (quotation: Quotations.Expr) : WFuncDecl =
    let types = { runtimeTypeMap () with ResolveCustom = fun t -> if t = typeof<WasmBytes> then Some(WType.Ref(bytesIdx, false)) else None }
    let intrinsics =
        standardIntrinsics StringTypeIdx StringBuilderTypeIdx
        |> Map.add "$wasmBytes_length" (fun a -> arrayLen a.[0])
        |> Map.add "$wasmBytes_get" (fun a -> arrayGet a.[0] a.[1] WType.I32)
        |> Map.add "$wasmBytes_set" (fun a -> arraySet a.[0] a.[1] a.[2])
        |> Map.add "$wasmBytes_create" (fun a -> arrayNew bytesIdx a.[0] (i32Const 0) (WType.Ref(bytesIdx, false)))
    translateReflected name types intrinsics quotation |> resolveLocals

/// $utf8Encode(s): a surrogate pair is one character of four bytes, a surrogate without its partner is U+FFFD.
let makeUtf8EncodeHelper (bytesIdx: int) () : WFuncDecl =
    qb bytesIdx "$utf8Encode"
        <@ fun (s: WasmStr) ->
            let n = wsLen s
            // first the length, then the bytes: one pass each, no buffer that grows
            let mutable size = 0
            let mutable i = 0
            while i < n do
                let c = wsGet s i
                if c < 0x80 then size <- size + 1
                else
                    if c < 0x800 then size <- size + 2
                    else
                        if c >= 0xD800 && c < 0xDC00 && i + 1 < n && (wsGet s (i + 1) &&& 0xFC00) = 0xDC00 then
                            size <- size + 4
                            i <- i + 1
                        else size <- size + 3
                i <- i + 1
            let bytes = wbCreate size
            let mutable at = 0
            i <- 0
            while i < n do
                let mutable c = wsGet s i
                if c >= 0xD800 && c < 0xE000 then
                    if c < 0xDC00 && i + 1 < n && (wsGet s (i + 1) &&& 0xFC00) = 0xDC00 then
                        c <- 0x10000 + ((c - 0xD800) <<< 10) + (wsGet s (i + 1) - 0xDC00)
                        i <- i + 1
                    else c <- 0xFFFD
                if c < 0x80 then
                    wbSet bytes at c
                    at <- at + 1
                else
                    if c < 0x800 then
                        wbSet bytes at (0xC0 ||| (c >>> 6))
                        wbSet bytes (at + 1) (0x80 ||| (c &&& 0x3F))
                        at <- at + 2
                    else
                        if c < 0x10000 then
                            wbSet bytes at (0xE0 ||| (c >>> 12))
                            wbSet bytes (at + 1) (0x80 ||| ((c >>> 6) &&& 0x3F))
                            wbSet bytes (at + 2) (0x80 ||| (c &&& 0x3F))
                            at <- at + 3
                        else
                            wbSet bytes at (0xF0 ||| (c >>> 18))
                            wbSet bytes (at + 1) (0x80 ||| ((c >>> 12) &&& 0x3F))
                            wbSet bytes (at + 2) (0x80 ||| ((c >>> 6) &&& 0x3F))
                            wbSet bytes (at + 3) (0x80 ||| (c &&& 0x3F))
                            at <- at + 4
                i <- i + 1
            bytes @>

/// $utf8Decode(bytes, start, count): every longest prefix of a sequence that cannot be completed is one U+FFFD (the Unicode practice .NET follows).
let makeUtf8DecodeHelper (bytesIdx: int) () : WFuncDecl =
    qb bytesIdx "$utf8Decode"
        <@ fun (bytes: WasmBytes) (start: int) (count: int) ->
            // never more characters than bytes
            let chars = wsCreateFill count 0
            let stop = start + count
            let mutable i = start
            let mutable at = 0
            while i < stop do
                let lead = wbGet bytes i
                i <- i + 1
                if lead < 0x80 then
                    wsSet chars at lead
                    at <- at + 1
                else
                    // how many bytes follow, and the range of the first of them (which rules out overlong forms, surrogates and what is past U+10FFFF)
                    let mutable more = 0
                    let mutable low = 0x80
                    let mutable high = 0xBF
                    let mutable c = 0
                    if lead >= 0xC2 && lead <= 0xDF then
                        more <- 1
                        c <- lead &&& 0x1F
                    if lead >= 0xE0 && lead <= 0xEF then
                        more <- 2
                        c <- lead &&& 0x0F
                        if lead = 0xE0 then low <- 0xA0
                        if lead = 0xED then high <- 0x9F
                    if lead >= 0xF0 && lead <= 0xF4 then
                        more <- 3
                        c <- lead &&& 0x07
                        if lead = 0xF0 then low <- 0x90
                        if lead = 0xF4 then high <- 0x8F
                    let mutable ok = more > 0
                    while ok && more > 0 do
                        let next = if i < stop then wbGet bytes i else -1
                        if next >= low && next <= high then
                            c <- (c <<< 6) ||| (next &&& 0x3F)
                            i <- i + 1
                            more <- more - 1
                            low <- 0x80
                            high <- 0xBF
                        else ok <- false
                    if not ok then
                        wsSet chars at 0xFFFD
                        at <- at + 1
                    else
                        if c < 0x10000 then
                            wsSet chars at c
                            at <- at + 1
                        else
                            wsSet chars at (0xD800 + ((c - 0x10000) >>> 10))
                            wsSet chars (at + 1) (0xDC00 + ((c - 0x10000) &&& 0x3FF))
                            at <- at + 2
            let text = wsCreateFill at 0
            wsCopy text 0 chars 0 at
            text @>

/// $utf16Encode(s): little-endian, two bytes a unit; a surrogate without its partner is U+FFFD.
let makeUtf16EncodeHelper (bytesIdx: int) () : WFuncDecl =
    qb bytesIdx "$utf16Encode"
        <@ fun (s: WasmStr) ->
            let n = wsLen s
            let bytes = wbCreate (n * 2)
            let mutable i = 0
            while i < n do
                let mutable c = wsGet s i
                if c >= 0xD800 && c < 0xE000 then
                    let paired =
                        if c < 0xDC00 then i + 1 < n && (wsGet s (i + 1) &&& 0xFC00) = 0xDC00
                        else i > 0 && (wsGet s (i - 1) &&& 0xFC00) = 0xD800
                    if not paired then c <- 0xFFFD
                wbSet bytes (i * 2) (c &&& 0xFF)
                wbSet bytes (i * 2 + 1) (c >>> 8)
                i <- i + 1
            bytes @>

/// $utf16Decode(bytes, start, count): an odd byte at the end and a surrogate without its partner are U+FFFD.
let makeUtf16DecodeHelper (bytesIdx: int) () : WFuncDecl =
    qb bytesIdx "$utf16Decode"
        <@ fun (bytes: WasmBytes) (start: int) (count: int) ->
            let units = count / 2
            let n = units + (count &&& 1)
            let chars = wsCreateFill n 0xFFFD
            let mutable i = 0
            while i < units do
                let c = wbGet bytes (start + 2 * i) ||| (wbGet bytes (start + 2 * i + 1) <<< 8)
                wsSet chars i c
                i <- i + 1
            i <- 0
            while i < units do
                let c = wsGet chars i
                if c >= 0xD800 && c < 0xE000 then
                    if c < 0xDC00 && i + 1 < units && (wsGet chars (i + 1) &&& 0xFC00) = 0xDC00 then i <- i + 1
                    else wsSet chars i 0xFFFD
                i <- i + 1
            chars @>
