/// JS imports with strings, arrays and closures: the host interop ABI (docs/host-interop.md), driven by test-runner.mjs.
module HostInterop

open Fable.Core

/// The module's own linear memory: stores and loads are instructions of WebAssembly (no import), the host reaches the same bytes as `exports.memory`.
[<Import("f32.store", "wasm:memory")>]
let storeF32 (byteOffset: int) (value: float32) : unit = nativeOnly

[<Import("f32.load", "wasm:memory")>]
let loadF32 (byteOffset: int) : float32 = nativeOnly

[<Import("sumF32", "host.js")>]
let sumF32 (byteOffset: int) (count: int) : float = nativeOnly

[<Import("fillF32", "host.js")>]
let fillF32 (byteOffset: int) (count: int) (value: float) : unit = nativeOnly

[<Import("shout", "host.js")>]
let shout (s: string) : string = nativeOnly

[<Import("maybeNull", "host.js")>]
let maybeNull () : string = nativeOnly

[<Import("length", "host.js")>]
let jsLength (s: string) : int = nativeOnly

[<Import("each", "host.js")>]
let each (n: int) (f: int -> unit) : unit = nativeOnly

[<Import("fold", "host.js")>]
let fold (n: int) (seed: float) (f: float -> int -> float) : float = nativeOnly

[<Import("onText", "host.js")>]
let onText (cb: string -> unit) : unit = nativeOnly

[<Import("onMixed", "host.js")>]
let onMixed (cb: string -> float -> int -> unit) : unit = nativeOnly

[<Import("later", "host.js")>]
let later (cb: unit -> unit) : unit = nativeOnly

[<Import("names", "host.js")>]
let names () : string array = nativeOnly

[<Import("withNames", "host.js")>]
let withNames (cb: string array -> unit) : unit = nativeOnly

[<Import("eachRect", "host.js")>]
let eachRect (n: int) (f: int -> float -> float -> float -> float -> bool -> unit) : unit = nativeOnly

[<Import("eachEight", "host.js")>]
let eachEight (f: int -> int -> int -> int -> int -> int -> int -> int -> unit) : unit = nativeOnly

[<Import("report", "host.js")>]
let report (s: string) : unit = nativeOnly

[<Import("isEven", "host.js")>]
let isEven (n: int) : bool = nativeOnly

// ── an object of the host that the program holds and hands back: JsObj is an externref ──────────────────────────────────────────────────────────────────────────────────────────────────────────────

[<Import("makeThing", "host.js")>]
let makeThing (n: float) : JsObj = nativeOnly

[<Import("thingNum", "host.js")>]
let thingNum (o: JsObj) (key: string) : float = nativeOnly

[<Import("thingStr", "host.js")>]
let thingStr (o: JsObj) (key: string) : string = nativeOnly

[<Import("thingSet", "host.js")>]
let thingSet (o: JsObj) (key: string) (v: float) : unit = nativeOnly

[<Import("thingNone", "host.js")>]
let thingNone () : JsObj = nativeOnly

[<Import("sameThing", "host.js")>]
let sameThing (a: JsObj) (b: JsObj) : bool = nativeOnly

[<Import("eachThing", "host.js")>]
let eachThing (n: int) (f: JsObj -> unit) : unit = nativeOnly

type Holder = { Name: string; Thing: JsObj }

let mutable private collected = ""

// Two exceptions of one shape are put into one `rec` group so that a type test tells them apart, and with them every type registered in between.  The i16 array of the
// `js-string` builtins is first needed by the strings below: inside that group it was another type than the one the builtins take, and the module did not link.
exception First of int

let testFirst () : int =
    try raise (First 1) with
    | First n -> n
    | _ -> 0

/// A string crosses both ways, non-ASCII included: "héllo" → "HÉLLO!".
let testShout () : int =
    let s = shout "héllo"
    if s = "HÉLLO!" then s.Length else -1   // 6

/// A JS null / undefined arrives as the empty string.
let testNullIsEmpty () : int = (maybeNull ()).Length   // 0

/// The host reads an F# string (UTF-16 code units, a surrogate pair counts twice).
let testStringToJs () : int = jsLength "wörld" + jsLength "a😀"   // 5 + 3

/// A closure the host calls repeatedly; it captures and updates a mutable local.
let testEach () : int =
    let mutable total = 0
    each 5 (fun i -> total <- total + i)
    total   // 0+1+2+3+4 = 10

/// A closure with a result and two arguments: the host folds.
let testFold () : float = fold 4 0.5 (fun acc i -> acc + float i * 2.0)   // 0.5 + 0 + 2 + 4 + 6 = 12.5

/// Callbacks that receive a string / several mixed arguments, delivered later by the host (test-runner fires them).
let testRegister () : int =
    collected <- ""
    onText (fun s -> collected <- collected + s + ";")
    onMixed (fun s x n -> collected <- collected + s + "|" + string x + "|" + string n + ";")
    later (fun () -> collected <- collected + "later;")
    0

/// What the callbacks collected, handed to the host as a string.
let testReport () : unit = report collected

/// A JS array of strings comes back as a string array.
let testNames () : int = names () |> Array.sumBy (fun s -> s.Length)   // "a" "bb" "ccc" = 6

/// … and a callback may receive one.
let testWithNames () : int =
    let mutable n = 0
    withNames (fun xs -> n <- xs.Length * 100 + xs.[0].Length)
    n   // 3 names, first "a" → 301

/// A callback with six arguments (an id, four floats and a bool: what measuring the drop slots of a page delivers), then the widest one the ABI carries (eight).
let testWideCallbacks () : int =
    let mutable area = 0.0
    let mutable nests = 0
    eachRect 3 (fun id x y w h n -> area <- area + float id * w * h + x + y; if n then nests <- nests + 1)
    let mutable digits = 0
    eachEight (fun a b c d e f g h -> digits <- a * 10000000 + b * 1000000 + c * 100000 + d * 10000 + e * 1000 + f * 100 + g * 10 + h)
    int area * 100 + nests * 10 + (if digits = 12345678 then 1 else 0)
    // ids 0..2, x = id, y = 2 id, w = 10, h = 2: area = (0 + 1 + 2) * 20 + (0 + 1 + 2) + (0 + 2 + 4) = 69; odd ids nest: 1 → 6900 + 10 + 1

/// Registers a closure with the host `n` times; each is dropped by the host right away.
let testChurn (n: int) : int =
    let mutable calls = 0
    for _ in 1 .. n do
        each 1 (fun _ -> calls <- calls + 1)
    calls

let testBool () : int = (if isEven 4 then 1 else 0) + (if isEven 5 then 10 else 0)   // 1

/// What the module stores in its linear memory the host reads, and what the host writes there the module loads (Browser.Gpu moves buffers this way).
let testLinearMemory () : int =
    for i in 0 .. 9 do
        storeF32 (i * 4) (float32 (i * i))
    let seenByHost = sumF32 0 10        // 0 + 1 + 4 + ... + 81 = 285
    fillF32 64 4 2.5                    // the host writes four floats of 2.5 at byte 64
    let mutable back = 0.0f
    for i in 0 .. 3 do
        back <- back + loadF32 (64 + i * 4)
    (if seenByHost = 285.0 then 10 else 0) + (if back = 10.0f then 1 else 0)   // 11

/// An object of the host is made, kept in a local, in a record and in an array, handed back to the host, read and written there, and a null of the host is a null here.
let testJsObj () : int =
    let a = makeThing 41.0
    let b = makeThing 2.0
    let held = { Name = "held"; Thing = a }
    let many = [| a; b; held.Thing |]
    thingSet a "n" (thingNum a "n" + 1.0)                                                          // 42
    let sum = many |> Array.sumBy (fun o -> thingNum o "n")                                        // 42 + 2 + 42
    let same = sameThing many.[0] many.[2]                                                         // the same object, kept three ways
    let other = sameThing a b
    let none = thingNone ()
    (if thingNum held.Thing "n" = 42.0 then 1 else 0)
    + (if sum = 86.0 then 10 else 0)
    + (if same && not other then 100 else 0)
    + (if isNull none then 1000 else 0)
    + (if thingStr a "name" = "thing-41" then 10000 else 0)                                         // a string of the host's object

/// A callback that receives an object of the host, which the module reads: the host hands over three.
let testJsObjCallback () : int =
    let mutable total = 0.0
    eachThing 3 (fun o -> total <- total + thingNum o "n")
    int total   // 0 + 1 + 2 = 3

/// The `null` of the language, for a value of the host: in a local, as a field of a union (`Element.nil` of the runtime), passed to the host, and read back from it.
type JsBox = JsBox of JsObj
let testJsObjNullLiteral () : int =
    let nothing : JsObj = null
    let boxed = JsBox null
    (if isNull nothing then 1 else 0)
    + (if (match boxed with JsBox o -> isNull o) then 10 else 0)
    + (if sameThing nothing (thingNone ()) then 100 else 0)
    + (if isNull (thingNone ()) then 1000 else 0)

/// A value that holds an object of the host is equal to another by the object: the same one, not another with the same fields (structural equality of a union and a record over a `JsObj`).
type JsCase = JsCase of JsObj
let testJsObjEquality () : int =
    let a, b = makeThing 1.0, makeThing 1.0
    let h1, h2, h3 = { Name = "n"; Thing = a }, { Name = "n"; Thing = a }, { Name = "n"; Thing = b }
    (if h1 = h2 then 1 else 0)
    + (if h1 <> h3 then 10 else 0)
    + (if JsCase a = JsCase a && JsCase a <> JsCase b then 100 else 0)
    + (if hash h1 = hash h2 then 1000 else 0)
    + (if List.contains (JsCase a) [ JsCase b; JsCase a ] then 10000 else 0)

/// The host's `stamp` and a function of the program of that name are two things, when it is called and when it is handed on as a value.
[<Import("stamp", "host.js")>]
let hostStamp () : float = nativeOnly

let private stamp () : int = 7

let testHostNameTakenByTheProgram () : int =
    let read (clock: unit -> float) = int (clock ())
    int (hostStamp ()) * 100 + read hostStamp * 10 + stamp ()   // 300 + 30 + 7

exception Second of int

let testSecond () : int =
    try raise (Second 2) with
    | First _ -> 0
    | Second n -> n
    | _ -> 0

/// A function of the host called `length` is not `List.length`: it was, once the program had a list.
let testHostLength () : int =
    let xs = [ 1; 2; 3 ]
    jsLength "wörld" * 10 + List.length xs   // 53
