module ExceptionKinds

// Which exception each operation raises, against .NET: the numbers are what this program answers under `dotnet run` (measured 2026-12-24).
open System
open System.Collections.Generic

// 1 ArgumentNull, 2 ArgumentOutOfRange, 3 Argument, 4 KeyNotFound, 5 InvalidOperation, 6 NotSupported, 7 IndexOutOfRange, 8 Overflow,
// 10 NullReference, 11 Format, 9 only Exception; 0 nothing raised
let private kind (action: unit -> unit) : int =
    try
        action ()
        0
    with
    | :? ArgumentNullException -> 1
    | :? ArgumentOutOfRangeException -> 2
    | :? ArgumentException -> 3
    | :? KeyNotFoundException -> 4
    | :? InvalidOperationException -> 5
    | :? NotSupportedException -> 6
    | :? IndexOutOfRangeException -> 7
    | :? OverflowException -> 8
    | :? NullReferenceException -> 10
    | :? FormatException -> 11
    | _ -> 9

/// The operators of `Operators.Checked`, which the other code of this file does not use.
module private Ops =
    open Microsoft.FSharp.Core.Operators.Checked

    let add (a: int) (b: int) = a + b
    let mulU (a: uint32) (b: uint32) = a * b
    let subL (a: int64) (b: int64) = a - b
    let mulL (a: int64) (b: int64) = a * b
    let mulUL (a: uint64) (b: uint64) = a * b
    let addS (a: sbyte) (b: sbyte) = a + b
    let subB (a: byte) (b: byte) = a - b
    let neg (a: int) = -a
    let toByte (a: int) = byte a
    let toInt (a: int64) = int a
    let toUInt64 (a: float) = uint64 a
    let toInt64 (a: float) = int64 a
    let toChar (a: int) = char a

let private none () : int list = []
let private empty () : int[] = [||]
let private one () = [ 1 ]
let private arr () = [| 1 |]

let private cases () : (int * (unit -> unit)) list =
    [
      4, fun () -> ignore (raise (KeyNotFoundException "x"))
      3, fun () -> ignore (raise (ArgumentException "x"))
      3, fun () -> ignore (invalidArg "a" "b")
      5, fun () -> ignore (invalidOp "x")
      1, fun () -> ignore (nullArg "x")
      9, fun () -> ignore (failwith "x")
      3, fun () -> ignore (List.head (none ()))
      4, fun () -> ignore (List.find (fun x -> x > 5) (one ()))
      4, fun () -> ignore ((Map.empty: Map<int, int>).[1])
      3, fun () -> ignore (Array.head (empty ()))
      4, fun () -> ignore ((Dictionary<int, int>()).[1])
      2, fun () -> ignore ((ResizeArray<int>()).[1])
      5, fun () -> ignore (Array.take 5 (arr ()))
      2, fun () -> ignore (Array.skip 5 (arr ()))
      4, fun () -> ignore (Array.find (fun x -> x > 5) (arr ()))
      3, fun () -> ignore (Array.exactlyOne (empty ()))
      3, fun () -> ignore (Array.average ([||]: float[]))
      4, fun () -> ignore (Array.pick (fun _ -> None: int option) (arr ()))
      3, fun () -> ignore (Array.windowed 0 (arr ()))
      3, fun () -> ignore (Array.chunkBySize 0 (arr ()))
      3, fun () -> ignore (Array.zip3 (arr ()) (empty ()) (arr ()))
      3, fun () -> ignore (Array.map2 (+) (arr ()) (empty ()))
      3, fun () -> ignore (Array.removeAt 5 (arr ()))
      3, fun () -> ignore (Array.insertAt 5 0 (arr ()))
      3, fun () -> ignore (Array.replicate -1 0)
      3, fun () -> ignore (Array.reduce (+) (empty ()))
      4, fun () -> ignore (Array.findIndex (fun x -> x > 5) (arr ()))
      2, fun () -> ignore (Array.sub (arr ()) 0 5)
      2, fun () -> ignore (List.skip 5 (one ()))
      5, fun () -> ignore (List.take 5 (one ()))
      3, fun () -> ignore (List.item -1 (one ()))
      3, fun () -> ignore (List.item 5 (one ()))
      3, fun () -> ignore (List.replicate -1 0)
      3, fun () -> ignore (List.windowed 0 (one ()))
      3, fun () -> ignore (List.chunkBySize 0 (one ()))
      3, fun () -> ignore (List.tail (none ()))
      3, fun () -> ignore (List.last (none ()))
      3, fun () -> ignore (List.reduce (+) (none ()))
      3, fun () -> ignore (List.max (none ()))
      3, fun () -> ignore (List.zip (one ()) (none ()))
      3, fun () -> ignore (Seq.head (Seq.ofList (none ())))
      3, fun () -> ignore (Option.get (None: int option))
      10, fun () -> ignore ((None: int option).Value)
      5, fun () -> ignore (Stack<int>().Pop())
      5, fun () -> ignore (Queue<int>().Dequeue())
      3, fun () -> ignore (let d = Dictionary<int, int>() in d.Add(1, 1); d.Add(1, 1))
      3, fun () -> ignore (ResizeArray<int>([ 1 ]).GetRange(0, 5))
      8, fun () -> ignore (abs (List.sum [ Int32.MinValue ]))
      3, fun () -> ignore (max 1 (min 2 3) |> fun hi -> Math.Clamp(1, hi, 0))
      3, fun () -> ignore ([ 1 .. 0 .. List.length (one ()) ])
      7, fun () -> ignore ((Array2D.zeroCreate<int> 1 1).[0, 5])
      3, fun () -> ignore (String.replicate -1 "a")
      3, fun () -> ignore (Set.minElement (Set.empty: Set<int>))
      4, fun () -> ignore (Map.find 1 (Map.empty: Map<int, int>))
      3, fun () -> ignore (Array.take -1 (arr ()))
      0, fun () -> ignore (Array.skip -1 (arr ()))
      3, fun () -> ignore (List.take -1 (one ()))
      0, fun () -> ignore (List.skip -1 (one ()))
      3, fun () -> ignore (List.map2 (+) (one ()) (none ()))
      3, fun () -> ignore (List.fold2 (fun s a b -> s + a + b) 0 (one ()) (none ()))
      3, fun () -> ignore (List.iter2 (fun a b -> ()) (one ()) (none ()))
      3, fun () -> ignore (Array.fold2 (fun s a b -> s + a + b) 0 (arr ()) (empty ()))
      3, fun () -> ignore (Array.zip (arr ()) (empty ()))
      5, fun () -> ignore (Array.splitAt 5 (arr ()))
      3, fun () -> ignore (Array.splitAt -1 (arr ()))
      2, fun () -> ignore (ResizeArray<int>([ 1 ]).GetRange(-1, 0))
      2, fun () -> ignore (ResizeArray<int>([ 1 ]).InsertRange(5, [ 1 ]))
      2, fun () -> ignore ((let r = ResizeArray<int>() in r.[0] <- 1))
      2, fun () -> ignore ((ResizeArray<int>([ 1 ])).[-1])
      3, fun () -> ignore (Seq.head (Seq.ofArray (empty ())))
      3, fun () -> ignore (Array.max (empty ()))
      3, fun () -> ignore (Array.sub (arr ()) -1 1)
      3, fun () -> ignore (List.forall2 (fun a b -> a = b) (one ()) (none ()))
      3, fun () -> ignore (List.exists2 (fun a b -> a = b) (one ()) (none ()))
      3, fun () -> ignore (Array.iter2 (fun a b -> ()) (arr ()) (empty ()))
      3, fun () -> ignore (Array.forall2 (fun a b -> a = b) (arr ()) (empty ()))
      3, fun () -> ignore (Seq.reduce (+) (Seq.ofList (none ())))
      3, fun () -> ignore (Seq.max (Seq.ofList (none ())))
      3, fun () -> ignore (Seq.last (Seq.ofList (none ())))
      3, fun () -> ignore (Array.last (empty ()))
      3, fun () -> ignore (List.minBy id (none ()))
      2, fun () -> ignore (ResizeArray<int>().RemoveAt(0))
      2, fun () -> ignore (ResizeArray<int>().Insert(5, 1))
      4, fun () -> ignore (List.findIndex (fun x -> x > 5) (one ()))
      3, fun () -> ignore (Seq.item 5 (Seq.ofList (one ())))
      4, fun () -> ignore (Seq.find (fun x -> x > 5) (one ()))
      3, fun () -> ignore (List.zip3 (one ()) (none ()) (one ()))
      9, fun () -> ignore (Math.Sign(nan))
      3, fun () -> ignore (Array.average ([||]: float[]))
      3, fun () -> ignore (Array.min (empty ()))
      11, fun () -> ignore (Int32.Parse "x")
      11, fun () -> ignore (Int64.Parse "12a")
      11, fun () -> ignore (Double.Parse "1.2.3")
      11, fun () -> ignore (int "")
      11, fun () -> ignore (float "abc")
      8, fun () -> ignore (Int32.Parse "99999999999")
      8, fun () -> ignore (byte "256")
      8, fun () -> ignore (uint32 "-1")
      8, fun () -> ignore (Ops.add Int32.MaxValue 1)
      8, fun () -> ignore (Ops.mulU 65536u 65536u)
      8, fun () -> ignore (Ops.subL Int64.MinValue 1L)
      8, fun () -> ignore (Ops.mulL -1L Int64.MinValue)
      8, fun () -> ignore (Ops.mulL 3037000500L 3037000500L)
      8, fun () -> ignore (Ops.mulUL 4294967296UL 4294967296UL)
      8, fun () -> ignore (Ops.addS 127y 1y)
      8, fun () -> ignore (Ops.subB 0uy 1uy)
      8, fun () -> ignore (Ops.neg Int32.MinValue)
      8, fun () -> ignore (Ops.toByte 256)
      8, fun () -> ignore (Ops.toInt 3000000000L)
      8, fun () -> ignore (Ops.toUInt64 -1.0)
      8, fun () -> ignore (Ops.toInt64 nan)
      8, fun () -> ignore (Ops.toChar 65536)
      0, fun () -> ignore (Seq.zip (one ()) (none ()) |> Seq.length)
      0, fun () -> ignore (Seq.map2 (+) (one ()) (none ()) |> Seq.length)
      0, fun () -> ignore (Seq.iter2 (fun a b -> ()) (one ()) (none ()))
      0, fun () -> ignore (Seq.forall2 (fun a b -> a = b) (one ()) (none ()))
      0, fun () -> ignore (List.forall2 (fun a b -> a <> b) [ 1; 1 ] [ 1 ])
      0, fun () -> ignore (List.exists2 (fun a b -> a = b) [ 1; 1 ] [ 1 ])
      0, fun () -> ignore (Array.take 0 (empty ()))
      0, fun () -> ignore (Array.skip 1 (arr ()))
      0, fun () -> ignore (ResizeArray<int>([ 1; 2 ]).RemoveRange(1, 1))
      0, fun () -> ignore (ResizeArray<int>([ 1 ]).Insert(1, 2))
      // more digits than a float (15) or a float32 (6) has, and a mode that is none (2026-12-25)
      2, fun () -> ignore (Math.Round(1.5, (arr ()).[0] * 16))
      2, fun () -> ignore (MathF.Round(1.5f, (arr ()).[0] * 7))
      3, fun () -> ignore (Math.Round(1.5, enum<MidpointRounding> ((arr ()).[0] * 9)))
      2, fun () -> ignore ("a".PadLeft(-1, '0'))
      2, fun () -> ignore ("a".PadRight -1)
    ]

/// The number of the first case that raises something else than on .NET (from 1); 0: none.
let testExceptionKinds () : int =
    cases ()
    |> List.mapi (fun i (expected, action) -> if kind action = expected then 0 else i + 1)
    |> List.tryFind (fun n -> n <> 0)
    |> Option.defaultValue 0

/// A raise of the back end after a caught one: the handler sees its own exception, not the one before.
let testExceptionAfterAnother () : int =
    let first = kind (fun () -> invalidArg "a" "b")
    let second = kind (fun () -> ignore (Array.find (fun x -> x > 5) (arr ())))
    first * 10 + second

/// The values `Parse` and the conversions of a string answer: exact, to the last bit of each width; 0: all as on .NET, else the bits of the ones that differ.
let testParseValues () : int =
    (if int " -42 " = -42 && Int64.Parse "9223372036854775807" = Int64.MaxValue then 0 else 1)
    + (if uint64 "18446744073709551615" = UInt64.MaxValue && uint32 "4000000000" = 4000000000u then 0 else 2)
    + (if int16 "-32768" = -32768s && byte "255" = 255uy then 0 else 4)
    + (if float " -2.25e1 " = -22.5 && float32 "1.5" = 1.5f && Double.Parse "1,5" = 15.0 then 0 else 8)
    + (if Convert.ToInt32 "41" = 41 && Convert.ToDouble "0.5" = 0.5 then 0 else 16)

/// The values of checked operations at the ends of their types; 0: all as on .NET, else the bits of the ones that differ.
let testCheckedValues () : int =
    (if Ops.add 2147483646 1 = Int32.MaxValue && Ops.neg Int32.MaxValue = -2147483647 then 0 else 1)
    + (if Ops.mulU 65535u 65537u = UInt32.MaxValue && Ops.mulUL 4294967295UL 4294967297UL = UInt64.MaxValue then 0 else 2)
    + (if Ops.mulL -3037000499L 3037000499L = -9223372030926249001L && Ops.subL -1L Int64.MaxValue = Int64.MinValue then 0 else 4)
    + (if Ops.addS -127y -1y = -128y && Ops.subB 255uy 255uy = 0uy && Ops.toByte 255 = 255uy then 0 else 8)
    + (if Ops.toUInt64 18446744073709549568.0 = 18446744073709549568UL && Ops.toUInt64 -0.9 = 0UL && Ops.toInt64 -9223372036854775808.0 = Int64.MinValue then 0 else 16)
    + (if Ops.toInt -2147483648L = Int32.MinValue && Ops.toChar 65535 = '\uffff' then 0 else 32)

// Classes of the program that derive from an exception: what `inherit` passes to the base constructor arrives.
type Coded(name: string, code: int) =
    inherit Exception("code " + name)
    member _.Code = code

type Missing'(name: string) =
    inherit InvalidOperationException(name)

type Defaulted() =
    inherit InvalidOperationException()

type BadParam(message: string) =
    inherit ArgumentException(message, "p")

type Deeper(n: int) =
    inherit Coded(string n, n + 1)
    member _.N = n

/// 0: as on .NET, else the bits of the checks that differ.
let testDerivedExceptions () : int =
    let caught (make: unit -> exn) = try raise (make ()) with e -> e.Message
    let coded = Coded("boom", 42)
    let held : exn list = [ coded; Missing' "gone"; Defaulted() ]
    (if coded.Message = "code boom" && coded.Code = 42 && caught (fun () -> coded) = "code boom" then 0 else 1)
    + (if held |> List.map (fun e -> e.Message) = [ "code boom"; "gone"; "Operation is not valid due to the current state of the object." ] then 0 else 2)
    + (if kind (fun () -> raise (Missing' "x")) = 5 && kind (fun () -> raise (Defaulted())) = 5 && kind (fun () -> raise (BadParam "m")) = 3 then 0 else 4)
    + (if BadParam("bad").ParamName = "p" && BadParam("bad").Message.StartsWith "bad" then 0 else 8)
    + (if Deeper(3).Message = "code 3" && Deeper(3).Code = 4 && Deeper(3).N = 3 then 0 else 16)

let testInvalidArgMessage () : int =
    try invalidArg "a" "b" with :? ArgumentException as e -> (if e.Message = "b (Parameter 'a')" then 1 else 0)
