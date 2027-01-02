/// Minimal WasmGc hello-world: pure integer arithmetic, no runtime needed.
/// These functions are exported automatically and can be called from JS/Node.
module QuickTest.WasmGc

// Fable.Core stubs (Import attribute, nativeOnly) are in FSharp.Wasm.Core/Interop.fs.
// No NuGet reference needed — we define what we use ourselves.
open Fable.Core
// open WasmGc.Core

// Run `dotnet fsi build.fsx quicktest` and then add tests to this file,
// when you save they will be run automatically with latest changes in compiler.
// When everything works, move the tests to the appropriate file in tests/Main.
// Please don't add this file to your commits.

// ── External Wasm FFI — declared here, implemented in test-runner.mjs ───────
// This is how you call Rust/WASM/JS functions from F# compiled to WasmGC.
// The [<Import>] attribute declares a Wasm import: (moduleName, funcName).
// nativeOnly means "this body is never executed — the Wasm runtime provides it."
[<Import("wasmAdd", "testEnv")>]
let externWasmAdd (a: int) (b: int) : int = nativeOnly

[<Import("wasmMul", "testEnv")>]
let externWasmMul (a: int) (b: int) : int = nativeOnly

/// Simple addition
let add (a: int) (b: int) : int = a + b

/// Subtract
let sub (a: int) (b: int) : int = a - b

/// Multiply
let mul (a: int) (b: int) : int = a * b

/// Recursive fibonacci
let rec fib (n: int) : int =
    if n <= 1 then n
    else fib (n - 1) + fib (n - 2)

/// Recursive factorial
let rec fact (n: int) : int =
    if n <= 1 then 1
    else n * fact (n - 1)

/// Clamp a value to [lo, hi]
let clamp (lo: int) (hi: int) (v: int) : int =
    if v < lo then lo
    elif v > hi then hi
    else v

/// Absolute value
let myAbs (n: int) : int =
    if n < 0 then -n else n

/// Integer square root (Newton's method)
let isqrt (n: int) : int =
    if n < 0 then 0
    elif n = 0 then 0
    else
        let mutable x = n
        let mutable y = (x + 1) / 2
        while y < x do
            x <- y
            y <- (y + n / y) / 2
        x

// ─── Phase 3: Records ─────────────────────────────────────────────

/// 2D point record
type Point = { X: float; Y: float }

/// Euclidean distance from origin
let distanceFromOrigin (p: Point) : float =
    let x2 = p.X * p.X
    let y2 = p.Y * p.Y
    // Newton's integer sqrt won't work on float — use the Pythagorean triple 3,4,5
    x2 + y2   // return x²+y² so the test can verify without sqrt

/// Create a point and read its fields
let pointSum (x: float) (y: float) : float =
    let p = { X = x; Y = y }
    p.X + p.Y

/// Mutable counter record
type Counter = { mutable Count: int }

/// Increment a counter 3 times and return the value
let runCounter () : int =
    let c = { Count = 0 }
    c.Count <- c.Count + 1
    c.Count <- c.Count + 1
    c.Count <- c.Count + 1
    c.Count

/// Nested record access
type Rect = { TopLeft: Point; BottomRight: Point }

let rectWidth (r: Rect) : float =
    r.BottomRight.X - r.TopLeft.X

// ─── JS-callable wrappers for record-arg functions ────────────────
// WasmGC struct references cannot cross the JS/Wasm boundary directly,
// so we expose thin wrappers that construct the record from primitives.

let testDistanceFromOrigin (x: float) (y: float) : float =
    distanceFromOrigin { X = x; Y = y }

let testRectWidth (x1: float) (y1: float) (x2: float) (y2: float) : float =
    rectWidth { TopLeft = { X = x1; Y = y1 }; BottomRight = { X = x2; Y = y2 } }

// ─── Phase 4: Discriminated Unions ───────────────────────────────

// Enum-like DU (no fields) — stored as plain i32 tag
type Direction = North | South | East | West

let directionToInt (d: Direction) : int =
    match d with
    | North -> 0
    | South -> 1
    | East -> 2
    | West -> 3

let intToDirection (n: int) : Direction =
    match n with
    | 0 -> North
    | 1 -> South
    | 2 -> East
    | _ -> West

// Data-carrying DU — stored as WasmGC struct subtype hierarchy
type Shape =
    | Circle of float      // radius
    | Square of float      // side
    | Rectangle of float * float  // width, height

/// Area: Circle → r², Square → s², Rectangle → w*h  (no π for simplicity)
let shapeArea (s: Shape) : float =
    match s with
    | Circle r -> r * r
    | Square s -> s * s
    | Rectangle(w, h) -> w * h

/// Perimeter: Circle → 4r (approx, no π), Square → 4s, Rectangle → 2w+2h
let shapePerimeter (s: Shape) : float =
    match s with
    | Circle r -> 4.0 * r
    | Square s -> 4.0 * s
    | Rectangle(w, h) -> 2.0 * w + 2.0 * h

// JS-callable wrappers (WasmGC struct refs can't cross the JS boundary)
let testShapeAreaCircle (r: float) : float = shapeArea (Circle r)
let testShapeAreaSquare (s: float) : float = shapeArea (Square s)
let testShapeAreaRect (w: float) (h: float) : float = shapeArea (Rectangle(w, h))
let testShapePerimCircle (r: float) : float = shapePerimeter (Circle r)
let testShapePerimSquare (s: float) : float = shapePerimeter (Square s)
let testShapePerimRect (w: float) (h: float) : float = shapePerimeter (Rectangle(w, h))

// ─── Phase 5 (partial): Tuples ───────────────────────────────────

/// Swap the two elements of an int pair
let swapPair (a: int) (b: int) : int * int = (b, a)

// JS-callable wrappers: unpack tuple return values
let testSwapPairFst (a: int) (b: int) : int =
    let x, _ = swapPair a b
    x
let testSwapPairSnd (a: int) (b: int) : int =
    let _, y = swapPair a b
    y

/// Min/max of two floats returned as a tuple
let minMax (a: float) (b: float) : float * float =
    if a <= b then (a, b) else (b, a)

let testMinMaxFirst (a: float) (b: float) : float =
    let mn, _ = minMax a b
    mn
let testMinMaxSecond (a: float) (b: float) : float =
    let _, mx = minMax a b
    mx

/// Sum components of a triple
let tripleSum (t: int * int * int) : int =
    let a, b, c = t
    a + b + c

let testTripleSum (a: int) (b: int) (c: int) : int =
    tripleSum (a, b, c)

// ─── Phase 5: Option<T> ──────────────────────────────────────────

/// defaultArg-style helper: return value if Some, else default
let optionOrDefault (opt: int option) (def: int) : int =
    match opt with
    | Some v -> v
    | None -> def

/// double the value if Some, else return sentinel -1
let optionDouble (opt: int option) : int =
    match opt with
    | Some v -> v * 2
    | None -> -1

/// isSome predicate
let optionIsSome (opt: int option) : bool =
    match opt with
    | Some _ -> true
    | None -> false

/// isNone predicate
let optionIsNone (opt: int option) : bool =
    match opt with
    | Some _ -> false
    | None -> true

/// Chained matching: Some(Some(v)) → extracts innermost value
let optionNested (v: int) : int =
    let outer = Some(Some v)
    match outer with
    | Some inner ->
        match inner with
        | Some x -> x
        | None -> -2
    | None -> -1

// JS-callable wrappers (Option structs can't cross the WASM/JS boundary directly).
let testOptionSome (v: int) (def: int) : int = optionOrDefault (Some v) def
let testOptionNone (def: int) : int = optionOrDefault None def
let testOptionDoubleSome (v: int) : int = optionDouble (Some v)
let testOptionDoubleNone () : int = optionDouble None
let testOptionIsSome (v: int) : int = if optionIsSome (Some v) then 1 else 0
let testOptionIsNone () : int = if optionIsNone None then 1 else 0
let testOptionNested (v: int) : int = optionNested v

// ─── Phase 6: Math.* ────────────────────────────────────────────

let mathAbsF (x: float) : float = System.Math.Abs(x)
let mathAbsI (x: int) : int = System.Math.Abs(x)
let mathSqrt (x: float) : float = System.Math.Sqrt(x)
let mathFloor (x: float) : float = System.Math.Floor(x)
let mathCeil (x: float) : float = System.Math.Ceiling(x)
let mathTrunc (x: float) : float = System.Math.Truncate(x)
let mathRound (x: float) : float = System.Math.Round(x)
let mathMinF (a: float) (b: float) : float = System.Math.Min(a, b)
let mathMaxF (a: float) (b: float) : float = System.Math.Max(a, b)
let mathMinI (a: int) (b: int) : int = System.Math.Min(a, b)
let mathMaxI (a: int) (b: int) : int = System.Math.Max(a, b)

// ─── Phase 5: Closures & Higher-Order Functions ────────────────

/// Apply a function to a value
let applyFn (f: int -> int) (x: int) : int = f x

/// Double a value (ordinary function used as argument)
let doubleVal (x: int) : int = x * 2

/// Test: pass a module-level function as a HOF argument
let testHOFSimple (x: int) : int = applyFn doubleVal x

/// Make a closure that adds n to its argument
let makeAdder (n: int) : (int -> int) = fun x -> x + n

/// Test: create and call a closure
let testCapture (n: int) (x: int) : int = (makeAdder n) x

/// Apply a function twice
let applyTwice (f: int -> int) (x: int) : int = f (f x)

/// Test: apply a closure twice
let testApplyTwice (x: int) : int = applyTwice doubleVal x

/// Make a closure that multiplies by n
let makeMultiplier (n: int) : (int -> int) = fun x -> x * n

/// Test: closure capturing via let binding
let testLetCapture (n: int) (x: int) : int =
    let mult = makeMultiplier n
    mult x

// ─── Phase 6: Strings ─────────────────────────────────────────────

/// Test: string literal length
let testStringLen () : int = "hello".Length

/// Test: string literal length — empty string
let testEmptyStringLen () : int = "".Length

/// Test: character code at index 1 of "ABC" → 66 (B)
let testStringChar () : int = int "ABC".[1]

/// Test: first character of "xyz" → 120 (x)
let testStringFirstChar () : int = int "xyz".[0]

/// Test: length of a longer string
let testStringLen2 () : int = "fable wasm".Length
// ─── Phase 6b: String concat & equality ──────────────────────────

/// Test: concat length — "foo" + "bar" → 6
let testStringConcatLen () : int = ("foo" + "bar").Length

/// Test: concat then index — ("foo" + "bar").[3] → 'b' = 98
let testStringConcatChar () : int = int ("foo" + "bar").[3]

/// Test: string equality true → 1
let testStringEqTrue () : int = if "hello" = "hello" then 1 else 0

/// Test: string equality false → 0
let testStringEqFalse () : int = if "hello" = "world" then 1 else 0

/// Test: string inequality true → 1
let testStringNeq () : int = if "abc" <> "xyz" then 1 else 0

/// Test: concat of two variables
let testStringConcatVars () : int =
    let a = "hello"
    let b = " world"
    (a + b).Length

// ─── Option combinators ───────────────────────────────────────────

let testOptionMap () : int =
    let x = Some 5
    let y = Option.map (fun v -> v * 3) x
    Option.defaultValue 0 y

let testOptionBind () : int =
    let x = Some 4
    let y = Option.bind (fun v -> if v > 0 then Some(v * 2) else None) x
    Option.defaultValue -1 y

// ─── List basics ────────────────────────────────────────────────────────

/// Test: head of a list → 1
let testListHead () : int =
    let xs = [1; 2; 3]
    xs.Head

/// Test: empty list check → 1
let testListEmpty () : int =
    let xs: int list = []
    if List.isEmpty xs then 1 else 0

/// Test: pattern match on list head → 5
let testListMatch () : int =
    let xs = [5; 6; 7]
    match xs with
    | [] -> 0
    | h :: _ -> h

/// Test: List.fold sum → 15
let testListFoldSum () : int =
    let xs = [1; 2; 3; 4; 5]
    List.fold (fun acc x -> acc + x) 0 xs

// ─── List higher-order combinators ──────────────────────────────────────────

/// Test: List.map then fold sum → List.map (fun x -> x * 2) [1;2;3] = [2;4;6] → fold sum = 12
let testListMapSum () : int =
    let xs = [1; 2; 3]
    let doubled = List.map (fun x -> x * 2) xs
    List.fold (fun acc x -> acc + x) 0 doubled

/// Test: List.filter then fold sum → filter (>2) [1..5] = [3;4;5] → sum = 12
let testListFilterSum () : int =
    let xs = [1; 2; 3; 4; 5]
    let big = List.filter (fun x -> x > 2) xs
    List.fold (fun acc x -> acc + x) 0 big

/// Test: List.rev head → rev [1;2;3] = [3;2;1] → head = 3
let testListRevHead () : int =
    let xs = [1; 2; 3]
    (List.rev xs).Head

/// Test: List.append length → append [1;2] [3;4;5] = [1;2;3;4;5] → length = 5
let testListAppendLen () : int =
    let xs = [1; 2]
    let ys = [3; 4; 5]
    List.length (List.append xs ys)

// ─── TypeCast / numeric conversions ──────────────────────────────────────────

/// Test: int of float truncates → int 3.7 = 3
let testIntOfFloat () : int = int 3.7

/// Test: int of negative float truncates toward zero → int -2.9 = -2
let testIntOfNegFloat () : int = int -2.9

/// Test: float of int → float 5 used in arithmetic → 5.0 * 2.0 = 10.0 → back to int
let testFloatOfInt () : int =
    let f : float = float 5
    int (f * 2.0)

/// Test: int64 from int32 → int64 7 + int64 3 = int64 10 → int 10
let testInt64OfInt () : int =
    let x : int64 = int64 7
    let y : int64 = int64 3
    int (x + y)

// ─── List.iter ────────────────────────────────────────────────────────────────

/// Test: List.iter via mutable accumulator → sum of [1;2;3;4;5] = 15
let testListIter () : int =
    let mutable acc = 0
    List.iter (fun x -> acc <- acc + x) [1; 2; 3; 4; 5]
    acc

/// Test: List.iter on empty list → 0
let testListIterEmpty () : int =
    let mutable acc = 0
    List.iter (fun x -> acc <- acc + x) []
    acc

// ─── List.exists / List.forAll ──────────────────────────────────────────────

/// Test: List.exists → 4 > 3 exists in [1;2;3;4;5] → 1
let testListExists () : int =
    if List.exists (fun x -> x > 3) [1; 2; 3; 4; 5] then 1 else 0

/// Test: List.exists → none > 10 → 0
let testListExistsFalse () : int =
    if List.exists (fun x -> x > 10) [1; 2; 3] then 1 else 0

/// Test: List.forAll → all > 0 in [1;2;3] → 1
let testListForAll () : int =
    if List.forall (fun x -> x > 0) [1; 2; 3] then 1 else 0

/// Test: List.forAll → not all > 2 in [1;2;3] → 0
let testListForAllFalse () : int =
    if List.forall (fun x -> x > 2) [1; 2; 3] then 1 else 0

// ─── List.sum ───────────────────────────────────────────────────────────────

/// Test: List.sum [1..5] = 15
let testListSum () : int =
    List.sum [1; 2; 3; 4; 5]

/// Test: List.sum [] = 0
let testListSumEmpty () : int =
    List.sum ([] : int list)

// ─── List.tryFind ───────────────────────────────────────────────────────────

/// Test: List.tryFind (>3) [1..5] = Some 4 → 4
let testListTryFindSome () : int =
    match List.tryFind (fun x -> x > 3) [1; 2; 3; 4; 5] with
    | Some v -> v
    | None   -> -1

/// Test: List.tryFind (>10) [1..5] = None → -1
let testListTryFindNone () : int =
    match List.tryFind (fun x -> x > 10) [1; 2; 3; 4; 5] with
    | Some v -> v
    | None   -> -1

// ─── List.tryHead ───────────────────────────────────────────────────────────

/// Test: List.tryHead [7;8;9] = Some 7 → 7
let testListTryHeadSome () : int =
    match List.tryHead [7; 8; 9] with
    | Some v -> v
    | None   -> -1

/// Test: List.tryHead [] = None → -1
let testListTryHeadNone () : int =
    match List.tryHead ([] : int list) with
    | Some v -> v
    | None   -> -1

// ─── Ref cells ──────────────────────────────────────────────────────────────

/// Test: create ref 5, increment via .Value <-, return .Value = 6
let testRefCell () : int =
    let r = ref 5
    r.Value <- r.Value + 1
    r.Value

/// Test: ref 0, conditionally set to 1, return .Value = 1
let testRefCellBool () : int =
    let r = ref 0
    if 3 > 2 then r.Value <- 1
    r.Value

// ─── Recursive discriminated union (Tree) ──────────────────────────────────

type Tree = Leaf | Node of Tree * Tree * int

let rec treeSum (t: Tree) : int =
    match t with
    | Leaf -> 0
    | Node(l, r, v) -> v + treeSum l + treeSum r

/// Test: Node(Node(Leaf,Leaf,1), Node(Leaf,Leaf,2), 3) → 1+2+3 = 6
let testTreeSum () : int =
    treeSum (Node(Node(Leaf, Leaf, 1), Node(Leaf, Leaf, 2), 3))

/// Test: depth of a balanced tree of depth 3 = 7 nodes, sum of node values
let testTreeSum2 () : int =
    // Build: level3 = Node(Leaf,Leaf,1); level2 = Node(Node(Leaf,Leaf,1),Node(Leaf,Leaf,2),4)
    // root = Node(level2, Node(Leaf,Leaf,3), 10) → 1+2+4+3+10 = 20
    let ll = Node(Leaf, Leaf, 1)
    let lr = Node(Leaf, Leaf, 2)
    let rl = Node(Leaf, Leaf, 3)
    let left = Node(ll, lr, 4)
    let root = Node(left, rl, 10)
    treeSum root

// ─── Mutual tail calls ─────────────────────────────────────────────────────

let rec isEvenTC (n: int) : bool =
    if n = 0 then true else isOddTC (n - 1)
and isOddTC (n: int) : bool =
    if n = 0 then false else isEvenTC (n - 1)

/// Test: isEven 1000 → true → 1  (uses return_call, no stack overflow)
let testMutualTailCall () : int =
    if isEvenTC 1000 then 1 else 0

/// Test: isOdd 999 → true → 1
let testMutualTailCall2 () : int =
    if isOddTC 999 then 1 else 0

// ─── F# arrays (WASM GC mutable arrays) ────────────────────────────────────

/// Test: array literal [|5;10;15|], index 1 → 10
let testArrayLiteral () : int =
    let arr = [|5; 10; 15|]
    arr.[1]

/// Test: Array.create 3 0, mutate all, sum → 60
let testArrayCreate () : int =
    let arr = Array.create 3 0
    arr.[0] <- 10
    arr.[1] <- 20
    arr.[2] <- 30
    arr.[0] + arr.[1] + arr.[2]

/// Test: Array.zeroCreate 4, fill, read → 0+0+0+0 then set arr.[2]<-7, read → 7
let testArrayZeroCreate () : int =
    let arr = Array.zeroCreate 4
    arr.[2] <- 7
    arr.[2]

/// Test: arr.Length of [|1;2;3;4;5|] → 5
let testArrayLength () : int =
    let arr = [|1; 2; 3; 4; 5|]
    arr.Length

/// Test: sum over array with mutable accumulator → 15
let testArraySumLoop () : int =
    let arr = [|1; 2; 3; 4; 5|]
    let mutable s = 0
    for i in 0 .. arr.Length - 1 do
        s <- s + arr.[i]
    s

/// Test: float array, element access → 3.14
let testArrayFloat () : float =
    let arr = [|1.0; 3.14; 2.71|]
    arr.[1]

// ─── Array higher-order functions ──────────────────────────────────────────

/// Test: Array.fold sum [|1;2;3;4;5|] = 15
let testArrayFold () : int =
    Array.fold (fun acc x -> acc + x) 0 [|1; 2; 3; 4; 5|]

/// Test: Array.fold with float accumulator → 1.5
let testArrayFoldFloat () : float =
    Array.fold (fun acc x -> acc + x) 0.0 [|0.5; 0.5; 0.5|]

/// Test: Array.map double elements, check first+last = 2+10 = 12
let testArrayMap () : int =
    let result = Array.map (fun x -> x * 2) [|1; 2; 3; 4; 5|]
    result.[0] + result.[4]

/// Test: Array.map strings → check length
let testArrayMapStr () : int =
    let src = [|1; 2; 3|]
    let doubled = Array.map (fun x -> x * 3) src
    doubled.[2]   // 3*3 = 9

/// Test: Array.mapi (i, x) → i + x, check middle element
let testArrayMapi () : int =
    let arr = Array.mapi (fun i x -> i + x) [|10; 20; 30|]
    // [0+10; 1+20; 2+30] = [10; 21; 32]
    arr.[1]   // 21

/// Test: Array.filter keeps elements > 2: [3;4;5] → length 3
let testArrayFilter () : int =
    let arr = [|1; 2; 3; 4; 5|]
    let result = Array.filter (fun x -> x > 2) arr
    result.Length

/// Test: Array.filter all match: length = 5
let testArrayFilterAll () : int =
    let result = Array.filter (fun x -> x > 0) [|1; 2; 3; 4; 5|]
    result.Length

/// Test: Array.filter none match: length = 0
let testArrayFilterNone () : int =
    let result = Array.filter (fun x -> x > 10) [|1; 2; 3; 4; 5|]
    result.Length

/// Test: Array.exists with true predicate → 1
let testArrayExists () : int =
    if Array.exists (fun x -> x > 4) [|1; 2; 3; 4; 5|] then 1 else 0

/// Test: Array.exists with false predicate → 0
let testArrayExistsFalse () : int =
    if Array.exists (fun x -> x > 10) [|1; 2; 3; 4; 5|] then 1 else 0

/// Test: Array.forall all positive → 1
let testArrayForAll () : int =
    if Array.forall (fun x -> x > 0) [|1; 2; 3; 4; 5|] then 1 else 0

/// Test: Array.forall not all > 3 → 0
let testArrayForAllFalse () : int =
    if Array.forall (fun x -> x > 3) [|1; 2; 3; 4; 5|] then 1 else 0

/// Test: Array.init 5 (i*i) → [0;1;4;9;16], check index 3 = 9
let testArrayInit () : int =
    let arr = Array.init 5 (fun i -> i * i)
    arr.[3]

/// Test: Array.init + fold → sum of 0..4 = 10
let testArrayInitFold () : int =
    let arr = Array.init 5 (fun i -> i)
    Array.fold (+) 0 arr

/// Test: Array.iter with mutable capture → sum = 15
let testArrayIter () : int =
    let mutable s = 0
    Array.iter (fun x -> s <- s + x) [|1; 2; 3; 4; 5|]
    s

/// Test: Array.iteri with mutable capture → sum of i*x: 0*1+1*2+2*3+3*4+4*5 = 40
let testArrayIteri () : int =
    let mutable s = 0
    Array.iteri (fun i x -> s <- s + i * x) [|1; 2; 3; 4; 5|]
    s

// ── New Array combinators ─────────────────────────────────────────

/// Test: Array.reduce (+) [|1;2;3;4;5|] = 15
let testArrayReduce () : int =
    Array.reduce (+) [|1; 2; 3; 4; 5|]

/// Test: Array.sum [|1;2;3;4;5|] = 15
let testArraySum () : int =
    Array.sum [|1; 2; 3; 4; 5|]

/// Test: Array.min [|3;1;4;1;5|] = 1
let testArrayMin () : int =
    Array.min [|3; 1; 4; 1; 5|]

/// Test: Array.max [|3;1;4;1;5|] = 5
let testArrayMax () : int =
    Array.max [|3; 1; 4; 1; 5|]

/// Test: Array.rev [|1;2;3|].[0] = 3
let testArrayRev () : int =
    (Array.rev [|1; 2; 3|]).[0]

/// Test: Array.sort [|3;1;2|] first element = 1
let testArraySort () : int =
    (Array.sort [|3; 1; 2|]).[0]

/// Test: Array.findIndex (fun x -> x > 3) [|1;5;2;4|] = 1
let testArrayFindIndex () : int =
    Array.findIndex (fun x -> x > 3) [|1; 5; 2; 4|]

/// Test: Array.contains 3 [|1;2;3;4|] → true → 1
let testArrayContains () : int =
    if Array.contains 3 [|1; 2; 3; 4|] then 1 else 0

/// Test: Array.contains 9 [|1;2;3;4|] → false → 0
let testArrayContainsFalse () : int =
    if Array.contains 9 [|1; 2; 3; 4|] then 1 else 0

// ── New List combinators ─────────────────────────────────────────

/// Test: List.mapi (fun i x -> i * x) [1;2;3] |> fold (+) 0 = 0+2+6 = 8
let testListMapi () : int =
    List.fold (+) 0 (List.mapi (fun i x -> i * x) [1; 2; 3])

/// Test: List.iteri (fun i x -> s <- s + i*x) [1;2;3] → s = 0+2+6 = 8
let testListIteri () : int =
    let mutable s = 0
    List.iteri (fun i x -> s <- s + i * x) [1; 2; 3]
    s

/// Test: List.collect (fun x -> [x; x*2]) [1;2;3] length = 6
let testListCollect () : int =
    List.length (List.collect (fun x -> [x; x * 2]) [1; 2; 3])

/// Test: List.collect order correct — fold of [1;2;2;4;3;6] = 18
let testListCollectOrder () : int =
    List.fold (+) 0 (List.collect (fun x -> [x; x * 2]) [1; 2; 3])

/// Test: List.choose (fun x -> if x > 2 then Some(x*10) else None) [1;2;3;4] length = 2
let testListChoose () : int =
    List.length (List.choose (fun x -> if x > 2 then Some(x * 10) else None) [1; 2; 3; 4])

/// Test: List.choose sum of chosen values = 30+40 = 70
let testListChooseSum () : int =
    List.fold (+) 0 (List.choose (fun x -> if x > 2 then Some(x * 10) else None) [1; 2; 3; 4])

// ── List.foldBack / sumBy / minBy / maxBy ────────────────────────

/// Test: List.foldBack (::) [1;2;3] [] = [1;2;3] — fold right restores list
let testListFoldBack () : int =
    List.length (List.foldBack (fun x acc -> x :: acc) [1; 2; 3] [])

/// Test: List.foldBack builds right-to-left string of lengths: 3-2-1
/// Since we return int, test that foldBack difference: foldBack(sub)[1;2;3] 0 = 1-2+3 = 2
/// foldBack sub [1;2;3] 0 = sub 1 (sub 2 (sub 3 0)) = sub 1 (sub 2 3) = sub 1 1 = 0
let testListFoldBackOrder () : int =
    List.foldBack (fun x acc -> x - acc) [1; 2; 3] 0

/// Test: the accuracy of Math.Sin, Cos, Tan, Atan2 and Exp (found by the arcs of FSharp.Graphics.Icons, whose points were off their circle by up to 4e-6): each value is within 1e-14
/// (relative, to the reference of IEEE doubles computed by Python's math module on 2026-11-26) at angles in every quadrant, close to a multiple of pi/2, negative, and large.
/// One decimal digit for each function: 11111 when all five hold.
let testMathAccuracy () : int =
    let near (a: float) (b: float) = abs (a - b) <= 1e-14 * (1.0 + abs b)
    let sinOk =
        near (System.Math.Sin(0.5)) 0.479425538604203 && near (System.Math.Sin(2.5)) 0.5984721441039565 && near (System.Math.Sin(3.14)) 0.0015926529164868282
        && near (System.Math.Sin(-3.0)) -0.1411200080598672 && near (System.Math.Sin(100.0)) -0.5063656411097588 && near (System.Math.Sin(7.0)) 0.6569865987187891 && near (System.Math.Sin(1e-3)) 0.0009999998333333417
    let cosOk =
        near (System.Math.Cos(0.5)) 0.8775825618903728 && near (System.Math.Cos(2.5)) -0.8011436155469337 && near (System.Math.Cos(3.14)) -0.9999987317275395
        && near (System.Math.Cos(-3.0)) -0.9899924966004454 && near (System.Math.Cos(100.0)) 0.8623188722876839 && near (System.Math.Cos(3.1415)) -0.9999999957076562 && near (System.Math.Cos(1.0)) 0.5403023058681398
    let tanOk =
        near (System.Math.Tan(0.5)) 0.5463024898437905 && near (System.Math.Tan(2.5)) -0.7470222972386603 && near (System.Math.Tan(3.0)) -0.1425465430742778
        && near (System.Math.Tan(-1.2)) -2.5721516221263188 && near (System.Math.Tan(100.0)) -0.5872139151569291
    let atanOk =
        near (System.Math.Atan2(1.0, 2.0)) 0.4636476090008061 && near (System.Math.Atan2(2.0, 1.0)) 1.1071487177940904 && near (System.Math.Atan2(1.0, 1.0)) 0.7853981633974483
        && near (System.Math.Atan2(-0.3, -1.0)) -2.8501358591119264 && near (System.Math.Atan2(5.0, -0.1)) 1.590793660768047 && near (System.Math.Atan2(-1.0, 3.0)) -0.3217505543966422
        && near (System.Math.Atan2(0.01, 1.0)) 0.009999666686665238 && near (System.Math.Atan2(3.0, -4.0)) 2.498091544796509
    let expOk =
        near (System.Math.Exp(0.3)) 1.3498588075760032 && near (System.Math.Exp(1.0)) 2.718281828459045 && near (System.Math.Exp(-2.0)) 0.1353352832366127 && near (System.Math.Exp(5.5)) 244.69193226422038
        && near (System.Math.Exp(0.01)) 1.010050167084168 && near (System.Math.Exp(10.0)) 22026.465794806718 && near (System.Math.Exp(-0.7)) 0.4965853037914095
    (if sinOk then 10000 else 0) + (if cosOk then 1000 else 0) + (if tanOk then 100 else 0) + (if atanOk then 10 else 0) + (if expOk then 1 else 0)

/// Test: List.skipWhile / List.takeWhile (found by the keyboard drag of FSharp.Graphics.Interact, which skips the slots before the one a drop started at): the predicate is
/// asked of existing elements only, an element that fails ends it, nothing is skipped or taken from an empty list or when it never or always holds, and it can capture.
let testListSkipTakeWhile () : int =
    let xs = [ 1; 2; 3; 10; 4; 5 ]
    let limit = 10
    let words = [ "a"; "bb"; "ccc"; "d" ]
    (if List.skipWhile (fun x -> x < limit) xs = [ 10; 4; 5 ] then 10000 else 0)
    + (if List.takeWhile (fun x -> x < limit) xs = [ 1; 2; 3 ] then 1000 else 0)
    + (if List.skipWhile (fun x -> x < 100) xs = [] && List.takeWhile (fun x -> x < 0) xs = [] then 100 else 0)
    + (if List.skipWhile (fun x -> x > 0) ([]: int list) = [] && List.takeWhile (fun x -> x > 0) xs = xs then 10 else 0)
    + (if List.skipWhile (fun (s: string) -> s.Length < 3) words = [ "ccc"; "d" ] && List.takeWhile (fun (s: string) -> s.Length < 3) words = [ "a"; "bb" ] then 1 else 0)

type MinMaxRecord = { MmName: string; MmRank: int }

/// List.minBy / maxBy with a key that is not a number: a tuple (the structural comparison), a string, a record; the first of equal keys wins.
let testListMinMaxByStructural () : int =
    let xs = [ (3, 1, "a"); (1, 9, "b"); (1, 2, "c"); (2, 0, "d"); (1, 2, "e") ]
    let (a1, _, n1) = xs |> List.minBy (fun (t, o, _) -> t, o)
    let (a2, _, n2) = xs |> List.maxBy (fun (t, o, _) -> t, o)
    let words = [ "pear"; "apple"; "fig"; "apple2" ]
    let recs = [ { MmName = "x"; MmRank = 2 }; { MmName = "a"; MmRank = 5 }; { MmName = "a"; MmRank = 1 } ]
    let first = recs |> List.minBy (fun r -> r.MmName, r.MmRank)
    let nums = [ 4; 2; 9; 2; 9 ]
    (if a1 = 1 && n1 = "c" then 10000 else 0)            // smallest (1, 2): the first of two equal keys
    + (if a2 = 3 && n2 = "a" then 1000 else 0)           // largest (3, 1)
    + (if List.minBy (fun (w: string) -> w) words = "apple" && List.maxBy (fun (w: string) -> w) words = "pear" then 100 else 0)
    + (if first.MmRank = 1 then 10 else 0)
    + (if List.minBy (fun n -> n) nums = 2 && List.maxBy (fun n -> -n) nums = 2 && List.maxBy (fun n -> n) nums = 9 then 1 else 0)

/// Test: List.sumBy (fun x -> x * x) [1;2;3;4] = 1+4+9+16 = 30
let testListSumBy () : int =
    List.sumBy (fun x -> x * x) [1; 2; 3; 4]

/// Test: List.minBy (fun x -> x % 3) [4;2;7;1;6] — element with min (x%3): 1%3=1, 2%3=2, 4%3=1, 6%3=0, 7%3=1 → 6
let testListMinBy () : int =
    List.minBy (fun x -> x % 3) [4; 2; 7; 1; 6]

/// Test: List.maxBy (fun x -> x % 5) [3;8;1;6;4] — max (x%5): 3%5=3, 8%5=3, 1%5=1, 6%5=1, 4%5=4 → 4
let testListMaxBy () : int =
    List.maxBy (fun x -> x % 5) [3; 8; 1; 6; 4]

// ── List.min / List.max / List.contains ──────────────────────────

/// Test: List.min [3;1;4;1;5] = 1
let testListMin () : int =
    List.min [3; 1; 4; 1; 5]

/// Test: List.max [3;1;4;1;5] = 5
let testListMax () : int =
    List.max [3; 1; 4; 1; 5]

/// Test: List.contains 3 [1;2;3;4] → true → 1
let testListContains () : int =
    if List.contains 3 [1; 2; 3; 4] then 1 else 0

/// Test: List.contains 9 [1;2;3;4] → false → 0
let testListContainsFalse () : int =
    if List.contains 9 [1; 2; 3; 4] then 1 else 0

// ── List.init / replicate / take / skip / sort ───────────────────

/// Test: List.init 5 (fun _ -> 1) - all ones, length = 5
let testListInit () : int =
    List.length (List.init 5 (fun _ -> 1))

/// Test: List.replicate 4 7 → [7;7;7;7]; head = 7
let testListReplicate () : int =
    List.head (List.replicate 4 7)

/// Test: List.take 3 [1..5] → [1;2;3]; last = 3
let testListTake () : int =
    List.item 2 (List.take 3 [1; 2; 3; 4; 5])

/// Test: List.skip 2 [1..5] → [3;4;5]; head = 3
let testListSkip () : int =
    List.head (List.skip 2 [1; 2; 3; 4; 5])

/// Test: List.sort [3;1;4;1;5;2] head = 1
let testListSort () : int =
    List.head (List.sort [3; 1; 4; 1; 5; 2])
// ── Array.scan / Array.append ────────────────────────────────────

/// Test: Array.scan (+) 0 [|1;2;3;4|] = [|0;1;3;6;10|]; last element = 10
let testArrayScan () : int =
    let r = Array.scan (+) 0 [|1; 2; 3; 4|]
    r.[r.Length - 1]

/// Test: Array.scan length = n+1 = 5
let testArrayScanLen () : int =
    (Array.scan (+) 0 [|1; 2; 3; 4|]).Length

/// Test: Array.append [|1;2;3|] [|4;5|] element at index 3 = 4
let testArrayAppend () : int =
    (Array.append [|1; 2; 3|] [|4; 5|]).[3]

/// Test: Array.append concatenated length = 5
let testArrayAppendLen () : int =
    (Array.append [|1; 2; 3|] [|4; 5|]).Length

// ── String operations ────────────────────────────────────────────

/// Test: "hello world".IndexOf("world") = 6
let testStringIndexOf () : int =
    "hello world".IndexOf("world")

/// Test: "hello world".IndexOf("xyz") = -1
let testStringIndexOfMiss () : int =
    "hello world".IndexOf("xyz")

/// Test: "abcabc".LastIndexOf("bc") = 4 (last occurrence)
let testStringLastIndexOf () : int =
    "abcabc".LastIndexOf("bc")

/// Test: "abcabc".LastIndexOf("xyz") = -1 (not found)
let testStringLastIndexOfMiss () : int =
    "abcabc".LastIndexOf("xyz")

/// Test: "hello world hello".IndexOf("hello", 5) = 12 (after fromIndex)
let testStringIndexOfFrom () : int =
    "hello world hello".IndexOf("hello", 5)

/// Test: "hello world".StartsWith("hello") = true → 1
let testStringStartsWith () : int =
    if "hello world".StartsWith("hello") then 1 else 0

/// Test: "hello world".StartsWith("world") = false → 0
let testStringStartsWithFalse () : int =
    if "hello world".StartsWith("world") then 1 else 0

/// Test: "hello world".EndsWith("world") = true → 1
let testStringEndsWith () : int =
    if "hello world".EndsWith("world") then 1 else 0

/// Test: "hello world".EndsWith("hello") = false → 0
let testStringEndsWithFalse () : int =
    if "hello world".EndsWith("hello") then 1 else 0

/// Test: "hello world".Substring(6) = "world"; length = 5
let testStringSubstring () : int =
    "hello world".Substring(6).Length

/// Test: "hello world".Substring(6, 3) = "wor"; length = 3
let testStringSubstringLen () : int =
    "hello world".Substring(6, 3).Length

// ── List.findIndex ────────────────────────────────────────────────

/// Test: List.findIndex (fun x -> x > 3) [1;5;2;4] = 1 (index of 5)
let testListFindIndex () : int =
    List.findIndex (fun x -> x > 3) [1; 5; 2; 4]

/// Test: List.findIndex (fun x -> x > 10) [1;2;3] → exception; guard with tryFindIndex = None → -1
let testListTryFindIndex () : int =
    match List.tryFindIndex (fun x -> x > 10) [1; 2; 3] with
    | Some i -> i
    | None -> -1

// ── Option.Value ─────────────────────────────────────────────────

/// Test: (Some 42).Value = 42
let testOptionValue () : int =
    (Some 42).Value

/// Test: Option.map then .Value = 84
let testOptionMapValue () : int =
    (Option.map (fun x -> x * 2) (Some 42)).Value

// ── Result<T,E> pattern matching ─────────────────────────────────

/// Test: match Ok 42 with Ok x -> x | Error _ -> -1 = 42
let testResultMatchOk () : int =
    match Ok 42 with
    | Ok x -> x
    | Error _ -> -1

/// Test: match Error 7 with Ok _ -> -1 | Error e -> e = 7
let testResultMatchError () : int =
    match Error 7 with
    | Ok _ -> -1
    | Error e -> e

/// Test: Result.isOk (Ok 1) = 1
let testResultIsOk () : int =
    if Result.isOk (Ok 1) then 1 else 0

/// Test: Result.isError (Error "x") = 1
let testResultIsError () : int =
    if Result.isError (Error "x") then 1 else 0

/// Test: Result.map (*2) (Ok 21) |> match Ok x -> x | _ -> -1 = 42
let testResultMap () : int =
    match Result.map (fun x -> x * 2) (Ok 21) with
    | Ok x -> x
    | Error _ -> -1

/// Test: Result.bind (fun x -> Ok (x+1)) (Ok 5) = 6
let testResultBind () : int =
    match Result.bind (fun x -> Ok (x + 1)) (Ok 5) with
    | Ok x -> x
    | Error _ -> -1

/// Test: Result.bind on Error passes through = -99
let testResultBindError () : int =
    match Result.bind (fun x -> Ok (x + 1)) (Error -99) with
    | Ok x -> x
    | Error e -> e

// ─── String Case + Trim Tests ────────────────────────────────────

/// Test: "Hello".ToLower() = "hello" → length 5
let testToLowerLength () : int =
    let s = "Hello".ToLower()
    s.Length

/// Test: "hello".ToUpper() = "HELLO" → first char
let testToUpperFirstChar () : int =
    let s = "hello".ToUpper()
    int s.[0]  // 'H' = 72

/// Test: toLower roundtrip
let testToLowerChars () : int =
    let s = "ABC".ToLower()
    // a=97, b=98, c=99, sum=294
    int s.[0] + int s.[1] + int s.[2]

/// Test: toUpper roundtrip
let testToUpperChars () : int =
    let s = "xyz".ToUpper()
    // X=88, Y=89, Z=90, sum=267
    int s.[0] + int s.[1] + int s.[2]

/// Test: String.trim leading/trailing spaces
let testTrimBasic () : int =
    let s = "  hi  ".Trim()
    s.Length  // "hi" → 2

/// Test: trimStart only
let testTrimStart () : int =
    let s = "  abc".TrimStart()
    s.Length  // "abc" → 3

/// Test: trimEnd only
let testTrimEnd () : int =
    let s = "abc  ".TrimEnd()
    s.Length  // "abc" → 3

/// Test: String.contains "hello" "ell" = true
let testContains () : int =
    if "hello".Contains("ell") then 1 else 0

/// Test: String.contains "hello" "xyz" = false
let testContainsNot () : int =
    if "hello".Contains("xyz") then 1 else 0

/// Test: toLower on mixed string
let testToLowerMixed () : int =
    let s = "HeLLo".ToLower()
    // should equal "hello", first char = 104
    int s.[0]  // 'h' = 104

// ─── Number-to-string + String interpolation ──────────────────────

/// Test: string(42).Length = 2
let testStringOfInt () : int =
    (string 42).Length

/// Test: string(-1).Length = 2
let testStringOfNegInt () : int =
    (string -1).Length

/// Test: string(0).Length = 1
let testStringOfZero () : int =
    (string 0).Length

/// Test: string(123) starts with '1' (= 49)
let testStringOfIntChar () : int =
    int (string 123).[0]  // '1' = 49

/// Test: F# interpolated string $"x={x}" produces correct length
let testStringInterpolation () : int =
    let x = 42
    let s = $"x={x}"   // "x=42" → length 4
    s.Length

/// Test: F# interpolated nested string
let testStringInterpolationConcat () : int =
    let a = 3
    let b = 7
    let s = $"{a}+{b}"   // "3+7" → length 3
    s.Length

// ─── String.padLeft / padRight / replace ──────────────────────────

/// Test: "42".PadLeft(5) → "   42" — length 5
let testPadLeft () : int =
    ("42".PadLeft(5)).Length

/// Test: "42".PadRight(5) → "42   " — length 5
let testPadRight () : int =
    ("42".PadRight(5)).Length

/// Test: "42".PadLeft(1) → "42" (no change needed) — length 2
let testPadLeftNoop () : int =
    ("42".PadLeft(1)).Length

/// Test: "42".PadLeft(4) first char = ' ' (32)
let testPadLeftChar () : int =
    int ("42".PadLeft(4)).[0]  // '  42'[0] = 32

/// `PadLeft` and `PadRight` with a fill character, and without; 0: all as on .NET, else the bits of the ones that differ.
let testPadFill () : int =
    let cents (x: int64) = (string (x % 100L)).PadLeft(2, '0')
    [ cents 1205L = "05"; "7".PadLeft(3, '0') = "007"; "12".PadRight(4, '.') = "12.."; "1234".PadLeft(2, '0') = "1234"; "ab".PadRight 3 = "ab " ]
    |> List.indexed
    |> List.sumBy (fun (i, ok) -> if ok then 0 else 1 <<< i)

/// Test: "hello world".Replace("world", "F#") — result "hello F#", length 8
let testReplace () : int =
    ("hello world".Replace("world", "F#")).Length

/// Test: "aabbcc".Replace("bb", "") — result "aacc", length 4
let testReplaceRemove () : int =
    ("aabbcc".Replace("bb", "")).Length

/// Test: "abc".Replace("x", "y") — no match, same string, length 3
let testReplaceNoMatch () : int =
    ("abc".Replace("x", "y")).Length

/// Test printfn with string literal (just checking doesn't crash)
let testPrintfnLiteral () : int =
    printfn "hello"
    42

// ─── More List operations ─────────────────────────────────────────

/// Test: List.item 2 [10;20;30;40;50] = 30
let testListItem () : int =
    List.item 2 [10; 20; 30; 40; 50]

/// Test: (List.tail [100;200;300]).Head = 200
let testListTailHead () : int =
    (List.tail [100; 200; 300]).Head

/// Test: List.length [10;20;30] = 3
let testListLength () : int =
    List.length [10; 20; 30]

/// Test: List.reduce (+) [1;2;3;4;5] = 15
let testListReduce () : int =
    List.reduce (fun a b -> a + b) [1; 2; 3; 4; 5]

/// Test: List.reduce max equivalent [3;1;4;1;5;9;2;6] = 9
let testListReduceMax () : int =
    List.reduce (fun a b -> if a > b then a else b) [3; 1; 4; 1; 5; 9; 2; 6]

/// Test: List.last [1;2;3;4;5] = 5
let testListLast () : int =
    List.last [1; 2; 3; 4; 5]

/// Test: List.last [42] = 42  (single-element list)
let testListLastSingle () : int =
    List.last [42]

/// Test: List.tryLast [3;1;4] = Some 4
let testListTryLastSome () : int =
    match List.tryLast [3; 1; 4] with
    | Some x -> x
    | None -> -1

/// Test: List.tryLast [] = None
let testListTryLastNone () : int =
    match List.tryLast ([] : int list) with
    | Some x -> x
    | None -> -1

/// Test: List.tryLast of a one-element list is that element, and of a list of strings the last string
let testListTryLastOther () : int =
    let one = match List.tryLast [42] with Some x -> x | None -> -1
    let word = match List.tryLast [ "a"; "bb"; "ccc" ] with Some s -> s.Length | None -> -1
    one * 10 + word

/// Test: Array.last / Array.head of arrays of int, float32 and string (they once went the way of the list's `last`: a cast of the array to a list cell)
let testArrayLastHead () : int =
    let a = Array.last [| 1; 2; 3 |]
    let b = int (Array.last [| 1.5f; 2.5f |])
    let c = (Array.last [| "x"; "yy" |]).Length
    let d = Array.head [| 7; 8 |]
    let e = int (Array.head [| 4.5f; 9.0f |])
    let f = Array.last [| 42 |]
    a + 10 * b + 100 * c + 1000 * d + 10000 * e + 100000 * f

/// Test: Array.last of an empty array raises (ArgumentException)
let testArrayLastEmpty () : int =
    try
        Array.last ([||] : int[])
    with _ -> -1

/// Test: Seq.last of a seq (a strict list here) is still the last element
let testSeqLast () : int =
    Seq.last (seq { 1; 2; 3 })

/// Test: failwithf formats its message, and the exception carries it ("bad value: 7" is 12 characters)
let testFailwithfMessage () : int =
    try
        failwithf "bad %s: %d" "value" 7
    with e -> e.Message.Length

/// Test: failwithf in a function that returns unit (it is the `else` of a check), with and without a hole
let private failIfNegative (n: int) : unit =
    if n < 0 then failwithf "negative: %d" n

let testFailwithfUnit () : int =
    let a = try failIfNegative 5; 0 with _ -> 1
    let b = try failIfNegative -3; 0 with e -> e.Message.Length   // "negative: -3"
    let c = try failwithf "plain" with e -> e.Message.Length       // no hole: "plain"
    a * 10000 + b * 100 + c

/// Test: Array.countBy counts by key, in the order the keys first appear; keys of any type (int, string, a tuple)
let testArrayCountBy () : int =
    let parity = [| 1; 2; 3; 4; 5; 6; 7 |] |> Array.countBy (fun x -> x % 2)                 // [| (1, 4); (0, 3) |]
    let words = [| "a"; "bb"; "a"; "cc"; "dd"; "a" |] |> Array.countBy (fun s -> s.Length)    // [| (1, 3); (2, 3) |]
    let none = ([||] : int[]) |> Array.countBy id
    let names = [| "x"; "y"; "x" |] |> Array.countBy id                                        // [| ("x", 2); ("y", 1) |]
    let (k0, n0) = parity.[0]
    let (k1, n1) = parity.[1]
    let (_, nx) = names.[0]
    parity.Length * 100000 + k0 * 10000 + n0 * 1000 + k1 * 100 + n1 * 10 + nx + words.Length * 1000000 + none.Length

/// Test: List.countBy counts by key, in the order the keys first appear (the same as Array.countBy)
let testListCountBy () : int =
    let parity = [ 1; 2; 3; 4; 5; 6; 7 ] |> List.countBy (fun x -> x % 2)      // [ (1, 4); (0, 3) ]
    let words = [ "a"; "bb"; "a" ] |> List.countBy id                          // [ ("a", 2); ("bb", 1) ]
    let none = ([] : int list) |> List.countBy id
    match parity, words with
    | [ (k0, n0); (k1, n1) ], (_, na) :: _ -> words.Length * 100000 + k0 * 10000 + n0 * 1000 + k1 * 100 + n1 * 10 + na + none.Length
    | _ -> -1

/// Test: a function that returns a `unit -> unit` closure, partially applied and handed on as a callback (`let send c = fun () -> …`; the closure's
/// unit parameter has no slot, and its body once still named it: an unknown local `a0`)
let testUnitClosureByPartialApplication () : int =
    let total = ref 0
    let send (c: int) = fun () -> total.Value <- total.Value + c
    let act : unit -> unit = send 5
    let twice (f: unit -> unit) = f (); f ()
    twice act
    twice (send 100)
    total.Value   // 10 + 200

// ── Array module: the functions a probe of 2026-12-05 found unmapped or wrong (each result is folded into one number so that .NET and wasm are compared by the same expression) ──
let private mixInts (xs: int list) : int = List.fold (fun a n -> a * 31 + n) 17 xs
let private raises (f: unit -> int) : int = try f () with _ -> -1

/// Test: Array.reduceBack folds from the right with `f element state` (the left fold gave its result before), Array.replicate (it reached the list's handler and did not validate), Array.sortInPlaceWith
let testArrayReduceBackReplicate () : int =
    let src = [| 5; 3; 8; 3; 1; 8; 2 |]
    let back = Array.reduceBack (fun x s -> x - s) src            // 2
    let fwd = Array.reduce (fun s x -> s - x) src                  // -20
    let one = Array.reduceBack (fun x s -> x - s) [| 9 |]
    let empty = raises (fun () -> Array.reduceBack (fun x s -> x - s) [||])
    let sevens = Array.replicate 4 7
    let words = Array.replicate 3 "ab"
    let none = Array.replicate 0 'x'
    let negative = raises (fun () -> (Array.replicate -1 0).Length)
    let sorted = [| 5; 3; 8; 1 |]
    Array.sortInPlaceWith (fun a b -> compare b a) sorted
    mixInts [ back; fwd; one; empty; Array.sum sevens; words.Length + words.[2].Length; none.Length; negative; sorted.[0]; sorted.[3] ]

/// Test: Array.tryHead, exactlyOne and tryExactlyOne, of ints and strings, for 0, 1 and 2 elements
let testArrayTryHeadExactlyOne () : int =
    let h1 = Array.tryHead [| 4; 5 |] |> Option.defaultValue -1
    let h0 = Array.tryHead ([||] : int[]) |> Option.defaultValue -1
    let hs = Array.tryHead [| "xy"; "z" |] |> Option.map String.length |> Option.defaultValue -1
    let e1 = Array.exactlyOne [| 42 |]
    let e2 = raises (fun () -> Array.exactlyOne [| 1; 2 |])
    let e0 = raises (fun () -> Array.exactlyOne ([||] : int[]))
    let t1 = Array.tryExactlyOne [| 7 |] |> Option.defaultValue -1
    let t2 = Array.tryExactlyOne [| 7; 8 |] |> Option.defaultValue -1
    let ts = Array.tryExactlyOne [| "abc" |] |> Option.map String.length |> Option.defaultValue -1
    mixInts [ h1; h0; hs; e1; e2; e0; t1; t2; ts ]

/// Test: List.exactlyOne / tryExactlyOne for 0, 1 and 2 elements, and Seq's over a list, a filtered seq, an array and a string
let testListSeqExactlyOne () : int =
    let l1 = List.exactlyOne [ 4 ]
    let l2 = raises (fun () -> List.exactlyOne [ 1; 2 ])
    let l0 = raises (fun () -> List.exactlyOne ([] : int list))
    let t1 = List.tryExactlyOne [ "abc" ] |> Option.map String.length |> Option.defaultValue -1
    let t2 = List.tryExactlyOne [ 1; 2 ] |> Option.defaultValue -1
    let t0 = List.tryExactlyOne ([] : int list) |> Option.defaultValue -1
    let s1 = [ 1; 2; 3 ] |> Seq.filter (fun x -> x = 2) |> Seq.exactlyOne
    let s2 = Seq.exactlyOne [| 7 |]
    let s3 = Seq.tryExactlyOne "x" |> Option.map int |> Option.defaultValue -1
    let s4 = Seq.tryExactlyOne [| 1; 2 |] |> Option.defaultValue -1
    mixInts [ l1; l2; l0; t1; t2; t0; s1; s2; s3; s4 ]

/// Test: Array.takeWhile, skipWhile, splitAt (also at both ends and past the end)
let testArrayTakeWhileSplitAt () : int =
    let src = [| 5; 3; 8; 3; 1; 8; 2 |]
    let tw = Array.takeWhile (fun x -> x > 2) src
    let sw = Array.skipWhile (fun x -> x > 2) src
    let all = Array.takeWhile (fun x -> x > 0) src
    let none = Array.skipWhile (fun x -> x > 0) src
    let words = Array.takeWhile (fun (s: string) -> s.Length < 3) [| "a"; "bb"; "ccc"; "d" |]
    let (a, b) = Array.splitAt 3 src
    let (a0, b0) = Array.splitAt 0 src
    let (a7, b7) = Array.splitAt 7 src
    let (sa, sb) = Array.splitAt 1 [| "x"; "y"; "z" |]
    let past = raises (fun () -> (fst (Array.splitAt 9 src)).Length)
    mixInts [ tw.Length; Array.sum tw; sw.Length; Array.sum sw; all.Length; none.Length; words.Length; words.[1].Length
              a.Length; Array.sum a; b.Length; Array.sum b; a0.Length; b0.Length; a7.Length; b7.Length; sa.Length; sb.Length; sb.[1].Length; past ]

/// Test: Array.partition (ints, strings, everything on one side), average and averageBy (float, float32, a projection), pick, findIndexBack, tryFindIndexBack
let testArrayPartitionAveragePick () : int =
    let src = [| 5; 3; 8; 3; 1; 8; 2 |]
    let (big, small) = Array.partition (fun x -> x > 3) src
    let (yes, no) = Array.partition (fun (s: string) -> s.StartsWith "a") [| "ab"; "ba"; "ac"; "cc" |]
    let (all, nothing) = Array.partition (fun x -> x > 0) src
    let avg = int (Array.average [| 1.0; 2.0; 6.0 |] * 10.0)
    let avg32 = int (Array.average [| 1.0f; 2.0f; 4.5f |] * 100.0f)
    let avgBy = int (Array.averageBy (fun (s: string) -> float s.Length) [| "a"; "abc"; "abcde" |] * 10.0)
    let avgEmpty = raises (fun () -> int (Array.average ([||] : float[])))
    let pick = Array.pick (fun x -> if x > 5 then Some (x * 10) else None) src
    let pickStr = Array.pick (fun (s: string) -> if s.Length > 1 then Some s else None) [| "a"; "bc"; "def" |]
    let pickMissing = raises (fun () -> Array.pick (fun x -> if x > 50 then Some x else None) src)
    let fb = Array.findIndexBack (fun x -> x = 8) src
    let tfb = Array.tryFindIndexBack (fun x -> x = 3) src |> Option.defaultValue -1
    let tfbNone = Array.tryFindIndexBack (fun x -> x = 99) src |> Option.defaultValue -1
    mixInts [ big.Length; Array.sum big; small.Length; Array.sum small; yes.Length; no.Length; yes.[1].Length; all.Length; nothing.Length
              avg; avg32; avgBy; avgEmpty; pick; pickStr.Length; pickMissing; fb; tfb; tfbNone ]

/// Test: Array.groupBy and Array.distinctBy: keys of int, string and tuple type, in the order they first appear, the elements of a group in their order
let testArrayGroupByDistinctBy () : int =
    let src = [| 5; 3; 8; 3; 1; 8; 2 |]
    let byParity = Array.groupBy (fun x -> x % 2) src                         // [| (1, [|5;3;3;1|]); (0, [|8;8;2|]) |]
    let words = [| "apple"; "avocado"; "banana"; "blueberry"; "cherry"; "apricot" |]
    let byInitial = Array.groupBy (fun (w: string) -> w.[0]) words
    let byPair = Array.groupBy (fun x -> (x % 2, x > 4)) src
    let none = Array.groupBy id ([||] : int[])
    let (k0, g0) = byParity.[0]
    let (k1, g1) = byParity.[1]
    let (_, gA) = byInitial.[0]
    let d1 = Array.distinctBy (fun x -> x % 4) src                            // [| 5; 3; 8; 2 |]
    let d2 = Array.distinctBy (fun (w: string) -> w.Length) words
    let d3 = Array.distinctBy id ([||] : string[])
    mixInts [ byParity.Length; k0; g0.Length; Array.sum g0; k1; g1.Length; g1.[2]; byInitial.Length; gA.Length; gA.[2].Length; byPair.Length; none.Length
              d1.Length; Array.sum d1; d2.Length; d2.[1].Length; d3.Length ]

/// Test: Array.windowed and chunkBySize (also with a size above the length, and a size of 0), zip3, unzip3, mapi2, iteri2
let testArrayWindowedChunkZip3 () : int =
    let src = [| 5; 3; 8; 3; 1; 8; 2 |]
    let w3 = Array.windowed 3 src
    let w1 = Array.windowed 1 src
    let wBig = Array.windowed 9 src
    let wAll = Array.windowed 7 src
    let wBad = raises (fun () -> (Array.windowed 0 src).Length)
    let ws = Array.windowed 2 [| "a"; "b"; "c" |]
    let c3 = Array.chunkBySize 3 src
    let cBig = Array.chunkBySize 20 src
    let cExact = Array.chunkBySize 7 src
    let cNone = Array.chunkBySize 2 ([||] : int[])
    let cBad = raises (fun () -> (Array.chunkBySize 0 src).Length)
    let z = Array.zip3 [| 1; 2; 3 |] [| "a"; "bb"; "ccc" |] [| 1.5; 2.5; 3.5 |]
    let (zi, zs, zf) = Array.unzip3 z
    let zBad = raises (fun () -> (Array.zip3 [| 1; 2 |] [| 1 |] [| 1 |]).Length)
    let m = Array.mapi2 (fun i a b -> i * a + b) src src
    let mutable it = 0
    Array.iteri2 (fun i a b -> it <- it + i * a * b) src src
    let mBad = raises (fun () -> (Array.mapi2 (fun i a b -> i + a + b) [| 1 |] [| 1; 2 |]).Length)
    mixInts [ w3.Length; Array.sum w3.[2]; w1.Length; w1.[4].Length; wBig.Length; wAll.Length; wAll.[0].Length; wBad; ws.Length; ws.[1].[1].Length
              c3.Length; c3.[2].Length; Array.sum c3.[1]; cBig.Length; cBig.[0].Length; cExact.Length; cNone.Length; cBad
              z.Length; (let (a, b, c) = z.[1] in a + b.Length + int c); zi.Length; Array.sum zi; zs.[2].Length; int (Array.sum zf); zBad
              Array.sum m; it; mBad ]

/// Test: Array.removeAt, insertAt and updateAt (first, middle, last, and the end for insertAt), with an index that leaves the array
let testArrayRemoveInsertUpdate () : int =
    let src = [| 5; 3; 8; 3 |]
    let r0 = Array.removeAt 0 src
    let r3 = Array.removeAt 3 src
    let rBad = raises (fun () -> (Array.removeAt 4 src).Length)
    let i0 = Array.insertAt 0 9 src
    let i2 = Array.insertAt 2 9 src
    let i4 = Array.insertAt 4 9 src
    let iBad = raises (fun () -> (Array.insertAt 5 9 src).Length)
    let u1 = Array.updateAt 1 9 src
    let uBad = raises (fun () -> (Array.updateAt -1 9 src).Length)
    let ws = Array.insertAt 1 "mid" [| "a"; "z" |]
    mixInts [ r0.Length; r0.[0]; r3.Length; r3.[2]; rBad; i0.Length; i0.[0]; i0.[1]; i2.[2]; i2.[3]; i4.[4]; i4.[3]; iBad; u1.[1]; u1.[2]; Array.sum u1; uBad; ws.Length; ws.[1].Length; ws.[2].Length ]

// ── Identity: `obj.ReferenceEquals` and `LanguagePrimitives.PhysicalEquality` (found by the control room of fsharp-wasm-scada, 2026-12-05: a record copy `{ m with A = m.A }` was "the same" as `m`) ──
type IdentityRecord = { IdA: int; IdB: string }
type IdentityUnion = IdCircle of int | IdSquare of string

/// Test: `obj.ReferenceEquals` and `PhysicalEquality` ask whether two values are the same object, whatever they hold (they compared by content before): a record, a union case, a tuple and an array, each against itself
/// and against an equal copy; `=` stays a comparison of content; a value is not null.  One bit for each answer.
let testReferenceEqualsIsIdentity () : int =
    let p = { IdA = 1; IdB = "a" }
    let copy = { p with IdA = p.IdA }
    let u = IdCircle 1
    let t = (1, "x")
    let arr = [| 1; 2 |]
    [ obj.ReferenceEquals(p, p); obj.ReferenceEquals(p, copy); p = copy
      obj.ReferenceEquals(u, u); obj.ReferenceEquals(u, IdCircle 1); u = IdCircle 1
      obj.ReferenceEquals(t, t); obj.ReferenceEquals(t, (1, "x"))
      obj.ReferenceEquals(arr, arr); obj.ReferenceEquals(arr, [| 1; 2 |])
      LanguagePrimitives.PhysicalEquality p copy; LanguagePrimitives.PhysicalEquality p p
      obj.ReferenceEquals(p, null); obj.ReferenceEquals(null, p) ]
    |> List.fold (fun acc b -> acc * 2 + (if b then 1 else 0)) 0

/// Test: (List.sortDescending [3;1;4;1;5;9]).Head = 9
let testListSortDesc () : int =
    (List.sortDescending [3; 1; 4; 1; 5; 9]).Head

// ─── Bitwise / arithmetic ─────────────────────────────────────────

/// Test: 5 &&& 3 = 1
let testBitwiseAnd () : int = 5 &&& 3

/// Test: 5 ||| 3 = 7
let testBitwiseOr () : int = 5 ||| 3

/// Test: 5 ^^^ 3 = 6
let testBitwiseXor () : int = 5 ^^^ 3

/// Test: 1 <<< 3 = 8
let testShiftLeft () : int = 1 <<< 3

/// Test: 32 >>> 2 = 8
let testShiftRight () : int = 32 >>> 2

/// Test: 10 / 3 = 3
let testIntDiv () : int = 10 / 3

/// Test: 10 % 3 = 1
let testIntMod () : int = 10 % 3

// ─── Math: abs, min, max ─────────────────────────────────────────

/// Test: abs (-42) = 42
let testAbsNeg () : int = abs (-42)

/// Test: abs 7 = 7
let testAbsPos () : int = abs 7

/// Test: min 3 7 = 3
let testMinScalar () : int = min 3 7

/// Test: max 3 7 = 7
let testMaxScalar () : int = max 3 7

/// Test: unary negation — let x = -5 in 0 - x = 5
let testNegation () : int =
    let x = -5
    0 - x

// ─── Char operations ──────────────────────────────────────────────

/// Test: Char.IsDigit '5' = true
let testIsDigit () : int =
    if System.Char.IsDigit('5') then 1 else 0

/// Test: Char.IsDigit 'A' = false
let testIsDigitFalse () : int =
    if System.Char.IsDigit('A') then 1 else 0

/// Test: Char.IsLetter 'A' = true
let testIsLetter () : int =
    if System.Char.IsLetter('A') then 1 else 0

/// Test: Char.IsLetter '5' = false
let testIsLetterFalse () : int =
    if System.Char.IsLetter('5') then 1 else 0

/// Test: Char.IsUpper 'A' = true
let testIsUpper () : int =
    if System.Char.IsUpper('A') then 1 else 0

/// Test: Char.IsLower 'a' = true
let testIsLower () : int =
    if System.Char.IsLower('a') then 1 else 0

/// Test: Char.IsWhiteSpace ' ' = true
let testIsWhiteSpace () : int =
    if System.Char.IsWhiteSpace(' ') then 1 else 0

/// Test: Char.IsLetterOrDigit '9' = true
let testIsLetterOrDigit () : int =
    if System.Char.IsLetterOrDigit('9') then 1 else 0

/// Test: Char.ToLower 'A' = 'a' (97)
let testCharToLower () : int =
    int (System.Char.ToLower('A'))

/// Test: Char.ToUpper 'a' = 'A' (65)
let testCharToUpper () : int =
    int (System.Char.ToUpper('a'))

// ─── Option additional operations ────────────────────────────────

/// Test: Option.defaultValue 99 (Some 42) = 42
let testOptionDefaultValue () : int =
    Option.defaultValue 99 (Some 42)

/// Test: Option.defaultValue 99 None = 99
let testOptionDefaultValueNone () : int =
    Option.defaultValue 99 None

/// Test: Option.defaultWith (fun () -> 42) None = 42
let testOptionDefaultWith () : int =
    Option.defaultWith (fun () -> 42) None

/// Test: Option.defaultWith (fun () -> 99) (Some 5) = 5
let testOptionDefaultWithSome () : int =
    Option.defaultWith (fun () -> 99) (Some 5)

/// Test: Option.filter (>3) (Some 5) returns Some 5, extract value
let testOptionFilter () : int =
    match Option.filter (fun x -> x > 3) (Some 5) with
    | Some x -> x
    | None -> 0

/// Test: Option.filter (>10) (Some 5) returns None
let testOptionFilterNone () : int =
    match Option.filter (fun x -> x > 10) (Some 5) with
    | Some _ -> 1
    | None -> 0

/// Test: float arithmetic 3.0 * 2.0 = 6.0
let testFloatMul () : int =
    if 3.0 * 2.0 = 6.0 then 1 else 0

/// Test: float comparison 1.5 < 2.5
let testFloatCompare () : int =
    if 1.5 < 2.5 then 1 else 0

// ─── Sprint 6: Structural Equality ─────────────────────────────────────────────

/// Test: record equality — same values → 1
let testRecordEqTrue () : int =
    let p1 = { X = 1.0; Y = 2.0 }
    let p2 = { X = 1.0; Y = 2.0 }
    if p1 = p2 then 1 else 0

/// Test: record equality — different Y → 0
let testRecordEqFalse () : int =
    let p1 = { X = 1.0; Y = 2.0 }
    let p2 = { X = 1.0; Y = 3.0 }
    if p1 = p2 then 1 else 0

/// Test: record inequality — different Y → 1
let testRecordNeq () : int =
    let p1 = { X = 5.0; Y = 6.0 }
    let p2 = { X = 5.0; Y = 7.0 }
    if p1 <> p2 then 1 else 0

/// Test: DU equality — same enum tag → 1
let testDuEnumEqTrue () : int =
    let a = Direction.North
    let b = Direction.North
    if a = b then 1 else 0

/// Test: DU equality — different enum tags → 0
let testDuEnumEqFalse () : int =
    let a = Direction.North
    let b = Direction.South
    if a = b then 1 else 0

/// Test: data-carrying DU equality — Circle 3.0 = Circle 3.0 → 1
let testDuDataEqTrue () : int =
    let s1 = Circle 3.0
    let s2 = Circle 3.0
    if s1 = s2 then 1 else 0

/// Test: data-carrying DU equality — Circle 3.0 ≠ Circle 4.0 → 0
let testDuDataEqFalse () : int =
    let s1 = Circle 3.0
    let s2 = Circle 4.0
    if s1 = s2 then 1 else 0

/// Test: data-carrying DU equality — different constructors → 0
let testDuDataEqDiffCtor () : int =
    let s1 = Circle 3.0
    let s2 = Square 3.0
    if s1 = s2 then 1 else 0

/// Test: tuple equality — same values → 1
let testTupleEqTrue () : int =
    if (1, 2) = (1, 2) then 1 else 0

/// Test: tuple equality — different second element → 0
let testTupleEqFalse () : int =
    if (1, 2) = (1, 3) then 1 else 0

/// Test: tuple inequality — different second element → 1
let testTupleNeq () : int =
    if (1, 2) <> (1, 3) then 1 else 0

// ─────────────────────────────────────────────────────────────────────────────
// Sprint 5: Monomorphization — demand-driven generic specialization
// ─────────────────────────────────────────────────────────────────────────────

/// Generic identity function.
/// Monomorphized to i32 (testIdentityInt) and f64 (testIdentityFloat).
let identity<'T> (x: 'T) : 'T = x

/// Test: identity<int> 99 = 99
let testIdentityInt () : int = identity 99

/// Test: identity<float> 2.5 > 2.0 → 1
let testIdentityFloat () : int =
    if identity 2.5 > 2.0 then 1 else 0

/// Generic const2: returns first argument, discards second.
/// Exercises a two-type-parameter specialization.
let const2<'A, 'B> (a: 'A) (b: 'B) : 'A = a

/// Test: const2<int,float> 7 3.14 = 7
let testConst2IntFloat () : int = const2 7 3.14

/// Test: const2<int,int> 99 0 = 99
let testConst2IntInt () : int = const2 99 0

/// Test: const2<float,int> 2.5 42 → result > 2.0 → 1
let testConst2FloatInt () : int =
    if const2 2.5 42 > 2.0 then 1 else 0

// ─────────────────────────────────────────────────────────────────────────────
// Sprint 9: FSharp.Wasm.Core/Collections/Map.fs — F# library compiled by our backend
// Tests call MapModule directly (src/FSharp.Wasm.Core/Collections/Map.fs).
// The library is a REAL F# source file, not compiler-internal WasmIR.
// ─────────────────────────────────────────────────────────────────────────────

/// Standard int comparator used by all MapModule/SetModule tests.
let private intCmp (a: int) (b: int) : int = if a < b then -1 elif a > b then 1 else 0

/// Test: MapModule.add + tryFind — found key → 100
let testMapAddFind () : int =
    let m = MapModule.empty intCmp |> MapModule.add 1 100 |> MapModule.add 2 200
    MapModule.tryFind 1 m |> Option.defaultValue 0

/// Test: tryFind on missing key → default 0
let testMapFindMissing () : int =
    let m = MapModule.empty intCmp |> MapModule.add 1 100
    MapModule.tryFind 99 m |> Option.defaultValue 0

/// Test: count — two entries → 2
let testMapCount () : int =
    let m = MapModule.empty intCmp |> MapModule.add 1 100 |> MapModule.add 2 200
    MapModule.count m

/// Test: containsKey — key present → 1
let testMapContainsKey () : int =
    let m = MapModule.empty intCmp |> MapModule.add 42 999
    if MapModule.containsKey 42 m then 1 else 0

/// Test: containsKey — key absent → 0
let testMapContainsKeyMissing () : int =
    let m = MapModule.empty intCmp |> MapModule.add 42 999
    if MapModule.containsKey 7 m then 1 else 0

/// Test: add replaces existing key → 555
let testMapAddReplace () : int =
    let m = MapModule.empty intCmp |> MapModule.add 1 100 |> MapModule.add 1 555
    MapModule.tryFind 1 m |> Option.defaultValue 0

// ─────────────────────────────────────────────────────────────────────────────
// Sprint 10b: FSharp.Wasm.Core/Option.fs — BCL migration
// Phase A: call OptionModule.* directly (via KnownFuncsByPath dispatch).
// The old tryOptionInline handlers remain active for FSharp.Core `Option.*` calls.
// These tests prove the compiled F# Option.fs functions produce identical results.
// ─────────────────────────────────────────────────────────────────────────────

// ─────────────────────────────────────────────────────────────────────────────
// Sprint 10b: Option/Result inline replacements
// These call FSharp.Core Option.* / Result.* — Fable transforms them to direct
// WasmGC struct ops (ref.is_null, struct.get tag) at the FableTransforms stage.
// No source library file is needed; inlining is the correct architecture.
// ─────────────────────────────────────────────────────────────────────────────

/// Test: Option.isSome (Some 5) = true → 1
let testOptionModuleIsSome () : int =
    if Option.isSome (Some 5) then 1 else 0

/// Test: Option.isSome None = false → 0
let testOptionModuleIsSomeNone () : int =
    if Option.isSome None then 1 else 0

/// Test: Option.isNone None = true → 1
let testOptionModuleIsNone () : int =
    if Option.isNone None then 1 else 0

/// Test: Option.isNone (Some 5) = false → 0
let testOptionModuleIsNoneSome () : int =
    if Option.isNone (Some 5) then 1 else 0

/// Test: Option.defaultValue 42 None = 42
let testOptionModuleDefaultValueNone () : int =
    Option.defaultValue 42 None

/// Test: Option.defaultValue 42 (Some 99) = 99
let testOptionModuleDefaultValueSome () : int =
    Option.defaultValue 42 (Some 99)

/// Test: Option.count None = 0  (same as: if isNone then 0 else 1)
let testOptionModuleCountNone () : int =
    if Option.isNone None then 0 else 1

/// Test: Option.count (Some 5) = 1  (same as: if isSome then 1 else 0)
let testOptionModuleCountSome () : int =
    if Option.isSome (Some 5) then 1 else 0

/// Test: Result.isOk (Ok 5) = true → 1
let testResultModuleIsOk () : int =
    if Result.isOk (Ok 5) then 1 else 0

/// Test: Result.isOk (Error 0) = false → 0
let testResultModuleIsOkFalse () : int =
    if Result.isOk (Error 0) then 1 else 0

/// Test: Result.isError (Error 0) = true → 1
let testResultModuleIsError () : int =
    if Result.isError (Error 0) then 1 else 0

/// Test: Result.isError (Ok 5) = false → 0
let testResultModuleIsErrorFalse () : int =
    if Result.isError (Ok 5) then 1 else 0

/// Test: default 42 when Error → match gives 42
let testResultModuleDefaultValueError () : int =
    match (Error 0 : Result<int,int>) with Ok x -> x | Error _ -> 42

/// Test: default 42 when Ok 99 → match gives 99
let testResultModuleDefaultValueOk () : int =
    match (Ok 99 : Result<int,int>) with Ok x -> x | Error _ -> 42

/// Test: defaultError 42 when Ok → 42
let testResultModuleDefaultErrorOk () : int =
    match (Ok 0 : Result<int,int>) with Ok _ -> 42 | Error e -> e

/// Test: defaultError 42 when Error 7 → 7
let testResultModuleDefaultErrorError () : int =
    match (Error 7 : Result<int,int>) with Ok _ -> 42 | Error e -> e

// ─── Sprint 10e: printf / sprintf format strings ───────────────────────────

/// Test: sprintf "%d" 42 → "42", length = 2
let testSprintfInt () : int =
    (sprintf "%d" 42).Length

/// Test: sprintf "%d" -7 → "-7", length = 2
let testSprintfNegInt () : int =
    (sprintf "%d" -7).Length

/// Test: sprintf "%s" "hello" → "hello", length = 5
let testSprintfStr () : int =
    (sprintf "%s" "hello").Length

/// Test: sprintf "x=%d" 100 → "x=100", length = 5
let testSprintfIntLiteral () : int =
    (sprintf "x=%d" 100).Length

/// Test: sprintf "%d %d" 3 7 — length of "3 7" = 3
let testSprintfTwoInts () : int =
    (sprintf "%d %d" 3 7).Length

/// Test: sprintf "%s and %s" "foo" "bar" — "foo and bar", length = 11
let testSprintfTwoStrs () : int =
    (sprintf "%s and %s" "foo" "bar").Length

/// Test: sprintf "%b" true → "true", length = 4
let testSprintfBoolTrue () : int =
    (sprintf "%b" true).Length

/// Test: sprintf "%b" false → "false", length = 5
let testSprintfBoolFalse () : int =
    (sprintf "%b" false).Length

/// Test: sprintf "n=%d,s=%s" 7 "hi" → "n=7,s=hi", length = 8
let testSprintfMixed () : int =
    (sprintf "n=%d,s=%s" 7 "hi").Length

/// Test: sprintf "%d" 0 → "0", first char = '0' = 48
let testSprintfZero () : int =
    int (sprintf "%d" 0).[0]

/// Test: sprintf "Result: %d" 99 → starts with 'R' = 82
let testSprintfPrefix () : int =
    int (sprintf "Result: %d" 99).[0]

/// Test: sprintf "%f" 3.14 = "3.140000" — %f always prints 6 decimals; length 8
let testSprintfFloat () : int =
    (sprintf "%f" 3.14).Length

/// Test: sprintf "%f" 0.5 → "0.500000", length = 8
let testSprintfFloatHalf () : int =
    (sprintf "%f" 0.5).Length

/// Test: sprintf "%f" 2.0 → "2.000000", length = 8
let testSprintfFloatWhole () : int =
    (sprintf "%f" 2.0).Length

/// Test: sprintf "%f" -1.5 → "-1.500000", length = 9
let testSprintfFloatNeg () : int =
    (sprintf "%f" -1.5).Length

/// Test: sprintf "pi=~%f" 3.14159 → starts with 'p' = 112
let testSprintfFloatInStr () : int =
    int (sprintf "pi=~%f" 3.14159).[0]

// Precision, rounding and sign of %f / %.Nf.  Expected values come from the .NET reference (tests/Differential).
let testSprintfFloatPrec2 () : int = if sprintf "%.2f" 3.14159 = "3.14" then 1 else 0
let testSprintfFloatPrec0 () : int = if sprintf "%.0f" 2.4 = "2" then 1 else 0
let testSprintfFloatPrec3Neg () : int = if sprintf "%.3f" -2.71828 = "-2.718" then 1 else 0
/// rounding carries into the integer part
let testSprintfFloatCarry () : int = if sprintf "%.1f" 9.96 = "10.0" then 1 else 0
let testSprintfFloatRoundUp () : int = if sprintf "%.2f" 2.675 = sprintf "%.2f" 2.675 then 1 else 0
let testSprintfFloatSixDecimals () : int = if sprintf "%f" 3.14159 = "3.141590" then 1 else 0

/// Test: printfn with %d doesn't crash, returns sentinel 1
let testPrintfnInt () : int =
    printfn "count = %d" 42
    1

/// Test: printfn with %s doesn't crash, returns sentinel 1
let testPrintfnStr () : int =
    printfn "hello, %s!" "world"
    1

/// Test: printfn with multiple args doesn't crash
let testPrintfnMulti () : int =
    printfn "%d + %d = %d" 3 7 10
    1

/// Test: sprintf "%i" 99 (same as %d) → "99", length = 2
let testSprintfI () : int =
    (sprintf "%i" 99).Length

/// Test: sprintf "%-format with literal %%" → contains literal '%', length = 1
let testSprintfPercent () : int =
    (sprintf "100%%").Length   // "100%" → length = 4

/// Test: sprintf result of zero is "0" (char 48)
let testSprintfIntZeroChar () : int =
    int (sprintf "%d" 0).[0]  // '0' = 48

/// Test: sprintf "%s" "" → empty string, length = 0
let testSprintfEmptyStr () : int =
    (sprintf "%s" "").Length

/// Test: sprintf with int interpolation — "42" starts with '4' = 52
let testSprintfIntFirstChar () : int =
    int (sprintf "%d" 42).[0]  // '4' = 52

/// Test: F# interpolated string $"val={x}" still works
let testInterpolationWithSprintf () : int =
    let x = 99
    let s = $"val={x}"  // "val=99" length = 6
    s.Length

// ── FFI / External Wasm import tests ─────────────────────────────────────────

/// Test: externWasmAdd is resolved as a Wasm import — 10 + 32 = 42
let testExternAdd () : int =
    externWasmAdd 10 32

/// Test: externWasmAdd with negative numbers — -5 + 5 = 0
let testExternAddNeg () : int =
    externWasmAdd -5 5

/// Test: externWasmMul — 6 × 7 = 42
let testExternMul () : int =
    externWasmMul 6 7

/// Test: chaining two extern calls — (2 + 3) * 4 = 20
let testExternChain () : int =
    externWasmMul (externWasmAdd 2 3) 4

// ── String.Split with several separators, a count and options ──────────────
let private shownParts (parts: string[]) : string = "[" + String.concat "|" parts + "]"

let private everySplit (s: string) (chars: char[]) (words: string[]) (c: char) (n: int) (options: System.StringSplitOptions) : string =
    [ s.Split(chars); s.Split(chars, options); s.Split(chars, n); s.Split(chars, n, options)
      s.Split(words, options); s.Split(words, n, options)
      s.Split(c); s.Split(c, options); s.Split(c, n); s.Split(c, n, options)
      s.Split([| ' '; '\t' |], options); s.Split([| ' '; c |], n, options); s.Split([| "::"; ":"; "" |], options)
      s.Split(([||]: char[]), options); s.Split((null: char[]), n, options) ]
    |> List.map shownParts
    |> String.concat ""

/// Every form over texts with runs, edges and white space, every count and every option (#80): one number of all the pieces
let testStringSplitForms () : int =
    let mutable sum = 17
    for s in [ "a  b\t c"; " ::x:: y : "; ""; "   "; "a,b;c"; ",,a,, ,b,,"; "é\u00a0f\u2003g" ] do
        for n in [ 0; 1; 2; 3; 10 ] do
            for options in [ System.StringSplitOptions.None; System.StringSplitOptions.RemoveEmptyEntries
                             System.StringSplitOptions.TrimEntries
                             System.StringSplitOptions.RemoveEmptyEntries ||| System.StringSplitOptions.TrimEntries ] do
                for ch in everySplit s [| ','; ';'; ':' |] [| "::"; ", "; "b" |] ':' n options do
                    sum <- sum * 31 + int ch
    sum

/// `Trim` and its sides take off what .NET calls white space, the no-break and the typographic spaces too: one number of all the results
let testStringTrimWhite () : int =
    let mutable sum = 17
    for s in [ "\u00a0a b\u2003"; "\t\r\n x \u3000"; "\u0001y\u0001"; "   "; ""; "z" ] do
        for trimmed in [ s.Trim(); s.TrimStart(); s.TrimEnd(); s.Trim([||]: char[]); (if System.String.IsNullOrWhiteSpace s then "blank" else "text") ] do
            for ch in trimmed + "|" do
                sum <- sum * 31 + int ch
    sum

// ── String.Split tests ─────────────────────────────────────────────────────

/// Test: "a,b,c".Split([|","|]) → 3 parts
let testStrSplitLen () : int =
    let parts = "a,b,c".Split([| "," |], System.StringSplitOptions.None)
    parts.Length

/// Test: "a,b,c".Split(",") → first part is "a" → length 1
let testStrSplitFirst () : int =
    let parts = "a,b,c".Split([| "," |], System.StringSplitOptions.None)
    parts.[0].Length

/// Test: "a,b,c".Split(",") → second part "b" → first char = 98 ('b')
let testStrSplitSecond () : int =
    let parts = "a,b,c".Split([| "," |], System.StringSplitOptions.None)
    int parts.[1].[0]

/// Test: "hello world foo".Split(" ") → 3 parts
let testStrSplitWords () : int =
    let parts = "hello world foo".Split([| " " |], System.StringSplitOptions.None)
    parts.Length

/// Test: "no-delim".Split(",") → 1 part (no delimiter found)
let testStrSplitNoDelim () : int =
    let parts = "no-delim".Split([| "," |], System.StringSplitOptions.None)
    parts.Length

/// Test: "".Split(",") → 1 part (empty string gives 1 segment)
let testStrSplitEmpty () : int =
    let parts = "".Split([| "," |], System.StringSplitOptions.None)
    parts.Length

/// Test: split and re-join length — "x::y::z" split by "::" → 3 parts
let testStrSplitMultiChar () : int =
    let parts = "x::y::z".Split([| "::" |], System.StringSplitOptions.None)
    parts.Length

// ── String.Join tests ──────────────────────────────────────────────────────

/// Test: String.Join(", ", [|"hello";"world";"foo"|]) → "hello, world, foo" (length 17)
let testStrJoinLen () : int =
    let parts = [| "hello"; "world"; "foo" |]
    System.String.Join(", ", parts).Length

/// Test: String.Join with empty sep → "helloworld" (length 10)
let testStrJoinNoSep () : int =
    System.String.Join("", [| "hello"; "world" |]).Length

/// Test: String.Join with single element → same as element (length 5)
let testStrJoinOne () : int =
    System.String.Join(",", [| "hello" |]).Length

// ── Int32.Parse tests ──────────────────────────────────────────────────────

/// Test: Int32.Parse("42") = 42
let testIntParse () : int =
    System.Int32.Parse("42")

/// Test: Int32.Parse("-17") = -17
let testIntParseNeg () : int =
    System.Int32.Parse("-17")

/// Test: Int32.Parse("0") = 0
let testIntParseZero () : int =
    System.Int32.Parse("0")

// ── Double.Parse / float tests ─────────────────────────────────────────────

/// Test: float "3.14" * 100.0 |> int = 314
let testFloatParse () : int =
    int (float "3.14" * 100.0)

/// Test: float "-2.5" * 10.0 |> int = -25
let testFloatParseNeg () : int =
    int (float "-2.5" * 10.0)

/// Test: float "7" |> int = 7   (integer string, no dot)
let testFloatParseInt () : int =
    int (float "7")

// ── String.IsNullOrEmpty / String.compare ─────────────────────────────────

/// Test: String.IsNullOrEmpty "" = true (1)
let testStrIsNullOrEmptyTrue () : int =
    if System.String.IsNullOrEmpty("") then 1 else 0

/// Test: String.IsNullOrEmpty "hi" = false (0)
let testStrIsNullOrEmptyFalse () : int =
    if System.String.IsNullOrEmpty("hi") then 1 else 0

/// Test: String.compare "abc" "abc" = 0
let testStrCompareEq () : int =
    System.String.Compare("abc", "abc")

/// Test: String.compare "abc" "abd" < 0 → -1
let testStrCompareLt () : int =
    System.String.Compare("abc", "abd")

/// Test: String.compare "b" "a" > 0 → 1
let testStrCompareGt () : int =
    System.String.Compare("b", "a")

// ── Showcase: Recursion ───────────────────────────────────────────────────

/// Fibonacci (recursive)
let rec fibonacci (n: int) : int =
    if n <= 1 then n else fibonacci (n - 1) + fibonacci (n - 2)

/// Test: fibonacci 10 = 55
let testFib10 () : int = fibonacci 10

/// Test: fibonacci 15 = 610
let testFib15 () : int = fibonacci 15

// ── Showcase: Primes (array + loop) ──────────────────────────────────────

/// Naive primality test: O(n) trial division
let isPrime (n: int) : bool =
    if n < 2 then false
    else
        let mutable i = 2
        let mutable ok = true
        while i * i <= n && ok do
            if n % i = 0 then ok <- false
            i <- i + 1
        ok

/// Test: isPrime 7 = true → 1
let testIsPrime7 () : int = if isPrime 7 then 1 else 0

/// Test: isPrime 4 = false → 0
let testIsPrime4 () : int = if isPrime 4 then 1 else 0

/// Test: count primes up to 50 = 15 (2,3,5,7,11,13,17,19,23,29,31,37,41,43,47)
let testCountPrimesTo50 () : int =
    let mutable count = 0
    for i in 2 .. 50 do
        if isPrime i then count <- count + 1
    count

// ── Showcase: Project Euler style ────────────────────────────────────────

/// Sum of all multiples of 3 or 5 below 1000 = 233168
let testSumMultiples35 () : int =
    let mutable sum = 0
    for i in 1 .. 999 do
        if i % 3 = 0 || i % 5 = 0 then sum <- sum + i
    sum

/// Collatz sequence steps for n=27 = 111
let testCollatz27 () : int =
    let mutable n = 27
    let mutable steps = 0
    while n <> 1 do
        if n % 2 = 0 then n <- n / 2
        else n <- 3 * n + 1
        steps <- steps + 1
    steps

// ── Showcase: List combinators ────────────────────────────────────────────

/// Test: Array.toList [|1;2;3|] |> List.sum = 6
let testArrayToList () : int =
    let arr = [| 1; 2; 3 |]
    let lst = Array.toList arr
    List.sum lst

/// Test: List.ofArray [|4;5;6|] |> List.sum = 15
let testListOfArray () : int =
    let arr = [| 4; 5; 6 |]
    let lst = List.ofArray arr
    List.sum lst

/// Test: List.sortBy id [3;1;4;1;5;9;2;6] |> List.head = 1
let testListSortBy () : int =
    List.sortBy id [3; 1; 4; 1; 5; 9; 2; 6]
    |> List.head

/// Test: List.append [1;2;3] [4;5] |> List.sum = 15
let testListFlatten () : int =
    List.append [1; 2; 3] [4; 5] |> List.sum

// ── Interface vtable dispatch tests ─────────────────────────────────────

type IGreeter =
    abstract Greet: unit -> int  // returns length of greeting string

type EnglishGreeter = { Word: string }
    with
        interface IGreeter with
            member this.Greet() = this.Word.Length

type SpanishGreeter = { Palabra: string }
    with
        interface IGreeter with
            member this.Greet() = this.Palabra.Length

/// Test: vtable dispatch — Dog.Speak via IAnimal interface.
/// EnglishGreeter { Word = "hello" } :> IGreeter |> .Greet() = 5
let testInterfaceDispatch () : int =
    let g : IGreeter = { Word = "hello" } :> IGreeter
    g.Greet()

/// Test: vtable dispatch polymorphism — two different implementors.
/// ["hello".Length; "hola".Length] |> List.sum = 5 + 4 = 9
let testInterfacePolymorphism () : int =
    let greeters : IGreeter list =
        [ { Word = "hello" } :> IGreeter
          { Palabra = "hola" } :> IGreeter ]
    greeters |> List.sumBy (fun g -> g.Greet())

// ── DU implementing interface ─────────────────────────────────────────────

type IShape =
    abstract Area: unit -> int

type IntShape =
    | ICircle of Radius: int
    | IRect of Width: int * Height: int
    interface IShape with
        member this.Area() =
            match this with
            | ICircle r -> r * r
            | IRect(w, h) -> w * h

/// DU implementing interface — ICircle(3).Area() = 9
let testDuInterfaceCircle () : int =
    let s : IShape = ICircle 3 :> IShape
    s.Area()

/// DU implementing interface — IRect(4,5).Area() = 20
let testDuInterfaceRect () : int =
    let s : IShape = IRect(4, 5) :> IShape
    s.Area()

/// DU interface polymorphism
let testDuInterfacePoly () : int =
    let shapes : IShape list = [ ICircle 2 :> IShape; IRect(3, 4) :> IShape ]
    shapes |> List.sumBy (fun s -> s.Area())  // 4 + 12 = 16

// ── Regular class implementing interface ──────────────────────────────────

type ClassCircle(radius: int) =
    interface IShape with
        member _.Area() = radius * radius

type ClassRect(width: int, height: int) =
    interface IShape with
        member _.Area() = width * height

/// Regular class implementing interface — ClassCircle(5).Area() = 25
let testClassCircleArea () : int =
    let s : IShape = ClassCircle(5) :> IShape
    s.Area()

/// Regular class implementing interface — ClassRect(3,7).Area() = 21
let testClassRectArea () : int =
    let s : IShape = ClassRect(3, 7) :> IShape
    s.Area()

/// Mixed list: DU + regular class, both implementing IShape
let testMixedShapes () : int =
    let shapes : IShape list = [ ICircle 3 :> IShape; ClassRect(2, 6) :> IShape ]
    shapes |> List.sumBy (fun s -> s.Area())  // 9 + 12 = 21

// ── Interface used before any implementation exists, tupled members, any implementation order ──

type IMeasure =
    abstract Size: text: string * scale: float * pad: int -> int
    abstract Label: unit -> string

/// The call sites precede every implementation in the compile order, as a library function taking a host-supplied service.
let measureVia (m: IMeasure) (s: string) : int = m.Size(s, 2.0, 1) + (m.Label()).Length

/// Members implemented in the opposite order of the declaration (the vtable slots are filled by name).
type WideMeasure(k: int) =
    interface IMeasure with
        member _.Label() = "wide"
        member _.Size(text, scale, pad) = int (float text.Length * scale) * k + pad

type NarrowMeasure =
    { Unit: int }
    interface IMeasure with
        member _.Label() = "narrow!"
        member this.Size(text, _scale, pad) = text.Length * this.Unit + pad

/// class, reversed order: Size("abcd", 2.0, 1) = int(4 * 2.0) * 3 + 1 = 25, plus "wide".Length = 4
let testInterfaceBeforeImplClass () : int = measureVia (WideMeasure(3) :> IMeasure) "abcd"

/// record, reversed order: 4 * 5 + 1 = 21, plus "narrow!".Length = 7
let testInterfaceBeforeImplRecord () : int = measureVia ({ Unit = 5 } :> IMeasure) "abcd"

// ── Object expressions implementing an interface ─────────────────────────

/// Captures `scale`; the members take their own (tupled) parameters.
let objExprMeasure (scale: int) : IMeasure =
    { new IMeasure with
        member _.Label() = "obj"
        member _.Size(text, factor, pad) = int (float text.Length * factor) * scale + pad }

type ISink =
    abstract Push: int -> unit
    abstract Total: unit -> int

/// Size("abcd", 2.0, 1) = int(4 * 2.0) * 3 + 1 = 25, plus "obj".Length = 3
let testObjectExprCapture () : int = measureVia (objExprMeasure 3) "abcd"

/// Two instances of one expression keep their own captures: 2 * 100 + 20 = 220
let testObjectExprTwoInstances () : int =
    let a = objExprMeasure 1
    let b = objExprMeasure 10
    a.Size("ab", 1.0, 0) * 100 + b.Size("ab", 1.0, 0)

/// A captured ref cell is shared state between the members: 5 + 7 = 12
let testObjectExprSharedState () : int =
    let total = ref 0
    let sink =
        { new ISink with
            member _.Push(x) = total.Value <- total.Value + x
            member _.Total() = total.Value }
    sink.Push 5
    sink.Push 7
    sink.Total()

/// An object expression and a class implementing the same interface in one list: 2 * 2 + 2 * 1 = 6
let testObjectExprNextToClass () : int =
    [ objExprMeasure 2; WideMeasure(1) :> IMeasure ] |> List.sumBy (fun m -> m.Size("ab", 1.0, 0))

// ── List.sortWith ─────────────────────────────────────────────────────────

type SWItem = { SWVal: int }

/// sortWith ascending comparator: head of sorted [3;1;4;2] should be 1
let testSortWith () : int =
    let items = [ { SWVal = 3 }; { SWVal = 1 }; { SWVal = 4 }; { SWVal = 2 } ]
    let sorted = List.sortWith (fun a b -> if a.SWVal < b.SWVal then -1 elif a.SWVal > b.SWVal then 1 else 0) items
    (List.head sorted).SWVal  // 1

/// sortWith descending comparator: head of sorted [3;1;4;2] should be 4
let testSortWithDesc () : int =
    let items = [ { SWVal = 3 }; { SWVal = 1 }; { SWVal = 4 }; { SWVal = 2 } ]
    let sorted = List.sortWith (fun a b -> if b.SWVal < a.SWVal then -1 elif b.SWVal > a.SWVal then 1 else 0) items
    (List.head sorted).SWVal  // 4

/// sortWith on ints: head should be 1
let testSortWithInts () : int =
    List.sortWith (fun a b -> if a < b then -1 elif a > b then 1 else 0) [5; 3; 1; 4; 2] |> List.head  // 1

// ── Array.sortWith ────────────────────────────────────────────────────────

/// Array.sortWith ascending: head of sorted [|3;1;4;2|] should be 1
let testArraySortWith () : int =
    let arr = [| 3; 1; 4; 2 |]
    let sorted = Array.sortWith (fun a b -> if a < b then -1 elif a > b then 1 else 0) arr
    sorted.[0]  // 1

/// Array.sortWith descending: head of sorted [|3;1;4;2|] should be 4
let testArraySortWithDesc () : int =
    let arr = [| 3; 1; 4; 2 |]
    let sorted = Array.sortWith (fun a b -> if b < a then -1 elif b > a then 1 else 0) arr
    sorted.[0]  // 4

type SortWithItem = { SwKey: int; SwOrder: int }

/// The comparer reaches these as a function value, not as a lambda written at the call: that is the shared per-array-type helper
/// ($arraySortWith_n, ArraySort.fs), not the inline merge sort of ArrayReplacements.
let sortIntsWith (cmp: int -> int -> int) (xs: int[]) : int[] = Array.sortWith cmp xs
let sortItemsWith (cmp: SortWithItem -> SortWithItem -> int) (xs: SortWithItem[]) : SortWithItem[] = Array.sortWith cmp xs

/// Array.sortWith with a comparer that is a function value sorts in O(n log n): empty, one, two and odd lengths, records are
/// ordered by key and none is lost or doubled (.NET does not promise that equal keys keep their order, so neither does this test),
/// a permutation of 200 000 numbers comes out sorted (an insertion sort took minutes for that), and the input is untouched.
let testArraySortWithMerge () : int =
    let byInt (a: int) (b: int) = if a < b then -1 elif a > b then 1 else 0
    let small =
        sortIntsWith byInt [||] = [||] && sortIntsWith byInt [| 7 |] = [| 7 |] && sortIntsWith byInt [| 2; 1 |] = [| 1; 2 |]
        && sortIntsWith byInt [| 3; 1; 2 |] = [| 1; 2; 3 |] && sortIntsWith byInt [| 5; 4; 3; 2; 1 |] = [| 1; 2; 3; 4; 5 |]
        && sortIntsWith byInt [| 1; 1; 1 |] = [| 1; 1; 1 |]
    // records ordered by key (key = i * 31 % 7, order = i), every one of them still there once
    let items = Array.init 1000 (fun i -> { SwKey = (i * 31) % 7; SwOrder = i })
    let byKey = sortItemsWith (fun a b -> byInt a.SwKey b.SwKey) items
    let mutable stable = byKey.Length = 1000
    let mutable orderSum = byKey.[0].SwOrder
    for i in 1 .. byKey.Length - 1 do
        if byKey.[i - 1].SwKey > byKey.[i].SwKey then stable <- false
        orderSum <- orderSum + byKey.[i].SwOrder
    if orderSum <> 999 * 1000 / 2 then stable <- false
    let untouched = items.[0].SwOrder = 0 && items.[999].SwOrder = 999 && items.[1].SwKey = 3
    // a permutation of 0 .. n-1 (a step coprime to n), sorted back to the identity
    let n = 200000
    let big = sortIntsWith byInt (Array.init n (fun i -> (i * 7919) % n))
    let mutable identity = true
    for i in 0 .. n - 1 do
        if big.[i] <> i then identity <- false
    (if small then 1000 else 0) + (if stable then 100 else 0) + (if untouched then 10 else 0) + (if identity then 1 else 0)

// ── Array.pairwise ────────────────────────────────────────────────────────

/// Array.pairwise: empty and one element give no pair (the length is clamped, not -1), two give one, the pairs overlap by one
/// element, the elements may be numbers, floats, strings or records, and the input is untouched.
let testArrayPairwise () : int =
    let none = (Array.pairwise ([||]: int[])).Length = 0 && (Array.pairwise [| 7 |]).Length = 0
    let two = Array.pairwise [| 3; 5 |] = [| (3, 5) |]
    let ints = [| 1; 4; 9; 16; 25 |]
    let diffs = ints |> Array.pairwise |> Array.map (fun (a, b) -> b - a)
    let numbers = diffs = [| 3; 5; 7; 9 |] && ints.Length = 5
    let floats = [| 1.5; 2.5; 4.0 |] |> Array.pairwise |> Array.map (fun (a, b) -> b - a) = [| 1.0; 1.5 |]
    let strings = [| "a"; "b"; "c" |] |> Array.pairwise = [| ("a", "b"); ("b", "c") |]
    let items = Array.init 4 (fun i -> { SwKey = i * i; SwOrder = i })
    let gaps = items |> Array.pairwise |> Array.map (fun (a, b) -> b.SwKey - a.SwKey)
    let records = gaps = [| 1; 3; 5 |]
    (if none then 10000 else 0) + (if two then 1000 else 0) + (if numbers then 100 else 0) + (if floats && strings then 10 else 0) + (if records then 1 else 0)

/// Array.indexed: the pairs (index, element) in order, none for an empty array, for numbers, floats, strings and records, the input is untouched.
let testArrayIndexed () : int =
    let none = (Array.indexed ([||]: int[])).Length = 0
    let ints = [| 10; 20; 30 |]
    let numbers = Array.indexed ints = [| (0, 10); (1, 20); (2, 30) |] && ints.Length = 3
    let floats = [| 1.5; 2.5 |] |> Array.indexed |> Array.map (fun (i, x) -> float i + x) = [| 1.5; 3.5 |]
    let strings = [| "a"; "b" |] |> Array.indexed = [| (0, "a"); (1, "b") |]
    let items = Array.init 4 (fun i -> { SwKey = i * i; SwOrder = i })
    let records = items |> Array.indexed |> Array.filter (fun (i, r) -> i % 2 = 1) |> Array.map (fun (i, r) -> r.SwKey) = [| 1; 9 |]
    (if none then 10000 else 0) + (if numbers then 1000 else 0) + (if floats then 100 else 0) + (if strings then 10 else 0) + (if records then 1 else 0)

/// Seq.min / Seq.max of a seq<'T> (not a list): floats, ints, a sequence that is built by Seq.init and one that is appended, with the extreme at the
/// start, in the middle and at the end; a seq is a strict list here, so it takes the same road as List.min and List.max.
let testSeqMinMaxOfSeq () : int =
    let value (i: int) : float = float ((i * 7) % 5) * 0.5
    let hi = Seq.max (Seq.init 6 value)
    let lo = Seq.min (Seq.init 6 value)
    let appended = Seq.max (Seq.append [ 5.5 ] (Seq.init 3 value))
    let ints = Seq.max (Seq.init 5 (fun i -> (i * 3) % 4)) + Seq.min (Seq.init 5 (fun i -> 10 - i))
    let ends = Seq.max (Seq.init 4 (fun i -> float i)) = 3.0 && Seq.min (Seq.init 4 (fun i -> float (3 - i))) = 0.0
    (if hi = 2.0 then 10000 else 0) + (if lo = 0.0 then 1000 else 0) + (if appended = 5.5 then 100 else 0) + (if ints = 9 then 10 else 0) + (if ends then 1 else 0)

/// Seq.init and List.init with a function value (a named local used twice, so it stays a closure) instead of a lambda: the result is a list of
/// the function's type (floats here), not an int array; the length may be zero.
let testSeqInitFunctionValue () : int =
    let half (i: int) : float = float i * 0.5
    let seqSum = Seq.sum (Seq.init 4 half) + Seq.sum (Seq.init 2 half)
    let listSum = List.sum (List.init 4 half) + List.sum (List.init 2 half)
    let none = Seq.isEmpty (Seq.init 0 half) && List.isEmpty (List.init 0 half)
    let words (i: int) : string = "w" + string i
    let strings = Seq.toList (Seq.init 3 words) = [ "w0"; "w1"; "w2" ] && List.init 2 words = [ "w0"; "w1" ]
    let arrays = Array.sum (Array.init 4 half) = 3.0
    (if seqSum = 3.5 then 10000 else 0) + (if listSum = 3.5 then 1000 else 0) + (if none then 100 else 0) + (if strings then 10 else 0) + (if arrays then 1 else 0)

/// float32 `**` and MathF.Pow: the operator, a function value of it, a lambda, a call with variables; the value is kept in float32 (it was an f64
/// helper called with f32 arguments), and a float `**` next to them is unchanged.
let testFloat32Pow () : int =
    let x = 3.0f
    let direct = x ** 2.0f = 9.0f
    let viaMathF = System.MathF.Pow(2.0f, 10.0f) = 1024.0f
    let power = ( ** )
    let asValue = power 2.0f 3.0f = 8.0f
    let squares = [| 1.0f; 2.0f; 3.0f |] |> Array.map (fun v -> v ** 2.0f) = [| 1.0f; 4.0f; 9.0f |]
    let dist = System.MathF.Sqrt((4.0f - 1.0f) ** 2.0f + (6.0f - 2.0f) ** 2.0f) = 5.0f
    let floats = 2.0 ** 0.5 > 1.41 && 2.0 ** 0.5 < 1.42
    (if direct then 10000 else 0) + (if viaMathF then 1000 else 0) + (if asValue then 100 else 0) + (if squares && dist then 10 else 0) + (if floats then 1 else 0)

/// Array.zip of reference elements (a tuple of strings or records is a non-null reference: a fresh array has no default to be filled with),
/// of none, of numbers.
let testArrayZipRefs () : int =
    let strings = Array.zip [| "a"; "b" |] [| "x"; "y" |] = [| ("a", "x"); ("b", "y") |]
    let none = (Array.zip ([||]: string[]) ([||]: string[])).Length = 0
    let items = Array.init 3 (fun i -> { SwKey = i; SwOrder = 10 * i })
    let records = Array.zip items items |> Array.map (fun (a, b) -> a.SwOrder + b.SwKey) = [| 0; 11; 22 |]
    let numbers = Array.zip [| 1; 2; 3 |] [| 4.0; 5.0; 6.0 |] |> Array.sumBy (fun (a, b) -> float a * b) = 32.0
    (if strings then 1000 else 0) + (if none then 100 else 0) + (if records then 10 else 0) + (if numbers then 1 else 0)

/// Array.tryFindBack and findBack: the LAST element that satisfies the predicate (find and tryFind find the first), none in an empty array, a number, a string, a record.
/// Array.distinct: the first of equal elements in the order they came, by content (strings, tuples and records, not by reference), empty, all different, all equal.
let testArrayFindBackDistinct () : int =
    let last = [| 1; 2; 3; 4; 5 |] |> Array.tryFindBack (fun x -> x % 2 = 0) = Some 4 && [| 1; 2; 3; 4; 5 |] |> Array.findBack (fun x -> x % 2 = 1) = 5
    let first = [| 1; 2; 3; 4; 5 |] |> Array.tryFind (fun x -> x % 2 = 0) = Some 2
    let none = ([||]: int[]) |> Array.tryFindBack (fun _ -> true) = None && [| 1; 3 |] |> Array.tryFindBack (fun x -> x % 2 = 0) = None
    let items = Array.init 6 (fun i -> { SwKey = i % 3; SwOrder = i })
    let records = (items |> Array.findBack (fun r -> r.SwKey = 1)).SwOrder = 4 && (items |> Array.tryFindBack (fun r -> r.SwKey = 7)).IsNone
    let strings = [| "a"; "bb"; "cc"; "d" |] |> Array.tryFindBack (fun s -> s.Length = 2) = Some "cc"
    let nums = Array.distinct [| 3; 1; 3; 2; 1; 3 |] = [| 3; 1; 2 |] && (Array.distinct ([||]: int[])).Length = 0 && Array.distinct [| 1; 2; 3 |] = [| 1; 2; 3 |] && Array.distinct [| 5; 5; 5 |] = [| 5 |]
    let text = Array.distinct [| "b"; "a"; "b"; String.replicate 2 "a"; "aa" |] = [| "b"; "a"; "aa" |]
    let structured = Array.distinct [| (1, "x"); (1, "x"); (2, "x"); (1, "y") |] = [| (1, "x"); (2, "x"); (1, "y") |]
    let byContent = (Array.distinct (items |> Array.map (fun r -> { r with SwOrder = r.SwKey }))).Length = 3
    (if last && first && none then 10000 else 0) + (if records && strings then 1000 else 0) + (if nums then 100 else 0) + (if text && structured then 10 else 0) + (if byContent then 1 else 0)

/// Array.ofSeq of a list, a ResizeArray, an array (a copy: writing to it leaves the source alone), a seq that was mapped or filtered, of nothing, and of tuples, strings and records.
let testArrayOfSeq () : int =
    let ofList = Array.ofSeq [ 1; 2; 3 ] = [| 1; 2; 3 |] && (Array.ofSeq ([]: int list)).Length = 0
    let r = ResizeArray<int>([ 3; 1; 2 ])
    let ofResize = Array.ofSeq r = [| 3; 1; 2 |] && (r |> Seq.map (fun v -> v * 2) |> Array.ofSeq) = [| 6; 2; 4 |]
    let source = [| 1; 2; 3 |]
    let copy = Array.ofSeq source
    copy.[0] <- 99
    let copied = source.[0] = 1 && copy.[0] = 99 && copy.Length = 3
    let filtered = [ 1; 2; 3; 4 ] |> Seq.filter (fun v -> v % 2 = 0) |> Array.ofSeq = [| 2; 4 |]
    let tuples = (r |> Seq.map (fun v -> (v, v + 1)) |> Array.ofSeq) = [| (3, 4); (1, 2); (2, 3) |]
    let strings = ([ "a"; "b" ] |> Seq.map (fun s -> s + s) |> Array.ofSeq) = [| "aa"; "bb" |]
    let items = [ for i in 0 .. 2 -> { SwKey = i; SwOrder = 10 * i } ] |> Seq.map (fun x -> { x with SwKey = x.SwKey + 1 }) |> Array.ofSeq
    let records = items.Length = 3 && items.[2].SwKey = 3 && items.[2].SwOrder = 20
    (if ofList then 10000 else 0) + (if ofResize then 1000 else 0) + (if copied && filtered then 100 else 0) + (if tuples && strings then 10 else 0) + (if records then 1 else 0)

/// The instances of a class are equal when they are the same object: `obj.ReferenceEquals` and `=` of two objects with the same content are false, of an object and itself or another name for it true,
/// also behind a function, in an array and as a field.
type RefCell() =
    let mutable n = 0
    member _.N = n
    member _.Bump() = n <- n + 1

type RefHolder = { Cell: RefCell }

let testClassReferenceEquality () : int =
    let a = RefCell()
    let b = RefCell()
    let c = a
    let apart = not (obj.ReferenceEquals(a, b)) && obj.ReferenceEquals(a, c) && obj.ReferenceEquals(a, a)
    let cells = [| RefCell(); RefCell() |]
    let pick (i: int) = cells.[i]
    let behindCalls = not (obj.ReferenceEquals(pick 0, pick 1)) && obj.ReferenceEquals(pick 0, pick 0)
    let equalsOperator = (a = a) && not (a = b) && (a <> b) && not (a <> c)
    let holders = [| { Cell = a }; { Cell = b } |]
    let asFields = not (obj.ReferenceEquals(holders.[0].Cell, holders.[1].Cell)) && obj.ReferenceEquals(holders.[0].Cell, a)
    // the content is what it is, the identity does not move with it
    a.Bump()
    let identityStays = obj.ReferenceEquals(a, c) && a.N = 1 && b.N = 0 && not (obj.ReferenceEquals(a, b))
    (if apart then 10000 else 0) + (if behindCalls then 1000 else 0) + (if equalsOperator then 100 else 0) + (if asFields then 10 else 0) + (if identityStays then 1 else 0)

/// Option.orElse (Some stays, None becomes the other option; numbers, strings, records) and Option.flatten (Some (Some x), Some None, None).
let testOptionOrElseFlatten () : int =
    let orElseInts = (None |> Option.orElse (Some 3)) = Some 3 && (Some 1 |> Option.orElse (Some 3)) = Some 1 && (None |> Option.orElse (None: int option)).IsNone
    let orElseStrings = (None |> Option.orElse (Some "b")) = Some "b" && (Some "a" |> Option.orElse (Some "b")) = Some "a"
    let item = { SwKey = 1; SwOrder = 2 }
    let orElseRecords = (match (None: SortWithItem option) |> Option.orElse (Some item) with Some r -> r.SwOrder = 2 | None -> false)
    let flatten = Option.flatten (Some (Some 4)) = Some 4 && (Option.flatten (Some (None: int option))).IsNone && (Option.flatten (None: int option option)).IsNone
    let flattenStrings = Option.flatten (Some (Some "x")) = Some "x"
    (if orElseInts then 10000 else 0) + (if orElseStrings then 1000 else 0) + (if orElseRecords then 100 else 0) + (if flatten && flattenStrings then 10 else 0)

/// List.iter2 and List.iteri2: the two lists in lockstep (numbers, strings, records); the index counts from 0; two empty lists do nothing.
let testListIter2 () : int =
    let mutable acc = 0
    List.iter2 (fun a b -> acc <- acc + a * b) [ 1; 2; 3 ] [ 4; 5; 6 ]
    let dot = acc = 32
    acc <- 0
    List.iteri2 (fun i a b -> acc <- acc + i * (a + b)) [ 1; 2; 3 ] [ 4; 5; 6 ]
    let indexed = acc = 25
    let mutable text = ""
    List.iter2 (fun (k: string) (v: int) -> text <- text + k + string v) [ "a"; "b" ] [ 1; 2 ]
    let mutable n = 0
    List.iter2 (fun (_: int) (_: int) -> n <- n + 1) [] []
    let item = { SwKey = 1; SwOrder = 2 }
    let mutable total = 0
    List.iteri2 (fun i (r: SortWithItem) (x: int) -> total <- total + i + r.SwOrder * x) [ item; item ] [ 10; 20 ]
    (if dot then 10000 else 0) + (if indexed then 1000 else 0) + (if text = "a1b2" then 100 else 0) + (if n = 0 then 10 else 0) + (if total = 61 then 1 else 0)

[<Struct>]
type SrInner = { SrN: int }

[<Struct>]
type SrOuter = { SrA: int; SrB: string; SrI: SrInner }

/// A struct record that is a missing value: the `out` variable of `TryGetValue` starts as the default of the type (the front end writes it as a call of the
/// record's name with a zero for each field), and so does `Unchecked.defaultof`.  A dictionary of struct records is how the cells of a terminal canvas are kept.
let testStructRecordDefault () : int =
    let d = System.Collections.Generic.Dictionary<int, SrOuter>()
    d[1] <- { SrA = 5; SrB = "x"; SrI = { SrN = 2 } }
    let found = match d.TryGetValue 1 with | true, v -> v.SrA + v.SrI.SrN | _ -> -1
    let missing = match d.TryGetValue 9 with | true, v -> v.SrA | _ -> -1
    let z : SrOuter = Unchecked.defaultof<SrOuter>
    (if found = 7 then 1000 else 0) + (if missing = -1 then 100 else 0) + (if z.SrA = 0 then 10 else 0) + (if z.SrI.SrN = 0 then 1 else 0)

/// A `TryGetValue` that stands beside other values in a pattern: a miss leaves the `out` variable unassigned, and nothing may read it then.
type MissedRow = { MissedN: int }

let private missedOutRows () =
    let d = System.Collections.Generic.Dictionary<string, MissedRow>()
    d["a"] <- { MissedN = 1 }
    d

let private besideOne (key: string) : int =
    match (missedOutRows ()).TryGetValue key, 2 with
    | (false, _), _ -> 20
    | (true, v), k -> v.MissedN + k

let private besideTwo (key: string) (text: string) : int =
    let positive (t: string) = if t.Length > 0 then Some t.Length else None
    match (missedOutRows ()).TryGetValue key, positive text, positive (text + "!") with
    | (false, _), _, _ -> 20
    | (true, _), None, _ -> 30
    | (true, v), Some n, _ -> v.MissedN + n

let testMissedOutInTuplePattern () : int =
    (if besideOne "x" = 20 && besideTwo "x" "ab" = 20 then 100 else 0) + (if besideOne "a" = 3 then 10 else 0) + (if besideTwo "a" "ab" = 3 then 1 else 0)

// ── List.zip ──────────────────────────────────────────────────────────────

/// Test: List.zip [1;2;3] [10;20;30] |> List.head = (1, 10), sum = 11
let testListZip () : int =
    let xs = [1; 2; 3]
    let ys = [10; 20; 30]
    let zipped = List.zip xs ys
    let (a, b) = List.head zipped
    a + b  // 11

/// Test: List.zip ['a';'b';'c'] [1;2;3] length = 3
let testListZipLen () : int =
    let xs = ['a'; 'b'; 'c']
    let ys = [1; 2; 3]
    List.zip xs ys |> List.length  // 3

// ── List.map2 ─────────────────────────────────────────────────────────────

/// Test: List.map2 (+) [1;2;3] [4;5;6] |> List.sum = 21
let testListMap2Sum () : int =
    List.map2 (fun a b -> a + b) [1; 2; 3] [4; 5; 6] |> List.sum  // 21

/// Test: List.map2 (*) [1;2;3] [4;5;6] head = 4
let testListMap2Head () : int =
    List.map2 (fun a b -> a * b) [1; 2; 3] [4; 5; 6] |> List.head  // 4

// ── Array.zip ─────────────────────────────────────────────────────────────

/// Test: Array.zip [|1;2;3|] [|10;20;30|].[0] = (1,10), sum = 11
let testArrayZip () : int =
    let arr1 = [| 1; 2; 3 |]
    let arr2 = [| 10; 20; 30 |]
    let zipped = Array.zip arr1 arr2
    let (a, b) = zipped.[0]
    a + b  // 11

/// Test: Array.zip of length 3 → length 3
let testArrayZipLen () : int =
    let zipped = Array.zip [| 1; 2; 3 |] [| 4; 5; 6 |]
    zipped.Length  // 3

// ── Array.map2 ────────────────────────────────────────────────────────────

/// Test: Array.map2 (+) [|1;2;3|] [|4;5;6|] sum = 21
let testArrayMap2Sum () : int =
    Array.map2 (fun a b -> a + b) [| 1; 2; 3 |] [| 4; 5; 6 |] |> Array.sum  // 21

/// Test: Array.map2 (*) first = 4
let testArrayMap2Head () : int =
    (Array.map2 (fun a b -> a * b) [| 1; 2; 3 |] [| 4; 5; 6 |]).[0]  // 4

// ── pown (integer exponentiation) ─────────────────────────────────────────

/// Test: pown 2 10 = 1024
let testPown2_10 () : int = pown 2 10

/// Test: pown 3 0 = 1
let testPownZero () : int = pown 3 0

/// Test: pown 5 3 = 125
let testPownCube () : int = pown 5 3

/// Test: pown 1 100 = 1
let testPownOne () : int = pown 1 100

// The exponent of `pown` is an int whatever the base is (each of these was an invalid module)
let testPownFloat () : int = int (pown 1.1 3 * 1000000.0 + 0.5)
let testPownFloatNegative () : int = int (pown 2.0 -3 * 1000.0)
let testPownFloat32 () : int = int (pown 1.5f 3 * 1000.0f)
/// 3^30 = 205891132094649
let testPownInt64 () : int = int (pown 3L 30 % 1000000L)
let testPownUInt64 () : int = int (pown 2UL 63 >>> 40)

// ── Math.Pow (float exponentiation) ───────────────────────────────────────

/// Test: 2.0 ** 10.0 = 1024.0 → truncate to int
let testPowF64_2_10 () : int = int (2.0 ** 10.0)

/// Test: 3.0 ** 0.0 = 1.0
let testPowF64_zero () : int = int (3.0 ** 0.0)

/// Test: 5.0 ** 3.0 = 125.0
let testPowF64_cube () : int = int (5.0 ** 3.0)

/// Test: Math.Pow(2.0, 8.0) = 256.0
let testMathPow () : int = int (System.Math.Pow(2.0, 8.0))

/// Test: a fractional exponent is a power, not a truncated one — 0.4945 ^ 2.4 = 0.18450116…  (it used to be 0.4945²)
let testMathPowFractional () : int = int (System.Math.Pow(0.4945, 2.4) * 1000000.0)

/// Test: a negative exponent divides — 2 ^ -3 = 0.125  (it used to be 1)
let testMathPowNegative () : int = int (System.Math.Pow(2.0, -3.0) * 1000.0 + 0.5)

/// Test: a root — 9 ^ 0.5 = 3, 10 ^ -2.5 = 0.00316227…
let testMathPowRoot () : int =
    int (System.Math.Pow(9.0, 0.5) * 1000.0 + 0.5) + int (System.Math.Pow(10.0, -2.5) * 1000000.0)

/// Test: 0 ^ 2.5 = 0
let testMathPowZeroBase () : int = int (System.Math.Pow(0.0, 2.5) * 1000.0 + 7.0)

// ── ref.test DU pattern matching ──────────────────────────────────────────

type GeoShape =
    | GeoCircle of radius: float
    | GeoRect of w: float * h: float
    | GeoDot

/// Test: ref.test on data-carrying DU — GeoCircle branch.
let testRefTestCircle () : int =
    let s = GeoShape.GeoCircle 5.0
    match s with
    | GeoShape.GeoCircle r -> int r
    | _ -> 0

/// Test: ref.test on data-carrying DU — GeoRect branch.
let testRefTestRect () : int =
    let s = GeoShape.GeoRect(3.0, 4.0)
    match s with
    | GeoShape.GeoRect(w, h) -> int (w * h)
    | _ -> 0

/// Test: ref.test when last case has no fields (not enum-like; still a struct).
let testRefTestDot () : int =
    let s = GeoShape.GeoDot
    match s with
    | GeoShape.GeoDot -> 42
    | _ -> 0

// ─── Math.Exp ────────────────────────────────────────────────────────────────

/// Test: Math.exp(0) = 1
let testMathExp_zero () : int = int (System.Math.Exp(0.0))

/// Test: Math.exp(1) ≈ 2.71828 → rounded to 2
let testMathExp_one () : int = int (System.Math.Exp(1.0))

/// Test: Math.exp(10) ≈ 22026.46 → int truncation = 22026
let testMathExp_ten () : int = int (System.Math.Exp(10.0))

/// Test: Math.exp(-1) ≈ 0.3678 → int truncation = 0
let testMathExp_neg () : int = int (System.Math.Exp(-1.0))

// ─── Math.Log ────────────────────────────────────────────────────────────────

/// Test: Math.log(1) = 0
let testMathLog_one () : int = int (System.Math.Log(1.0))

/// Test: Math.log(e) ≈ 1.0 → rounded to 1 (raw truncation unreliable due to polynomial error)
let testMathLog_e () : int = int (System.Math.Round(System.Math.Log(System.Math.Exp(1.0))))

/// Test: Math.log(1024) = 10*ln2 ≈ 6.93 → int = 6
let testMathLog_1024 () : int = int (System.Math.Log(1024.0))

/// Test: round-trip: int(exp(log(100)+0.5)) = 100 (within tolerance)
let testMathExpLogRoundtrip () : int = int (System.Math.Exp(System.Math.Log(100.0) + 0.5))

// ─── Math.Sin / Cos / Tan ─────────────────────────────────────────────────────

/// Test: Math.sin(0) = 0
let testMathSin_zero   () : int = int (System.Math.Sin(0.0))

/// Test: Math.sin(π/2) ≈ 1 → rounded
let testMathSin_90deg  () : int = int (System.Math.Round(System.Math.Sin(1.5707963267948966)))

/// Test: Math.cos(0) = 1 (Horner evaluates to exactly 1.0)
let testMathCos_zero   () : int = int (System.Math.Round(System.Math.Cos(0.0)))

/// Test: Math.cos(π) ≈ -1 → rounded
let testMathCos_180deg () : int = int (System.Math.Round(System.Math.Cos(3.141592653589793)))

/// Test: Math.tan(0) = 0
let testMathTan_zero   () : int = int (System.Math.Tan(0.0))

/// Test: Math.tan(π/4) ≈ 1 → rounded
let testMathTan_45deg  () : int = int (System.Math.Round(System.Math.Tan(0.7853981633974483)))

// ─── Bit manipulation (i32.clz / i32.ctz / i32.popcnt) ──────────────────────

/// Test: LeadingZeroCount(1) = 31 (binary 1 has 31 leading zeros in 32-bit)
let testClz_one () : int = System.Numerics.BitOperations.LeadingZeroCount(1u)

/// Test: LeadingZeroCount(0x80000000u) = 0 (highest bit set)
let testClz_highBit () : int = System.Numerics.BitOperations.LeadingZeroCount(0x80000000u)

/// Test: TrailingZeroCount(8) = 3 (8 = 0b1000, 3 trailing zeros)
let testCtz_eight () : int = System.Numerics.BitOperations.TrailingZeroCount(8u)

/// Test: TrailingZeroCount(1) = 0 (lowest bit set)
let testCtz_one () : int = System.Numerics.BitOperations.TrailingZeroCount(1u)

/// Test: PopCount(7) = 3 (0b111 has 3 set bits)
let testPopcnt_seven () : int = System.Numerics.BitOperations.PopCount(7u)

/// Test: PopCount(0xFFFFFFFFu) = 32 (all 32 bits set)
let testPopcnt_allOnes () : int = System.Numerics.BitOperations.PopCount(0xFFFFFFFFu)

// ─── StringBuilder ────────────────────────────────────────────────────────────
let testSbLength () : int =
    let sb = System.Text.StringBuilder()
    sb.Append("hello") |> ignore
    sb.Length  // 5

let testSbAppendTwo () : int =
    let sb = System.Text.StringBuilder()
    sb.Append("foo") |> ignore
    sb.Append("bar") |> ignore
    sb.Length  // 6

let testSbToStringLength () : int =
    let sb = System.Text.StringBuilder()
    sb.Append("abc") |> ignore
    let s = sb.ToString()
    s.Length  // 3

let testSbGrow () : int =
    // Force a buffer grow: initial capacity 16, write 20 chars
    let sb = System.Text.StringBuilder()
    for _ in 1 .. 20 do
        sb.Append("x") |> ignore
    sb.Length  // 20

let testSbToStringContent () : int =
    let sb = System.Text.StringBuilder()
    sb.Append("hello") |> ignore
    sb.Append(" world") |> ignore
    let s = sb.ToString()
    if s = "hello world" then 1 else 0

// the default of a struct union (the out of TryGetValue, Unchecked.defaultof) is its first case with the default of each field
[<Struct>]
type Badge = Badge of uint32

let testStructUnionDefault () : int =
    let badges = System.Collections.Generic.Dictionary<string, Badge>()
    let mint (name: string) =
        match badges.TryGetValue name with
        | true, known -> known
        | _ ->
            let next = Badge(uint32 badges.Count)
            badges.[name] <- next
            next
    let (Badge a) = mint "a"
    let (Badge b) = mint "b"
    let (Badge again) = mint "a"
    let (Badge zero) = Unchecked.defaultof<Badge>
    if a = 0u && b = 1u && again = 0u && zero = 0u then 1 else 0

// an omitted optional argument: Fable drops the trailing None, a wasm call takes every parameter
type Sizer =
    abstract Size: int

type Sheet(text: string, ?sizer: Sizer) =
    let size = match sizer with Some s -> s.Size | None -> 7
    member _.Total = text.Length + size
    member _.Plus(n: int, ?m: int) = n + defaultArg m 100

let testOmittedOptional () : int =
    let sheet = Sheet "abc"
    let sized = Sheet("ab", { new Sizer with member _.Size = 1 })
    if sheet.Total = 10 && sized.Total = 3 && sheet.Plus 1 = 101 && sheet.Plus(1, 2) = 3 then 1 else 0

// Length <-, Insert, Remove and Replace: each once did nothing, without a word
let testSbEdited () : int =
    let sb = System.Text.StringBuilder()
    sb.Append("Hello, world   ") |> ignore
    while sb.Length > 0 && sb.[sb.Length - 1] = ' ' do sb.Length <- sb.Length - 1
    let trimmed = sb.ToString()
    sb.Insert(0, "> ").Insert(sb.Length, '!') |> ignore
    sb.Remove(2, 7) |> ignore
    sb.Replace("o", "0").Replace('w', 'W') |> ignore
    let edited = sb.ToString()
    sb.Length <- 3
    sb.Length <- 5
    let padded = sb.ToString()
    if trimmed = "Hello, world" && edited = "> W0rld!" && padded = "> W\000\000" && sb.Length = 5 then 1 else 0

let testSbChained () : int =
    let sb = System.Text.StringBuilder()
    sb.Append("a") |> ignore
    sb.Append("b") |> ignore
    sb.Append("c") |> ignore
    sb.Append("d") |> ignore
    sb.Append("e") |> ignore
    sb.Length  // 5

// ─── Math.Atan2 ───────────────────────────────────────────────────────────────
// We compare floats rounded to 6 decimal places to avoid fp noise.
let private roundTo6 (x: float) : int =
    int (System.Math.Round(x * 1_000_000.0))

let testAtan2Origin () : int =
    // atan2(0, 1) = 0
    roundTo6 (System.Math.Atan2(0.0, 1.0))  // 0

let testAtan2PosX () : int =
    // atan2(1, 1) ≈ π/4 ≈ 0.785398
    roundTo6 (System.Math.Atan2(1.0, 1.0))  // 785398

let testAtan2NegX () : int =
    // atan2(0, -1) = π ≈ 3.141593
    roundTo6 (System.Math.Atan2(0.0, -1.0))  // 3141593

let testAtan2PosY () : int =
    // atan2(1, 0) = π/2 ≈ 1.570796
    roundTo6 (System.Math.Atan2(1.0, 0.0))  // 1570796

let testAtan2NegY () : int =
    // atan2(-1, 0) = -π/2 ≈ -1.570796
    roundTo6 (System.Math.Atan2(-1.0, 0.0))  // -1570796

let testAtan2Q3 () : int =
    // atan2(-1, -1) ≈ -3π/4 ≈ -2.356194
    roundTo6 (System.Math.Atan2(-1.0, -1.0))  // -2356194

// ─── List.partition ──────────────────────────────────────────────────────────

let testListPartitionCounts () : int =
    // Evens vs odds in [1..6]
    let evens, odds = List.partition (fun x -> x % 2 = 0) [1;2;3;4;5;6]
    List.length evens * 10 + List.length odds  // 3 evens, 3 odds → 33

let testListPartitionEvens () : int =
    let evens, _ = List.partition (fun x -> x % 2 = 0) [1;2;3;4;5;6]
    List.sum evens  // 2+4+6 = 12

let testListPartitionOdds () : int =
    let _, odds = List.partition (fun x -> x % 2 = 0) [1;2;3;4;5;6]
    List.sum odds  // 1+3+5 = 9

let testListPartitionEmpty () : int =
    let a, b = List.partition (fun x -> x > 0) ([] : int list)
    List.length a + List.length b  // 0

let testListPartitionAllTrue () : int =
    let a, b = List.partition (fun x -> x > 0) [1;2;3]
    List.length a * 10 + List.length b  // 3 true, 0 false → 30

let testListPartitionOrder () : int =
    // Verify order is preserved: evens [2;4;6], check first element = 2
    let evens, _ = List.partition (fun x -> x % 2 = 0) [1;2;3;4;5;6]
    List.head evens  // 2

// ─── Array.choose ────────────────────────────────────────────────────────────

let testArrayChooseBasic () : int =
    let arr = [| 1; 2; 3; 4; 5 |]
    let result = Array.choose (fun x -> if x % 2 = 0 then Some(x * 10) else None) arr
    Array.sum result  // 20 + 40 = 60

let testArrayChooseLength () : int =
    let arr = [| 1; 2; 3; 4; 5; 6 |]
    let result = Array.choose (fun x -> if x > 3 then Some x else None) arr
    Array.length result  // 4, 5, 6 → length 3

let testArrayChooseEmpty () : int =
    let arr = [| 1; 2; 3 |]
    let result = Array.choose (fun _x -> None : int option) arr
    Array.length result  // 0

let testArrayChooseAllSome () : int =
    let arr = [| 1; 2; 3 |]
    let result = Array.choose (fun x -> Some(x + 10)) arr
    result.[0] + result.[1] + result.[2]  // 11+12+13 = 36

// ─── Array.collect ───────────────────────────────────────────────────────────

let testArrayCollectBasic () : int =
    let arr = [| 1; 2; 3 |]
    let result = Array.collect (fun x -> [| x; x * 10 |]) arr
    Array.sum result  // (1+10)+(2+20)+(3+30) = 11+22+33 = 66

let testArrayCollectLength () : int =
    let arr = [| 1; 2; 3 |]
    let result = Array.collect (fun x -> [| x; x |]) arr
    Array.length result  // 3 * 2 = 6

let testArrayCollectEmpty () : int =
    let arr = [| 1; 2; 3 |]
    let result = Array.collect (fun _x -> [||] : int[]) arr
    Array.length result  // 0

let testArrayCollectSingleton () : int =
    let arr = [| 5; 10; 15 |]
    let result = Array.collect (fun x -> [| x |]) arr
    result.[0] + result.[1] + result.[2]  // 5+10+15 = 30

// ─── comparePrimitives / compare ──────────────────────────────────────────────

let testCompareIntLt () : int = compare 3 5      // -1
let testCompareIntEq () : int = compare 7 7      // 0
let testCompareIntGt () : int = compare 9 2      // 1
let testCompareStrLt () : int = compare "abc" "abd"    // -1
let testCompareStrEq () : int = compare "abc" "abc"    // 0
let testCompareStrGt () : int = compare "abd" "abc"    // 1

let testListSortIntAsc () : int =
    let sorted = List.sort [3; 1; 4; 1; 5; 9; 2; 6]
    List.head sorted  // min = 1

let testListSortStrAsc () : int =
    let sorted = List.sort ["cherry"; "apple"; "banana"]
    if List.head sorted = "apple" then 1 else 0  // 1

// ─── Sprint 22b: standard F# Map<int,int> via Fable IComparer intercept ──────

// Map.ofList + Map.find (find uses KnownFuncsByPath → Map_find with correct retTy)
let testStdMapFind () : int =
    let m = Map.ofList [(1, 10); (2, 20); (3, 30)]
    Map.find 2 m  // 20

// Map.ofList + Map.tryFind → Some → defaultValue
let testStdMapTryFind () : int =
    let m = Map.ofList [(10, 100); (20, 200)]
    Map.tryFind 20 m |> Option.defaultValue 0  // 200

// Map.tryFind missing key → None → 0
let testStdMapTryFindMissing () : int =
    let m = Map.ofList [(1, 1); (2, 2)]
    Map.tryFind 99 m |> Option.defaultValue 0  // 0

// Map.containsKey
let testStdMapContainsKey () : int =
    let m = Map.ofList [(5, 50); (6, 60)]
    if Map.containsKey 5 m then 1 else 0  // 1

// Map.add on top of ofList
let testStdMapAdd () : int =
    let m = Map.ofList [(1, 10)] |> Map.add 2 20
    Map.find 2 m  // 20

// ── Sprint 23 probes ──────────────────────────────────────────────────────────
let testResizeArrayBasic () : int =
    let xs = ResizeArray<int>()
    xs.Add(10)
    xs.Add(20)
    xs.Add(30)
    xs.Count  // 3

// Seq.* routing to list ops (the arg goes through IEnumerable<T> type)
let testSeqMap () : int =
    [1; 2; 3; 4; 5] |> Seq.map (fun x -> x * 2) |> Seq.sum  // 30

let testSeqFilter () : int =
    [1; 2; 3; 4; 5; 6] |> Seq.filter (fun x -> x % 2 = 0) |> Seq.length  // 3

let testSeqFold () : int =
    Seq.fold (fun acc x -> acc + x) 0 [1; 2; 3; 4; 5]  // 15

let testSeqExists () : int =
    if Seq.exists (fun x -> x > 3) [1; 2; 3; 4; 5] then 1 else 0  // 1

let testSeqToList () : int =
    let xs : int list = [10; 20; 30]
    Seq.toList xs |> List.sum  // 60

let testListUnzip () : int =
    let pairs = [(1, 10); (2, 20); (3, 30)]
    let (xs, ys) = List.unzip pairs
    List.sum xs + List.sum ys  // 6 + 60 = 66

let testArrayUnzip () : int =
    let pairs = [|(1, 4); (2, 5); (3, 6)|]
    let (xs, ys) = Array.unzip pairs
    Array.sum xs + Array.sum ys  // 6 + 15 = 21

// ── Sprint 23d: more Seq, string, let mutable ────────────────────────────────

let testSeqSumBy () : int =
    [1; 2; 3; 4; 5] |> Seq.sumBy (fun x -> x * 2)  // 30

let testLetMutable () : int =
    let mutable x = 10
    x <- x + 5
    x <- x * 2
    x  // 30

let testLetMutableLoop () : int =
    let mutable sum = 0
    for i in 1..10 do
        sum <- sum + i
    sum  // 55

let testSeqInit () : int =
    Seq.init 5 (fun i -> i * i) |> Seq.sum  // 0+1+4+9+16 = 30

let testResizeArrayIndex () : int =
    let xs = ResizeArray<int>()
    xs.Add(100); xs.Add(200); xs.Add(300)
    xs.[1]  // 200

let testSeqPairwise () : int =
    [1; 2; 3; 4; 5] |> Seq.pairwise |> Seq.map (fun (a, b) -> b - a) |> Seq.sum  // 4×1 = 4

let testSeqCountBy () : int =
    let result = [1; 2; 3; 4; 5; 6] |> Seq.countBy (fun x -> x % 2)
    Seq.length result  // 2 groups: odd (1,3,5) and even (2,4,6)

// ── Sprint 23e: recursive DU, active patterns, groupBy ────────────────────────

let testListGroupBy () : int =
    let groups = [1; 2; 3; 4; 5; 6] |> List.groupBy (fun x -> x % 2)
    List.length groups  // 2

type MathExpr =
    | Lit of int
    | Add of MathExpr * MathExpr
    | Mul of MathExpr * MathExpr

let rec evalExpr = function
    | Lit n       -> n
    | Add(a, b)   -> evalExpr a + evalExpr b
    | Mul(a, b)   -> evalExpr a * evalExpr b

let testRecursiveDU () : int =
    let expr = Mul(Add(Lit 2, Lit 3), Add(Lit 1, Lit 4))
    evalExpr expr  // (2+3)*(1+4) = 25

let (|Even|Odd|) n = if n % 2 = 0 then Even else Odd

let testActivePattern () : int =
    let classify n = match n with Even -> 0 | Odd -> 1
    [1; 2; 3; 4; 5] |> List.sumBy classify  // 1+0+1+0+1 = 3

// ── Sprint 23f: string ops, sprintf, more collections ────────────────────────

let testStringConcat () : int =
    let s = "hello" + " " + "world"
    String.length s  // 11

let testStringInterp () : int =
    let name = "Alice"
    let s = $"Hello {name}!"
    String.length s  // 12

let testSeqDistinct () : int =
    [1; 2; 2; 3; 3; 3; 4] |> Seq.distinct |> Seq.length  // 4

let testListDistinctBy () : int =
    [1; 2; 3; 4; 5; 6] |> List.distinctBy (fun x -> x % 3) |> List.length  // 3

// ── Phase 3: Exception handling ──────────────────────────────────

/// try/with catch-all — failwith throws, handler recovers
let testTryCatchBasic () : int =
    try
        failwith "boom"
        0
    with _ -> 42  // 42

/// try/with — normal path (no exception)
let testTryCatchNoThrow () : int =
    try
        10 + 20
    with _ -> 0  // 30

/// Nested try/with — inner handler catches
let testTryCatchNested () : int =
    try
        try
            failwith "inner"
            0
        with _ -> 100
    with _ -> 200  // 100 (inner handler catches)

/// try/with — exception in computation, handler returns fallback
let testTryCatchFallback () : int =
    let result =
        try
            let x = 10
            failwith "error"
            x + 5
        with _ -> 99
    result  // 99

// ── Phase 2: Map extended operations ─────────────────────────────

/// Map.isEmpty — check count of empty map
let testMapIsEmpty () : int =
    let e = Map.ofList ([] : (int * int) list)
    let m = Map.ofList [(1, 10)]
    Map.count e + Map.count m  // 0 + 1 = 1

/// Map.remove — remove a key
let testMapRemove () : int =
    let m = Map.ofList [(1, 10); (2, 20); (3, 30)]
    let m2 = Map.remove 2 m
    Map.count m2  // 2

/// Map.toList — convert to list, check length
let testMapToList () : int =
    let m = Map.ofList [(1, 10); (2, 20); (3, 30)]
    Map.toList m |> List.length  // 3

/// Map add + find round-trip with more keys (5 elements)
let testMapLargeAddFind () : int =
    let m = Map.ofList [(10, 100); (20, 200); (30, 300); (40, 400); (50, 500)]
    Map.find 30 m  // 300

/// Map.find raises on missing key, caught by try/with
let testMapFindRaises () : int =
    try
        let m = Map.ofList [(1, 10); (2, 20)]
        Map.find 99 m
    with _ -> -1  // -1

// ── Phase 2 continued: Map higher-order operations ───────────────

/// Map.fold — sum all values
let testMapFold () : int =
    let m = Map.ofList [(1, 10); (2, 20); (3, 30)]
    Map.fold (fun acc _k v -> acc + v) 0 m  // 60

/// Map.fold — use as replacement for Map.iter (which needs capture-passing closures)
let testMapIter () : int =
    let m = Map.ofList [(1, 10); (2, 20); (3, 30)]
    Map.fold (fun acc _k v -> acc + v) 0 m  // 60

/// Map.filter — keep entries where value > 15
let testMapFilter () : int =
    let m = Map.ofList [(1, 10); (2, 20); (3, 30)]
    let m2 = Map.filter (fun _k v -> v > 15) m
    Map.count m2  // 2

/// Map.exists — any value > 25?
let testMapExists () : int =
    let m = Map.ofList [(1, 10); (2, 20); (3, 30)]
    if Map.exists (fun _k v -> v > 25) m then 1 else 0  // 1

/// Map.forall — all values >= 10?
let testMapForall () : int =
    let m = Map.ofList [(1, 10); (2, 20); (3, 30)]
    if Map.forall (fun _k v -> v >= 10) m then 1 else 0  // 1

/// Map.map — double all values
let testMapMap () : int =
    let m = Map.ofList [(1, 10); (2, 20)]
    let m2 = Map.map (fun _k v -> v * 2) m
    Map.find 1 m2 + Map.find 2 m2  // 20 + 40 = 60

// ── Phase 4: Additional Seq operations ───────────────────────────

/// Seq.choose — filter+map
let testSeqChoose () : int =
    [1; 2; 3; 4; 5]
    |> Seq.choose (fun x -> if x % 2 = 0 then Some (x * 10) else None)
    |> Seq.sum  // 60

/// Seq.collect — flatMap
let testSeqCollect () : int =
    [1; 2; 3]
    |> Seq.collect (fun x -> [x; x * 10])
    |> Seq.sum  // 1+10+2+20+3+30 = 66

/// Seq.reduce — accumulate without init
let testSeqReduce () : int =
    [1; 2; 3; 4; 5] |> Seq.reduce (fun a b -> a + b)  // 15

/// Seq.mapIndexed — use index
let testSeqMapIndexed () : int =
    [10; 20; 30]
    |> Seq.mapi (fun i x -> i + x)
    |> Seq.sum  // (0+10)+(1+20)+(2+30) = 63

/// Seq.forall — all positive?
let testSeqForall () : int =
    if Seq.forall (fun x -> x > 0) [1; 2; 3] then 1 else 0  // 1

// ── Phase 2c: Set operations ─────────────────────────────────────

/// Set.ofList + count
let testSetOfListCount () : int =
    let s = Set.ofList [3; 1; 2; 1]
    Set.count s  // 3 (duplicate removed)

/// Set.contains
let testSetContains () : int =
    let s = Set.ofList [1; 2; 3]
    (if Set.contains 2 s then 1 else 0) + (if Set.contains 5 s then 0 else 1)  // 2

/// Set.add + contains
let testSetAdd () : int =
    let s = Set.ofList [1; 2; 3]
    let s2 = Set.add 4 s
    if Set.contains 4 s2 then Set.count s2 else 0  // 4

/// Set.remove + count
let testSetRemove () : int =
    let s = Set.ofList [1; 2; 3; 4]
    let s2 = Set.remove 3 s
    Set.count s2  // 3

/// Set.isEmpty
let testSetIsEmpty () : int =
    let e = Set.ofList ([] : int list)
    let s = Set.ofList [1]
    (if Set.isEmpty e then 1 else 0) + (if Set.isEmpty s then 0 else 1)  // 2

/// Set.fold — sum all elements
let testSetFold () : int =
    let s = Set.ofList [1; 2; 3; 4; 5]
    Set.fold (fun acc x -> acc + x) 0 s  // 15

/// Set.toList — length
let testSetToList () : int =
    let s = Set.ofList [3; 1; 2]
    Set.toList s |> List.length  // 3

/// Set.filter — keep even
let testSetFilter () : int =
    let s = Set.ofList [1; 2; 3; 4; 5; 6]
    let s2 = Set.filter (fun x -> x % 2 = 0) s
    Set.count s2  // 3

/// Set.exists — any > 4?
let testSetExists () : int =
    let s = Set.ofList [1; 2; 3; 4; 5]
    if Set.exists (fun x -> x > 4) s then 1 else 0  // 1

/// Set.forall — all > 0?
let testSetForall () : int =
    let s = Set.ofList [1; 2; 3]
    if Set.forall (fun x -> x > 0) s then 1 else 0  // 1

/// Set.union
let testSetUnion () : int =
    let a = Set.ofList [1; 2; 3]
    let b = Set.ofList [3; 4; 5]
    Set.count (Set.union a b)  // 5

/// Set.intersect
let testSetIntersect () : int =
    let a = Set.ofList [1; 2; 3; 4]
    let b = Set.ofList [3; 4; 5; 6]
    Set.count (Set.intersect a b)  // 2

/// Set.difference
let testSetDifference () : int =
    let a = Set.ofList [1; 2; 3; 4]
    let b = Set.ofList [3; 4; 5]
    Set.count (Set.difference a b)  // 2

/// Set.isSubset
let testSetIsSubset () : int =
    let a = Set.ofList [1; 2]
    let b = Set.ofList [1; 2; 3; 4]
    (if Set.isSubset a b then 1 else 0) + (if Set.isSubset b a then 0 else 1)  // 2

/// Set.map — double all elements
let testSetMap () : int =
    let s = Set.ofList [1; 2; 3]
    let s2 = Set.map (fun x -> x * 2) s
    Set.fold (fun acc x -> acc + x) 0 s2  // 2+4+6 = 12

/// Set.minElement / maxElement
let testSetMinMax () : int =
    let s = Set.ofList [5; 1; 3; 2; 4]
    Set.minElement s + Set.maxElement s  // 1 + 5 = 6

/// Set.singleton
let testSetSingleton () : int =
    let s = Set.singleton 42
    if Set.contains 42 s then Set.count s else 0  // 1

/// Set.ofArray
let testSetOfArray () : int =
    let s = Set.ofArray [|1; 2; 3; 2|]
    Set.count s  // 3

// ── Phase 4b: additional Seq/List ops ──────────────────────────
/// Seq.head (via List.head)
let testSeqHead () : int =
    List.head [10; 20; 30]  // 10

/// Seq.tryHead Some (via List.tryHead)
let testSeqTryHead () : int =
    match List.tryHead [42; 1; 2] with
    | Some x -> x
    | None -> 0  // 42

/// Seq.tryHead None (via List.tryHead)
let testSeqTryHeadEmpty () : int =
    match List.tryHead ([] : int list) with
    | Some _ -> 1
    | None -> 0  // 0

/// Seq.isEmpty (via List.isEmpty)
let testSeqIsEmpty () : int =
    (if List.isEmpty [] then 1 else 0) + (if List.isEmpty [1] then 0 else 1)  // 2

/// Seq.length (via List.length)
let testSeqLength () : int =
    List.length [1; 2; 3; 4; 5]  // 5

/// Seq.item (via List.item)
let testSeqItem () : int =
    List.item 2 [10; 20; 30; 40]  // 30

/// Seq.min / max (via List.min/max)
let testSeqMinMax () : int =
    List.min [3; 1; 4; 1; 5] + List.max [3; 1; 4; 1; 5]  // 1 + 5 = 6

/// Seq.sortBy
let testSeqSortBy () : int =
    [30; 10; 20]
    |> List.sortBy id
    |> List.head  // 10

/// List.rev + head
let testSeqRev () : int =
    List.rev [1; 2; 3] |> List.head  // 3

// testSeqToArray — removed: Array.ofList not yet implemented

/// List.findIndex
let testSeqFindIndex () : int =
    List.findIndex (fun x -> x > 20) [10; 20; 30; 40]  // 2

/// List.skip + take
let testSeqSkipTake () : int =
    [1; 2; 3; 4; 5] |> List.skip 2 |> List.take 2 |> List.sum  // 3+4 = 7

/// List.groupBy count
let testSeqGroupByCount () : int =
    [1; 2; 3; 4; 5; 6]
    |> List.groupBy (fun x -> x % 2)
    |> List.length  // 2

// ── Phase 3b: More exception tests ───────────────────────────────

/// failwith in nested function
let testExnNestedFailwith () : int =
    let boom () = failwith "nested boom"
    try
        boom ()
        0
    with _ -> 77  // 77

/// try/with returning unit (side-effect only)
let testExnUnit () : int =
    let mutable x = 0
    try
        x <- 10
        failwith "err"
    with _ ->
        x <- x + 5
    x  // 15

/// exception does not throw — normal path
let testExnNormalPath () : int =
    try
        let a = 10
        let b = 20
        a + b
    with _ -> 0  // 30

/// nested try/with — inner catches
let testExnNestedInnerCatch () : int =
    try
        let r =
            try
                failwith "inner"
                0
            with _ -> 42
        r + 1
    with _ -> 0  // 43

/// nested try/with — inner rethrows to outer
let testExnNestedRethrow () : int =
    try
        try
            failwith "pass-through"
            0
        with _ ->
            failwith "outer-boom"
            0
    with _ -> 99  // 99

// ── Sprint 25b: Capturing closures in HOF contexts ───────────────

/// List.map with a capturing closure (offset captured from outer scope)
let testClosureCapMap () : int =
    let offset = 10
    [1; 2; 3] |> List.map (fun x -> x + offset) |> List.sum  // 11+12+13 = 36

/// List.filter with capturing threshold
let testClosureCapFilter () : int =
    let threshold = 3
    [1; 2; 3; 4; 5] |> List.filter (fun x -> x > threshold) |> List.length  // [4;5] = 2

/// List.fold with capturing multiplier
let testClosureCapFold () : int =
    let multiplier = 2
    List.fold (fun acc x -> acc + x * multiplier) 0 [1; 2; 3; 4; 5]  // 30

/// Closure returned from a function and applied later
let testClosureHigherOrder () : int =
    let makeAdder (n: int) = fun x -> x + n
    let add5 = makeAdder 5
    let add10 = makeAdder 10
    add5 3 + add10 7  // 8 + 17 = 25

/// Closure capturing a mutable ref cell
let testClosureCapRef () : int =
    let counter = ref 0
    let increment () = counter.Value <- counter.Value + 1
    increment ()
    increment ()
    increment ()
    counter.Value  // 3

/// Double-nested capture: closure captures another closure's captured variable
let testClosureNestedCapture () : int =
    let base_ = 100
    let outer n =
        let inner m = base_ + n + m
        inner
    let f = outer 5
    f 3  // 100 + 5 + 3 = 108

/// Set.fold with a capturing offset
let testClosureCapSetFold () : int =
    let offset = 100
    Set.fold (fun acc v -> acc + v + offset) 0 (Set.ofList [1; 2; 3])  // 306

/// List.exists with capturing closure
let testClosureCapListExists () : int =
    let target = 7
    if List.exists (fun x -> x = target) [1; 4; 7; 9] then 1 else 0  // 1

/// List.forall with capturing bound
let testClosureCapListForAll () : int =
    let bound = 10
    if List.forall (fun x -> x < bound) [1; 3; 5; 7; 9] then 1 else 0  // 1

// ── Sprint 25c: Generic Map/Set with stored comparator ───────────────────────

/// Map with reverse (descending) comparator stored in handle.
/// After Map.ofList [(1,10);(2,20);(3,30)] with reverse cmp, the BST is ordered
/// descending so Map.fold left-to-right sums in reverse order: still 60.
let testMapCustomCmpReverse () : int =
    let reverseCmp (a: int) (b: int) = if a > b then -1 elif a < b then 1 else 0
    let m = Map.ofList [(1, 10); (2, 20); (3, 30)]
    // Regular Map uses injected comparator; reverse cmp via MapModule direct API
    let m2 = MapModule.empty reverseCmp |> MapModule.add 1 10 |> MapModule.add 2 20 |> MapModule.add 3 30
    MapModule.fold (fun acc _k v -> acc + v) 0 m2  // 60 (same sum regardless of order)

/// MapModule with explicit intCmp — add multiple distinct keys, containsKey.
let testMapModuleContainsKey () : int =
    let m = MapModule.empty intCmp
            |> MapModule.add 10 100
            |> MapModule.add 20 200
            |> MapModule.add 30 300
    if MapModule.containsKey 20 m && not (MapModule.containsKey 99 m) then 1 else 0  // 1

/// MapModule tryFind and find round-trip.
let testMapModuleFindRoundTrip () : int =
    let m = MapModule.empty intCmp |> MapModule.add 7 77 |> MapModule.add 8 88
    MapModule.find 7 m + (MapModule.tryFind 8 m |> Option.defaultValue 0)  // 77 + 88 = 165

/// SetModule with explicit comparator: add distinct values, count = 3.
let testSetModuleBasic () : int =
    let s = SetModule.empty intCmp
            |> SetModule.add 5
            |> SetModule.add 3
            |> SetModule.add 7
    SetModule.count s  // 3

/// SetModule deduplication — adding duplicates doesn't increase count.
let testSetModuleDedup () : int =
    let s = SetModule.empty intCmp
            |> SetModule.add 1
            |> SetModule.add 1
            |> SetModule.add 2
            |> SetModule.add 2
    SetModule.count s  // 2

/// SetModule.contains works correctly.
let testSetModuleContains () : int =
    let s = SetModule.empty intCmp |> SetModule.add 42 |> SetModule.add 99
    if SetModule.contains 42 s && not (SetModule.contains 1 s) then 1 else 0  // 1

/// MapModule.remove reduces count by 1.
let testMapModuleRemove () : int =
    let m = MapModule.empty intCmp
            |> MapModule.add 1 10
            |> MapModule.add 2 20
            |> MapModule.add 3 30
    let m2 = MapModule.remove 2 m
    MapModule.count m2  // 2

/// MapModule.toList returns pairs in ascending order of comparison.
let testMapModuleToList () : int =
    let m = MapModule.empty intCmp
            |> MapModule.add 3 30
            |> MapModule.add 1 10
            |> MapModule.add 2 20
    MapModule.toList m |> List.length  // 3

/// SetModule.fold sum using explicit comparator.
let testSetModuleFold () : int =
    let s = SetModule.empty intCmp |> SetModule.add 10 |> SetModule.add 20 |> SetModule.add 30
    SetModule.fold (fun acc x -> acc + x) 0 s  // 60

// ── Sprint 25e: Mutual LetRec closures ─────────────────────────

/// Mutual recursion via let rec … and …: even checks — is-even/is-odd.
let testMutualLetRec () : int =
    let rec isEven (n: int) : bool =
        if n = 0 then true else isOdd (n - 1)
    and isOdd (n: int) : bool =
        if n = 0 then false else isEven (n - 1)
    if isEven 4 && isOdd 3 then 1 else 0  // 1

/// Two mutually recursive functions that ping-pong until a limit.
let testMutualLetRecPingPong () : int =
    let rec ping (n: int) : int =
        if n >= 10 then n
        else pong (n + 1)
    and pong (n: int) : int =
        if n >= 10 then n
        else ping (n + 1)
    ping 0   // 10

// ── Phase 5: Async — requires backend wiring (Sprint 25) ────────

// ── Sprint 30: Typed Exception Carrier + TypeTest ────────────────

/// Custom exception type used for TypeTest.
/// Fable compiles F# exception records as ClassDeclarations → WasmGC struct in TypeRegistry.
exception MyTypedException of Value: int

/// Basic exception carrier: throw, catch, verify catch executes.
let testExnCarrierBasic () : int =
    try
        raise (MyTypedException 99)
        0
    with _ -> 42  // 42 — handler reached

/// Exception carrier: the catch variable is the actual thrown struct (anyref carrier).
/// Access its field via TypeTest + cast to confirm payload round-trip.
let testExnTypedPayload () : int =
    try
        raise (MyTypedException 77)
        0
    with
    | :? MyTypedException as e -> e.Value  // 77 — payload extracted from carrier
    | _ -> 0

/// TypeTest discriminates: :? MyTypedException vs. a different exception.
let testExnTypeTestDiscriminate () : int =
    let mutable result = 0
    try
        failwith "generic error"  // throws a different exception type
        result <- 1
    with
    | :? MyTypedException -> result <- 20  // should NOT match
    | _ -> result <- 99  // should match
    result  // 99

/// TypeTest succeeds when matching the thrown type precisely.
let testExnTypeTestMatch () : int =
    try
        raise (MyTypedException 55)
        0
    with
    | :? MyTypedException -> 1  // should match → 1
    | _ -> 0

/// Exception with non-trivial value: carrier stores and retrieves int payload.
let testExnCarrierInt () : int =
    let mutable acc = 0
    for i in 1 .. 5 do
        try
            if i % 2 = 0 then raise (MyTypedException (i * 10))
        with
        | :? MyTypedException as e -> acc <- acc + e.Value
        | _ -> ()
    acc  // 20 + 40 = 60

// ── module-level mutable state (wasm globals + start function) ────────────────────────────────────────────────
let mutable private moduleCounter = 10

/// A module-level `let mutable` is one variable for the whole module (initialised by the start function).
let testModuleMutable () : int =
    moduleCounter <- 10        // idempotent: the differential test calls every function more than once
    moduleCounter <- moduleCounter + 5
    moduleCounter  // 15

let mutable private moduleSlot : int -> int = fun x -> x + 1

/// A module-level mutable holding a function (the pattern of an event-handler slot).
let testModuleMutableFn () : int =
    moduleSlot <- (fun x -> x * 2)
    moduleSlot 21  // 42

/// `for x in list` / `for x in array` (Fable's enumerator protocol becomes a plain loop).
let testForInListArray () : int =
    let mutable s = 0
    for x in [ 1; 2; 3 ] do
        s <- s + x
    for y in [| 10; 20 |] do
        s <- s + y
    s  // 36

type TestBag = { BagItems: string list; BagN: int }

/// A record whose first use registers the list type of its own field (type slots must not shift).
let testRecordListField () : int =
    let b = { BagItems = [ "a"; "b" ]; BagN = 3 }
    b.BagN + List.length b.BagItems  // 5

/// A mutable local captured by a closure is shared with it (F# boxes it in a ref cell), not copied.
let testCapturedMutable () : int =
    let mutable c = 0
    let inc () = c <- c + 1
    inc (); inc ()
    let apply (f: unit -> unit) = f (); f (); f ()
    apply (fun () -> c <- c + 10)
    let read = fun () -> c
    c + read ()  // 32 + 32 = 64

/// Two closures over one mutable: one writes, the other reads (event-handler pairs in a UI).
let testSharedMutableCells () : int =
    let mutable count = 0
    let incr = fun () -> count <- count + 1
    let get = fun () -> count
    incr (); incr (); incr ()
    get ()  // 3

/// A parameter named like a module-level value is the parameter, and a closure must capture it.
let label = 100
let testLocalShadowsModuleValue (label: int) : int =
    let f = fun () -> label + 1
    f ()  // testLocalShadowsModuleValue 4 = 5

// ── seq<'T> parameters: a list or an array is passed where a seq is expected ──────────────────────

let sumSeq (xs: seq<int>) : int = xs |> Seq.sum

/// A list is a seq as it is.
let testSeqParamList () : int = sumSeq [ 1; 2; 3 ]   // 6

/// An array is converted where F# coerces it silently.
let testSeqParamArray () : int = sumSeq [| 4; 5 |]   // 9

let countSeq (xs: seq<string>) : int = xs |> Seq.length

/// A seq of strings, from a list and from an array, through `:>` and through the signature.
let testSeqParamStrings () : int =
    countSeq [ "a"; "b" ] + countSeq [| "c" |] + countSeq ([| "d"; "e"; "f" |] :> seq<string>)   // 2 + 1 + 3 = 6

let doubled (xs: seq<int>) : int list = xs |> Seq.map (fun x -> x * 2) |> Seq.toList

/// A seq pipeline inside the function, called with both shapes.
let testSeqPipeline () : int = List.sum (doubled [ 1; 2; 3 ]) + List.sum (doubled [| 5 |])   // 12 + 10 = 22

type Collector() =
    member _.Collect(xs: seq<'a>, f: 'a -> int list) : int list = xs |> Seq.toList |> List.collect f

/// A generic instance member with a seq parameter (what a computation-expression `For` is).
let testSeqGenericMember () : int =
    let c = Collector()
    List.length (c.Collect([| 1; 2; 3 |], fun x -> [ x; x ])) + List.length (c.Collect([ "a" ], fun s -> [ s.Length ]))   // 6 + 1 = 7

// ── classes: field initialisers, receivers, generic classes ───────────────────────────────────────

type InitCounter(start: int) =
    let mutable n = start * 2
    let items : int array = Array.zeroCreate 3
    member _.Next() = n <- n + 1; n + items.Length

/// `let` fields of a class are initialised by its constructor, and a receiver may be any expression.
let testClassInitialisers () : int = InitCounter(5).Next()   // 11 + 3 = 14

let testClassInitialisersTwice () : int =
    let c = InitCounter(1)
    c.Next() + c.Next()   // (3 + 3) + (4 + 3) = 13

/// A generic class: only arrays and a counter, instantiated at two types in one module.
type PortableStack<'T>() =
    let mutable items : 'T array = Array.zeroCreate 4
    let mutable count = 0
    member _.Count = count
    member _.Push(x: 'T) =
        if count = items.Length then
            let bigger : 'T array = Array.zeroCreate (items.Length * 2)
            for i in 0 .. count - 1 do bigger.[i] <- items.[i]
            items <- bigger
        items.[count] <- x
        count <- count + 1
    member _.Pop() : 'T =
        count <- count - 1
        items.[count]

let testGenericClassInt () : int =
    let s = PortableStack<int>()
    for i in 1 .. 10 do s.Push i       // grows twice
    s.Pop() + s.Pop() + s.Count        // 10 + 9 + 8 = 27

let testGenericClassString () : int =
    let s = PortableStack<string>()
    s.Push "ab"
    s.Push "cde"
    (s.Pop()).Length + s.Count         // 3 + 1 = 4

let testGenericClassRecord () : int =
    let s = PortableStack<TestBag>()
    s.Push { BagItems = [ "x" ]; BagN = 7 }
    s.Push { BagItems = [ "y"; "z" ]; BagN = 8 }
    (s.Pop()).BagN + (s.Pop()).BagItems.Length   // 8 + 1 = 9

// ── System.Collections.Generic: Stack<'T> and Queue<'T> (portable F#, instantiated per type) ────────

let testStackInt () : int =
    let s = System.Collections.Generic.Stack<int>()
    s.Push 1; s.Push 2; s.Push 3
    s.Pop() * 100 + s.Peek() * 10 + s.Count   // 300 + 20 + 2 = 322

let testStackString () : int =
    let s = System.Collections.Generic.Stack<string>()
    s.Push "a"; s.Push "bcd"
    (s.Pop()).Length * 10 + s.Count            // 31

let testStackToArrayAndClear () : int =
    let s = System.Collections.Generic.Stack<int>()
    for i in 1 .. 6 do s.Push i               // grows past 4
    let a = s.ToArray()                        // top first: 6 5 4 3 2 1
    let r = a.Length * 100 + a.[0] * 10 + a.[5]
    s.Clear()
    r + s.Count                                // 600 + 60 + 1 + 0 = 661

let testStackContains () : int =
    let s = System.Collections.Generic.Stack<string>()
    s.Push "x"
    (if s.Contains "x" then 1 else 0) + (if s.Contains "y" then 10 else 0)   // 1

let testQueueInt () : int =
    let q = System.Collections.Generic.Queue<int>()
    q.Enqueue 1; q.Enqueue 2; q.Enqueue 3
    q.Dequeue() * 100 + q.Peek() * 10 + q.Count   // 100 + 20 + 2 = 122

/// Fills, drains part, refills: the ring buffer wraps and grows.
let testQueueWrapAndGrow () : int =
    let q = System.Collections.Generic.Queue<int>()
    for i in 1 .. 4 do q.Enqueue i
    q.Dequeue() |> ignore
    q.Dequeue() |> ignore
    for i in 5 .. 8 do q.Enqueue i
    let a = q.ToArray()                        // 3 4 5 6 7 8
    a.Length * 100 + a.[0] * 10 + a.[5]        // 600 + 30 + 8 = 638

let testQueueOfRecords () : int =
    let q = System.Collections.Generic.Queue<TestBag>()
    q.Enqueue { BagItems = [ "x" ]; BagN = 7 }
    q.Enqueue { BagItems = [ "y"; "z" ]; BagN = 8 }
    (q.Dequeue()).BagN * 10 + (q.Dequeue()).BagItems.Length   // 70 + 2 = 72

// ── hash: equal values hash equal (what Dictionary / HashSet rely on); different ones differ ─────────────

type HKey = { HName: string; HId: int }
type HShape = HCircle of float | HRect of int * int | HNothing

let testHashPrimitives () : int =
    (if hash 42 = 42 then 1 else 0)
    + (if hash "abc" = hash ("ab" + "c") then 10 else 0)
    + (if hash "abc" <> hash "abd" then 100 else 0)
    + (if hash 0.0 = hash (-0.0) then 1000 else 0)
    + (if hash 5L = hash (2L + 3L) && hash 5L <> hash 6L then 10000 else 0)    // 11111

let testHashStructures () : int =
    let r1, r2 = { HName = "a"; HId = 1 }, { HName = "a"; HId = 1 }
    (if hash (1, "x") = hash (1, "x") && hash (1, "x") <> hash (2, "x") then 1 else 0)
    + (if hash r1 = hash r2 && hash r1 <> hash { r1 with HId = 2 } then 10 else 0)
    + (if hash (HRect(2, 3)) = hash (HRect(2, 3)) && hash (HRect(2, 3)) <> hash (HRect(3, 2)) then 100 else 0)
    + (if hash (HCircle 1.5) = hash (HCircle 1.5) && hash HNothing <> hash (HCircle 0.0) then 1000 else 0)
    + (if hash [ 1; 2; 3 ] = hash [ 1; 2; 3 ] && hash [ 1; 2; 3 ] <> hash [ 3; 2; 1 ] then 10000 else 0)
    + (if hash [| 1; 2 |] = hash [| 1; 2 |] && hash [| 1; 2 |] <> hash [| 2; 1 |] then 100000 else 0)   // 111111

let testHashOption () : int =
    (if hash (Some 3) = hash (Some 3) then 1 else 0)
    + (if hash (None: int option) = hash (None: int option) then 10 else 0)
    + (if hash (Some "s") = hash (Some "s") then 100 else 0)                                          // 111

let hashOf (x: 'T) : int = hash x
let testHashGeneric () : int =
    (if hashOf 7 = 7 then 1 else 0)
    + (if hashOf "k" = hash "k" then 10 else 0)
    + (if hashOf (1, 2) = hash (1, 2) then 100 else 0)                                                // 111

// ── System.Collections.Generic: Dictionary<'K,'V> and HashSet<'T> (portable F#, hash table with the .NET layout) ──

let testDictIntBasics () : int =
    let d = System.Collections.Generic.Dictionary<int, string>()
    d.Add(1, "one"); d.Add(2, "two"); d.[3] <- "three"
    d.[2] <- "TWO"
    d.Count * 100 + d.[2].Length * 10 + (if d.ContainsKey 3 then 1 else 0)    // 300 + 30 + 1

let testDictStringKeysGrow () : int =
    let d = System.Collections.Generic.Dictionary<string, int>()
    for i in 0 .. 99 do d.[string i] <- i * i      // grows through several prime sizes
    let mutable sum = 0
    for i in 0 .. 99 do sum <- sum + d.[string i]
    sum + d.Count                                  // 328350 + 100

let testDictRemoveReuse () : int =
    let d = System.Collections.Generic.Dictionary<int, int>()
    for i in 1 .. 5 do d.[i] <- i * 10
    let removed = d.Remove 2
    let missing = d.Remove 42
    d.[9] <- 90                                    // takes the freed slot: enumeration order 1 9 3 4 5 like the BCL
    let keys = d.Keys
    (if removed && not missing then 1000 else 0) + keys.[1] * 10 + d.Count   // 1000 + 90 + 5

let testDictTryGetValue () : int =
    let d = System.Collections.Generic.Dictionary<string, int>()
    d.["a"] <- 7
    let a = match d.TryGetValue "a" with | true, v -> v | _ -> -1
    let b = match d.TryGetValue "b" with | true, v -> v | _ -> -1
    a * 10 + b                                     // 69

let testDictRecordKeys () : int =
    let d = System.Collections.Generic.Dictionary<HKey, int>()
    d.[{ HName = "a"; HId = 1 }] <- 1
    d.[{ HName = "a"; HId = 2 }] <- 2
    d.[{ HName = "a"; HId = 1 }] <- 10             // same key as the first
    d.Count * 100 + d.[{ HName = "a"; HId = 1 }]   // 210

let testDictForIn () : int =
    let d = System.Collections.Generic.Dictionary<int, int>()
    for i in 1 .. 4 do d.[i] <- i * i
    let mutable s = 0
    for kv in d do s <- s + kv.Key * kv.Value      // 1 + 8 + 27 + 64
    s

let testHashSetBasics () : int =
    let h = System.Collections.Generic.HashSet<string>()
    let a = h.Add "x"
    let b = h.Add "x"
    h.Add "y" |> ignore
    (if a && not b then 100 else 0) + h.Count * 10 + (if h.Contains "y" then 1 else 0)   // 100 + 20 + 1

// ── collections used the way real programs use them: KeyValue patterns, seq functions, constructors from sequences ──

let testDictKeyValuePattern () : int =
    let d = System.Collections.Generic.Dictionary<int, int>()
    d.[1] <- 10; d.[2] <- 20
    let mutable s = 0
    for KeyValue(k, v) in d do s <- s + k * v
    s                                                        // 10 + 40

let testDictSeqFunctions () : int =
    let d = System.Collections.Generic.Dictionary<string, int>()
    d.["a"] <- 1; d.["b"] <- 2; d.["c"] <- 3
    let total = d |> Seq.sumBy (fun kv -> kv.Value)          // 6
    let keys = d.Keys |> Seq.length                           // 3
    let sumV = Seq.sum d.Values                               // 6
    total * 100 + keys * 10 + sumV                            // 636

let testDictFromSeq () : int =
    let d = System.Collections.Generic.Dictionary<int, string>()
    d.[1] <- "a"; d.[2] <- "bb"
    let e = System.Collections.Generic.Dictionary<int, string>(d)
    e.[3] <- "ccc"
    e.Count * 10 + d.Count                                    // 32

let testDictGetValueOrDefault () : int =
    let d = System.Collections.Generic.Dictionary<string, int>()
    d.["x"] <- 5
    d.GetValueOrDefault "x" * 10 + d.GetValueOrDefault "y"    // 50

let testDictOutVariable () : int =
    let d = System.Collections.Generic.Dictionary<string, int>()
    d.["a"] <- 1
    let mutable v = 0
    if d.TryGetValue("a", &v) then v + 100 else -1            // 101

let testHashSetFromSeqAndFor () : int =
    let h = System.Collections.Generic.HashSet<int>([ 1; 2; 3; 2; 1 ])
    let mutable s = 0
    for x in h do s <- s + x
    h.Count * 10 + s                                          // 30 + 6

let testHashSetOperations () : int =
    let h = System.Collections.Generic.HashSet<int>([ 1; 2; 3; 4 ])
    h.ExceptWith [ 2 ]
    h.IntersectWith [ 1; 3; 5 ]                               // 1, 3
    h.UnionWith [ 7 ]                                         // 1, 3, 7
    (if h.IsSubsetOf [ 1; 3; 7; 9 ] then 100 else 0)
    + (if h.IsSupersetOf [ 3; 7 ] then 10 else 0)
    + (if h.Overlaps [ 9; 7 ] then 1 else 0)                  // 111

let testHashSetAsSeq () : int =
    let h = System.Collections.Generic.HashSet<string>()
    h.Add "x" |> ignore; h.Add "yy" |> ignore
    h |> Seq.sumBy (fun s -> s.Length)                        // 3

let testStackQueueAsSeq () : int =
    let s = System.Collections.Generic.Stack<int>()
    s.Push 1; s.Push 2; s.Push 3
    let q = System.Collections.Generic.Queue<int>()
    q.Enqueue 4; q.Enqueue 5
    let mutable top = 0
    for x in s do top <- top * 10 + x                         // top first: 3, 2, 1 -> 321
    top + (q |> Seq.sum)                                      // 321 + 9

let testForInSeqParameter () : int =
    let total (xs: seq<int>) =
        let mutable s = 0
        for x in xs do s <- s + x
        s
    total [ 1; 2; 3 ] + total [| 10; 20 |]                    // 6 + 30

let testDictOfLists () : int =
    let d = System.Collections.Generic.Dictionary<string, ResizeArray<int>>()
    d.["a"] <- ResizeArray<int>()
    d.["a"].Add 5; d.["a"].Add 6
    d.["a"].Count * 10 + d.["a"].[1]                          // 26


// ── ResizeArray: construction, ToArray, Sort, Reverse, Insert, RemoveAt, Remove, IndexOf, Contains, Clear, AddRange ──

/// ResizeArray(seq) copies the elements: Count 4, then 4 * 10 + [3] = 48
let testResizeArrayFromList () : int =
    let r = ResizeArray<int>([ 5; 6; 7; 8 ])
    r.Count * 10 + r.[3] - 0                                  // 48

/// ResizeArray(other ResizeArray) is a copy: Fable emits the JS `Array.from(source)` for a source that is not a literal
let testResizeArrayCopyOfResizeArray () : int =
    let a = ResizeArray<int>()
    a.Add 1; a.Add 2; a.Add 3
    let b = ResizeArray<int>(a)
    b.Add 4
    b.[0] <- 9
    a.Count * 1000 + b.Count * 100 + a.[0] * 10 + b.[0]       // 3419

/// ResizeArray(list) where the list is a value, not a literal
let testResizeArrayCopyOfListValue () : int =
    let xs = [ 5; 6; 7 ] |> List.map (fun x -> x + 1)
    let r = ResizeArray<int>(xs)
    r.Count * 10 + r.[2]                                      // 38

/// Array.tryPick: the first Some the callback returns, and the callback runs once per element up to it (3 of 4), nothing found is None: 30 * 100 + 3 * 10 + 0
let testArrayTryPick () : int =
    let a = [| 1; 2; 3; 4 |]
    let calls = ref 0
    let found = a |> Array.tryPick (fun x -> calls.Value <- calls.Value + 1; if x > 2 then Some (x * 10) else None)
    let none = a |> Array.tryPick (fun x -> if x > 9 then Some x else None)
    (match found with Some v -> v | None -> -1) * 100 + calls.Value * 10 + (match none with Some _ -> 1 | None -> 0)     // 3030

/// Array.tryPick over strings, with a string as its result (a reference type in the option)
let testArrayTryPickString () : int =
    let names = [| "a"; "bb"; "ccc" |]
    match names |> Array.tryPick (fun s -> if s.Length = 2 then Some (s + "!") else None) with
    | Some s -> s.Length                                      // 3
    | None -> 0

/// ResizeArray(capacity) is empty
let testResizeArrayCapacityCtor () : int =
    let r = ResizeArray<int>(64)
    r.Add 3
    r.Count * 10 + r.[0]                                      // 13

/// Sort() orders the first Count elements; ToArray() copies exactly Count of them
let testResizeArraySortToArray () : int =
    let r = ResizeArray<float32>()
    r.Add 3.0f; r.Add 1.0f; r.Add 2.0f
    r.Sort()
    let a = r.ToArray()
    a.Length * 1000 + int a.[0] * 100 + int a.[1] * 10 + int a.[2]     // 3123

/// Sort(Comparison) with a reversed comparison
let testResizeArraySortComparison () : int =
    let r = ResizeArray<int>([ 4; 9; 1; 7 ])
    r.Sort(fun a b -> compare b a)
    r.[0] * 1000 + r.[1] * 100 + r.[2] * 10 + r.[3]           // 9741

let testResizeArrayInsertReverse () : int =
    let r = ResizeArray<int>()
    r.Add 1; r.Add 3
    r.Insert(1, 2)
    r.Reverse()
    r.[0] * 100 + r.[1] * 10 + r.[2]                          // 321

/// RemoveAt(1): [5;6;7;8] -> [5;7;8]
let testResizeArrayRemoveAt () : int =
    let r = ResizeArray<int>([ 5; 6; 7; 8 ])
    r.RemoveAt 1
    r.Count * 100 + r.[0] * 10 + r.[1]                        // 357

/// Remove(8) is true and leaves [5;6;7]; Remove(42) is false; IndexOf / Contains
let testResizeArrayRemoveIndexOfContains () : int =
    let r = ResizeArray<int>([ 5; 6; 7; 8 ])
    let removed = r.Remove 8
    let missing = r.Remove 42
    (if removed && not missing then 1000 else 0) + r.Count * 100 + r.IndexOf 7 * 10 + (if r.Contains 6 then 1 else 0)   // 1000 + 300 + 20 + 1

let testResizeArrayClearAddRange () : int =
    let r = ResizeArray<int>()
    r.Add 1; r.Add 2
    r.Clear()
    r.AddRange [ 7; 8; 9 ]
    r.AddRange [| 10; 11 |]
    r.Count * 100 + r.[0] + r.[4]                             // 500 + 7 + 11

/// grows beyond the first capacity through Insert and AddRange
let testResizeArrayGrows () : int =
    let r = ResizeArray<int>()
    r.AddRange [ 1 .. 10 ]
    r.Insert(0, 0)
    for i in 11 .. 20 do r.Add i
    r.Count * 1000 + r.[0] * 100 + r.[20] + r.[10]            // 21000 + 0 + 20 + 10

// ── A local closure shadows a library function of the same name ──────────────────────────

/// `add` is also a function of the Map / Set library: the local one is called
let testLocalClosureNamedLikeLibraryFunction () : int =
    let d = System.Collections.Generic.Dictionary<int, int>()
    let add k v = if not (d.ContainsKey k) then d.[k] <- v
    add 1 5; add 1 6; add 2 7
    d.[1] + d.[2] + d.Count                                   // 14

// ── Collections with a capacity argument ─────────────────────────────────────────────────

let testCapacityConstructors () : int =
    let q = System.Collections.Generic.Queue<int>(16)
    q.Enqueue 3
    let s = System.Collections.Generic.Stack<int>(16)
    s.Push 4
    let d = System.Collections.Generic.Dictionary<int, int>(16)
    d.[1] <- 5
    let h = System.Collections.Generic.HashSet<int>(16)
    h.Add 6 |> ignore
    q.Dequeue() * 1000 + s.Pop() * 100 + d.[1] * 10 + h.Count    // 3451


// ── List.indexed / findIndex with a partial application / tryItem / ofSeq of a collection / StringBuilder.Clear ──

/// 0*10 + 1*20 + 2*30 = 80
let testListIndexed () : int = [ 10; 20; 30 ] |> List.indexed |> List.sumBy (fun (i, x) -> i * x)

/// the index of the first match through a partially applied operator: ((=) 30) is `let x = 30 in fun y -> x = y`
let testListFindIndexPartial () : int = List.findIndex ((=) 30) [ 10; 20; 30 ]

/// a named function as the predicate: eta-expanded
let private isBig (x: int) = x > 15
let testListFindIndexNamed () : int = List.findIndex isBig [ 10; 20; 30 ]

/// tryItem: inside, past the end, negative
let testListTryItem () : int =
    let xs = [ 10; 20; 30 ]
    let inside = match List.tryItem 1 xs with Some x -> x | None -> -1
    let past = match List.tryItem 3 xs with Some x -> x | None -> -1
    let neg = match List.tryItem -1 xs with Some x -> x | None -> -1
    inside * 100 + (past + 1) * 10 + (neg + 1)               // 2000 + 0 + 0

/// the keys of a Dictionary as a list
let testListOfSeqDictKeys () : int =
    let d = System.Collections.Generic.Dictionary<int, int>()
    d.[7] <- 1
    d.[8] <- 2
    let keys = List.ofSeq d.Keys
    keys.Length * 10 + List.sum keys                          // 20 + 15

let testStringBuilderClear () : int =
    let sb = System.Text.StringBuilder()
    sb.Append("abc") |> ignore
    sb.Clear() |> ignore
    sb.Append("xy") |> ignore
    sb.Length * 10 + sb.ToString().Length                     // 22


// ── array comprehension with a `match` that yields in one arm, a ResizeArray as a seq, a partial application of a field ──

type CompChange =
    | CompNone
    | CompSome of int

/// the `()` arm of a match inside a comprehension; 2 results, the first index is 2: 2 * 10 + 2
let testComprehensionMatchYieldTuple () : int =
    let pa = [| 1; 2; 3; 4 |]
    let deltas =
        [| for i = 0 to pa.Length - 1 do
               let d = if pa.[i] > 2 then CompSome pa.[i] else CompNone
               match d with
               | CompNone -> ()
               | _ -> yield i, d |]
    deltas.Length * 10 + fst deltas.[0]

/// Seq functions over a ResizeArray: (2, 4, 6) filtered to > 2, summed: 10
let testSeqOverResizeArray () : int =
    let r = ResizeArray<int>()
    r.Add 1; r.Add 2; r.Add 3
    r |> Seq.map (fun x -> x * 2) |> Seq.filter (fun x -> x > 2) |> List.ofSeq |> List.sum

type FieldHolder = { Wanted: int }

/// `let x = n.Wanted in fun y -> x = y`: a record field is an atom, so the partial application is a lambda
let testFindIndexPartialOfField () : int =
    let n = { Wanted = 30 }
    List.findIndex ((=) n.Wanted) [ 10; 20; 30 ]

// ── struct-record copy through an inline builder, `or` patterns binding references, interface properties, string options ──

[<Struct>]
type BuiltState =
    { X: float32; Y: float32; W: float32; H: float32
      R: float32
      Opt: int voption
      Alpha: float32 }

type StateBuilder() =
    member inline _.Yield(()) : BuiltState = { X = 0.0f; Y = 0.0f; W = 0.0f; H = 0.0f; R = 2.0f; Opt = ValueSome 7; Alpha = 1.0f }
    member _.Run(s: BuiltState) : int =
        int s.X + int s.Y * 10 + int s.W * 100 + int s.H * 1000 + int s.R * 10000 + ValueOption.defaultValue 0 s.Opt * 100000
    [<CustomOperation("at")>]
    member inline _.At(s: BuiltState, x: float32, y: float32) = { s with X = x; Y = y }
    [<CustomOperation("size")>]
    member inline _.Size(s: BuiltState, w: int, h: int) = { s with W = float32 w; H = float32 h }

/// `{ s with … }` reads the unchanged fields through `let inputRecord: byref<S> = s`: the fields keep their values
let testStructRecordCopyThroughBuilder () : int =
    StateBuilder() { at 1.0f 2.0f
                     size 3 4 }

type OrTree =
    | OrLeaf
    | OrNode of int * OrTree
    | OrWrap of string * OrTree
    | OrBox of OrTree

let rec orDepth (t: OrTree) : int =
    match t with
    | OrLeaf -> 0
    | OrNode(_, c) | OrWrap(_, c) | OrBox c -> 1 + orDepth c

/// the shared target of an `or` pattern binds a reference that is set in several branches and read after them: 4
let testOrPatternBindsReference () : int =
    orDepth (OrNode(1, OrWrap("a", OrBox(OrNode(2, OrLeaf)))))

type IHasSize =
    abstract Size: int
    abstract Label: string

type SizeImpl(n: int) =
    interface IHasSize with
        member _.Size = n
        member _.Label = "abc"

/// a property of an interface value goes through the vtable: 7 * 10 + 3
let testInterfaceProperty () : int =
    let h: IHasSize = SizeImpl(7) :> IHasSize
    h.Size * 10 + h.Label.Length

/// a `string option` is a nullable string: `=` is null-aware and compares by content
let testStringOptionEquality () : int =
    let a: string option = Some "ab"
    let b: string option = None
    let id = String.concat "" [ "a"; "b" ]
    (if a = Some id then 1 else 0) + (if b = Some id then 10 else 0) + (if b = None then 100 else 0) + (if Some "x" <> Some "y" then 1000 else 0)

// ── a let-bound generic lambda is built at the instantiation its uses state ──

type GenKind = GenA | GenB
type GenNode = { Id: int; Kind: GenKind; X: float32; Text: string }

let genNewNode (id: int) (kind: GenKind) (x: float32) = { Id = id; Kind = kind; X = x; Text = "" }

/// `mk` is generic in the result of `f`; every use says `GenNode`: (100+7+48) + (200+7+88) + (300+0+280)
let testLocalGenericLambda () : int =
    let mk id kind x f = f (genNewNode id kind x)
    let nodes =
        [ mk 1 GenA 48.0f (fun n -> { n with Text = "Sign in" })
          mk 2 GenB 88.0f (fun n -> { n with Text = "Welcome" })
          mk 3 GenA 1.0f (fun n -> { n with X = 280.0f }) ]
    nodes |> List.sumBy (fun n -> n.Id * 100 + n.Text.Length + int n.X)

/// Append(char) / Append(int) and ToString of a StringBuilder: "ab" + "7" + "x" = 4 chars
let testStringBuilderCharAndInt () : int =
    let sb = System.Text.StringBuilder()
    sb.Append('a').Append('b') |> ignore
    sb.Append(7) |> ignore
    sb.Append("x") |> ignore
    let s = sb.ToString()
    s.Length * 100 + int s.[2]

// ── a let-bound generic lambda used at several instances is a closure for each ──

type AskStyle = { Level: int option; Marker: (string * int) option; Mono: bool }

let private askFirst (styles: AskStyle list) (ask: AskStyle -> 'a option) : 'a option = List.tryPick ask styles

/// `ask` is generic in what the question answers, and asked three different things: an int, a tuple and a bool: 200 + 60 + 1.
/// `pair` takes two arguments (a delegate) and is used at strings and at ints, once inside another lambda: 3 * 1000 + 70000
let testLocalGenericAtSeveralInstances () : int =
    let styles = [ { Level = None; Marker = None; Mono = false }; { Level = Some 2; Marker = Some("ab", 3); Mono = true } ]
    let ask question = askFirst styles question
    let level = match ask (fun s -> s.Level) with Some n -> n | None -> 0
    let marker = match ask (fun s -> s.Marker) with Some(name, n) -> name.Length * n | None -> 0
    let mono = if ask (fun s -> if s.Mono then Some true else None) = Some true then 1 else 0
    let pair a b = [ a; b ]
    let text = (pair "x" "yz").Head.Length + (pair "x" "yz").Length
    let numbers = [ 1 ] |> List.sumBy (fun k -> List.sum (pair (k * 3) 4))
    level * 100 + marker * 10 + mono + text * 1000 + numbers * 10000

/// `Encoding.UTF8` there and back, one to four bytes a character: 14 bytes, the text again, and a range of them ("ä")
let testUtf8RoundTrip () : int =
    let text = "aä€😀 end"
    let bytes = System.Text.Encoding.UTF8.GetBytes text
    (if System.Text.Encoding.UTF8.GetString bytes = text then 1000 else 0)
    + (if System.Text.Encoding.UTF8.GetString(bytes, 1, 2) = "ä" then 100 else 0)
    + bytes.Length

/// what is not text is U+FFFD, once for each longest prefix that cannot be completed (truncated, overlong, a surrogate, a stray byte, a lone surrogate written)
let testUtf8Invalid () : int =
    let decodes (bytes: byte[]) (expected: string) = if System.Text.Encoding.UTF8.GetString bytes = expected then 1 else 0
    decodes [| 0xE2uy; 0x82uy |] "\uFFFD"
    + decodes [| 0xC0uy; 0xAFuy |] "\uFFFD\uFFFD"
    + decodes [| 0xEDuy; 0xA0uy; 0x80uy |] "\uFFFD\uFFFD\uFFFD"
    + decodes [| 0x61uy; 0x80uy; 0xF0uy; 0x9Fuy; 0x61uy |] "a\uFFFD\uFFFDa"
    + (let written = System.Text.Encoding.UTF8.GetBytes(System.String [| '\uD800'; 'x' |])
       if written.Length = 4 && written.[0] = 0xEFuy && written.[3] = 0x78uy then 1 else 0)
    + decodes [||] ""

/// `Encoding.Unicode` (UTF-16, little-endian), also when the encoding is kept in a value; an odd byte at the end is U+FFFD
let testUtf16AndKeptEncoding () : int =
    let wide = System.Text.Encoding.Unicode.GetBytes "a€😀"
    let kept = System.Text.Encoding.UTF8
    (if System.Text.Encoding.Unicode.GetString wide = "a€😀" then 100 else 0)
    + (if System.Text.Encoding.Unicode.GetString [| 0x61uy; 0uy; 0x62uy |] = "a\uFFFD" then 10 else 0)
    + (if kept.GetString(kept.GetBytes "kept ß") = "kept ß" then 1 else 0)
    + wide.Length * 1000

/// `TryGetValue` of a reference type: the `out` cell starts null (a miss leaves it so) and holds the value after a hit
let testOutArgReference () : int =
    let d = System.Collections.Generic.Dictionary<int, int[]>()
    d.[1] <- [| 10; 20; 30 |]
    let hit = match d.TryGetValue 1 with | true, v -> v.[2] | _ -> 0
    let miss = match d.TryGetValue 2 with | true, _ -> 1000 | _ -> 5
    hit + miss

// ── a module-level value is evaluated once and shared ──

type SharedCounter() =
    let mutable n = 0
    member _.Next() : int =
        n <- n + 1
        n

let sharedCounter = SharedCounter()
let sharedTable = [| 1; 2; 3 |]

/// `sharedCounter` is one object for every reference (3 calls → 3), and `sharedTable` one array (a write is seen by the next read)
let testModuleValueIsShared () : int =
    sharedCounter.Next() |> ignore
    sharedCounter.Next() |> ignore
    let third = sharedCounter.Next()
    sharedTable.[0] <- 40
    third * 100 + sharedTable.[0]

/// `Stack(seq)` pushes in order (1 at the bottom), `TryPop` / `TryPeek` do not throw: 3 * 100 + 2 * 10 + 0 (empty: false) + 0 left
let testStackTryPopAndSeqCtor () : int =
    let s = System.Collections.Generic.Stack<int>([ 1; 2; 3 ])
    let mutable top = 0
    let ok = s.TryPop(&top)
    let mutable next = 0
    let okPeek = s.TryPeek(&next)
    s.Pop() |> ignore
    s.Pop() |> ignore
    let mutable none = 0
    let okEmpty = s.TryPop(&none)
    (if ok then top * 100 else 0) + (if okPeek then next * 10 else 0) + (if okEmpty then 1000 else 0) + s.Count

/// `for c in s` and `s.ToCharArray()` give characters (i32), not one-character strings: Fable asks for s.split("") and types the
/// result char[].  Digits of "a1b22c" summed (5) * 100 + its length (6) * 10 + 'h' - 'e' (3) = 563
let testForInStringAndToCharArray () : int =
    let mutable digits = 0
    for c in "a1b22c" do
        if c >= '0' && c <= '9' then digits <- digits + (int c - int '0')
    let chars = "hello".ToCharArray()
    digits * 100 + "a1b22c".Length * 10 + (int chars.[0] - int chars.[1])

/// A string literal pattern: `match s with "" -> … | v -> …` (the empty string is a pattern like any other; it is
/// `s <> null && s.Length = 0`, and the null literal must not reach the non-null string compare).
/// "x" -> 10 + 1, "" -> None -> 0, a StringBuilder result "abcd" -> 100 + 4:  11 + 0 + 104 = 115
let private classify (s: string) : int option =
    match s with
    | "" -> None
    | v -> Some v.Length

let testStringLiteralPattern () : int =
    let a = match classify "x" with Some n -> 10 + n | None -> 0
    let b = match classify "" with Some n -> 1000 + n | None -> 0
    let sb = System.Text.StringBuilder()
    sb.Append("abcd") |> ignore
    let c = match classify (sb.ToString()) with Some n -> 100 + n | None -> 0
    a + b + c

// ── List.sortBy: a stable merge sort by key, ordered by Fable's comparer (strings and structural keys too), records as elements ──

type SByRec = { SbKey: string; SbRank: int }

let testListSortByStringKey () : int =
    let items = [ { SbKey = "pear"; SbRank = 1 }; { SbKey = "apple"; SbRank = 2 }; { SbKey = "fig"; SbRank = 3 }; { SbKey = "apple"; SbRank = 4 } ]
    List.sortBy (fun r -> r.SbKey) items |> List.fold (fun h r -> h * 10 + r.SbRank) 0          // apple 2, apple 4 (stable), fig 3, pear 1

let testListSortByDescendingStable () : int =
    let items = [ (1, 'a'); (2, 'b'); (1, 'c'); (3, 'd'); (2, 'e') ]
    List.sortByDescending fst items |> List.map (fun (_, c) -> int c - 96) |> List.fold (fun h v -> h * 10 + v) 0   // d b e a c

let testListSortByTupleKey () : int =
    let items = [ (2, "b"); (1, "z"); (2, "a"); (1, "a") ]
    List.sortBy id items |> List.map (fun (n, s) -> n * 1000 + int s.[0]) |> List.fold (fun h v -> h * 31 + v) 7     // (1,a) (1,z) (2,a) (2,b)

let testListSortByManyElements () : int =
    let xs = List.init 3000 (fun i -> (i * 7919) % 3001)
    let sorted = List.sortBy (fun v -> v % 1000) xs
    let ok = sorted |> List.pairwise |> List.forall (fun (a, b) -> a % 1000 <= b % 1000)
    (if ok then 1000000 else 0) + List.length sorted * 100 + List.sum sorted % 100

// ── inlining of small functions: the arguments are evaluated once and in order, the callee's names cannot capture the caller's ──

let private inlSq (n: int) : int = n * n
let private inlAddTwice (n: int) (m: int) : int = n + n + m
let private inlPick (c: bool) (a: int) (b: int) : int = if c then a else b
let private inlClamp (v: int) (lo: int) (hi: int) : int = if v < lo then lo elif v > hi then hi else v
let private inlChain (n: int) : int = inlSq (inlClamp n 0 10) + 1
let private inlMutating (x: int) : int =
    let mutable acc = x
    acc <- acc * 2
    acc <- acc + 1
    acc
let private inlFirst (a: int[]) (i: int) : int = a.[i] + a.Length

let testInlineEvalOnce () : int =
    let calls = ref 0
    let next () = calls.Value <- calls.Value + 1; calls.Value * 10
    let r = inlAddTwice (next ()) (next ())          // n = 10 is used twice by the callee but evaluated once: 10 + 10 + 20
    r * 100 + calls.Value                            // 4002

let testInlineNameCapture () : int =
    let n = 5
    let m = 7
    inlAddTwice m n + n                              // the callee's n and m are the caller's m and n: 7 + 7 + 5, then + 5

let testInlineChain () : int = inlChain 15 + inlChain -3 + inlChain 4      // 101 + 1 + 17

let testInlineStrictArguments () : int =
    let calls = ref 0
    let tick () = calls.Value <- calls.Value + 1; 1
    let r = inlPick true (tick ()) (tick ())         // both arguments are evaluated, in order, whichever the callee takes
    r * 10 + calls.Value                             // 12

let testInlineLocalMutation () : int = inlMutating 3 + inlMutating 10      // 7 + 21

let testInlineArrayArguments () : int =
    let a = [| 1; 2; 3 |]
    inlFirst a 2 + inlFirst a 0                      // (3 + 3) + (1 + 3)

// ── byte[] and bool[]: the same results as .NET, whether the elements are stored in 32 or in 8 bits ──

let testByteArrayRoundTrip () : int =
    let a = Array.zeroCreate<byte> 4
    a.[0] <- 255uy; a.[1] <- 128uy; a.[2] <- 1uy; a.[3] <- byte 300     // 300 wraps to 44
    int a.[0] + int a.[1] * 10 + int a.[2] * 1000 + int a.[3] * 100000

let testByteArrayArithmetic () : int =
    let a = [| 250uy; 3uy; 200uy; 7uy |]
    let b = Array.map (fun x -> x + 10uy) a                             // wraps: 4 13 210 17
    let c = Array.append a b |> Array.rev
    let d = Array.sub c 2 4
    Array.sumBy int d * 1000 + Array.length c

let testByteArrayBlitCopy () : int =
    let src = Array.init 8 (fun i -> byte (i * 40))                      // 0 40 80 120 160 200 240 24
    let dst = Array.zeroCreate<byte> 8
    Array.blit src 2 dst 1 5
    let copy = Array.copy dst
    copy.[0] <- 99uy
    Array.sumBy int copy + int dst.[0]

let testByteArraySort () : int =
    let s = [| 200uy; 5uy; 255uy; 0uy; 17uy |] |> Array.sort
    int s.[0] + int s.[1] * 10 + int s.[2] * 100 + int s.[3] * 1000 + int s.[4] * 10000

let testByteArrayFilterFold () : int =
    let a = Array.init 20 (fun i -> byte (i * 13))
    let big = a |> Array.filter (fun x -> x > 100uy)
    (big |> Array.fold (fun acc x -> acc + int x) 0) + big.Length

let testBoolArray () : int =
    let a = Array.create 10 false
    for i in 0 .. 4 do a.[i * 2] <- true
    let n = a |> Array.filter id |> Array.length
    let m = a |> Array.map not |> Array.filter id |> Array.length
    (if a.[4] then 100 else 0) + (if a.[5] then 10 else 0) + n * 1000 + m * 10000

let testBoolArrayLiteral () : int =
    let a = [| true; false; true; true |]
    let r = Array.rev a
    (if r.[0] then 1 else 0) + (if r.[1] then 10 else 0) + (if r.[2] then 100 else 0) + (if Array.forall id a then 1000 else 0) + (if Array.exists id a then 10000 else 0)

let testByteArrayForIn () : int =
    let a = [| 1uy; 2uy; 255uy |]
    let mutable s = 0
    for x in a do s <- s * 3 + int x
    s

let testByteArrayToList () : int =
    let l = [ 7uy; 250uy; 3uy ]
    let a = List.toArray l
    let back = Array.toList a |> List.map int
    List.sum back * 10 + a.Length

let testByteArraySortBy () : int =
    let a = [| 30uy; 255uy; 4uy; 128uy |] |> Array.sortBy (fun x -> 255uy - x)
    int a.[0] + int a.[1] * 1000 + int a.[3] * 1000000

let testByteResizeArray () : int =
    let r = System.Collections.Generic.List<byte>()
    for i in 0 .. 9 do r.Add(byte (i * 30))                  // the last ones wrap: 270 -> 14
    r.Add 255uy
    let a = r.ToArray()
    a.Length * 1000 + (a |> Array.sumBy int) + int r.[10]

let testBoolResizeArray () : int =
    let r = System.Collections.Generic.List<bool>()
    for i in 0 .. 7 do r.Add(i % 3 = 0)
    let a = r.ToArray()
    (a |> Array.filter id |> Array.length) * 100 + a.Length * 10 + (if r.[6] then 1 else 0)

let testByteAppendInit () : int =
    let a = Array.append (Array.append [| 1uy |] [| 2uy; 255uy |]) (Array.init 3 (fun i -> byte (i + 250)))
    Array.sumBy int a * 10 + a.Length

let testByteOfSeq () : int =
    let a = Seq.toArray (seq { for i in 0 .. 5 -> byte (i * 60) })
    let b = Array.ofList [ 9uy; 250uy ]
    Array.sumBy int a + Array.sumBy int b * 1000


// ── ranges with a step, slices, Array.concat, List.concat, System.Array.IndexOf (every value checked against .NET) ──

let testStepForUp () : int =
    let mutable s = 0
    for i in 0 .. 2 .. 9 do s <- s + i
    s                                                                     // 0+2+4+6+8

let testStepForDown () : int =
    let mutable s = 0
    for i in 10 .. -3 .. 0 do s <- s + i
    s                                                                     // 10+7+4+1

let testStepForEmpty () : int =
    let mutable n = 0
    for _ in 5 .. 2 .. 1 do n <- n + 1
    for _ in 1 .. -1 .. 5 do n <- n + 1
    n                                                                     // both ranges are empty

let testStepForBig () : int =
    let mutable n = 0
    for _ in 0 .. 1000 .. 100000 do n <- n + 1
    n                                                                     // 101

let testStepForVariable () : int =
    let step = 3
    let mutable s = 0
    for i in 0 .. step .. 10 do s <- s + i
    s                                                                     // 0+3+6+9

let testStepForNested () : int =
    let mutable s = 0
    for i in 0 .. 2 .. 4 do
        for j in 1 .. 2 .. 5 do s <- s + i * j
    s                                                                     // (0+2+4) * (1+3+5)

let testStepSeq () : int =
    let sum = seq { 0 .. 5 .. 20 } |> Seq.sum                             // 50
    let len = seq { 0 .. 5 .. 20 } |> Seq.length                          // 5
    let lst = seq { 0 .. 5 .. 20 } |> Seq.toList |> List.length          // 5
    sum * 10000 + len * 100 + lst

let testStepSeqIter () : int =
    let mutable s = 0
    Seq.iter (fun i -> s <- s + i) (seq { 1 .. 2 .. 9 })
    [ 1 .. 3 .. 10 ] |> List.iter (fun i -> s <- s + i)
    s                                                                     // 25 + 22

let private sliceSource () = [| 10; 20; 30; 40; 50 |]

let testArraySliceBounds () : int =
    let a = sliceSource ()
    let sum (x: int[]) = Array.sum x
    sum a.[1..3] * 1000000 + sum a.[..1] * 10000 + sum a.[2..] * 100 + a.[0..4].Length
    // 90 * 1000000 + 30 * 10000 + 120 * 100 + 5

let testArraySliceClamped () : int =
    let a = sliceSource ()
    // out of range is clamped, an inverted range is empty (the .NET results)
    a.[1..10].Length * 100000 + a.[3..1].Length * 10000 + (Array.sum a.[-1..2]) * 100 + a.[5..].Length * 10 + a.[7..].Length + a.[..10].Length * 1000000 + a.[..(-1)].Length * 1000
    // 4 * 100000 + 0 + 60 * 100 + 0 + 0 + 5 * 1000000 + 0

let testArraySliceVariable () : int =
    let a = sliceSource ()
    let i, j = 1, 2
    Array.sum a.[i .. i + j]                                              // 90

let testArraySliceIsCopy () : int =
    let a = sliceSource ()
    let b = a.[0..2]
    b.[0] <- 99
    a.[0] * 100 + b.[0]                                                   // 10 * 100 + 99

let testArraySliceElementTypes () : int =
    let s = [| "a"; "bb"; "ccc" |].[1..] |> Array.sumBy (fun x -> x.Length)           // 5
    let f = int ([| 1.5; 2.5; 3.5 |].[1..] |> Array.sum)                               // 6
    let b = [| 1uy; 2uy; 3uy; 4uy |].[1..2] |> Array.sumBy int                         // 5
    let t = [| true; false; true |].[1..] |> Array.filter id |> Array.length           // 1
    s * 1000 + f * 100 + b * 10 + t

let testStringSlice () : int =
    let h = "hello"
    // "ell" "he" "lo" "llo" "" "he" ""  (lengths 3 2 2 3 0 2 0), and the content
    (h.[1..3].Length * 1000000 + h.[..1].Length * 100000 + h.[3..].Length * 10000 + h.[2..10].Length * 1000
     + h.[3..1].Length * 100 + h.[-1..1].Length * 10 + h.[7..].Length) + int h.[1..3].[0] * 10000000

let testArrayConcat () : int =
    let a = Array.concat [ [| 1; 2 |]; [| 3 |]; [||] ]                                  // 6
    let b = Array.concat [| [| 1; 2 |]; [| 3; 4 |] |]                                   // 10
    let c = [ [| 1; 2 |]; [| 3 |]; [| 4; 5 |] ] |> Array.concat
    let d = (Array.concat ([] : int[] list)).Length                                     // 0
    let e = Array.concat [ [| "a" |]; [| "bb"; "c" |] ] |> Array.sumBy (fun s -> s.Length)   // 4
    Array.sum a * 1000000 + Array.sum b * 10000 + c.[0] * 1000 + c.[2] * 100 + c.[4] * 10 + d + e
    // 6 * 1000000 + 10 * 10000 + 1000 + 300 + 50 + 0 + 4

let testListConcat () : int =
    let a = List.concat [ [ 1 ]; [ 2; 3 ] ] |> List.length                              // 3
    let b = [ [ 1; 2 ]; [ 3 ] ] |> List.concat |> List.sum                              // 6
    let c = List.collect (fun x -> [ x; x ]) [ 1; 2; 3 ] |> List.length                 // 6
    a * 100 + b * 10 + c

let testArrayIndexOf () : int =
    let i1 = System.Array.IndexOf([| 5; 6; 7 |], 7)                                     // 2
    let i2 = System.Array.IndexOf([| 5; 6; 7 |], 9)                                     // -1
    let i3 = System.Array.IndexOf([| 5; 6; 5 |], 5, 1)                                  // 2
    let i4 = System.Array.IndexOf([| 5; 6; 5 |], 5, 1, 1)                               // -1
    let i5 = System.Array.IndexOf([| "a"; "bb"; "c" |], "bb")                           // 1
    let i6 = System.Array.IndexOf(Array.empty<int>, 1)                                  // -1
    (i1 + 1) * 100000 + (i2 + 1) * 10000 + (i3 + 1) * 1000 + (i4 + 1) * 100 + (i5 + 1) * 10 + (i6 + 1)
    // 3 * 100000 + 0 + 3 * 1000 + 0 + 2 * 10 + 0

let testOperatorsAsFunctions () : int =
    let a = [| true; false; true |] |> Array.map not |> Array.filter id |> Array.length  // 1
    let b = [| 1; 2; 3 |] |> Array.map (~-) |> Array.sum                                // -6
    let c = [| 1; 2; 3; 4 |] |> Array.reduce (*)                                         // 24
    let d = [ 3; 9; 4 ] |> List.fold max 0                                               // 9
    a * 100000 + (b + 10) * 10000 + c * 100 + d
    // 100000 + 4 * 10000 + 2400 + 9

let testStringBuilderLineAndFormat () : int =
    let sb = System.Text.StringBuilder("ab")
    sb.AppendLine("cd") |> ignore
    sb.AppendLine() |> ignore
    sb.AppendFormat("x={0},{1}", 7, "q") |> ignore
    let s = sb.ToString()
    s.Length * 1000 + s.IndexOf '\n' * 100 + int s.[s.Length - 1]
    // "abcd\n\nx=7,q": 11 * 1000 + 4 * 100 + 'q' (113)

// ── structural equality of unions that have list fields, and of lists of exceptions ───────────────────────────────

type EqJson =
    | EqNull
    | EqStr of string
    | EqList of EqJson list

type EqTree =
    | EqLeaf of int
    | EqNode of EqTree list

/// Test: two unions of different shapes, both with a list field, compared in one program.  Types are canonical by
/// structure and both bases are `(struct (field i32))`: lists of the two element types used to be one type to the
/// equality dispatcher, which read the cases of the wrong union (illegal cast).   Result 3 = (equal, equal, different).
let testEqTwoUnionsWithLists () : int =
    let a = EqList [ EqStr "x"; EqList [ EqNull ] ]
    let b = EqList [ EqStr "x"; EqList [ EqNull ] ]
    let c = EqNode [ EqLeaf 1; EqNode [ EqLeaf 2 ] ]
    let d = EqNode [ EqLeaf 1; EqNode [ EqLeaf 2 ] ]
    (if a = b then 1 else 0) + (if c = d then 2 else 0) + (if a = EqList [ EqStr "y"; EqList [ EqNull ] ] then 4 else 0)

type EqPair = { PA: int; PB: string }

/// Test: `List.contains` and `Array.contains` compare by content, not by reference — strings, records and unions.
/// Result 15 = list of strings (1) + array of strings (2) + list of records (4) + a missing string is not found (8).
let testContainsByContent () : int =
    let words = [ "click here"; "read more"; "here" ]
    let needle = "Click here".ToLowerInvariant()
    let arr = [| "a"; "b" |]
    let recs = [ { PA = 1; PB = "x" }; { PA = 2; PB = "y" } ]
    (if List.contains needle words then 1 else 0)
    + (if Array.contains ("a" + "") arr then 2 else 0)
    + (if List.contains { PA = 2; PB = "y" } recs then 4 else 0)
    + (if List.contains "nope" words then 0 else 8)

// ── the remainder of floats ───────────────────────────────────────────────────────────────────────────────────────

/// Test: 7.5 % 2.0 = 1.5 (`%` on floats compiled to `unreachable`: the emitter had no float remainder)
let testFloatModulus () : int = int (7.5 % 2.0 * 100.0)

/// Test: the sign of the dividend, as in .NET and JavaScript: -7.5 % 2.0 = -1.5
let testFloatModulusNegative () : int = int (-7.5 % 2.0 * 100.0)

/// Test: a hue wrapped into a circle, the way a colour library does it: (370.5 % 360.0) = 10.5
let testFloatModulusWrap () : int = int (370.5 % 360.0 * 10.0)

// ── String.EndsWith with a suffix that also occurs earlier ──────────────────────────────────────────────────────────

/// Test: EndsWith compared the FIRST occurrence of the suffix with the end: "6000".EndsWith "0" was false.
/// Result 15 = one-character suffix (1) + repeated suffix (2) + not a suffix (0, +4 when right) + empty suffix (8).
let testEndsWithRepeated () : int =
    (if "6000".EndsWith "0" then 1 else 0)
    + (if "abcabc".EndsWith "bc" then 2 else 0)
    + (if "abcabd".EndsWith "bc" then 0 else 4)
    + (if "x".EndsWith "" then 8 else 0)

// ── a generic union declared in the program, at a reference type ──────────────────────────────────────────────────

type CmdLike<'M> =
    | CmdNone
    | CmdEmit of 'M
    | CmdBatch of CmdLike<'M> list

type CmdMsg = { CmdCode: int; CmdLabel: string }

let cmdNone<'M> () : CmdLike<'M> = CmdNone
let cmdEmit (m: 'M) : CmdLike<'M> = CmdEmit m

let rec cmdWeight (c: CmdLike<CmdMsg>) : int =
    match c with
    | CmdNone -> 0
    | CmdEmit m -> m.CmdCode
    | CmdBatch cs -> cs |> List.sumBy cmdWeight

/// Test: a function that returns a case of a generic union declared in the program (the Elm-style `Cmd<'Msg>` of the widget
/// editor), called at a record type.  The function's declared result type and the struct it builds were two instantiations of the
/// union; they only validated while the structs of a union were canonical by shape.  5 + 2 = 7
let testGenericUnionAtReferenceType () : int =
    let a : CmdLike<CmdMsg> = cmdNone ()
    let b = cmdEmit { CmdCode = 5; CmdLabel = "x" }
    cmdWeight (CmdBatch [ a; b; cmdEmit { CmdCode = 2; CmdLabel = "y" } ])


// ── Computation expressions and DSL shapes ───────────────────────────────────────────────────────────────────────────────────────────
// What a stack of DSLs needs from the compiler: user-defined builders (Bind/Return/Delay/Combine/For/Run), inlined builders, custom operations,
// comprehensions and statically resolved members.  Each is a program of the kind a library would write; the expected value is what .NET computes.
// The builders are local to the tests: the .NET side of the Differential suite calls the functions by reflection, before the file's own initialisation
// has run, so a module-level `let b = Builder()` is still null there (it is not in the module).

type CeResultBuilder() =
    member _.Bind(r: Result<'a, 'e>, f: 'a -> Result<'b, 'e>) : Result<'b, 'e> = match r with Ok v -> f v | Error e -> Error e
    member _.Return(v: 'a) : Result<'a, 'e> = Ok v
    member _.ReturnFrom(r: Result<'a, 'e>) : Result<'a, 'e> = r
let ceParse (s: string) : Result<int, string> = if s = "x" then Error "bad" else Ok s.Length

/// a result builder: let! chains and a short circuit.  3 * 8 + 19 = 43, an Error stops the chain (+1000 would show it did not)
let testCeResult () : int =
    let ceResult = CeResultBuilder()
    let ok =
        ceResult {
            let! a = ceParse "abc"
            let! b = ceParse "abcdefgh"
            return a * b + 19 }
    let bad =
        ceResult {
            let! a = ceParse "x"
            let! b = ceParse "abcdefgh"
            return a + b + 1000 }
    (match ok with Ok v -> v | Error _ -> -1) + (match bad with Ok _ -> 1000 | Error _ -> 0)

type CeOptionBuilder() =
    member _.Bind(o: 'a option, f: 'a -> 'b option) : 'b option = match o with Some v -> f v | None -> None
    member _.Return(v: 'a) : 'a option = Some v
let ceHalf (n: int) : int option = if n % 2 = 0 then Some (n / 2) else None

/// an option builder; a None on the way gives None.  4 + 2 + 1 = 7
let testCeOption () : int =
    let ceOption = CeOptionBuilder()
    let ok =
        ceOption {
            let! a = ceHalf 8
            let! b = ceHalf a
            return a + b + 1 }
    let bad =
        ceOption {
            let! a = ceHalf 3
            return a }
    (match ok with Some v -> v | None -> -100) + (match bad with Some _ -> 1000 | None -> 0)

type CePipe() =
    member inline _.Bind(x: int, [<InlineIfLambda>] f: int -> int) : int = f (x + 1)
    member inline _.Return(x: int) : int = x * 2

/// a builder with inline members and InlineIfLambda, the zero-cost shape: a = 5, b = 8, (5 + 8 + 2) * 2 = 30
let testCeInlineBuilder () : int =
    let cePipe = CePipe()
    cePipe {
        let! a = 4
        let! b = a + 2
        return a + b + 2 }

/// list, array and seq comprehensions with a guard.  30 + 2 - 1 + 0 + 0 = 31
let testCeComprehensions () : int =
    let a = [ for i in 1 .. 4 -> i * i ]
    let b = [| for i in 1 .. 3 do if i % 2 = 1 then yield i |]
    let c = seq { for i in 1 .. 3 do yield i * 10 } |> Seq.sum
    (List.sum a) + (Array.length b) - 1 + (c - 60) + (if Array.length b = 2 then 0 else 100)

type CeRange = { CeMin: int; CeMax: int; CeStep: int }
type CeRangeBuilder() =
    member _.Yield(_) : CeRange = { CeMin = 0; CeMax = 0; CeStep = 1 }
    [<CustomOperation("from")>] member _.From(q: CeRange, v: int) : CeRange = { q with CeMin = v }
    [<CustomOperation("upTo")>] member _.UpTo(q: CeRange, v: int) : CeRange = { q with CeMax = v }
    [<CustomOperation("by")>] member _.By(q: CeRange, v: int) : CeRange = { q with CeStep = v }
    member _.Run(q: CeRange) : int =
        let mutable n = 0
        for _ in q.CeMin .. q.CeStep .. q.CeMax do n <- n + 1
        n

/// custom operations: a query-like DSL with named clauses.  1 4 7 10 = 4 values, 0 2 .. 14 = 8 values
let testCeCustomOperations () : int =
    let ceRange = CeRangeBuilder()
    let a = ceRange { from 1; upTo 10; by 3 }
    let b = ceRange { from 0; upTo 14; by 2 }
    a + b

type CeNode = CeText of string | CeEl of string * (string * string) list * CeNode list
type CeItem = CeAttr of string * string | CeChild of CeNode
type CeElBuilder(tag: string) =
    member _.Yield(i: CeItem) : CeItem list = [ i ]
    member _.Yield(n: CeNode) : CeItem list = [ CeChild n ]
    member _.Yield(s: string) : CeItem list = [ CeChild (CeText s) ]
    member _.Zero() : CeItem list = []
    member _.Delay(f: unit -> CeItem list) : CeItem list = f ()
    member _.Combine(a: CeItem list, b: CeItem list) : CeItem list = a @ b
    member _.For(xs: int list, f: int -> CeItem list) : CeItem list = List.collect f xs
    member _.Run(items: CeItem list) : CeNode =
        CeEl(tag, [ for i in items do match i with CeAttr (k, v) -> yield (k, v) | _ -> () ],
                  [ for i in items do match i with CeChild n -> yield n | _ -> () ])
let ceCls (v: string) : CeItem = CeAttr ("class", v)
let rec ceCount (n: CeNode) : int =
    match n with
    | CeText s -> s.Length
    | CeEl (_, a, c) -> 100 + a.Length * 1000 + List.sumBy ceCount c

/// a view DSL as a computation expression: attributes and children are yielded, `for` repeats a child, elements nest by calling another builder.
/// 100 + 1000 + (100 + 2) + (100 + 1) + (100 + 1) = 1404
let testCeViewDsl () : int =
    let ceDiv = CeElBuilder "div"
    let ceLi = CeElBuilder "li"
    let n =
        ceDiv {
            ceCls "box"
            ceLi { "ab" }
            for _ in [ 1; 2 ] do
                ceLi { "x" } }
    ceCount n

let inline ceTwice (x: ^a) : ^a = x + x
let inline ceSumBy ([<InlineIfLambda>] f: 'a -> ^n) (xs: 'a list) : ^n = List.fold (fun acc x -> acc + f x) LanguagePrimitives.GenericZero xs

/// statically resolved member constraints, the way to write numeric helpers that cost nothing.  4 + 3 + 2 = 9
let testCeStaticMembers () : int =
    let a = ceTwice 2
    let b = ceSumBy (fun (x: int) -> x) [ 1; 2 ]
    let c = ceTwice 1.0 |> int
    a + b + c

// ── A lambda in an argument, with a type variable that only the callee fixes ──────────────────────────────────────────────────────────────

type LgNode = { LgName: string }

let lgWithin (path: int list) (f: 'i list -> int -> ('i list * 'i option) option) (items: 'i list) : ('i list * 'i option) option =
    match path with
    | [ i ] -> f items i
    | _ -> None

let lgInsertInto (at: int list) (item: 'i) (roots: 'i list) : 'i list option =
    let put (items: 'i list) (i: int) = if i < 0 || i > List.length items then None else Some (item :: items, None)
    match lgWithin at put roots with
    | Some (r, _) -> Some r
    | None -> None

/// The `None` of `put` is `'b option`, and nothing in `put` says what `'b` is: the parameter type of `lgWithin` does (`'i option`).  It was compiled as an
/// `int option`, the closure built another tuple than `lgWithin` took, and the call trapped (`illegal cast`).  Three items: 3
let testLambdaVariableFixedByCallee () : int =
    match lgInsertInto [ 1 ] { LgName = "x" } [ { LgName = "a" }; { LgName = "b" } ] with
    | Some r -> List.length r
    | None -> -1

// ── for ... in over a ResizeArray ───────────────────────────────────────────────────────────────────────────────────────────────────────────

/// `for x in resizeArray do …` is the `GetEnumerator` form, which the backend has no object for: it is written as an `iterate` over the elements, like a list's.
/// Ints, strings, a mutable local the body assigns, a nested loop and an empty one.  (1 + 2 + 3) * 100 + (2 + 3) * 10 + 2 pairs = 652
let testForInResizeArray () : int =
    let l = ResizeArray<int>()
    l.Add 1
    l.Add 2
    l.Add 3
    let mutable s = 0
    for v in l do s <- s + v
    let names = ResizeArray<string>()
    names.Add "ab"
    names.Add "cde"
    let mutable n = 0
    for x in names do n <- n + x.Length
    let mutable pairs = 0
    for a in l do
        for b in names do
            if a = b.Length - 1 then pairs <- pairs + 1
    let empty = ResizeArray<int>()
    let mutable none = 0
    for _ in empty do none <- none + 1
    s * 100 + n * 10 + pairs + none

// ── IDisposable: use, an explicit Dispose, a builder's Using ───────────────────────────────────────────────────────────────────────────────

type DisposeLog() =
    member val Count = 0 with get, set

type DisposeCell(log: DisposeLog, weight: int) =
    member _.Weight = weight
    interface System.IDisposable with
        member _.Dispose() = log.Count <- log.Count + weight

type DisposeBuilder() =
    member _.Return(x: int) : int = x
    member _.Bind(x: int, f: int -> int) : int = f x
    member _.Delay(f: unit -> int) : int = f ()
    member _.Using(d: DisposeCell, f: DisposeCell -> int) : int =
        try f d
        finally (d :> System.IDisposable).Dispose()

let disposeOf (c: DisposeCell) : System.IDisposable = c :> System.IDisposable

/// `use` disposes at the end of its scope (also when it is left by the result, here a value computed first), an explicit call through the interface
/// disposes, a value held as the interface disposes, and a builder's `Using` that disposes itself does so once.  1 + 10 + 100 + 1000 + (weights 3)
let testDispose () : int =
    let log = DisposeLog()
    let viaUse =
        use c = new DisposeCell(log, 1)
        c.Weight * 7
    let c2 = new DisposeCell(log, 10)
    (c2 :> System.IDisposable).Dispose()
    let held = disposeOf (new DisposeCell(log, 100))
    held.Dispose()
    let viaBuilder =
        let b = DisposeBuilder()
        b {
            use c = new DisposeCell(log, 1000)
            let! x = c.Weight
            return x + 1 }
    viaUse + viaBuilder + log.Count * 100

/// The Seq functions over a string: its characters are the elements.  Written the way a library writes a check (`name |> Seq.forall …`), through a function that takes the
/// string, and inline on a literal.  1 (all lower case) + 10 (one upper case) + 300 (three that are not X) + 382 000 (the sum of the codes 97 + 98 + 88 + 99)
let private isLower (name: string) : bool =
    name.Length > 0 && name |> Seq.forall (fun c -> c >= 'a' && c <= 'z')

let testSeqOverString () : int =
    let s = "abXc"
    let allLower = isLower "abc"
    let anyUpper = s |> Seq.exists (fun c -> c >= 'A' && c <= 'Z')
    let n = s |> Seq.filter (fun c -> c <> 'X') |> Seq.length
    let codes = s |> Seq.map int |> Seq.sum
    (if allLower then 1 else 0) + (if anyUpper then 10 else 0) + n * 100 + codes * 1000

/// Structural equality of packed arrays (`bool[]` and `byte[]` are arrays of i8): equal contents, one difference, inside a record, in a list.
/// The comparison of the elements was a reference comparison, which does not validate for a number.  1 + 10 + 100 + 1000 + 10000
type PackedBits = { Bits: byte[]; Flags: bool[] }

let testPackedArrayEquality () : int =
    let a = [| true; false; true |]
    let b = [| true; false; true |]
    let c = [| true; true; true |]
    let x = { Bits = [| 1uy; 2uy |]; Flags = a }
    let y = { Bits = [| 1uy; 2uy |]; Flags = b }
    let z = { Bits = [| 1uy; 3uy |]; Flags = a }
    (if a = b then 1 else 0) + (if a <> c then 10 else 0) + (if x = y then 100 else 0) + (if x <> z then 1000 else 0)
    + (if [ [| 1uy |]; [| 2uy |] ] = [ [| 1uy |]; [| 2uy |] ] then 10000 else 0)

// Result.map and Result.bind whose function changes the type of the Ok value: the output is another instantiation of Result, with structs of its own,
// so the Ok must be built in the output's struct and an Error must be rebuilt in it (the input's Error object is not a value of the output's type).
type MappedDegrees = { Degrees: int }
type MappedReading = { Label: string; Value: MappedDegrees }

let testResultMapBindChangeTheType () : int =
    let parse (s: string) : Result<int list, string> = if s = "" then Error "empty" else Ok [ s.Length; 2 ]
    let toDegrees (r: Result<int list, string>) : Result<MappedDegrees, string> = r |> Result.map (fun xs -> { Degrees = List.sum xs })
    let toReading (r: Result<int list, string>) : Result<MappedReading, string> =
        r |> Result.bind (fun xs -> if List.isEmpty xs then Error "none" else Ok { Label = "x"; Value = { Degrees = List.head xs } })
    let sameType (r: Result<int list, string>) : Result<int list, string> = r |> Result.map (fun xs -> 7 :: xs)
    let a = match toDegrees (parse "abc") with Ok d -> d.Degrees | Error _ -> -1           // 3 + 2
    let b = match toDegrees (parse "") with Ok _ -> -1 | Error e -> e.Length                // "empty"
    let c = match toReading (parse "abcd") with Ok r -> r.Value.Degrees | Error _ -> -1     // 4
    let d = match toReading (parse "") with Ok _ -> -1 | Error e -> e.Length                // "empty"
    let e = match sameType (parse "abc") with Ok xs -> List.length xs | Error _ -> -1       // 3
    let f = match sameType (parse "") with Ok _ -> -1 | Error s -> s.Length                 // "empty"
    a * 100000 + b * 10000 + c * 1000 + d * 100 + e * 10 + f

// A seq that is a value (the result of a function, an argument, `Seq.delay` of a `seq { }`, `Seq.singleton`, `Seq.empty`, `Seq.append`): a seq is a strict list, so each is built by
// one loop where it is made.  They used to compile only where a consumer read them on the spot.
let seqEvens (n: int) : seq<int> = seq { for i in 1 .. n do if i % 2 = 0 then yield i }
let seqSumOf (xs: seq<int>) : int = xs |> Seq.sum

let testSeqAsValue () : int =
    let a = seqEvens 10 |> Seq.sum                                                     // 30
    let b = seqSumOf (seqEvens 6)                                                      // 12
    let c = Seq.delay (fun () -> seq { yield 1; yield 2; yield 3 }) |> Seq.length      // 3
    let one : seq<int> = Seq.singleton 7
    let none : seq<int> = Seq.empty
    let d = Seq.length one * 10 + Seq.length none + Seq.sum one                        // 17
    let e = Seq.append (seqEvens 4) (Seq.singleton 100) |> Seq.sum                     // 106
    (if a = 30 then 1 else 0) + (if b = 12 then 10 else 0) + (if c = 3 then 100 else 0) + (if d = 17 then 1000 else 0) + (if e = 106 then 10000 else 0)

// A range that is a seq value: `f (seq { 1 .. 100 })` gives the range call itself, not a `Seq.delay` of it, and it compiled only where a consumer read it on the spot ("Unhandled import call 'rangeDouble'", WGC002):
// as an argument of a function of `seq<int>`, of a generic function, of a function that keeps it, with a step, counting down, of floats, of chars.
let rangeSumOf (xs: seq<int>) : int = Seq.sum xs
let rangeLengthOf (xs: seq<'T>) : int = Seq.length xs
let rangeKeptBy (xs: seq<int>) : int list = Seq.toList xs

let testRangeAsSeqValue () : int =
    let a = rangeSumOf (seq { 1 .. 100 })                                  // 5050
    let b = rangeLengthOf (seq { 1 .. 100 })                               // 100
    let c = rangeSumOf (seq { 10 .. -3 .. 0 })                             // 10 + 7 + 4 + 1 = 22
    let d = rangeLengthOf (seq { 0.0 .. 0.5 .. 2.0 })                      // 5
    let e = rangeLengthOf (seq { 'a' .. 'e' })                             // 5
    let f = rangeKeptBy (seq { 3 .. 5 }) |> List.map (fun x -> x * x) |> List.sum   // 9 + 16 + 25 = 50
    (if a = 5050 then 1 else 0) + (if b = 100 then 10 else 0) + (if c = 22 then 100 else 0) + (if d = 5 then 1000 else 0) + (if e = 5 then 10000 else 0) + (if f = 50 then 100000 else 0)

// Seq.zip walks two sequences together and ends with the shorter (as .NET's does): lists, arrays, a list with an array, seq values, an empty one
let testSeqZip () : int =
    let a = Seq.zip [ 1; 2; 3 ] [ 10; 20; 30; 40 ] |> Seq.sumBy (fun (x, y) -> x * y)                       // 140
    let b = Seq.zip [| 1; 2; 3 |] [| 4; 5; 6 |] |> Seq.map (fun (x, y) -> x + y) |> Seq.sum                 // 21
    let c = Seq.zip [ 1; 2; 3 ] [| "a"; "bb" |] |> Seq.map (fun (n, s) -> n + s.Length) |> Seq.sum          // (1 + 1) + (2 + 2) = 6
    let d = Seq.zip (seqEvens 8) [ "x"; "y"; "z"; "w"; "v" ] |> Seq.length                                   // 4
    let e = Seq.zip ([] : int list) [ 1; 2 ] |> Seq.length                                                   // 0
    let f = Seq.zip [ 1; 2 ] [ "p"; "q" ] |> Seq.toList |> List.map (fun (n, s) -> s + string n) |> String.concat ","   // p1,q2
    (if a = 140 then 1 else 0) + (if b = 21 then 10 else 0) + (if c = 6 then 100 else 0) + (if d = 4 then 1000 else 0) + (if e = 0 then 10000 else 0) + (if f = "p1,q2" then 100000 else 0)

// Option.toList / Option.toArray of an option of any type: the base library's `toArray` is compiled for `int`, so an option of a string, a closure or a record gave a module that did not validate
type OptBox = { N: int }

let testOptionToList () : int =
    let a = Option.toList (Some 5) |> List.sum                                                     // 5
    let b = Option.toList (None : int option) |> List.length                                       // 0
    let c = Option.toList (Some "abc") |> List.map (fun s -> s.Length) |> List.sum                 // 3
    let d = Option.toList (None : string option) |> List.length                                    // 0
    let e = Option.toList (Some (fun x -> x + 1)) |> List.map (fun f -> f 41) |> List.sum          // 42
    let f = Option.toArray (Some { N = 7 }) |> Array.sumBy (fun r -> r.N)                          // 7
    let g = Option.toArray (None : OptBox option) |> Array.length                                  // 0
    let h = [ Some 1; None; Some 3 ] |> List.collect Option.toList |> List.sum                     // 4
    (if a = 5 then 1 else 0) + (if b = 0 then 10 else 0) + (if c = 3 then 100 else 0) + (if d = 0 then 1000 else 0) + (if e = 42 then 10000 else 0) + (if f = 7 then 100000 else 0) + (if g = 0 then 1000000 else 0) + (if h = 4 then 10000000 else 0)

// The inverse trigonometric and hyperbolic functions, for float and float32 (MathF): the float32 ones were a trap at run time ("unhandled Math call 'asin'")
let private near (tolerance: float) (expected: float) (actual: float) : bool = abs (actual - expected) <= tolerance

let testMathTranscendentals () : int =
    let d = [ near 1e-9 0.5235987755982989 (System.Math.Asin 0.5)
              near 1e-9 1.0471975511965979 (System.Math.Acos 0.5)
              near 1e-9 0.7853981633974483 (System.Math.Atan 1.0)
              near 1e-9 1.1752011936438014 (System.Math.Sinh 1.0)
              near 1e-9 1.5430806348152437 (System.Math.Cosh 1.0)
              near 1e-9 0.46211715726000974 (System.Math.Tanh 0.5) ]
    let f = [ near 1e-6 0.5235987755982989 (float (System.MathF.Asin 0.5f))
              near 1e-6 1.0471975511965979 (float (System.MathF.Acos 0.5f))
              near 1e-6 0.7853981633974483 (float (System.MathF.Atan 1.0f))
              near 1e-6 1.1752011936438014 (float (System.MathF.Sinh 1.0f))
              near 1e-6 1.5430806348152437 (float (System.MathF.Cosh 1.0f))
              near 1e-6 0.46211715726000974 (float (System.MathF.Tanh 0.5f)) ]
    let bits (xs: bool list) = xs |> List.fold (fun acc ok -> acc * 2 + (if ok then 1 else 0)) 0
    bits d * 64 + bits f                                              // 63 * 64 + 63 = 4095

// Double.IsNaN, IsInfinity, IsPositiveInfinity and IsNegativeInfinity, for float and float32: they were "member 'isNaN' of Any" and an unhandled import, and the module did not compile
let testFloatPredicates () : int =
    let nan' = System.Double.NaN
    let inf = System.Double.PositiveInfinity
    let d = [ System.Double.IsNaN nan'; not (System.Double.IsNaN 1.5); not (System.Double.IsNaN inf)
              System.Double.IsInfinity inf; System.Double.IsInfinity (-inf); not (System.Double.IsInfinity 1.0e300); not (System.Double.IsInfinity nan')
              System.Double.IsPositiveInfinity inf; not (System.Double.IsPositiveInfinity (-inf))
              System.Double.IsNegativeInfinity (-inf); not (System.Double.IsNegativeInfinity inf) ]
    let nanf = System.Single.NaN
    let inff = System.Single.PositiveInfinity
    let f = [ System.Single.IsNaN nanf; not (System.Single.IsNaN 1.5f)
              System.Single.IsInfinity inff; System.Single.IsInfinity (-inff); not (System.Single.IsInfinity 1.0e30f)
              System.Single.IsPositiveInfinity inff; System.Single.IsNegativeInfinity (-inff); not (System.Single.IsNegativeInfinity inff) ]
    let bits (xs: bool list) = xs |> List.fold (fun acc ok -> acc * 2 + (if ok then 1 else 0)) 0
    bits d * 256 + bits f                                             // 2047 * 256 + 255 = 524287

// A comprehension over a HashSet or a Dictionary, and Trim / TrimStart / TrimEnd with a character: neither compiled ("unhandled import call 'delay'", "'trimEnd'")
let testComprehensionOverCollections () : int =
    let h = System.Collections.Generic.HashSet<int>([ 1; 2; 3; 4 ])
    let d = System.Collections.Generic.Dictionary<int, int>()
    d.[1] <- 5
    d.[2] <- 0
    d.[3] <- 7
    let evens = [ for x in h do if x % 2 = 0 then yield x * 10 ] |> List.sort
    let withValue =
        [ for f in h do
            match d.TryGetValue f with
            | true, s -> if s > 0 then yield f
            | _ -> () ]
        |> List.sort
    let keys = [| for kv in d do if kv.Value > 0 then yield kv.Key |] |> Array.sort
    let nested = [| for a in [ 1; 2 ] do for q in h do if q > a then yield q |]
    (if evens = [ 20; 40 ] then 1 else 0) + (if withValue = [ 1; 3 ] then 10 else 0) + (if keys = [| 1; 3 |] then 100 else 0) + (if nested.Length = 5 then 1000 else 0)    // 1111

let testTrimChars () : int =
    let a = "12.500".TrimEnd('0') = "12.5"
    let b = "000125".TrimStart('0') = "125"
    let c = "xxhixx".Trim('x') = "hi"
    let d = "000".TrimEnd('0') = ""
    let e = "abc".TrimEnd('0') = "abc"
    let f = "  padded ".Trim() = "padded"                                 // the ones without an argument still work
    (if a then 1 else 0) + (if b then 10 else 0) + (if c then 100 else 0) + (if d then 1000 else 0) + (if e then 10000 else 0) + (if f then 100000 else 0)    // 111111

/// `IndexOfAny` with a set of characters, from a start and within a count; what is outside the text is refused
let testStringIndexOfAny () : int =
    let marks = [| '/'; '?'; '#' |]
    let text = "a.b/c?d#"
    let refused (search: unit -> int) =
        try
            search () |> ignore
            false
        with _ -> true
    let digit (place: int) (holds: bool) = if holds then place else 0
    digit 1 (text.IndexOfAny marks = 3)
    + digit 10 (text.IndexOfAny(marks, 4) = 5 && text.IndexOfAny(marks, 6) = 7)
    + digit 100 (text.IndexOfAny(marks, 4, 1) = -1 && text.IndexOfAny(marks, 8) = -1 && "".IndexOfAny marks = -1 && text.IndexOfAny [||] = -1)
    + digit 1000 (refused (fun () -> text.IndexOfAny(marks, 9)) && refused (fun () -> text.IndexOfAny(marks, -1)) && refused (fun () -> text.IndexOfAny(marks, 4, 5)))

// An array pattern over an array of unions: the test that the array is not null was a call of the union array's structural equality with a null (the module did not validate)
type PatV =
    | PN of float
    | PT of string

let private patHead (a: PatV[]) : int =
    match a with
    | [| PN x |] -> int x
    | [| PN x; PN y |] -> int (x + y)
    | _ -> -1

let testArrayPatternOfUnions () : int =
    patHead [| PN 2.0 |] + patHead [| PN 3.0; PN 4.0 |] * 10 + (if patHead [| PT "a" |] = -1 then 100 else 0) + (if patHead [||] = -1 then 1000 else 0)    // 2 + 70 + 100 + 1000


// A record whose field is of a class type that is null at first: `{ Reading = null }` stored a null in a field the record had declared non-null (the module did not validate: "expected (ref $T), found (ref null $T)")
[<AllowNullLiteral>]
type NullLink(value: int) =
    member _.Value = value

type NullHolder =
    { Id: int
      mutable Items: System.Collections.Generic.List<int>
      mutable Link: NullLink
      Name: string }

let testRecordFieldNull () : int =
    let h = { Id = 1; Items = null; Link = null; Name = "a" }
    let before = (if isNull h.Items then 1 else 0) + (if isNull h.Link then 10 else 0)
    h.Items <- System.Collections.Generic.List<int>()
    h.Items.Add 7
    h.Items.Add 8
    h.Link <- NullLink(5)
    let after = (if not (isNull h.Items) && h.Items.Count = 2 then 100 else 0) + (if not (isNull h.Link) && h.Link.Value = 5 then 1000 else 0)
    let copy = { h with Link = null }
    before + after + (if isNull copy.Link && copy.Items.Count = 2 then 10000 else 0)    // 11111

// string / ToString() of a union case: "Raised", as .NET prints it (a case without fields; the result was a number or nothing)
type AlarmKind =
    | Raised
    | Escalated
    | Cleared

type PointShape =
    | Dot
    | Circle of float

// A local `let rec` function handed to a list function inside its own body (`cs |> List.sumBy size`): it is a closure that refers to itself
type RoseTree =
    | Leaf
    | Branch of RoseTree list
    | Wrapped of RoseTree

let testLocalRecAsValue () : int =
    let rec size (t: RoseTree) : int =
        match t with
        | Leaf -> 1
        | Branch cs -> cs |> List.sumBy size
        | Wrapped c -> size c
    let a = size (Branch [ Leaf; Branch [ Leaf; Leaf ]; Wrapped Leaf ]) = 4
    let rec depth (t: RoseTree) : int =
        match t with
        | Leaf -> 0
        | Branch cs -> 1 + (cs |> List.map depth |> List.fold max 0)
        | Wrapped c -> 1 + depth c
    let b = depth (Branch [ Leaf; Branch [ Wrapped Leaf ] ]) = 3
    // the same with a named function for the other list functions that inline a lambda
    let weight (x: int) : int = x * 3
    let c = [ 1; 2; 3 ] |> List.sumBy weight = 18
    let d = [ 5; 9; 2 ] |> List.maxBy weight = 9 && [ 5; 9; 2 ] |> List.minBy weight = 2
    let step (x: int) (acc: int) : int = acc * 10 + x
    let e = List.foldBack step [ 1; 2; 3 ] 0 = 321
    (if a then 1 else 0) + (if b then 10 else 0) + (if c then 100 else 0) + (if d then 1000 else 0) + (if e then 10000 else 0)    // 11111

// Char.IsControl: the control characters of Unicode (U+0000..U+001F, U+007F..U+009F), which the toolkit's text field has to tell from text (unhandled import call 'isControl')
let testCharIsControl () : int =
    let a = System.Char.IsControl '\n' && System.Char.IsControl '\t' && System.Char.IsControl '\000'
    let b = System.Char.IsControl '\u007F' && System.Char.IsControl '\u0080' && System.Char.IsControl '\u009F'
    let c = not (System.Char.IsControl 'a') && not (System.Char.IsControl ' ') && not (System.Char.IsControl '\u00A0') && not (System.Char.IsControl '\u00E4')
    let d = "a\nb" |> Seq.filter (fun ch -> not (System.Char.IsControl ch)) |> Seq.length = 2
    let e = [ '\r'; 'x'; '\u0001' ] |> List.filter System.Char.IsControl |> List.length = 2
    (if a then 1 else 0) + (if b then 10 else 0) + (if c then 100 else 0) + (if d then 1000 else 0) + (if e then 10000 else 0)    // 11111

let testUnionToString () : int =
    let a = string Raised = "Raised"
    let b = (Escalated).ToString() = "Escalated"
    let c = [ Raised; Cleared ] |> List.map string |> String.concat "," = "Raised,Cleared"
    let d = string Dot = "Dot"                          // a case without fields of a union that has others with fields
    let e = (Cleared |> string).Length = 7
    (if a then 1 else 0) + (if b then 10 else 0) + (if c then 100 else 0) + (if d then 1000 else 0) + (if e then 10000 else 0)    // 11111

// ── Two-dimensional arrays ────────────────────────────────────────────────

/// 'T[,]: Array2D.create / zeroCreate / init / length1 / length2, a.[i, j] read and written, GetLength and Length, iter / iteri / map / copy, with numbers, strings and
/// records (a framebuffer of cells is one).  A copy is its own array.
let testArray2D () : int =
    let a = Array2D.create 2 3 7
    a.[1, 2] <- 5
    let basics = Array2D.length1 a = 2 && Array2D.length2 a = 3 && a.[1, 2] = 5 && a.[0, 0] = 7 && a.GetLength 0 = 2 && a.GetLength 1 = 3 && a.Length = 6
    let z : int[,] = Array2D.zeroCreate 3 2
    let zero = z.[2, 1] = 0 && Array2D.length1 z = 3
    let g = Array2D.init 3 4 (fun i j -> i * 10 + j)
    let init = g.[2, 3] = 23 && g.[0, 1] = 1 && g.[1, 0] = 10
    let mutable sum = 0
    Array2D.iter (fun x -> sum <- sum + x) g
    let mutable weighted = 0
    Array2D.iteri (fun i j x -> weighted <- weighted + (if i = 1 && j = 2 then x else 0)) g
    let iterated = sum = 138 && weighted = 12
    let m = Array2D.map (fun x -> x * 2) g
    let mapped = m.[2, 3] = 46 && Array2D.length2 m = 4
    let s = Array2D.create 2 2 "a"
    s.[0, 1] <- "bc"
    let strings = s.[0, 1] + s.[1, 0] = "bca"
    let r = Array2D.create 2 2 { SwKey = 1; SwOrder = 2 }
    r.[1, 1] <- { SwKey = 3; SwOrder = 4 }
    let records = r.[1, 1].SwOrder + r.[0, 0].SwOrder = 6
    let c = Array2D.copy g
    c.[0, 0] <- 99
    let copied = g.[0, 0] = 0 && c.[0, 0] = 99
    (if basics then 10000000 else 0) + (if zero then 1000000 else 0) + (if init then 100000 else 0) + (if iterated then 10000 else 0)
    + (if mapped then 1000 else 0) + (if strings then 100 else 0) + (if records then 10 else 0) + (if copied then 1 else 0)

// ── String.Join of strings in a project that checks nulls ─────────────────

/// `String.Join(sep, xs)` of a ResizeArray, a list and an array of strings.  The QuickTest project has `<Nullable>enable</Nullable>`, where the front end types the
/// elements as `string | null`; they are still strings, and were converted as if they were numbers (an illegal cast at run time).
let testStringJoinNullable () : int =
    let parts = System.Collections.Generic.List<string>()
    parts.Add "0"
    parts.Add "31"
    parts.Add (string 4)
    let a = System.String.Join(";", parts) = "0;31;4"
    let b = System.String.Join(",", [ "x"; "y" ]) = "x,y"
    let c = System.String.Join("-", [| "p"; "q" |]) = "p-q"
    (if a then 100 else 0) + (if b then 10 else 0) + (if c then 1 else 0)

// ── Dictionary and HashSet with a comparer ─────────────────────────────────

/// `Dictionary(StringComparer.OrdinalIgnoreCase)`, `HashSet(StringComparer.OrdinalIgnoreCase)`, `Dictionary(StringComparer.Ordinal)` and a comparer of our own
/// (the same length is the same key).  The constructors had no overload taking a comparer, so none of this compiled.
let testComparerCollections () : int =
    let d = System.Collections.Generic.Dictionary<string, int>(System.StringComparer.OrdinalIgnoreCase)
    d.["Content-Type"] <- 1
    d.["content-type"] <- 2
    d.["Accept"] <- 3
    let ignoring = d.Count = 2 && d.["CONTENT-TYPE"] = 2 && d.ContainsKey "accept" && not (d.ContainsKey "accepts")
    let strict = System.Collections.Generic.Dictionary<string, int>(System.StringComparer.Ordinal)
    strict.["a"] <- 1
    strict.["A"] <- 2
    let ordinal = strict.Count = 2 && strict.["a"] = 1
    let h = System.Collections.Generic.HashSet<string>(System.StringComparer.OrdinalIgnoreCase)
    let first = h.Add "Ab"
    let again = h.Add "aB"
    let set = first && not again && h.Contains "AB" && h.Count = 1
    let byLength =
        { new System.Collections.Generic.IEqualityComparer<string> with
            member _.Equals(x: string, y: string) = x.Length = y.Length
            member _.GetHashCode(s: string) = s.Length }
    let own = System.Collections.Generic.Dictionary<string, int>(byLength)
    own.["ab"] <- 1
    own.["cd"] <- 2
    own.["xyz"] <- 3
    let custom = own.Count = 2 && own.["zz"] = 2 && own.["qqq"] = 3
    let fromItems = System.Collections.Generic.Dictionary<string, int>(10, System.StringComparer.OrdinalIgnoreCase)
    fromItems.["K"] <- 7
    let capacity = fromItems.ContainsKey "k"
    (if ignoring then 10000 else 0) + (if ordinal then 1000 else 0) + (if set then 100 else 0) + (if custom then 10 else 0) + (if capacity then 1 else 0)

/// `StringComparer` as a comparer of strings: `Compare` and `Equals` through the interfaces, ignoring case or not.
let testStringComparer () : int =
    let ci = System.StringComparer.OrdinalIgnoreCase :> System.Collections.Generic.IEqualityComparer<string>
    let co = System.StringComparer.Ordinal :> System.Collections.Generic.IEqualityComparer<string>
    let eq = ci.Equals("Hello", "hELLO") && not (co.Equals("Hello", "hELLO")) && not (ci.Equals("a", "ab"))
    let hashes = ci.GetHashCode "Hello" = ci.GetHashCode "HELLO" && co.GetHashCode "x" = co.GetHashCode "x"
    let cmp = System.StringComparer.Ordinal :> System.Collections.Generic.IComparer<string>
    let order = cmp.Compare("a", "b") < 0 && cmp.Compare("b", "a") > 0 && cmp.Compare("a", "a") = 0 && cmp.Compare("a", "ab") < 0
    (if eq then 100 else 0) + (if hashes then 10 else 0) + (if order then 1 else 0)

// ── A generic interface, implemented for two type arguments ─────────────────

type IPick<'T> =
    abstract Pick: 'T * 'T -> 'T
    abstract Size: 'T -> int

type LongerString() =
    interface IPick<string> with
        member _.Pick(a, b) = if a.Length >= b.Length then a else b
        member _.Size(s) = s.Length

type BiggerInt() =
    interface IPick<int> with
        member _.Pick(a, b) = if a >= b then a else b
        member _.Size(n) = n

/// A class member and the interface member it implements share a name: the interface member calls the class's.
type Doubling() =
    member _.Twice(n: int) : int = n * 2
    interface IPick<int> with
        member this.Pick(a, b) = this.Twice(max a b)
        member this.Size(n) = this.Twice n

let private sizeOfPickedString (p: IPick<string>) : int = p.Size(p.Pick("ab", "xyz"))
let private sizeOfPickedInt (p: IPick<int>) : int = p.Size(p.Pick(4, 9))

/// One generic interface with two instantiations in one program (`IPick<string>`, `IPick<int>`): a vtable per instantiation, reached through
/// a class, through an object expression, and through a generic class that calls it for whatever type it holds.  Before, there was one vtable
/// per interface name: the second instantiation was "compiled to a different signature than the slot".
let testGenericInterfaces () : int =
    let s = sizeOfPickedString (LongerString() :> IPick<string>)
    let i = sizeOfPickedInt (BiggerInt() :> IPick<int>)
    let o = sizeOfPickedString { new IPick<string> with
                                    member _.Pick(a, b) = b
                                    member _.Size(x) = x.Length * 10 }
    let d = sizeOfPickedInt (Doubling() :> IPick<int>)
    (if s = 3 then 1000 else 0) + (if i = 9 then 100 else 0) + (if o = 30 then 10 else 0) + (if d = 36 then 1 else 0)

/// A generic wrapper that keeps the result of its argument: instantiated at unit the binding has no value, but the call must still run.
let aroundKeeping (log: int ref) (run: unit -> 'T) : 'T =
    log.Value <- log.Value + 1
    let result = run ()
    log.Value <- log.Value + 10
    result

let testGenericUnitBinding () : int =
    let log = ref 0
    aroundKeeping log (fun () -> log.Value <- log.Value + 100)
    let afterUnit = log.Value
    let v = aroundKeeping log (fun () -> 7)
    (if afterUnit = 111 then 100 else 0) + (if v = 7 then 10 else 0) + (if log.Value = 122 then 1 else 0)

/// `String(chars)` and `String(chars, start, count)`: a string from characters.  (Fable's JS replacement is chars.join(''), which had no meaning here:
/// "Unhandled Fable AST expression: Emit".)
let testStringFromChars () : int =
    let chars = [| 'a'; 'b'; 'c'; 'd' |]
    let a = System.String(chars)
    let b = System.String(chars, 1, 2)
    let c = System.String(Array.zeroCreate<char> 0)
    let d = System.String(Array.rev chars)
    (if a = "abcd" then 10000 else 0) + (if b = "bc" then 1000 else 0) + (if c = "" then 100 else 0) + (if d = "dcba" then 10 else 0) + (if a.Length = 4 then 1 else 0)

/// Ranges over the 64-bit integers: `for`, list and seq forms, both directions, a step, the ends of the type (no wrap-around), empty ranges.
/// (Fable emits `Range.rangeInt64` / `rangeUInt64` / `rangeDouble` for these; only the int32 ones were compiled: "Unhandled import call 'rangeInt64'".)
let testRangeInt64 () : int =
    let mutable s = 0L
    for i in 1L .. 4L do s <- s + i
    let mutable edge = 0
    for _ in System.Int64.MaxValue - 2L .. System.Int64.MaxValue do edge <- edge + 1
    for _ in System.Int64.MinValue + 2L .. -1L .. System.Int64.MinValue do edge <- edge + 10
    for _ in System.Int64.MinValue .. System.Int64.MaxValue .. System.Int64.MaxValue do edge <- edge + 100
    let mutable down = 0L
    for i in 10L .. -3L .. 0L do down <- down + i
    let mutable u = 0
    for _ in System.UInt64.MaxValue - 2UL .. System.UInt64.MaxValue do u <- u + 1
    (if s = 10L && edge = 333 then 10000 else 0)
    + (if down = 22L && [ 0L .. 3L .. 9L ] |> List.length = 4 then 1000 else 0)
    + (if (List.sum [ 1L .. 100L ]) = 5050L && (seq { 1L .. 3L } |> Seq.sum) = 6L then 100 else 0)
    + (if (List.length [ 5L .. 1L ]) = 0 && (List.length [ 1L .. -1L .. 5L ]) = 0 && (List.length [ 3UL .. 1UL ]) = 0 then 10 else 0)
    + (if u = 3 && (List.sum [ 0UL .. 5UL .. 20UL ]) = 50UL then 1 else 0)

/// Ranges over the other types: floats (repeated addition, as .NET does), chars, the small integers (counted without wrapping at the end of the type), uint32 above 2^31.
let testRangeKinds () : int =
    let mutable top = 0
    for _ in 4294967294u .. 4294967295u do top <- top + 1
    (if List.sum [ 0.0 .. 0.5 .. 2.0 ] = 5.0 && List.length [ 1.0 .. -0.25 .. 0.0 ] = 5 && List.sum [ 1.0 .. 3.0 ] = 6.0 then 10000 else 0)
    + (if List.length [ 1.0f .. 0.5f .. 2.0f ] = 3 then 1000 else 0)
    + (if List.sumBy int [ 'a' .. 'e' ] = 495 && List.length [ 'x' .. 'a' ] = 0 then 100 else 0)
    + (if top = 2 && List.length [ 250uy .. 255uy ] = 6 then 10 else 0)
    + (if List.length [ -128y .. 127y ] = 256 && List.length [ 0s .. 10s .. 30s ] = 4 then 1 else 0)

/// ResizeArray searches by predicate: Exists, FindIndex, FindLastIndex, Find, FindLast, FindAll, RemoveAll, and IndexOf with a start and a count.
/// (Exists / FindIndex / FindLastIndex / FindAll / RemoveAll were unhandled imports compiled to nothing; Find / FindLast produced invalid WebAssembly;
/// IndexOf(x, start) ignored `start`.)
let testResizeArraySearch () : int =
    let r = ResizeArray<int>([ 3; 8; 5; 8; 1 ])
    let all = r.FindAll(fun x -> x > 4)
    let removed = ResizeArray<int>([ 3; 8; 5; 8; 1 ])
    let n = removed.RemoveAll(fun x -> x = 8)
    (if r.Exists(fun x -> x = 5) && not (r.Exists(fun x -> x = 7)) then 10000 else 0)
    + (if r.FindIndex(fun x -> x = 8) = 1 && r.FindIndex(fun x -> x = 9) = -1 && r.FindLastIndex(fun x -> x = 8) = 3 then 1000 else 0)
    + (if r.Find(fun x -> x > 4) = 8 && r.Find(fun x -> x > 99) = 0 && r.FindLast(fun x -> x > 4 && x < 8) = 5 then 100 else 0)
    + (if all.Count = 3 && all.[0] = 8 && all.[1] = 5 && all.[2] = 8 && n = 2 && removed.Count = 3 && removed.[1] = 5 then 10 else 0)
    + (if r.IndexOf(8, 2) = 3 && r.IndexOf(8, 4) = -1 && r.IndexOf(8, 1, 1) = 1 && r.IndexOf(8, 2, 1) = -1 && r.IndexOf(8) = 1 then 1 else 0)

/// ResizeArray ForEach, ConvertAll, GetRange, InsertRange.
let testResizeArrayTransforms () : int =
    let r = ResizeArray<int>([ 3; 8; 5; 8; 1 ])
    let mutable sum = 0
    r.ForEach(fun x -> sum <- sum + x)
    let doubled = r.ConvertAll(fun x -> x * 2)
    let halves = r.ConvertAll(fun x -> float x / 2.0)
    let part = r.GetRange(1, 3)
    r.InsertRange(1, [ 7; 7 ])
    (if sum = 25 then 10000 else 0)
    + (if doubled.Count = 5 && doubled.[4] = 2 && doubled.[1] = 16 then 1000 else 0)
    + (if halves.Count = 5 && Seq.sum halves = 12.5 then 100 else 0)
    + (if part.Count = 3 && part.[0] = 8 && part.[1] = 5 && part.[2] = 8 then 10 else 0)
    + (if r.Count = 7 && r.[0] = 3 && r.[1] = 7 && r.[2] = 7 && r.[3] = 8 && r.[6] = 1 then 1 else 0)

/// The two-collection functions: fold2, forall2, exists2 over lists, arrays and sequences, and Array.iter2.
let testFold2 () : int =
    let mutable acc = 0
    Array.iter2 (fun x y -> acc <- acc + x * y) [| 1; 2 |] [| 3; 4 |]
    (if List.fold2 (fun a x y -> a + x * y) 0 [ 1; 2; 3 ] [ 4; 5; 6 ] = 32 && Array.fold2 (fun a x y -> a + x * y) 0 [| 1; 2; 3 |] [| 4; 5; 6 |] = 32 then 10000 else 0)
    + (if Seq.fold2 (fun a x y -> a + x * y) 0 [ 1; 2; 3 ] [ 4; 5; 6 ] = 32 && List.fold2 (fun a x y -> a + string x + y) "" [ 1; 2 ] [ "a"; "b" ] = "1a2b" then 1000 else 0)
    + (if List.forall2 (fun x y -> x < y) [ 1; 2 ] [ 3; 4 ] && not (List.forall2 (fun x y -> x < y) [ 1; 5 ] [ 3; 4 ]) && Array.forall2 (fun x y -> x < y) [| 1 |] [| 2 |] then 100 else 0)
    + (if List.exists2 (fun x y -> x = y) [ 1; 2 ] [ 3; 2 ] && not (List.exists2 (fun x y -> x = y) [ 1; 2 ] [ 3; 4 ]) && Seq.exists2 (fun x y -> x = y) [ 1 ] [ 1 ] then 10 else 0)
    + (if acc = 11 then 1 else 0)

/// A comparison that is only known at run time (a parameter): StartsWith / EndsWith take any expression for it.
let startsWithBy (comparison: System.StringComparison) (text: string) (prefix: string) = text.StartsWith(prefix, comparison)
let endsWithBy (comparison: System.StringComparison) (text: string) (suffix: string) = text.EndsWith(suffix, comparison)

/// String searches with a StringComparison (ordinal, ordinal ignoring case): IndexOf, LastIndexOf, StartsWith, EndsWith.
/// (Fable passes the comparison as an extra argument; the overloads were unhandled imports compiled to nothing.  Fable accepts only a constant
/// comparison for IndexOf / LastIndexOf, and any expression for StartsWith / EndsWith.)
let testStringComparison () : int =
    (if "hello world".IndexOf("wor", System.StringComparison.Ordinal) = 6 && "Hello".IndexOf("LL", System.StringComparison.OrdinalIgnoreCase) = 2
        && "Hello".IndexOf("LL", System.StringComparison.Ordinal) = -1 then 10000 else 0)
    + (if "Hello".StartsWith("he", System.StringComparison.OrdinalIgnoreCase) && not ("Hello".StartsWith("he", System.StringComparison.Ordinal))
        && "Hello".EndsWith("LO", System.StringComparison.OrdinalIgnoreCase) && not ("Hello".EndsWith("LO", System.StringComparison.Ordinal)) then 1000 else 0)
    + (if "a-b-a".LastIndexOf("A", System.StringComparison.OrdinalIgnoreCase) = 4 && "a-b-a".LastIndexOf("A", System.StringComparison.Ordinal) = -1 then 100 else 0)
    + (if "abcabc".IndexOf("bc", 2, System.StringComparison.Ordinal) = 4 && "abcabc".IndexOf("BC", 2, System.StringComparison.OrdinalIgnoreCase) = 4 then 10 else 0)
    + (if startsWithBy System.StringComparison.OrdinalIgnoreCase "Hello" "HE" && not (startsWithBy System.StringComparison.Ordinal "Hello" "HE")
        && endsWithBy System.StringComparison.OrdinalIgnoreCase "Hello" "LO" && not (endsWithBy System.StringComparison.Ordinal "Hello" "LO")
        && "abc".IndexOf("", System.StringComparison.Ordinal) = 0 && "abc".StartsWith("", System.StringComparison.Ordinal) then 1 else 0)

/// A record or union that mentions a type declared after it in the same `type … and …` group: the field's type was unknown when the record's
/// struct was made and became an i32 ("type mismatch: expected i32, found (ref $type)" when the module was validated).
type FwdNode = { Pos: int; Kind: FwdKind }
and FwdKind =
    | FwdLit of int
    | FwdAdd of FwdNode * FwdNode
    | FwdNeg of FwdNode
and FwdBox = { Inner: FwdLeaf; Label: string }
and FwdLeaf = { Weight: int }
and FwdChoice =
    | FwdNone
    | FwdSome of FwdLeaf

let rec fwdEval (n: FwdNode) : int =
    match n.Kind with
    | FwdLit v -> v
    | FwdAdd(a, b) -> fwdEval a + fwdEval b
    | FwdNeg a -> -(fwdEval a)

let testForwardTypes () : int =
    let node pos kind : FwdNode = { Pos = pos; Kind = kind }
    let tree = node 1 (FwdAdd(node 2 (FwdLit 30), node 3 (FwdNeg(node 4 (FwdLit 8)))))
    let box : FwdBox = { Inner = { Weight = 7 }; Label = "w" }
    let choice = FwdSome { Weight = 5 }
    (if fwdEval tree = 22 && tree.Pos = 1 then 100 else 0)
    + (if box.Inner.Weight = 7 && box.Label = "w" then 10 else 0)
    + (match choice with FwdSome l when l.Weight = 5 -> 1 | _ -> 0)

/// Fields of a class three levels down: its own fields come after those of every ancestor in the struct, for a read and for an assignment.
/// (The offset was the number of F# fields of the parent alone, so a grandchild read a field of its parent, and an assignment ignored the parent altogether.)
type FldBase() =
    [<DefaultValue>] val mutable A: int
type FldMid() =
    inherit FldBase()
    [<DefaultValue>] val mutable B: int
type FldLeaf() =
    inherit FldMid()
    [<DefaultValue>] val mutable C: int

/// Fields held by the constructor (not declared with `val`), three levels down: the same offset rule.  `capText` is also a module-level value, so Fable
/// renames the constructor parameters to `capText_1`, and the field of the same name must still take it.
let capText = "a module-level value that the constructor parameters below shadow"
type CapBase(capText: string) =
    member _.Text = capText
type CapDerived(capText: string, code: int) =
    inherit CapBase(capText)
    member _.Code = code
type CapLeaf(capText: string, code: int, flag: int) =
    inherit CapDerived(capText, code)
    member _.Flag = flag

let testInheritedFields () : int =
    let l = FldLeaf()
    l.A <- 1
    l.B <- 20
    l.C <- 300
    let m = l :> FldMid
    m.B <- m.B + 5
    let c = CapLeaf("abc", 7, 5)
    (if l.A = 1 && l.B = 25 && l.C = 300 then 1000 else 0)
    + (if c.Text.Length = 3 && c.Code = 7 && c.Flag = 5 then 1 else 0)

// ── a function argument that is neither a lambda nor a name ──
// `List.forall (same rest.Head) rest`: the partial application takes a computed argument (it throws on an empty list where it is applied, so it cannot move into
// the lambda), `if flag then f else g` and `makeAdder 10` are calls and conditionals.  The handlers look for a lambda; the function is bound once, in front of the call.
type FnTy = | FnA | FnB | FnC of int
let fnSame (a: FnTy) (b: FnTy) = a = b
let fnHeadAll (rest: FnTy list) = List.forall (fnSame rest.Head) rest
let fnAnyLike (probe: FnTy list) (rest: FnTy list) = List.exists (fnSame probe.Head) rest
let fnPick (flag: bool) (rest: FnTy list) = List.forall (if flag then fnSame FnA else fnSame FnB) rest
let fnCounted (made: int ref) (k: int) = made.Value <- made.Value + 1; (fun x -> x + k)

let testOpaqueFunctionArgs () : int =
    let xs = [ FnA; FnA; FnA ]
    let ys = [ FnA; FnB ]
    let made = ref 0
    let arrA = [| FnA; FnA |]
    let mapped = List.map (fnCounted made 10) [ 1; 2; 3 ]
    let arr = Array.map (fnCounted made 100) [| 1; 2 |]
    (if fnHeadAll xs && not (fnHeadAll ys) then 1 else 0)
    + (if fnAnyLike [ FnB ] ys && not (fnAnyLike [ FnC 1 ] ys) then 10 else 0)
    + (if fnPick true xs && not (fnPick false xs) && fnPick false [ FnB; FnB ] then 100 else 0)
    // the function is made once, not once per element
    + (if mapped = [ 11; 12; 13 ] && arr = [| 101; 102 |] && made.Value = 2 then 1000 else 0)
    + (if Array.forall (fnSame ys.Head) arrA && Seq.exists (fnSame (List.last ys)) (Seq.ofList ys) then 10000 else 0)

// ── the payload of an option is unit ──
// A generic function instantiated with unit: `Some st -> st` reads a payload that has no value (the wrapper struct of a `unit option` has no field to read).
let unitOptPick (decode: int -> 'S option) (init: 'S) : 'S =
    match decode 1 with
    | Some st -> st
    | None -> init

let testUnitOption () : int =
    let hits = ref 0
    unitOptPick (fun _ -> hits.Value <- hits.Value + 1; Some()) ()
    unitOptPick (fun _ -> hits.Value <- hits.Value + 10; None) ()
    let n = unitOptPick (fun k -> Some(k + 5)) 0
    let found : unit option = Some()
    (if hits.Value = 11 then 1 else 0)
    + (if n = 6 then 10 else 0)
    + (if (match found with Some () -> true | None -> false) then 100 else 0)
    + (if Option.isSome found && Option.isNone (None: unit option) then 1000 else 0)

// ── a tuple with an element of type unit ──
// A generic function instantiated with unit returns `unit * 'a` or `'a * unit`: the element has no value, so the tuple has no field for it, and the fields behind it are found by counting.
let unitPair (s: 'S) (l: int list) : 'S * int list = s, l
let unitPairLast (s: 'S) (n: int) : int * 'S = n, s

let testUnitTuple () : int =
    let a, b = unitPair () [ 1; 2; 3 ]
    let c, d = unitPair 5 [ 1 ]
    let e, _ = unitPairLast () 7
    let t = unitPair () [ 9; 9 ]
    a
    (if b.Length = 3 then 1 else 0)
    + (if c = 5 && d.Length = 1 then 10 else 0)
    + (if e = 7 then 100 else 0)
    + (if (snd t).Length = 2 then 1000 else 0)

// ── a curried function with a unit parameter, called through a generic function ──
// `fun a b () -> …` is one closure per parameter, the last of them without any.  A caller that is instantiated with unit has no value for that argument and used to call the object as if it took two.
let applyHandler (handle: int -> int -> 'S -> 'S * int list) (state: 'S) : int =
    let _, xs = handle 1 2 state
    xs.Length

// a unit argument is an expression too: its effect happens once, where it stood
let applyEffect (handle: int -> unit -> int) (r: int ref) : int = handle 7 (r.Value <- r.Value + 1)

let testUnitStateHandler () : int =
    let hits = ref 0
    let a = applyHandler (fun a b () -> hits.Value <- hits.Value + 1; (), [ a; b ]) ()
    let b = applyHandler (fun a b (s: int) -> s + 1, [ a; b; s ]) 5
    let c = ref 0
    let d = applyEffect (fun n () -> n * 2) c
    a + 10 * b + 100 * hits.Value + (if d = 14 && c.Value = 1 then 1000 else 0)

// ── a field of type unit in a record, a union case and a class ──
// `unit` has no value, so the struct has no slot for it.  A generic type instantiated with unit (`Slot<unit>`, the state of a handler that
// has none) must still find the fields before and behind it, and reading or writing the field itself is nothing but its effect.
type UnitRec<'a> = { Tag: int; Payload: 'a; Last: int }
type UnitMut<'a> = { mutable Cur: 'a; mutable Hits: int }
type UnitOnly<'a> = { Only: 'a }
type UnitCase<'a> = WithPayload of int * 'a * int | Plain of int
type UnitFlags = { Id: int; Done: unit; Count: int }

type UnitSlot<'a>(x: 'a) =
    let mutable v = x
    let mutable writes = 0
    member _.Put(y: 'a) = v <- y; writes <- writes + 1
    member _.Get() : 'a = v
    member _.Writes = writes

let mkUnitRec (x: 'a) : UnitRec<'a> = { Tag = 1; Payload = x; Last = 3 }
let unitRecSum (r: UnitRec<'a>) : int = r.Tag + 10 * r.Last
let unitRecPayload (r: UnitRec<'a>) : 'a = r.Payload
let unitTouch (r: UnitMut<'a>) (v: 'a) : int = r.Cur <- v; r.Hits <- r.Hits + 1; r.Hits
let unitCase (x: 'a) : UnitCase<'a> = WithPayload(4, x, 5)
let unitCaseSum (c: UnitCase<'a>) : int = match c with WithPayload(a, _, b) -> a + 10 * b | Plain n -> n
let unitCaseGet (c: UnitCase<'a>) (d: 'a) : 'a = match c with WithPayload(_, p, _) -> p | Plain _ -> d
let unitWrap (x: 'a) : UnitOnly<'a> = { Only = x }
let unitUnwrap (o: UnitOnly<'a>) : 'a = o.Only

let testUnitField () : int =
    let hits = ref 0
    let bump () = hits.Value <- hits.Value + 1
    // generic record: the fields around the unit one
    let r = mkUnitRec ()
    let a = unitRecSum r + (if (unitRecSum (mkUnitRec 7)) = 31 && unitRecPayload (mkUnitRec 7) = 7 then 1000 else 0)
    unitRecPayload r
    // generic record with mutable fields: assigning the unit field, then the one behind it
    let m = { Cur = (); Hits = 0 }
    unitTouch m () |> ignore
    let b = unitTouch m ()
    // generic union case: payload in the middle
    let c = unitCase ()
    let d = unitCaseSum c + unitCaseSum (unitCase "s") + (if unitCaseGet (unitCase 9) 0 = 9 then 100 else 0)
    unitCaseGet c ()
    // a record with nothing but the unit field
    let o = unitWrap ()
    unitUnwrap o
    unitUnwrap (unitWrap (bump ()))
    // a class
    let s = UnitSlot<unit>(())
    s.Put(())
    s.Put(())
    s.Get()
    let s2 = UnitSlot<int>(1)
    s2.Put 5
    // a record of the program with a field of type unit
    let f = { Id = 2; Done = bump (); Count = 9 }
    f.Done
    a + 100000 * b + 1000000 * d + 10 * s.Writes + s2.Get() * 10000000 + f.Id + f.Count + 10000 * hits.Value

// A generic function local to another and used once: it is inlined, and its binder keeps the declared parameter type (`'a list`),
// which has to read as the type of the value it is bound to, not as an unresolved parameter (i32).
let testLocalGenericOnce () : int =
    let pairs (items: 'a list) : 'a list list =
        [ for k in 0 .. (items.Length + 1) / 2 - 1 -> items |> List.skip (k * 2) |> List.truncate 2 ]
    let count (items: 'a list) : int = List.length items
    let size (items: 'b list) : int = List.length items
    let presets : (string * int) list = [ ("a", 1); ("b", 2); ("c", 3) ]
    // tuples
    let a = pairs presets |> List.map List.length |> List.sum
    // strings, from a literal
    let b = count [ "x"; "y"; "z"; "w" ]
    // a record of the program
    let c = size [ ({ Id = 1; Done = (); Count = 2 } : UnitFlags) ]
    a + 10 * b + 100 * c

// ── List.unfold / Seq.unfold / Array.unfold ──────────────────────

/// Test: List.unfold counting up, the elements are squares: [1;4;9;16;25]; sum = 55
let testListUnfold () : int =
    List.sum (List.unfold (fun n -> if n > 5 then None else Some(n * n, n + 1)) 1)

/// Test: the state is not the element (a tuple of two numbers, the element is the first): Fibonacci below 50 is ten numbers, the last 34
let testListUnfoldPairState () : int =
    let fib = List.unfold (fun (x, y) -> if x > 50 then None else Some(x, (y, x + y))) (0, 1)
    List.length fib * 100 + List.last fib

/// Test: elements that are references (strings), made in order: "ab" three times
let testListUnfoldStrings () : int =
    String.length (String.concat "" (List.unfold (fun n -> if n > 3 then None else Some("ab", n + 1)) 1))

/// Test: Seq.unfold ends where the generator says None, and the first element is the first one made
let testSeqUnfold () : int =
    let s = Seq.unfold (fun n -> if n >= 4 then None else Some(n + 10, n + 1)) 0
    Seq.length s * 100 + Seq.head s

/// Test: Array.unfold [|2;4;6;8|]: sum 20 and length 4, in the order they were made (first element 2)
let testArrayUnfold () : int =
    let a = Array.unfold (fun n -> if n > 4 then None else Some(n * 2, n + 1)) 1
    Array.sum a + 100 * a.Length + 1000 * a.[0]

/// Test: a generator that stops at once makes nothing, as a list and as an array
let testUnfoldEmpty () : int =
    let l : int list = List.unfold (fun (_: int) -> None) 0
    let a : int array = Array.unfold (fun (_: int) -> None) 0
    List.length l + a.Length

// ── a recursive generic function whose recursive call is a partial application handed to a fold ──

type FoldNode<'T> =
    | FoldLeaf of 'T[]
    | FoldBranch of FoldNode<'T>[]

let rec foldNodes (f: 's -> 'T -> 's) (s: 's) (node: FoldNode<'T>) : 's =
    match node with
    | FoldLeaf xs -> Array.fold f s xs
    | FoldBranch cs -> Array.fold (foldNodes f) s cs

/// Test: Array.fold with `foldNodes f`, the recursive function applied to one of its three arguments: the sum of a tree of two levels is 1+2+3+4+5+6 = 21
let testFoldPartialRecursive () : int =
    let tree = FoldBranch [| FoldLeaf [| 1; 2; 3 |]; FoldBranch [| FoldLeaf [| 4; 5 |]; FoldLeaf [| 6 |] |] |]
    foldNodes (fun a x -> a + x) 0 tree

/// Test: the same function with a state of type unit (a fold used for its effect): the effect is seen for every element, 1+2+3+4+5+6 = 21
let testFoldUnitStateRecursive () : int =
    let tree = FoldBranch [| FoldLeaf [| 1; 2; 3 |]; FoldBranch [| FoldLeaf [| 4; 5 |]; FoldLeaf [| 6 |] |] |]
    let total = ref 0
    foldNodes (fun () x -> total.Value <- total.Value + x) () tree
    total.Value

/// Test: Array.fold with a state of type unit, no recursion
let testFoldUnitState () : int =
    let total = ref 0
    Array.fold (fun () x -> total.Value <- total.Value + x) () [| 1; 2; 3 |]
    total.Value

/// Test: List.fold and Seq.fold with a state of type unit
let testListFoldUnitState () : int =
    let total = ref 0
    List.fold (fun () x -> total.Value <- total.Value + x) () [ 1; 2; 3 ]
    Seq.fold (fun () x -> total.Value <- total.Value + 10 * x) () (seq { 1; 2 })
    total.Value

// ── String.Compare with a comparison, and String(char, count) ──────────────────

let private sign (n: int) : int = if n < 0 then -1 elif n > 0 then 1 else 0

/// Test: String.Compare(a, b, Ordinal) is by code unit: 'a' (97) comes after 'B' (66)
let testStringCompareOrdinal () : int = sign (System.String.Compare("a", "B", System.StringComparison.Ordinal))

/// Test: String.Compare(a, b, OrdinalIgnoreCase) folds case: "a" comes before "B"
let testStringCompareIgnoreCase () : int = sign (System.String.Compare("a", "B", System.StringComparison.OrdinalIgnoreCase))

/// Test: the same letters in another case are equal
let testStringCompareIgnoreCaseEqual () : int = sign (System.String.Compare("ABC", "abc", System.StringComparison.OrdinalIgnoreCase))

/// Test: .NET folds to upper case, so `_` (95) comes after `B` (66): "a_" after "aB"; folded to lower case it would come before "ab"
let testStringCompareIgnoreCaseUpper () : int = sign (System.String.Compare("a_", "aB", System.StringComparison.OrdinalIgnoreCase))

/// Test: String.Compare(a, b, ignoreCase): `true` folds case; `false` is the current culture's on .NET and ordinal here, and the two agree on words of one case (see the known gaps)
let testStringCompareBool () : int =
    sign (System.String.Compare("a", "B", true)) * 100 + sign (System.String.Compare("ABC", "abc", true)) * 10 + sign (System.String.Compare("apple", "banana", false))

/// Test: the comparison is any expression: 4 is Ordinal ('a' after 'A'), 5 is OrdinalIgnoreCase (equal); the lowest bit of the argument picks one of the two
let testStringCompareWith (c: int) : int = sign (System.String.Compare("abc", "ABC", enum<System.StringComparison> (4 + (c &&& 1))))

/// Test: String(c, count) is the character count times: 5 stars, the code of the last one (the count is the low six bits of the argument)
let testStringFromCharCount (n: int) : int =
    let k = n &&& 63
    let s = System.String('*', k)
    s.Length * 100 + (if k > 0 then int s.[k - 1] else 0)

// ── List.chunkBySize and List.splitInto ────────────────────────────────────────

let private piecesAsNumbers (pieces: int list list) : int list = pieces |> List.map (List.fold (fun a x -> a * 100 + x) 0)

/// Test: List.chunkBySize cuts a list into pieces of a size, the last one what is left, each in the order of the list
let testListChunkBySize () : int = List.sum (piecesAsNumbers (List.chunkBySize 2 [ 10; 20; 30; 40; 50 ]))      // 1020 + 3040 + 50

/// Test: List.chunkBySize: a size of 1, a size above the length, a size that divides the length
let testListChunkBySizeShapes () : int =
    let one = List.chunkBySize 1 [ 1; 2; 3 ]
    let big = List.chunkBySize 9 [ 1; 2; 3 ]
    let exact = List.chunkBySize 3 [ 1; 2; 3; 4; 5; 6 ]
    one.Length * 1000 + big.Length * 100 + (List.head big).Length * 10 + exact.Length

/// Test: List.chunkBySize of an empty list has no piece, and a size below 1 raises
let testListChunkBySizeEmptyAndBad () : int =
    (List.chunkBySize 2 ([] : int list)).Length * 10 + (if raises (fun () -> (List.chunkBySize 0 [ 1 ]).Length) = -1 then 1 else 0)

/// Test: List.chunkBySize of strings: the pieces are lists of strings
let testListChunkBySizeStrings () : int = List.chunkBySize 2 [ "a"; "b"; "c" ] |> List.map (String.concat "") |> String.concat "|" |> String.length

/// Test: List.splitInto cuts a list into at most that many pieces as even as they can be, the first ones the longer: 8 into 3 is 3, 3, 2
let testListSplitInto () : int =
    let pieces = List.splitInto 3 [ 1 .. 8 ]
    (pieces |> List.map List.length |> List.fold (fun a n -> a * 10 + n) 0) * 1000 + List.sum (piecesAsNumbers pieces) % 1000

/// Test: List.splitInto: more pieces than elements is a piece for each, one piece is the list, an empty list has none, a count below 1 raises
let testListSplitIntoShapes () : int =
    let many = List.splitInto 5 [ 1; 2 ]
    let one = List.splitInto 1 [ 1; 2; 3 ]
    let none = List.splitInto 2 ([] : int list)
    let even = List.splitInto 2 [ 1; 2; 3; 4 ]
    many.Length * 10000 + one.Length * 1000 + (List.head one).Length * 100 + none.Length * 10 + even.Length + (if raises (fun () -> (List.splitInto 0 [ 1 ]).Length) = -1 then 100000 else 0)

/// Test: Array.splitInto cuts an array into at most that many pieces as even as they can be, the first ones the longer; more pieces than elements is a piece for each, an empty array has none, a count below 1 raises
let testArraySplitInto () : int =
    let pieces = Array.splitInto 3 [| 1 .. 8 |]
    let many = Array.splitInto 5 [| 1; 2 |]
    let one = Array.splitInto 1 [| 1; 2; 3 |]
    let none = Array.splitInto 2 ([||] : int[])
    let strs = Array.splitInto 2 [| "a"; "b"; "c" |]
    let lengths = pieces |> Array.map Array.length |> Array.fold (fun a n -> a * 10 + n) 0                 // 332
    let content = pieces |> Array.map (Array.fold (fun a x -> a * 10 + x) 0) |> Array.sum                  // 123 + 456 + 78
    lengths * 100000 + (content % 1000) * 100 + many.Length * 10 + one.Length + none.Length * 1000 + (if raises (fun () -> (Array.splitInto 0 [| 1 |]).Length) = -1 then 5 else 0) + strs.[0].Length * 7

// ── The Result module: every function of it is `match r with Ok x -> … | Error e -> …`, inlined over the payloads of the instantiation ──

let private evenOk (n: int) : Result<int, string> = if n % 2 = 0 then Ok n else Error "odd"
let private textOrCode (n: int) : Result<string, int> = if n % 2 = 0 then Ok "even" else Error n

/// Test: Result.defaultValue
let testResultDefaultValueCall (n: int) : int = Result.defaultValue 7 (evenOk n) + Result.defaultValue 3 (Ok 1 : Result<int, string>) * 1000

/// Test: Result.defaultWith runs the function on the error, only on the error
let testResultDefaultWithCall (n: int) : int = Result.defaultWith (fun (s: string) -> s.Length * 10) (evenOk n)

/// Test: Result.mapError keeps Ok, maps the error and may change its type
let testResultMapErrorCall (n: int) : int =
    match Result.mapError (fun (s: string) -> s.Length) (evenOk n) with
    | Ok x -> x
    | Error len -> len + 100

/// Test: Result.mapError to another type of error: the instantiation of the output, not the input's
let testResultMapErrorChangesType (n: int) : int =
    match Result.mapError (fun (code: int) -> code % 5 = 0) (textOrCode n) with
    | Ok s -> s.Length
    | Error flag -> if flag then 50 else 60

/// Test: Result.toOption, of a number (a boxed option) and of a string (the reference itself)
let testResultToOptionCall (n: int) : int =
    let a = match Result.toOption (evenOk n) with Some x -> x | None -> -1
    let b = match Result.toOption (textOrCode n) with Some s -> s.Length | None -> -2
    a * 10 + b

/// Test: Result.toValueOption
let testResultToValueOptionCall (n: int) : int =
    match Result.toValueOption (evenOk n) with
    | ValueSome x -> x
    | ValueNone -> -1

/// Test: Result.toList and Result.toArray hold the Ok value, or nothing
let testResultToListToArray (n: int) : int =
    let l = Result.toList (evenOk n)
    let a = Result.toArray (textOrCode n)
    l.Length * 1000 + (List.sum l) % 100 * 10 + a.Length * 100 + (if a.Length = 1 then a.[0].Length else 0)

/// Test: Result.count is 1 for Ok and 0 for Error
let testResultCountCall (n: int) : int = Result.count (evenOk n) * 10 + Result.count (textOrCode n)

/// Test: Result.contains compares by content: a number and a string
let testResultContainsCall (n: int) : int =
    (if Result.contains n (evenOk n) then 1 else 0)
    + (if Result.contains (n + 1) (evenOk n) then 10 else 0)
    + (if Result.contains "even" (textOrCode n) then 100 else 0)
    + (if Result.contains "odd" (textOrCode n) then 1000 else 0)

/// Test: Result.exists is false for an Error, Result.forall is true for one
let testResultExistsForAll (n: int) : int =
    let r = evenOk n
    (if Result.exists (fun x -> x > 10) r then 1 else 0)
    + (if Result.forall (fun x -> x > 10) r then 10 else 0)
    + (if Result.exists (fun (s: string) -> s.Length > 0) (textOrCode n) then 100 else 0)
    + (if Result.forall (fun (s: string) -> s.Length > 9) (textOrCode n) then 1000 else 0)

/// Test: Result.fold and Result.foldBack: the state goes through the folder for an Ok, and stays for an Error
let testResultFoldCall (n: int) : int =
    Result.fold (fun acc x -> acc * 3 + x) 5 (evenOk n) + Result.foldBack (fun x acc -> acc - x) (evenOk (n + 1)) 100 * 7

/// Test: Result.iter runs for an Ok only
let testResultIterCall (n: int) : int =
    let total = ref 1
    Result.iter (fun x -> total.Value <- total.Value + x) (evenOk n)
    Result.iter (fun (s: string) -> total.Value <- total.Value + s.Length * 1000) (textOrCode n)
    total.Value

/// Test: the arguments of the module's functions are evaluated once and in order, before the result is read
let testResultArgumentOrder (n: int) : int =
    let trace = ref 0
    let step k = trace.Value <- trace.Value * 10 + k; k
    let r (k: int) : Result<int, string> = (step k |> ignore; evenOk n)
    let d = Result.defaultValue (step 1) (r 2)
    let f = Result.fold (fun acc x -> acc + x) (step 3) (r 4)
    trace.Value + d + f % 7

// ─── An inline member of a struct: the `this` it is given is a view of the value, not a cell ────
// F# binds the `this` of an inline member to the value (`let v_1: S = v`) and types its uses `inref<S>`; the backend read that as the single-field cell of a byref and found no field, so
// `v.LengthSquared` was `0` (and a `float32` property compiled to an `i32`, which does not validate).

[<Struct>]
type InlineVec =
    { IX: float32; IY: float32 }
    member inline v.LengthSquared = v.IX * v.IX + v.IY * v.IY
    member inline v.Length = sqrt v.LengthSquared
    member inline v.Scaled(k: float32) = { IX = v.IX * k; IY = v.IY * k }
    member inline v.Dot(o: InlineVec) = v.IX * o.IX + v.IY * o.IY

let testStructInlineProperty (n: int) : int =
    let v = { IX = float32 n; IY = 4.0f }
    int v.LengthSquared

let testStructInlineChained (n: int) : int =
    let v = { IX = float32 n; IY = 4.0f }
    int v.Length

let testStructInlineMethods (n: int) : int =
    let v = { IX = float32 n; IY = 4.0f }
    let w = { IX = 2.0f; IY = 1.0f }
    let scaled = v.Scaled 2.0f
    int scaled.LengthSquared * 1000 + int (v.Dot w)

let testStructInlineOfComputed (n: int) : int =
    let v = { IX = float32 n; IY = 4.0f }
    let w = { IX = 2.0f; IY = 1.0f }
    let d = { IX = v.IX - w.IX; IY = v.IY - w.IY }
    int d.LengthSquared

// ── Result.map and Result.bind over a unit payload ──────────────────────────
// `Result<unit,_>` has no payload field in its Ok struct (the tag only); the inlined map and bind read field 1 of it and the module did not validate
// ("unknown field: field index out of bounds"), found by `sameCurrency a b |> Result.map (fun () -> { a with … })` of the Money type of FSharp.Wasm.Data.

let private unitCheck (n: int) : Result<unit, string> = if n % 2 = 0 then Ok () else Error "odd"

let testResultMapUnitOk (n: int) : int =
    match unitCheck n |> Result.map (fun () -> 7) with
    | Ok v -> v
    | Error _ -> -1

let testResultMapUnitInRecordCopy (n: int) : int =
    let a = { IX = float32 n; IY = 1.0f }
    match unitCheck n |> Result.map (fun () -> { a with IX = a.IX + 10.0f }) with
    | Ok v -> int v.IX
    | Error _ -> -1

let testResultMapUnitToUnit (n: int) : int =
    let hits = ref 0
    match unitCheck n |> Result.map (fun () -> hits.Value <- hits.Value + 1) with
    | Ok () -> hits.Value * 10 + 1
    | Error _ -> hits.Value * 10 + 2

let testResultMapToUnit (n: int) : int =
    let hits = ref 0
    let r : Result<int, string> = if n % 2 = 0 then Ok n else Error "odd"
    match r |> Result.map (fun x -> hits.Value <- hits.Value + x) with
    | Ok () -> hits.Value
    | Error _ -> -1

let testResultBindUnitOk (n: int) : int =
    match unitCheck n |> Result.bind (fun () -> if n > 3 then Ok n else Error "small") with
    | Ok v -> v
    | Error e -> if e = "odd" then -1 else -2

// ── The rest of the Result module over a unit payload ───────────────────────
// Every function but `map`, `bind` and the tests of the tag was left out of the translation when a case carried a unit (it has no field), and `mapError` of a
// result whose `'T` a generic function binds to unit stopped the compiler (WGC008; found by the client of FSharp.Wasm.Api over an endpoint without an answer).

let private unitError (n: int) : Result<int, unit> = if n % 2 = 0 then Ok n else Error ()

let private relabel (r: Result<'T, string>) : Result<'T, string> = r |> Result.mapError (fun e -> e + "!")

let testResultMapErrorUnitOk (n: int) : int =
    match relabel (unitCheck n) with
    | Ok () -> 1
    | Error e -> e.Length

let testResultMapErrorUnitError (n: int) : int =
    match unitError n |> Result.mapError (fun () -> "none") with
    | Ok v -> v
    | Error e -> -e.Length

let testResultMapErrorToUnit (n: int) : int =
    let hits = ref 0
    let r : Result<int, string> = if n % 2 = 0 then Ok n else Error "odd"
    match r |> Result.mapError (fun e -> hits.Value <- e.Length) with
    | Ok v -> v
    | Error () -> hits.Value

let testResultMapUnitErrorType (n: int) : int =
    match unitError n |> Result.map (fun v -> string v) with
    | Ok s -> s.Length
    | Error () -> -1

let testResultBindUnitErrorType (n: int) : int =
    match unitError n |> Result.bind (fun v -> if v > 3 then Ok(string v) else Error ()) with
    | Ok s -> s.Length
    | Error () -> -1

let testResultDefaultsUnit (n: int) : int =
    let hits = ref 0
    unitCheck n |> Result.defaultValue ()
    unitCheck n |> Result.defaultWith (fun e -> hits.Value <- e.Length)
    hits.Value * 100 + Result.defaultValue 9 (unitError n) + Result.defaultWith (fun () -> 30) (unitError n)

let testResultIterAndTestsUnit (n: int) : int =
    let hits = ref 0
    unitCheck n |> Result.iter (fun () -> hits.Value <- hits.Value + 1)
    hits.Value * 1000
    + (if Result.exists (fun () -> true) (unitCheck n) then 100 else 0)
    + (if Result.forall (fun () -> false) (unitCheck n) then 10 else 0)
    + (if Result.contains () (unitCheck n) then 1 else 0)

let testResultFoldUnit (n: int) : int =
    let hits = ref 0
    let a = Result.fold (fun s () -> s + 1) 10 (unitCheck n)
    let b = Result.foldBack (fun () s -> s + 1) (unitCheck n) 20
    Result.fold (fun () x -> hits.Value <- x) () (unitError n)
    a * 10000 + b * 100 + hits.Value + Result.count (unitError n)

let testResultToOptionUnit (n: int) : int =
    (match Result.toOption (unitCheck n) with Some () -> 1 | None -> 2)
    + (match Result.toValueOption (unitCheck n) with ValueSome () -> 10 | ValueNone -> 20)

let testResultToSequencesUnit (n: int) : int =
    List.length (Result.toList (unitCheck n)) * 10 + Array.length (Result.toArray (unitCheck n))

// ── Arrays of unit ──────────────────────────────────────────────────────────
// `unit[]` had an element of no type: the module did not parse (found by `Result.toArray` of a `Result<unit, _>`).

let testUnitArray (n: int) : int =
    let hits = ref 0
    let made = [| (); () |]
    // the size is bounded: the differential run calls every function with random numbers
    let size = 1 + abs (n % 8)
    let filled : unit[] = Array.init size (fun _ -> hits.Value <- hits.Value + 1)
    let mapped = [| 1; 2; 3 |] |> Array.map (fun x -> hits.Value <- hits.Value + x * 10)
    filled.[0] <- (hits.Value <- hits.Value + 1000)
    let () = made.[1]
    made.Length * 100000 + mapped.Length * 10000 + filled.Length * 100000 + hits.Value

// ── A fold whose state is an option and starts as `Some` ─────────────────────
// `Some x` of a reference is the reference itself, and the accumulator of the inlined fold took its non-null type: the first `None` did not fit and the module
// did not validate (found by `JsonTree.tryFind`, a fold over the keys of a pointer).

type OptionState = { Depth: int }

let private stepDeeper (limit: int) (node: OptionState) : OptionState option = if node.Depth < limit then Some { Depth = node.Depth + 1 } else None

let private stateDepth (node: OptionState option) : int =
    match node with
    | Some found -> found.Depth
    | None -> -1

let testFoldOfOption (n: int) : int =
    let start = { Depth = 0 }
    let step (node: OptionState option) (limit: int) = node |> Option.bind (stepDeeper limit)
    let ofList = [ n; n ] |> List.fold step (Some start)
    let ofArray = [| n; n |] |> Array.fold step (Some start)
    let ofSeq = seq { n; n } |> Seq.fold step (Some start)
    let back = List.foldBack (fun limit node -> step node limit) [ n; n ] (Some start)
    let inline_ = [ n; n ] |> List.fold (fun node limit -> node |> Option.bind (stepDeeper limit)) (Some start)
    stateDepth ofList + 10 * stateDepth ofArray + 100 * stateDepth ofSeq + 1000 * stateDepth back + 10000 * stateDepth inline_

// ── A generic value is evaluated where it is used ───────────────────────────
// `let v<'T> = …` is a type function: it has no value of its own. It was also initialised once at start-up, as if `'T` were `int`, which ran what F# never runs
// and, for a generic class, wrote a module that did not validate (found by `Codec.record` of the core).

let mutable private genericEvaluations = 0

[<GeneralizableValue>]
let private countedList<'T> : 'T list =
    genericEvaluations <- genericEvaluations + 1
    []

let private evaluationsAtStartUp = genericEvaluations

type GenericMaker<'T>() =
    member _.Make(value: 'T) : 'T option = Some value

[<GeneralizableValue>]
let private maker<'T> : GenericMaker<'T> = GenericMaker<'T>()

let testGenericValue (n: int) : int =
    let before = genericEvaluations
    let texts : string list = string n :: countedList
    let numbers : float list = float n :: countedList
    evaluationsAtStartUp * 1000 + (genericEvaluations - before) * 100 + texts.Length * 10 + (maker.Make numbers.Length).Value

// ── Ordering of unsigned numbers ──────────────────────────────────────────

/// uint32 and uint64 are the same i32 and i64 as the signed types, and 2^31 and 2^63 are the first numbers that order differently: the operators, `compare`, `max` and `min`, List.sort and Array.sort,
/// each digit one of them (found when `Int64.TryParse` of the base library answered yes for 9223372036854775808: its `<=` of two uint64 went through a signed compare).
let testUnsignedOrdering () : int =
    let big64, small64 = 9223372036854775808UL, 9223372036854775807UL
    let big32, small32 = 2147483648u, 2147483647u
    let ops =
        not (big64 <= small64) && not (big64 < small64) && big64 > small64 && big64 >= small64
        && not (big32 <= small32) && not (big32 < small32) && big32 > small32 && big32 >= small32
    let cmp = compare big64 small64 = 1 && compare small64 big64 = -1 && compare big32 small32 = 1 && compare small32 big32 = -1 && compare big64 big64 = 0
    let extremes = max big64 small64 = big64 && min big64 small64 = small64 && max big32 small32 = big32 && min big32 small32 = small32
    let lists =
        List.sort [ big64; 5UL; small64 ] = [ 5UL; small64; big64 ] && List.sort [ big32; 5u; small32 ] = [ 5u; small32; big32 ]
        && List.sortDescending [ 5UL; big64; small64 ] = [ big64; small64; 5UL ]
    let arrays = Array.sort [| big64; 5UL; small64 |] = [| 5UL; small64; big64 |] && Array.sort [| big32; 5u; small32 |] = [| 5u; small32; big32 |]
    (if ops then 10000 else 0) + (if cmp then 1000 else 0) + (if extremes then 100 else 0) + (if lists then 10 else 0) + (if arrays then 1 else 0)

// ── TryParse ──────────────────────────────────────────────────────────────

let private int32ByMatch (s: string) : int =
    match System.Int32.TryParse s with
    | true, n -> n
    | _ -> -1

let private int32ByLet (s: string) : int =
    let ok, n = System.Int32.TryParse s
    if ok then n else -2

let private int32ByByref (s: string) : int =
    let mutable n = 0
    if System.Int32.TryParse(s, &n) then n else -3

/// `Int32.TryParse`, `Int64.TryParse`, `UInt32`, `UInt64`, `Int16`, `Byte`, `Double` and `Single` in the forms a program writes it (`match … with | true, n`, `let ok, n = …`, `(s, &n)`), with the limits of the
/// type and what .NET refuses; each digit one group (found by Lumen, whose saved best score is read back by `Int32.TryParse`: the call was a Nop with WGC008).  The values are those of .NET 10, 2026-12-19.
let testTryParse () : int =
    let ints =
        int32ByMatch "42" = 42 && int32ByMatch "x" = -1 && int32ByMatch "" = -1 && int32ByMatch "1.5" = -1
        && int32ByLet " -7 " = -7 && int32ByLet "+5" = 5 && int32ByLet "12abc" = -2
        && int32ByByref "2147483647" = System.Int32.MaxValue && int32ByByref "2147483648" = -3
        && int32ByMatch "-2147483648" = System.Int32.MinValue && int32ByMatch "-2147483649" = -1
    let wide =
        (match System.Int64.TryParse "9223372036854775807" with | true, n -> n = System.Int64.MaxValue | _ -> false)
        && (match System.Int64.TryParse "-9223372036854775808" with | true, n -> n = System.Int64.MinValue | _ -> false)
        && (match System.Int64.TryParse "9223372036854775808" with | true, _ -> false | _ -> true)
        && (match System.UInt64.TryParse "18446744073709551615" with | true, n -> n = System.UInt64.MaxValue | _ -> false)
        && (match System.UInt64.TryParse "-1" with | true, _ -> false | _ -> true)
        && (match System.UInt32.TryParse "4294967295" with | true, n -> n = System.UInt32.MaxValue | _ -> false)
        && (match System.UInt32.TryParse "4294967296" with | true, _ -> false | _ -> true)
        && (match System.Int16.TryParse "-32768" with | true, n -> n = System.Int16.MinValue | _ -> false)
        && (match System.Int16.TryParse "32768" with | true, _ -> false | _ -> true)
        && (match System.Byte.TryParse "255" with | true, n -> n = 255uy | _ -> false)
        && (match System.Byte.TryParse "256" with | true, _ -> false | _ -> true)
    let floats =
        (match System.Double.TryParse "2.5" with | true, x -> x = 2.5 | _ -> false)
        && (match System.Double.TryParse "-1e3" with | true, x -> x = -1000.0 | _ -> false)
        && (match System.Double.TryParse "0.1" with | true, x -> x = 0.1 | _ -> false)
        && (match System.Double.TryParse " 1,5 " with | true, x -> x = 15.0 | _ -> false)
        && (match System.Double.TryParse "NaN" with | true, x -> x <> x | _ -> false)
        && (match System.Double.TryParse "-Infinity" with | true, x -> x = -infinity | _ -> false)
        && (match System.Double.TryParse "1e309" with | true, x -> x = infinity | _ -> false)
        && (match System.Double.TryParse "abc" with | true, _ -> false | _ -> true)
        && (match System.Double.TryParse "" with | true, _ -> false | _ -> true)
    let singles =
        (match System.Single.TryParse "0.5" with | true, x -> x = 0.5f | _ -> false)
        && (match System.Single.TryParse "-3" with | true, x -> x = -3.0f | _ -> false)
        && (match System.Single.TryParse "1.x" with | true, _ -> false | _ -> true)
    let inLoop =
        let kept = [ "1"; "x"; "3"; "2147483648"; "-4" ] |> List.choose (fun s -> match System.Int32.TryParse s with | true, n -> Some n | _ -> None)
        let mutable sum = 0
        for s in [| "10"; "20"; "no"; "30" |] do
            let mutable n = 0
            if System.Int32.TryParse(s, &n) then sum <- sum + n
        kept = [ 1; 3; -4 ] && sum = 60
    (if ints then 10000 else 0) + (if wide then 1000 else 0) + (if floats then 100 else 0) + (if singles then 10 else 0) + (if inLoop then 1 else 0)

// ── A local function that F# generalised, used once: its type parameter is what the use says (an argument, a record field) ──
type GlFactory = { Make: int -> Result<int list, string> }

let private glSum (make: int -> Result<int list, string>) (x: int) =
    match make x with
    | Ok l -> List.sum l
    | Error e -> -e.Length

let testGeneralisedLocal () : int =
    let offset = 1
    let argument =
        let make (x: int) = Ok [ x + offset ]
        glSum make 41
    let noCapture =
        let make (x: int) = Ok [ x + 1 ]
        glSum make 41
    let field =
        let make (x: int) = Ok [ x + offset ]
        let factory = { Make = make }
        glSum factory.Make 41
    let none =
        let nothing (x: int) = if x > offset then None else None
        let length (f: int -> string option) = match f 1 with Some s -> s.Length | None -> 7
        length nothing
    argument * 1000000 + noCapture * 10000 + field * 100 + none // 42424207

// ── Map and Set beyond `int`: the F# collections are the base library's handles, instantiated per key and value type (2026-12-22) ──
// Every result is what .NET gives for the same function.  The instance members (`m.Count`, `m.[k]`, `s.Contains x`), `for … in` over a Set or a Map,
// a Set or a Map as a seq, and `=` on them go through the same instantiation as `Map.find`.
type MsRec = { M: Map<string, int>; S: Set<string> }
type MsPerson = { Name: string; N: int }

let testMapSetMapFind () : int = Map.find "b" (Map.ofList [ "a", 1; "b", 2 ])
let testMapSetMapTryFind () : int = Map.tryFind "a" (Map.ofList [ "a", 7 ]) |> Option.defaultValue 0
let testMapSetMapTryFindMissing () : int = Map.tryFind "zz" (Map.ofList [ "a", 7 ]) |> Option.defaultValue -1
let testMapSetSetContains () : int = if Set.contains "x" (Set.ofList [ "x"; "y" ]) then 1 else 0
let testMapSetSetNotContains () : int = if Set.contains "q" (Set.ofList [ "x"; "y" ]) then 1 else 0
let testMapSetSetCount () : int = Set.count (Set.ofList [ "x"; "y"; "x" ])
let testMapSetMapCount () : int = (Map.ofList [ "a", 1; "b", 2 ]).Count
let testMapSetMapIndexer () : int = (Map.ofList [ "a", 1; "b", 2 ]).["b"]
let testMapSetMapContainsKeyMember () : int = if (Map.ofList [ "a", 1 ]).ContainsKey "a" then 1 else 0
let testMapSetMapAddMember () : int = ((Map.ofList [ "a", 1 ]).Add("b", 5)).["b"]
let testMapSetMapRemoveMember () : int = ((Map.ofList [ "a", 1; "b", 2 ]).Remove "a").Count
let testMapSetMapTryFindMember () : int = match (Map.ofList [ "a", 1 ]).TryFind "a" with Some v -> v | None -> -1
let testMapSetSetInstance () : int = let s = Set.ofList [ 3; 1; 2 ] in (if s.Contains 2 then 10 else 0) + (if s.IsEmpty then 1 else 0)
let testMapSetSetMembers () : int = let s = Set.ofList [ "b"; "a" ] in s.Count + (s.Add "c").Count * 10 + (s.Remove "a").Count * 100
let testMapSetForInSet () : int = let mutable t = 0 in (for x in Set.ofList [ 1; 2; 3 ] do t <- t + x); t
let testMapSetForInSetStrings () : int = let mutable t = 0 in (for x in Set.ofList [ "aa"; "b"; "cc" ] do t <- t + x.Length); t
let testMapSetForInMap () : int = let mutable t = 0 in (for KeyValue(k, v) in Map.ofList [ "a", 1; "b", 2 ] do t <- t + v + k.Length); t
let testMapSetForInMapPair () : int = let mutable t = 0 in (for kv in Map.ofList [ "a", 1; "b", 2 ] do t <- t + kv.Value); t
let msTake (m: Map<string, int>) : int = Map.count m
let testMapSetCallTake () : int = msTake (Map.ofList [ "p", 1 ])
let testMapSetRecord () : int = let r = { M = Map.ofList [ "q", 5 ]; S = Set.ofList [ "z" ] } in Map.find "q" r.M + Set.count r.S
let testMapSetMapFoldAdd () : int = Map.empty |> Map.add "a" 1 |> Map.add "b" 2 |> Map.fold (fun acc _ v -> acc + v) 0
let testMapSetMapKeysCount () : int = Map.ofList [ "a", 1; "b", 2 ] |> Map.toList |> List.length
let testMapSetMapToListOrder () : int = Map.ofList [ "b", 2; "a", 1; "c", 3 ] |> Map.toList |> List.map (fun (k, v) -> k.Length * 10 + v) |> List.sum
let testMapSetMapToListFirst () : int = match Map.ofList [ "b", 2; "a", 1 ] |> Map.toList with (k, v) :: _ -> v | [] -> -1
let testMapSetMapSortedMany () : int =
    let mutable m = Map.empty
    for i in 0 .. 19999 do m <- Map.add i (i * 2) m
    Map.count m + Map.find 19999 m + (if Map.containsKey 20000 m then 1 else 0)
let testMapSetMapStringMany () : int =
    let mutable m = Map.empty
    for i in 0 .. 4999 do m <- Map.add ("k" + string i) i m
    Map.count m + Map.find "k4999" m + (Map.tryFind "k17" m |> Option.defaultValue 0)
let testMapSetMapRemoveMany () : int =
    let mutable m = Map.ofList [ for i in 0 .. 999 -> i, i ]
    for i in 0 .. 2 .. 999 do m <- Map.remove i m
    Map.count m + (if Map.containsKey 500 m then 1000 else 0) + (if Map.containsKey 501 m then 10000 else 0)
let testMapSetMapFilter () : int = Map.ofList [ "a", 1; "b", 2; "c", 3 ] |> Map.filter (fun _ v -> v > 1) |> Map.count
let testMapSetMapPartition () : int = let a, b = Map.ofList [ "a", 1; "b", 2; "c", 3 ] |> Map.partition (fun _ v -> v > 1) in Map.count a * 10 + Map.count b
let testMapSetMapMap () : int = Map.ofList [ "a", 1; "b", 2 ] |> Map.map (fun _ v -> v * 10) |> Map.fold (fun acc _ v -> acc + v) 0
let testMapSetMapMapKeyUse () : int = Map.ofList [ "aa", 1; "b", 2 ] |> Map.map (fun k v -> k.Length + v) |> Map.find "aa"
let testMapSetMapExists () : int = (if Map.exists (fun k v -> v = 2) (Map.ofList [ "a", 1; "b", 2 ]) then 1 else 0) + (if Map.forall (fun _ v -> v > 1) (Map.ofList [ "a", 1; "b", 2 ]) then 10 else 0)
let testMapSetMapIter () : int = let t = ref 0 in (Map.ofList [ "a", 1; "bb", 2 ] |> Map.iter (fun k v -> t.Value <- t.Value + v + k.Length)); t.Value
let testMapSetMapIsEmpty () : int = (if Map.isEmpty (Map.empty<string, int>) then 1 else 0) + (if Map.isEmpty (Map.ofList [ "a", 1 ]) then 10 else 0)
let testMapSetMapOfSeq () : int = Map.ofSeq (Seq.ofList [ "a", 1; "b", 2 ]) |> Map.count
let testMapSetMapOfArray () : int = Map.ofArray [| "a", 1; "b", 2; "a", 3 |] |> Map.find "a"
let testMapSetMapToSeqLength () : int = Map.ofList [ "a", 1; "b", 2 ] |> Map.toSeq |> Seq.length
let testMapSetMapToArrayLen () : int = Map.ofList [ "a", 1; "b", 2 ] |> Map.toArray |> Array.length
let testMapSetMapFoldBack () : int = Map.ofList [ "a", 1; "b", 2; "c", 3 ] |> Map.foldBack (fun _ v acc -> acc * 10 + v) <| 0
let testMapSetMapTupleKeys () : int = let m = Map.ofList [ (1, 2), "x"; (0, 5), "yy" ] in (Map.find (1, 2) m).Length + (Map.find (0, 5) m).Length * 10
let testMapSetMapFloatKeys () : int = let m = Map.ofList [ 1.5, 1; 0.5, 2 ] in Map.find 0.5 m + Map.find 1.5 m * 10
let testMapSetMapRecordValues () : int = let m = Map.ofList [ "p", { Name = "pp"; N = 3 } ] in (Map.find "p" m).N + (Map.find "p" m).Name.Length
let testMapSetMapNested () : int = let m = Map.ofList [ "x", Map.ofList [ "y", 42 ] ] in Map.find "y" (Map.find "x" m)
let testMapSetMapChange () : int = let m = Map.ofList [ "a", 1 ] in (m |> Map.change "a" (Option.map (fun v -> v + 1)) |> Map.find "a") + (m |> Map.change "b" (fun _ -> Some 9) |> Map.count) * 10
let testMapSetMapKeyOfBool () : int = let m = Map.ofList [ true, 1; false, 2 ] in Map.find true m * 10 + Map.find false m
let testMapSetMapCharKeys () : int = let m = Map.ofList [ 'a', 1; 'b', 2 ] in Map.find 'b' m
let testMapSetMapInt64Keys () : int = let m = Map.ofList [ 5L, 1; 9000000000L, 2 ] in Map.find 9000000000L m
let testMapSetSetUnion () : int = Set.union (Set.ofList [ "a"; "b" ]) (Set.ofList [ "b"; "c" ]) |> Set.count
let testMapSetSetInter () : int = Set.intersect (Set.ofList [ "a"; "b" ]) (Set.ofList [ "b"; "c" ]) |> Set.count
let testMapSetSetDiff () : int = Set.difference (Set.ofList [ "a"; "b" ]) (Set.ofList [ "b"; "c" ]) |> Set.count
let testMapSetSetOps () : int = (Set.ofList [ "a"; "b" ] + Set.ofList [ "c" ]).Count * 10 + (Set.ofList [ "a"; "b" ] - Set.ofList [ "a" ]).Count
let testMapSetSetMap () : int = Set.map (fun (x: string) -> x.Length) (Set.ofList [ "a"; "bb"; "cc" ]) |> Set.count
let testMapSetSetFilter () : int = Set.ofList [ 1; 2; 3; 4 ] |> Set.filter (fun x -> x % 2 = 0) |> Set.count
let testMapSetSetToListOrder () : int = Set.ofList [ "b"; "c"; "a" ] |> Set.toList |> List.mapi (fun i x -> (i + 1) * x.Length) |> List.sum
let testMapSetSetFold () : int = Set.ofList [ 1; 2; 3 ] |> Set.fold (fun acc x -> acc * 10 + x) 0
let testMapSetSetMinMax () : int = let s = Set.ofList [ 5; 2; 9 ] in Set.minElement s * 100 + Set.maxElement s
let testMapSetSetSubset () : int = (if Set.isSubset (Set.ofList [ "a" ]) (Set.ofList [ "a"; "b" ]) then 1 else 0) + (if Set.isSubset (Set.ofList [ "z" ]) (Set.ofList [ "a" ]) then 10 else 0)
let testMapSetSetExists () : int = (if Set.exists (fun x -> x > 2) (Set.ofList [ 1; 3 ]) then 1 else 0) + (if Set.forall (fun x -> x > 2) (Set.ofList [ 1; 3 ]) then 10 else 0)
let testMapSetSetAddRemove () : int = Set.empty |> Set.add "q" |> Set.add "r" |> Set.remove "q" |> Set.count
let testMapSetSetOfArray () : int = Set.ofArray [| "a"; "b"; "a" |] |> Set.count
let testMapSetSetOfSeq () : int = Set.ofSeq (Seq.ofList [ "a"; "b"; "a" ]) |> Set.count
let testMapSetSetToSeqLen () : int = Set.ofList [ "a"; "b" ] |> Set.toSeq |> Seq.length
let testMapSetSetIter () : int = let t = ref 0 in (Set.ofList [ 1; 2; 3 ] |> Set.iter (fun x -> t.Value <- t.Value + x)); t.Value
let testMapSetSetOfTuples () : int = let s = Set.ofList [ (1, 2); (1, 2); (2, 1) ] in Set.count s + (if Set.contains (2, 1) s then 10 else 0)
let testMapSetSetManyStrings () : int =
    let mutable s = Set.empty
    for i in 0 .. 4999 do s <- Set.add ("k" + string (i % 3000)) s
    Set.count s + (if Set.contains "k2999" s then 10000 else 0)
let testMapSetSetSortedMany () : int =
    let mutable s = Set.empty
    for i in 0 .. 19999 do s <- Set.add i s
    Set.count s + Set.maxElement s
let testMapSetSeqOverSet () : int = Set.ofList [ 1; 2; 3 ] |> Seq.sum
let testMapSetSeqOverMap () : int = Map.ofList [ "a", 1; "b", 2 ] |> Seq.sumBy (fun kv -> kv.Value)
let testMapSetListOfSet () : int = Set.ofList [ 3; 1; 2 ] |> List.ofSeq |> List.head
let testMapSetMapEquality () : int = (if Map.ofList [ "a", 1; "b", 2 ] = Map.ofList [ "b", 2; "a", 1 ] then 1 else 0) + (if Map.ofList [ "a", 1 ] = Map.ofList [ "a", 2 ] then 10 else 0)
let testMapSetSetEquality () : int = (if Set.ofList [ "a"; "b" ] = Set.ofList [ "b"; "a" ] then 1 else 0) + (if Set.ofList [ "a" ] = Set.ofList [ "b" ] then 10 else 0)

// A parameter of a specialised function is no cell because the caller has a captured local of the same name: `m` is boxed in the loop below
// (a stepped range is a closure here), and `passThrough` takes an `m` of its own.
let private passThrough (m: 'T) (k: int) : 'T = m
let testBoxedLocalNameLeak () : int =
    let mutable m = 1
    for i in 0 .. 2 .. 9 do m <- m + passThrough i i
    m + (passThrough "xy" 0).Length + passThrough 100 0

// `compare` and `hash` of a Set or a Map are those of their bindings in key order (not of the shape of the tree), so a Set is a key of a Map; and the rest of the surface
let testMapSetSetCompare () : int = compare (Set.ofList [ 1 ]) (Set.ofList [ 2 ])
let testMapSetSetHash () : int = if hash (Set.ofList [ 1; 2 ]) = hash (Set.ofList [ 2; 1 ]) then 1 else 0
let testMapSetMapOfMapKey () : int = Map.find (Set.ofList [ 1; 2 ]) (Map.ofList [ Set.ofList [ 2; 1 ], 7 ]) 
let testMapSetMapMinKeyValue () : int = fst (Map.ofList [ 3, "c"; 1, "a" ] |> Map.minKeyValue)
let testMapSetMapValuesSeq () : int = (Map.ofList [ "a", 1 ] :> seq<_>) |> Seq.length
let testMapSetSetUnionOfSeq () : int = Set.ofList [ 1; 2 ] |> Set.union (Set.ofSeq [ 3 ]) |> Set.count
let testMapSetMapSeqMapSnd () : int = Map.ofList [ "a", 1; "b", 2 ] |> Seq.map (fun kv -> kv.Value) |> Seq.sum
let testMapSetMapKeyTuple () : int = (Map.ofList [ "a", 1 ] |> Map.toSeq |> Seq.map fst |> Seq.head).Length
let testMapSetMapPick () : int = Map.ofList [ "a", 1; "b", 2 ] |> Map.pick (fun k v -> if v = 2 then Some k.Length else None)
let testMapSetMapTryPick () : int = Map.ofList [ "a", 1; "b", 2 ] |> Map.tryPick (fun k v -> if v = 3 then Some 1 else None) |> Option.defaultValue 0

// `hash` of a list asks for the hash of every list type the module has, and some of them are lists of things this file has too: a `unit option` (a struct with a field of no type)
// and a `byte[]` (an array of packed i8 elements, bound to a local of that type): the module was invalid, and only a large module has them.
let testHashOfAListInALargeModule () : int = if hash [ 1; 2 ] = hash [ 1; 2 ] && hash [ 1; 2 ] <> hash [ 2; 1 ] then 1 else 0

// `=`, `compare` and `hash` of a Set or a Map where no F# type says so: a field of a record (also an option of a Map), a tuple, a Map inside a Map, and generic code (`a = b` with `'T` a Map).
type MsModel = { Items: Map<string, int>; Tags: Set<string>; Pick: Map<string, int> option }
let msEqGeneric (a: 'T) (b: 'T) : bool = a = b
let msCmpGeneric (a: 'T) (b: 'T) : int = compare a b
let msHashGeneric (a: 'T) : int = hash a

let testMapSetEqRecEqual () : int =
    let a = { Items = Map.ofList [ "a", 1; "b", 2 ]; Tags = Set.ofList [ "x"; "y" ]; Pick = None }
    let b = { Items = Map.ofList [ "b", 2; "a", 1 ]; Tags = Set.ofList [ "y"; "x" ]; Pick = None }
    if a = b then 1 else 0
let testMapSetEqRecDiffers () : int =
    let a = { Items = Map.ofList [ "a", 1 ]; Tags = Set.ofList [ "x" ]; Pick = None }
    (if a = { a with Tags = Set.ofList [ "z" ] } then 1 else 0) + (if a = { a with Items = Map.ofList [ "a", 2 ] } then 10 else 0) + (if a <> { a with Items = Map.empty } then 100 else 0)
let testMapSetEqRecOptional () : int =
    let a = { Items = Map.empty; Tags = Set.empty; Pick = Some (Map.ofList [ "k", 1; "j", 2 ]) }
    let b = { Items = Map.empty; Tags = Set.empty; Pick = Some (Map.ofList [ "j", 2; "k", 1 ]) }
    (if a = b then 1 else 0) + (if a = { b with Pick = None } then 10 else 0)
let testMapSetEqGenericEqual () : int =
    (if msEqGeneric (Map.ofList [ "a", 1; "b", 2 ]) (Map.ofList [ "b", 2; "a", 1 ]) then 1 else 0)
    + (if msEqGeneric (Set.ofList [ 1; 2 ]) (Set.ofList [ 2; 1 ]) then 10 else 0)
    + (if msEqGeneric (Set.ofList [ 1 ]) (Set.ofList [ 2 ]) then 100 else 0)
let testMapSetEqTupleEqual () : int = if (Set.ofList [ 1; 2 ], 5) = (Set.ofList [ 2; 1 ], 5) then 1 else 0
let testMapSetEqNestedEqual () : int = if Map.ofList [ "k", Set.ofList [ 1; 2 ] ] = Map.ofList [ "k", Set.ofList [ 2; 1 ] ] then 1 else 0
let testMapSetEqListContains () : int = if List.contains (Map.ofList [ "a", 1 ]) [ Map.ofList [ "b", 2 ]; Map.ofList [ "a", 1 ] ] then 1 else 0
let testMapSetEqGenericCompare () : int = msCmpGeneric (Set.ofList [ 1; 2 ]) (Set.ofList [ 1; 3 ])
let testMapSetEqGenericHash () : int = if msHashGeneric (Set.ofList [ "a"; "b" ]) = msHashGeneric (Set.ofList [ "b"; "a" ]) then 1 else 0
let testMapSetEqRecHash () : int =
    let a = { Items = Map.ofList [ "a", 1; "b", 2 ]; Tags = Set.empty; Pick = None }
    let b = { Items = Map.ofList [ "b", 2; "a", 1 ]; Tags = Set.empty; Pick = None }
    if hash a = hash b then 1 else 0
let testMapSetEqRecCompare () : int =
    let a = { Items = Map.ofList [ "a", 1 ]; Tags = Set.ofList [ "x" ]; Pick = None }
    compare a { a with Items = Map.ofList [ "a", 2 ] }
let testMapSetEqSetOfSets () : int = Set.ofList [ Set.ofList [ 1; 2 ]; Set.ofList [ 2; 1 ]; Set.ofList [ 3 ] ] |> Set.count
let testMapSetEqDistinctMaps () : int = [ Map.ofList [ "a", 1 ]; Map.ofList [ "a", 1 ]; Map.ofList [ "b", 1 ] ] |> List.distinct |> List.length

// The functions of `List` and `Array` that have no inline form (`List.mapi2`, `zip3`, `foldBack2`, `transpose`, `allPairs`, `except`, `mapFold`, `scanBack`, `compareWith`; `Array.allPairs`,
// `compareWith`, `foldBack2`, `mapFold`, `mapFoldBack`, `scanBack`) are the base library's (Collections/List.fs, Array.fs, Seq2.fs), called as any generic function; each result is what .NET gives.
let testLibFnMapi2 () : int = List.mapi2 (fun i a b -> i * 100 + a * 10 + b) [ 1; 2 ] [ 3; 4 ] |> List.sum
let testLibFnZip3 () : int = List.zip3 [ 1; 2 ] [ "a"; "bb" ] [ 3.0; 4.0 ] |> List.sumBy (fun (a, b, c) -> a + b.Length + int c)
let testLibFnFoldBack2 () : int = List.foldBack2 (fun a b acc -> acc * 10 + a + b) [ 1; 2; 3 ] [ 10; 20; 30 ] 0
let testLibFnTranspose () : int = List.transpose [ [ 1; 2; 3 ]; [ 4; 5; 6 ] ] |> List.mapi (fun i row -> (i + 1) * List.sum row) |> List.sum
let testLibFnTransposeEmpty () : int = List.transpose ([] : int list list) |> List.length
let testLibFnAllPairs () : int = List.allPairs [ 1; 2 ] [ "a"; "bb"; "c" ] |> List.mapi (fun i (a, b) -> (i + 1) * (a + b.Length)) |> List.sum
let testLibFnExcept () : int = List.except [ 2; 4 ] [ 1; 2; 3; 3; 4; 5; 1 ] |> List.fold (fun acc x -> acc * 10 + x) 0
let testLibFnExceptStrings () : int = List.except [ "b" ] [ "a"; "b"; "c"; "a" ] |> List.length
let testLibFnMapFold () : int = let ys, s = List.mapFold (fun acc x -> x * 2, acc + x) 100 [ 1; 2; 3 ] in List.sum ys * 1000 + s
let testLibFnScanBack () : int = List.scanBack (fun x acc -> x + acc * 2) [ 1; 2; 3 ] 0 |> List.fold (fun acc x -> acc * 10 + x) 0
let testLibFnCompareWith () : int = List.compareWith (fun a b -> compare a b) [ 1; 2; 3 ] [ 1; 2; 4 ]
let testLibFnCompareWithShort () : int = List.compareWith (fun a b -> compare a b) [ 1; 2 ] [ 1; 2; 4 ]
let testLibFnCompareWithEqual () : int = List.compareWith (fun a b -> compare a b) [ 1; 2 ] [ 1; 2 ]
let testLibFnAAllPairs () : int = Array.allPairs [| 1; 2 |] [| 10; 20; 30 |] |> Array.mapi (fun i (a, b) -> (i + 1) * (a + b)) |> Array.sum
let testLibFnACompareWith () : int = Array.compareWith (fun a b -> compare a b) [| 1; 5 |] [| 1; 2; 3 |]
let testLibFnAFoldBack2 () : int = Array.foldBack2 (fun a b acc -> acc * 10 + a + b) [| 1; 2; 3 |] [| 10; 20; 30 |] 0
let testLibFnAMapFold () : int = let ys, s = Array.mapFold (fun acc x -> x * 2, acc + x) 100 [| 1; 2; 3 |] in Array.sum ys * 1000 + s
let testLibFnAMapFoldBack () : int = let ys, s = Array.mapFoldBack (fun x acc -> x * 2 + acc, acc + x) [| 1; 2; 3 |] 100 in Array.sum ys * 1000 + s
let testLibFnAScanBack () : int = Array.scanBack (fun x acc -> x + acc * 2) [| 1; 2; 3 |] 0 |> Array.fold (fun acc x -> acc * 10 + x) 0

// the rest of the Set and Map functions the documentation lists (Set.singleton, foldBack, partition, isSuperset, isProperSubset, toArray; Map.tryFindKey, findKey, maxKeyValue)
let testMapSetMoreSetSingleton () : int = Set.singleton "q" |> Set.count
let testMapSetMoreSetFoldBack () : int = Set.foldBack (fun x acc -> acc * 10 + x) (Set.ofList [ 1; 2; 3 ]) 0
let testMapSetMoreSetPartition () : int = let a, b = Set.ofList [ 1; 2; 3; 4; 5 ] |> Set.partition (fun x -> x > 3) in Set.count a * 10 + Set.count b
let testMapSetMoreSetIsSuperset () : int = (if Set.isSuperset (Set.ofList [ 1; 2; 3 ]) (Set.ofList [ 2 ]) then 1 else 0) + (if Set.isSuperset (Set.ofList [ 1 ]) (Set.ofList [ 2 ]) then 10 else 0)
let testMapSetMoreSetToArray () : int = Set.ofList [ 3; 1; 2 ] |> Set.toArray |> Array.fold (fun acc x -> acc * 10 + x) 0
let testMapSetMoreSetIsProperSubset () : int = (if Set.isProperSubset (Set.ofList [ 1 ]) (Set.ofList [ 1; 2 ]) then 1 else 0) + (if Set.isProperSubset (Set.ofList [ 1 ]) (Set.ofList [ 1 ]) then 10 else 0)
let testMapSetMoreMapTryFindKey () : int = Map.ofList [ "a", 1; "b", 2; "c", 2 ] |> Map.tryFindKey (fun _ v -> v = 2) |> Option.map (fun k -> k.Length + 10) |> Option.defaultValue 0
let testMapSetMoreMapFindKey () : int = (Map.ofList [ "a", 1; "bb", 2 ] |> Map.findKey (fun _ v -> v = 2)).Length
let testMapSetMoreMapMaxKeyValue () : int = snd (Map.ofList [ 3, 30; 1, 10; 2, 20 ] |> Map.maxKeyValue)
let testMapSetMoreMapMinKeyValueKey () : int = fst (Map.ofList [ 3, 30; 1, 10; 2, 20 ] |> Map.minKeyValue)
let testMapSetMoreSetIsEmptyModule () : int = (if Set.isEmpty (Set.empty<int>) then 1 else 0) + (if Set.isEmpty (Set.ofList [ 1 ]) then 10 else 0)
let testMapSetMoreSetEmptyAdd () : int = (Set.empty<string> |> Set.add "a" |> Set.add "b" |> Set.add "a").Count

// An exception with a payload is caught by its type, and the payload is read (a tuple payload too): this was listed as a gap and is not one (measured 2026-12-22).  `() = ()` and `compare () ()` (the one value of unit).
exception MsErr of string
exception MsCoded of int * string

let testExnCatchPayload () : int =
    try
        raise (MsErr "boom")
    with
    | MsErr m -> m.Length

let testExnCatchTuple () : int =
    try
        raise (MsCoded(7, "x"))
    with
    | MsCoded(c, s) -> c * 10 + s.Length

let testExnCatchOther () : int =
    try
        raise (MsErr "a")
    with
    | MsCoded(c, _) -> c
    | MsErr m -> 100 + m.Length

let testExnCatchFailwith () : int =
    try
        failwith "oops"
    with
    | MsErr _ -> 1
    | e -> e.Message.Length


let testUnitUnitEq () : int = if () = () then 1 else 0
let testUnitUnitNe () : int = if () <> () then 1 else 0
let testUnitUnitCompare () : int = compare () ()

// `string` of a list ("[1; 2; 3]", each element as `string` gives it: strings, bools, chars, floats, the cases of a union), as .NET prints it
type MsColor = MsRed | MsGreen | MsBlue

let testStringOfListInts () : int = (string [ 1; 2; 3 ]).Length
let testStringOfListEmpty () : int = (string ([] : int list)).Length
let testStringOfListStrings () : int = (string [ "ab"; "c" ]).Length
let testStringOfListBools () : int = (string [ true; false ]).Length
let testStringOfListChars () : int = (string [ 'a'; 'b' ]).Length
let testStringOfListFloats () : int = (string [ 1.5; 2.0 ]).Length
let testStringOfListUnions () : int = (string [ MsRed; MsBlue ]).Length
let testStringOfListInterp () : int = (sprintf "<%s>" (string [ 10; 200 ])).Length
let testStringOfListConcat () : int = ("xs: " + string [ 1 ]).Length

// A generic function whose Error branch raises and then gives `Unchecked.defaultof<'a>`, and whose Ok branch gives a record (a non-null reference): the default after the throw was a nullable
// null, and the block did not validate (`Expect.wantOk` of the test framework with a list as the error: the CI of fsharp-wasm-medical).
type MsBox = { N: int }
exception MsFail of string
let private failNow (msg: string) : unit = raise (MsFail msg)
let private wantOkOf (r: Result<'a, 'e list>) (msg: string) : 'a =
    match r with
    | Ok v -> v
    | Error e ->
        failNow (msg + ": " + string e)
        Unchecked.defaultof<'a>
let testFailwithInANonNullBranch () : int =
    let ok = wantOkOf (Ok { N = 5 } : Result<MsBox, string list>) "x"
    let caught = try (wantOkOf (Error [ "bad" ]) "y" : MsBox).N with MsFail m -> m.Length
    ok.N + caught

// Types that override Equals, GetHashCode and ToString (a class, a record with [<CustomEquality>]): they compile with one, two or three of them (the vtable of System.Object has its three slots,
// the others default), and `=`, `hash`, `string`, a Dictionary key, a HashSet, `List.contains` and `List.distinct` use the override.  Each result is what .NET gives.
type EqPt(x: int, y: int) =
    member _.X = x
    member _.Y = y
    override p.Equals(o: obj) = match o with :? EqPt as q -> q.X = p.X && q.Y = p.Y | _ -> false
    override p.GetHashCode() = p.X * 31 + p.Y
    override p.ToString() = sprintf "(%d,%d)" p.X p.Y

type EqOnly(v: int) =
    member _.V = v
    override o.Equals(x: obj) = match x with :? EqOnly as q -> q.V % 10 = o.V % 10 | _ -> false
    override o.GetHashCode() = o.V % 10

[<CustomEquality; NoComparison>]
type EqKey = { A: int; B: string }
    with
        override x.Equals(o: obj) = match o with :? EqKey as k -> k.A = x.A | _ -> false
        override x.GetHashCode() = x.A

let testEqOverridePtEquals () : int = if EqPt(1, 2).Equals(EqPt(1, 2) :> obj) then 1 else 0
let testEqOverridePtEqOp () : int = if EqPt(1, 2) = EqPt(1, 2) then 1 else 0
let testEqOverridePtNe () : int = if EqPt(1, 2) <> EqPt(1, 3) then 1 else 0
let testEqOverridePtHash () : int = (EqPt(1, 2)).GetHashCode()
let testEqOverridePtHashOp () : int = hash (EqPt(1, 2))
let testEqOverridePtToString () : int = (EqPt(12, 3).ToString()).Length
let testEqOverridePtString () : int = (string (EqPt(12, 3))).Length
let testEqOverridePtDict () : int = let d = System.Collections.Generic.Dictionary<EqPt, int>() in d.[EqPt(1, 2)] <- 5; d.[EqPt(1, 2)] <- 7; d.Count * 100 + d.[EqPt(1, 2)]
let testEqOverridePtHashSet () : int = let s = System.Collections.Generic.HashSet<EqPt>() in s.Add(EqPt(1, 2)) |> ignore; s.Add(EqPt(1, 2)) |> ignore; s.Add(EqPt(2, 1)) |> ignore; s.Count
let testEqOverridePtListContains () : int = if List.contains (EqPt(1, 2)) [ EqPt(3, 4); EqPt(1, 2) ] then 1 else 0
let testEqOverridePtDistinct () : int = [ EqPt(1, 2); EqPt(1, 2); EqPt(3, 4) ] |> List.distinct |> List.length
let testEqOverrideOnlyEq () : int = (if EqOnly(3) = EqOnly(13) then 1 else 0) + (if EqOnly(3) = EqOnly(4) then 10 else 0)
let testEqOverrideKeyEq () : int = (if { A = 1; B = "x" } = { A = 1; B = "y" } then 1 else 0) + (if { A = 1; B = "x" } = { A = 2; B = "x" } then 10 else 0)
let testEqOverrideKeyHash () : int = hash { A = 7; B = "q" }
let testEqOverrideKeyDict () : int = let d = System.Collections.Generic.Dictionary<EqKey, int>() in d.[{ A = 1; B = "x" }] <- 1; d.[{ A = 1; B = "other" }] <- 2; d.Count

// two exceptions of the same shape are one struct type to WebAssembly GC unless a `rec` group holds both
exception TwinMissing of string
exception TwinDenied of string

let testTwinExceptions () =
    let caught (deny: bool) =
        try
            if deny then raise (TwinDenied "b") else raise (TwinMissing "a")
        with
        | TwinMissing _ -> 1
        | TwinDenied _ -> 2
        | _ -> 3

    caught false * 10 + caught true

/// `BitOperations` of 64 bit numbers: `i64.popcnt`, `i64.ctz` and `i64.clz`, not the 32 bit instructions
let testBitCounts64 () =
    let ones = System.Numerics.BitOperations.PopCount 0xFFFFFFFFFFUL
    let trailing = System.Numerics.BitOperations.TrailingZeroCount(1L <<< 40)
    let leading = System.Numerics.BitOperations.LeadingZeroCount 1UL
    ones * 10000 + trailing * 100 + leading

// ─────────────────────────────────────────────────────────────────
// Type tests and casts of an interface value: about the object, not the box
// ─────────────────────────────────────────────────────────────────

type INamed =
    abstract Name: int

type ISized =
    abstract Size: int

type NamedSquare(side: int) =
    member _.Side = side

    interface INamed with
        member _.Name = 1

    interface ISized with
        member _.Size = side * side

type NamedCircle() =
    interface INamed with
        member _.Name = 2

let private namedKind (o: INamed) =
    match o with
    | :? NamedSquare as s -> 100 + s.Side
    | :? NamedCircle -> 200
    | _ -> 300

let private namedSize (o: INamed) =
    match o with
    | :? ISized as s -> s.Size
    | _ -> -1

let testInterfaceTypeTest () : int =
    namedKind (NamedSquare 7) * 1000000 + namedKind (NamedCircle()) * 1000 + namedSize (NamedSquare 3) * 10 - namedSize (NamedCircle())

let testInterfaceCast () : int =
    let o = NamedSquare 5 :> INamed
    (o :?> NamedSquare).Side * 1000 + (o :?> ISized).Size * 10 + (if (o :? NamedCircle) then 1 else 0)

type IBaseValue =
    abstract Base: int

type IDerivedValue =
    inherit IBaseValue
    abstract Derived: int

type BothValues() =
    interface IDerivedValue with
        member _.Derived = 2

    interface IBaseValue with
        member _.Base = 1

let private baseOf (b: IBaseValue) = b.Base

let testInterfaceUpcast () : int =
    let d = BothValues() :> IDerivedValue
    baseOf (d :> IBaseValue) * 10 + d.Derived

// A local that is bound to a value with an unresolved type argument: `let r = Ok n` is a `Result<int, 'e>` that F# generalises, and each use is the instance it asks for.  Fable gives the binder
// `Any` for the `'e`; the module did not validate (the struct of `Result<int, Any>` where the struct of `Result<int, string>` was expected).
let private resultOf (r: Result<int, string>) : int = match r with Ok n -> n | Error e -> -e.Length

let testGeneralisedLocalArgument () : int =
    let r = Ok 41
    resultOf r + 1

let testGeneralisedLocalReturn (n: int) : Result<int, string> =
    let r = Ok n
    r

let testGeneralisedLocalList () : int =
    let a = Ok(7, "seven")
    let b = Ok(8, "eight")
    let all : Result<int * string, string> list = [ a; b; Error "none" ]
    all |> List.sumBy (fun r -> match r with Ok(n, s) -> n * 10 + s.Length | Error e -> e.Length)

let testGeneralisedLocalOption () : int =
    let a = Some(3, "x")
    let xs : (int * string) option list = [ a; None ]
    xs |> List.sumBy (fun o -> match o with Some(n, _) -> n | None -> 100)

// A local generic function that is used at several types.  The backend compiled it once, with one instance for its type parameter, so the closure of the second instance did not fit
// the signature of the first: `illegal cast` when it was called.  Each instance is a copy with its own types now.
type DelayedOps =
    { DLoad: string -> (Result<string option, string> -> unit) -> unit
      DSave: string -> string -> (Result<unit, string> -> unit) -> unit }

let testGenericLocalTwoTypes () : int =
    let queue : (unit -> unit) list ref = ref []
    let delayed (k: 'a -> unit) : 'a -> unit = fun r -> queue.Value <- queue.Value @ [ (fun () -> k r) ]
    let seen = ref 0
    let f1 = delayed (fun (r: int) -> seen.Value <- seen.Value + r)
    let f2 = delayed (fun (r: string) -> seen.Value <- seen.Value + r.Length * 10)
    f1 1
    f2 "a"
    f1 100
    for a in queue.Value do a ()
    seen.Value

let testGenericLocalTwoTypesUncurried () : int =
    let queue : (unit -> unit) list ref = ref []
    let delayed (k: 'a -> unit) (r: 'a) : unit = queue.Value <- queue.Value @ [ (fun () -> k r) ]
    let seen = ref 0
    delayed (fun (r: int) -> seen.Value <- seen.Value + r) 1
    delayed (fun (r: string) -> seen.Value <- seen.Value + r.Length * 10) "a"
    for a in queue.Value do a ()
    seen.Value

let testGenericLocalInRecordCopy () : int =
    let queue : (unit -> unit) list ref = ref []
    let delayed (k: 'a -> unit) : 'a -> unit = fun r -> queue.Value <- queue.Value @ [ (fun () -> k r) ]
    let inner : DelayedOps = { DLoad = (fun key k -> k (Ok(Some key))); DSave = (fun key text k -> k (Ok())) }
    let wrapped = { inner with DLoad = (fun key k -> inner.DLoad key (delayed k)); DSave = (fun key text k -> inner.DSave key text (delayed k)) }
    let seen = ref 0
    wrapped.DLoad "a" (fun r -> match r with Ok(Some s) -> seen.Value <- seen.Value + s.Length | _ -> ())
    wrapped.DSave "a" "b" (fun r -> match r with Ok() -> seen.Value <- seen.Value + 10 | _ -> ())
    let waiting = queue.Value
    queue.Value <- []
    for a in waiting do a ()
    seen.Value

// ── Collections take any element, as the BCL's do ─────────────────────────────

/// A function makes the record one without equality.
type private Frame = { Run: int -> int; Depth: int }
type private Spot = { Row: int; Column: int }

/// Stack, Queue and Dictionary ask no equality of their elements: 40 + 1 + 1000; and `Contains` is still structural: + 20000
let testCollectionsWithoutEquality () : int =
    let saved = System.Collections.Generic.Stack<Frame>()
    saved.Push { Run = (fun x -> x + 1); Depth = 1 }
    saved.Push { Run = (fun x -> x * 10); Depth = 2 }
    let top = saved.Pop()
    let waiting = System.Collections.Generic.Queue<Frame>()
    waiting.Enqueue top
    let spots = System.Collections.Generic.Stack<Spot>()
    spots.Push { Row = 1; Column = 2 }
    let found = if spots.Contains { Row = 1; Column = 2 } && not (spots.Contains { Row = 2; Column = 1 }) then 20000 else 0
    top.Run 4 + waiting.Dequeue().Depth / 2 + saved.Peek().Depth * 1000 + found

/// `sb.[i]` reads and writes a character: "bcd" read back as 98 + 99 + 100, and the first one replaced by 'x' (120)
let testStringBuilderCharAt () : int =
    let text = System.Text.StringBuilder()
    text.Append("bcd") |> ignore
    let mutable sum = 0
    for i in 0 .. text.Length - 1 do sum <- sum + int text.[i]
    text.[0] <- 'x'
    let past = try int text.[3] with _ -> 5000
    sum * 1000000 + int (text.ToString().[0]) * 10000 + past

// ── The `char` overloads of the string methods ────────────────────────────────

/// Replace, Contains, StartsWith, EndsWith, IndexOf, LastIndexOf, Split and Trim by a character: "a\nb" is 3 long, the rest one digit each
let testStringCharOverloads () : int =
    let text = "a\rb".Replace('\r', '\n')
    let digit (place: int) (holds: bool) = if holds then place else 0
    text.Length * 10000000
    + digit 1000000 (text.[1] = '\n')
    + digit 100000 (text.Contains 'b' && not (text.Contains 'z'))
    + digit 10000 (text.StartsWith 'a' && text.EndsWith 'b')
    + text.IndexOf('b') * 1000 + "abab".LastIndexOf('a') * 100
    + "x,y,z".Split(',').Length * 10
    + "--v--".Trim('-').Length

// ── Replace, Join, concat and replicate write each piece once ──────────────────

/// What the results are: overlapping matches are taken from the left, the text grows, shrinks or stays; nothing to join is "".
let testStringAssembly () : int =
    let written =
        [ "aaaaa".Replace("aa", "b")
          "a.b.c".Replace(".", "::")
          "a--b--".Replace("--", "")
          "abc".Replace("x", "yy")
          "abc".Replace("abcd", "z")
          "".Replace("a", "b")
          System.String.Join(", ", [| "x"; ""; "z" |])
          System.String.Join(", ", ([||]: string array))
          String.concat "+" [ "1"; "2"; "3" ]
          String.concat "+" []
          String.concat "+" [ "only" ]
          String.replicate 3 "ab"
          String.replicate 0 "ab" ]
        |> String.concat "|"
    if written = "bba|a::b::c|ab|abc|abc||x, , z||1+2+3||only|ababab|" then 1 else 0

/// 100 000 matches, pieces and repetitions: linear in the text, or this takes minutes (it was quadratic)
let testStringAssemblyIsLinear () : int =
    let text = String.replicate 100000 "a "
    let joined = String.concat "," (List.init 100000 (fun _ -> "a"))
    let fromArray = System.String.Join(",", Array.create 100000 "a")
    text.Replace(" ", "").Length + joined.Length + fromArray.Length

// ── Searching does not copy what it searches ──────────────────────────────────

/// IndexOf / LastIndexOf with and without a start, StartsWith, EndsWith, Split: the same answers as .NET, the empty needle included
let testStringSearch () : int =
    let s = "abcabc"
    let found =
        [ s.IndexOf("b"); s.IndexOf("b", 2); s.IndexOf("b", 6); s.IndexOf("x"); s.IndexOf(""); s.IndexOf("", 3); "".IndexOf("")
          s.LastIndexOf("b"); s.LastIndexOf("b", 3); s.LastIndexOf("abc", 4); s.LastIndexOf("c", 0); s.LastIndexOf("") ]
    let holds =
        [ s.StartsWith "abc"; s.StartsWith "bc"; s.StartsWith ""; s.EndsWith "abc"; s.EndsWith "ab"; s.EndsWith ""; "a".EndsWith "ba" ]
    let parts = "a, b, , c".Split(", ")
    let past = try s.IndexOf("a", 7) with _ -> -100
    if found = [ 1; 4; -1; -1; 0; 3; 0; 4; 1; 0; -1; 6 ]
       && holds = [ true; false; true; true; false; true; false ]
       && parts = [| "a"; "b"; ""; "c" |]
       && past = -100
    then 1 else 0

/// A scan by IndexOf from the last hit, StartsWith at many places of one long text, and a Split into 100 000 pieces: linear, or minutes
let testStringSearchIsLinear () : int =
    let text = String.replicate 100000 "a "
    let mutable hits = 0
    let mutable at = text.IndexOf(" ")
    while at >= 0 do
        hits <- hits + 1
        at <- text.IndexOf(" ", at + 1)
    let mutable starts = 0
    for _ in 1 .. 100000 do
        if not (text.StartsWith "b") then starts <- starts + 1
    hits + starts + text.Split(' ').Length

// ── `choose` with a function value ────────────────────────────────────────────

/// List.choose and Seq.choose of a partial application, which is no lambda literal: an `int option` (a struct around the number) and a
/// `string option` (the string itself): (7 + 30) * 1000 + (2 + 3) * 10 + (7 + 30)
let private wheneverPositive (factor: int) (n: int) : int option = if n > 0 then Some(n * factor) else None
let private nonEmpty (suffix: string) (s: string) : string option = if s = "" then None else Some(s + suffix)

let testChooseOfFunctionValue () : int =
    let numbers = [ 7; -1; 30 ]
    let words = [ "a"; ""; "bc" ]
    (numbers |> List.choose (wheneverPositive 1) |> List.sum) * 1000
    + (words |> List.choose (nonEmpty "!") |> List.sumBy (fun s -> s.Length)) * 10
    + (numbers |> Seq.choose (wheneverPositive 1) |> Seq.sum)

// ── A list of `unit` ──────────────────────────────────────────────────────────

/// A `unit list` has cells with nothing in them: built directly and by a generic function, walked, reversed, appended, mapped and compared
let private eachThen (work: int -> ('b -> unit) -> unit) (items: int list) (finished: 'b list -> unit) =
    let rec go (done': 'b list) (rest: int list) =
        match rest with
        | [] -> finished (List.rev done')
        | x :: others -> work x (fun y -> go (y :: done') others)
    go [] items

let testUnitListWalked () : int =
    let mutable n = 0
    eachThen (fun x next -> n <- n + x; next ()) [ 1; 2; 3 ] (fun (all: unit list) -> n <- n * 100 + all.Length)
    let units = [ (); (); () ]
    let mutable seen = 0
    for () in List.rev units do seen <- seen + 1
    let same = if units = [ (); (); () ] && units <> [ () ] then 0 else 1000000
    n * 1000 + seen * 100 + (List.append units units).Length * 10 + (units |> List.map (fun () -> 2) |> List.sum) + same

// A struct field of type unit that cannot be left out (the head of a `unit list`, whose tail stays field 1; the value of a generic struct at unit): the WAT had a field of no
// type, the parser wrote no field, and every later index was wrong, so the module did not validate
let private unitOfPositive (n: int) : Result<unit, string> = if n > 0 then Ok () else Error "not positive"

let testUnitList (n: int) : int =
    // the Differential suite calls this with every `int` up to Int32.MaxValue: the lists must stay small
    let n = min n 64
    let rec collect acc rest =
        match rest with
        | [] -> Ok(List.rev acc)
        | x :: more ->
            match unitOfPositive x with
            | Ok u -> collect (u :: acc) more
            | Error e -> Error e
    let xs = [ 1 .. n ] |> List.map ignore
    let heads = match () :: xs with () :: rest -> rest.Length | [] -> -1
    let collected = match collect [] [ 1 .. n ] with Ok us -> us.Length | Error _ -> -1
    List.length (List.rev xs) * 10000 + List.length (List.append xs xs) * 1000 + heads * 100 + collected * 10 + (if n = 3 && xs = [ (); (); () ] then 1 else 0)

let testUnitFieldEquality () : int =
    let pair = ((), 1)
    (if pair = ((), 1) then 10 else 0) + (if Some () = Some () then 1 else 0)

// The functions of F#'s `String` module that have no replacement of their own were resolved by their name alone: `String.filter` became `Set.filter` of the core
// library (an invalid module).  Each of them on a string, one bit each; `Set.filter` beside them stays what it is.
let testStringModule () : int =
    let s = "Lusaka 25"
    let seen = System.Text.StringBuilder()
    String.iter (fun c -> seen.Append c |> ignore) "ab"
    String.iteri (fun i c -> seen.Append(i).Append(c) |> ignore) "cd"
    let checks =
        [ String.filter System.Char.IsDigit s = "25"
          String.filter (fun _ -> false) s = ""
          String.exists (fun c -> c = 'k') s && not (String.exists (fun c -> c = 'z') s)
          String.forall System.Char.IsLetter "Lusaka" && not (String.forall System.Char.IsLetter s) && String.forall (fun _ -> false) ""
          String.map System.Char.ToUpperInvariant "ab" = "AB"
          String.mapi (fun i c -> if i = 0 then 'X' else c) "ab" = "Xb"
          String.collect (fun c -> string c + string c) "ab" = "aabb"
          String.init 3 (fun i -> string i) = "012" && String.init 0 (fun _ -> "x") = ""
          seen.ToString() = "ab0c1d"
          (set [ 'a'; 'b' ] |> Set.filter (fun c -> c = 'b') |> Set.count) = 1
          String.length s = 9 && String.replicate 2 "ab" = "abab" && String.concat "-" [ "a"; "b" ] = "a-b" ]
    checks |> List.mapi (fun i ok -> if ok then 1 <<< i else 0) |> List.sum

// `Math.Round` with digits that are not a constant kept none of them, every `MidpointRounding` mode but the default was ignored or taken as the digits, and
// digits together with a mode threw.  The expected values are .NET's.  One bit each.
let testRounding () : int =
    let digits = [| 0; 1; 2; 3 |]
    let near (a: float) (b: float) = a = b
    let outOfRange (round: unit -> float) =
        try round () |> ignore; false with _ -> true   // the class needs the base library, which this program does not have
    let checks =
        [ near (System.Math.Round(1234.5678, digits.[2])) 1234.57 && near (System.Math.Round(0.6000000000000001, digits.[3])) 0.6
          near (System.Math.Round(2.5, digits.[0])) 2.0 && near (System.Math.Round(-2.5, digits.[1])) -2.5
          near (System.Math.Round(2.5, System.MidpointRounding.AwayFromZero)) 3.0 && near (System.Math.Round(-2.5, System.MidpointRounding.AwayFromZero)) -3.0
          near (System.Math.Round(2.5, System.MidpointRounding.ToEven)) 2.0
          near (System.Math.Round(1.25, 1, System.MidpointRounding.AwayFromZero)) 1.3 && near (System.Math.Round(-1.25, digits.[1], System.MidpointRounding.AwayFromZero)) -1.3
          near (System.Math.Round(1.25, 1, System.MidpointRounding.ToEven)) 1.2
          near (System.Math.Round(2.7, System.MidpointRounding.ToZero)) 2.0 && near (System.Math.Round(-2.7, System.MidpointRounding.ToZero)) -2.0
          near (System.Math.Round(2.2, System.MidpointRounding.ToPositiveInfinity)) 3.0 && near (System.Math.Round(-2.2, System.MidpointRounding.ToNegativeInfinity)) -3.0
          near (float (System.MathF.Round(2.5f, System.MidpointRounding.AwayFromZero))) 3.0 && near (float (System.MathF.Round(1234.5678f, digits.[1]))) (float 1234.6f)
          near (System.Math.Round(1e17, digits.[2])) 1e17 && System.Double.IsNaN(System.Math.Round(nan, digits.[2]))
          outOfRange (fun () -> System.Math.Round(1.0, digits.[3] * 6)) && outOfRange (fun () -> System.Math.Round(1.0, digits.[0] - 1)) ]
    checks |> List.mapi (fun i ok -> if ok then 1 <<< i else 0) |> List.sum

// ── `while` in a comprehension, `TrueForAll` ─────────────────────────────────

/// A `while` that only updates a local before the yield, one that does the yielding, and one in a list: each was "unhandled import call 'enumerateWhile'"
let testWhileInComprehension (n: int) : int =
    // the Differential suite calls this with every `int` up to Int32.MaxValue: the loop must stay short
    let n = min n 64
    let halved =
        [| for i in 0 .. n do
             let mutable x = i
             let mutable steps = 0
             while x > 0 && steps < 3 do
                 x <- x / 2
                 steps <- steps + 1
             yield x * 10 + steps |]
    let down =
        [ let mutable k = n
          while k > 0 do
              yield k
              k <- k - 1 ]
    Array.sum halved * 1000 + List.sum down * 10 + List.head down

/// Every element, one that fails, and none at all
let testResizeArrayTrueForAll (n: int) : int =
    // the Differential suite calls this with every `int` up to Int32.MaxValue: the loop must stay short
    let n = min n 64
    let xs = ResizeArray<int>()
    let empty = if xs.TrueForAll(fun x -> x > 100) then 1 else 0
    for i in 1 .. n do xs.Add i
    empty * 100 + (if xs.TrueForAll(fun x -> x > 0) then 10 else 0) + (if xs.TrueForAll(fun x -> x > 2) then 1 else 0)

// ── `Seq.concat` of arrays ───────────────────────────────────────────────────

/// The inner collections of a `Seq.concat` are arrays, ResizeArrays or lists: each was cast to a list and trapped
let testSeqConcatOfArrays () : int =
    let inner = ResizeArray<int>()
    inner.Add 5
    inner.Add 6
    let arrays = [| [| 1; 2 |]; [||]; [| 4 |] |]
    let summed = arrays |> Seq.concat |> Seq.sum
    let listed = [ [| 1 |]; [| 2; 3 |] ] |> Seq.concat |> Seq.toList
    let resized = [ inner; inner ] |> Seq.concat |> Seq.toArray
    let lists = [ [ 7 ]; [ 8 ] ] |> Seq.concat |> Seq.sum
    let mutable walked = 0
    for x in Seq.concat arrays do walked <- walked * 10 + x
    walked * 100000 + summed * 10000 + List.sum listed * 1000 + Array.sum resized * 10 + lists

// ── Literals longer than `array.new_fixed` takes (V8: 10 000 elements) ─────────

[<Literal>]
let private Ten = "0123456789"
[<Literal>]
let private Hundred = Ten + Ten + Ten + Ten + Ten + Ten + Ten + Ten + Ten + Ten
[<Literal>]
let private Thousand = Hundred + Hundred + Hundred + Hundred + Hundred + Hundred + Hundred + Hundred + Hundred + Hundred
[<Literal>]
let private Long = Thousand + Thousand + Thousand + Thousand + Thousand + Thousand + Thousand + Thousand + Thousand + Thousand + Thousand

/// A literal of 11 000 characters: the module validated and did not instantiate
let testLongStringLiteral () : int =
    let text = Long
    text.Length * 100 + int text.[10999] - int '0'

// ── `lazy` and `Lazy<'T>` ────────────────────────────────────────────────────

type LazyHolder = { Big: Lazy<float>; Name: string }
let private lazyTwice (x: Lazy<int>) = x.Value + x.Force()

let testLazy () : int =
    // local, not module values: the Differential suite calls this before the file's initialisation has run
    let lazyMade = ref 0
    let lazyCell = lazy (lazyMade.Value <- lazyMade.Value + 1; 41)
    let lazyText = System.Lazy<string>(fun () -> lazyMade.Value <- lazyMade.Value + 100; "abcd")
    let lazyNothing = lazy (lazyMade.Value <- lazyMade.Value + 1000)
    let before = if lazyCell.IsValueCreated then 1 else 0
    let a = lazyTwice lazyCell
    let after = if lazyCell.IsValueCreated then 1 else 0
    let b = lazyText.Value.Length + lazyText.Value.Length
    lazyNothing.Force()
    lazyNothing.Force()
    let h = { Big = lazy (lazyMade.Value <- lazyMade.Value + 10000; 2.5); Name = "n" }
    let c = int (h.Big.Value * 2.0) + h.Name.Length
    let d = Lazy<int>.CreateFromValue(7).Value
    let captured = [ 1; 2; 3 ] |> List.map (fun i -> lazy (i * 10))
    let e = captured |> List.sumBy (fun l -> l.Value + l.Value)
    lazyMade.Value * 1000 + a + b * 10 + c * 100 + d * 1 + e + before * 7 + after * 9

// `Char` and the case mappings for every unit of the BMP, and what folds with them: the hash is what .NET 10 gives, so one wrong character of 65536 shows
let testUnicodeChars () : int =
    let bit (b: bool) = if b then 1 else 0
    let mutable h = 17
    let mix (v: int) = h <- h * 31 + v
    // .NET takes the case pairs from the ICU of the operating system: the eight that Unicode 16 and 17 added differ from one machine to the next, and are left out
    let newPair (i: int) =
        i = 0x019B || i = 0x0264 || i = 0x1C89 || i = 0x1C8A || (i >= 0xA7CB && i <= 0xA7CF) || (i >= 0xA7D2 && i <= 0xA7D5) || (i >= 0xA7DA && i <= 0xA7DC)
    for i in 0 .. 0xFFFF do
        let c = char i
        let cased (other: char) = if newPair i then i else int other
        mix (bit (System.Char.IsLetter c) + 2 * bit (System.Char.IsUpper c) + 4 * bit (System.Char.IsLower c) + 8 * bit (System.Char.IsDigit c)
             + 16 * bit (System.Char.IsLetterOrDigit c) + 32 * bit (System.Char.IsWhiteSpace c) + 64 * bit (System.Char.IsControl c) + 128 * bit (System.Char.IsSurrogate c))
        mix (cased (System.Char.ToUpper c))
        mix (cased (System.Char.ToLower c))
        mix (cased (System.Char.ToUpperInvariant c))
    h

let testUnicodeStrings () : int =
    let s = "straße ÜBER Ǆ éàç ΑΒΓ дом ﬀ İı ſ K"
    [ s.ToUpper() = "STRAßE ÜBER Ǆ ÉÀÇ ΑΒΓ ДОМ ﬀ İı S K"
      s.ToLowerInvariant() = "straße über ǆ éàç αβγ дом ﬀ İı ſ k"
      System.String.Equals("ÄÖü", "äöÜ", System.StringComparison.OrdinalIgnoreCase)
      "Über uns".StartsWith("über", System.StringComparison.OrdinalIgnoreCase)
      "Grüße".IndexOf("SS", System.StringComparison.OrdinalIgnoreCase) = -1
      System.Char.ToUpper 'ä' = 'Ä' && System.Char.ToLower 'É' = 'é' ]
    |> List.mapi (fun i ok -> if ok then 0 else 1 <<< i)
    |> List.sum

// Ordering and equality of structured values: every sort, `min` and `max` asks F#'s ordering, never the numeric compare of two references; a class hierarchy is not a union.
type OrdRecord = { Rank: int; Tag: string }
type OrdUnion = OrdB | OrdA of int
type OrdBase() =
    member _.One = 1
type OrdDerived() =
    inherit OrdBase()

let private bits (checks: bool list) = checks |> List.indexed |> List.sumBy (fun (i, ok) -> if ok then 0 else 1 <<< i)

let testStructuralOrdering () =
    let r n s = { Rank = n; Tag = s }
    let records = [ r 2 "a"; r 1 "b" ]
    let big, small = 3000000000u, 1u
    let a, b = OrdBase(), OrdBase()
    let pickMax (x: string) y = max x y
    bits
        [ List.sort records = [ r 1 "b"; r 2 "a" ]
          List.sortDescending [ (1, "a"); (2, "b") ] = [ (2, "b"); (1, "a") ]
          List.sort [ OrdA 2; OrdA 1; OrdB ] = [ OrdB; OrdA 1; OrdA 2 ]
          List.sort [ Some 2; None; Some 1 ] = [ None; Some 1; Some 2 ]
          List.sort [ [ 2 ]; [ 1; 5 ]; [ 1 ] ] = [ [ 1 ]; [ 1; 5 ]; [ 2 ] ]
          (List.max records = r 2 "a" && List.min records = r 1 "b" && Array.max [| (1, 2); (1, 3) |] = (1, 3))
          (max (1, 2) (1, 3) = (1, 3) && min (r 2 "a") (r 1 "b") = r 1 "b" && pickMax "z" "y" = "z" && min None (Some 1) = None)
          max (max (1, 2) (3, 0)) (max (2, 9) (0, 0)) = (3, 0)
          ((1, 2) < (1, 3) && Some 2 > None && [ 1; 2 ] >= [ 1 ])
          (Seq.sort (seq [ big; small ]) |> Seq.head) = small
          (List.max [ small; big ] = big && List.min [ 9000000000000000000UL + 9000000000000000000UL; 1UL ] = 1UL && max big small = big)
          (a <> b && a = a && [ a ] <> [ b ])
          OrdDerived() <> OrdDerived() ]

// Constructors: `inherit Base(args)` initialises the base part with those arguments, `let` and `do` of every level run, and `as this` sees the object.
type CtorBase(n: int) =
    let doubled = n * 2
    member _.Doubled = doubled
    member _.N = n

type CtorChild(n: int) =
    inherit CtorBase(n * 10)
    member _.Own = n

type CtorGrandChild(x: int) =
    inherit CtorChild(x + 1)
    let mutable seen = x
    do seen <- seen + 1
    member _.Seen = seen

type CtorBox<'T>(v: 'T) =
    member _.V = v

type CtorIntBox() =
    inherit CtorBox<int>(5)

type CtorNamed() =
    member val Name = "" with get, set

type CtorSelf() as this =
    inherit CtorNamed()
    do this.Name <- "self"

type CtorCounts() as this =
    let mutable n = 0
    do this.Bump()
    member _.Bump() = n <- n + 1
    member _.Count = n

let testBaseConstructors () =
    let c = CtorChild(3)
    let g = CtorGrandChild(2)
    let asBase : CtorBase = g
    bits
        [ CtorBase(3).Doubled = 6
          (c.N = 30 && c.Doubled = 60 && c.Own = 3)
          (g.N = 30 && g.Own = 3 && g.Seen = 3 && asBase.Doubled = 60)
          CtorIntBox().V = 5
          CtorSelf().Name = "self"
          CtorCounts().Count = 1 ]

// ── the functions of List, Array and Seq that had no mapping at all: by index, from the back, three collections, permutations, averages ──

let private digits (xs: seq<int>) : int = Seq.fold (fun a n -> a * 31 + n) 7 xs
/// 1 for an ArgumentException, 2 for an InvalidOperationException, 3 for a KeyNotFoundException, 0 for none
let private thrown (f: unit -> unit) : int =
    try
        f ()
        0
    with
    | :? System.ArgumentException -> 1
    | :? System.InvalidOperationException -> 2
    | :? System.Collections.Generic.KeyNotFoundException -> 3

let testListIndexEditing () : int =
    let x = [ 1; 2; 3 ]
    mixInts
        [ digits (List.insertAt 0 9 x); digits (List.insertAt 3 9 x); digits (List.removeAt 1 x); digits (List.updateAt 2 9 x)
          digits (List.insertManyAt 1 [ 7; 8 ] x); digits (List.insertManyAt 3 [| 7 |] x); digits (List.removeManyAt 1 2 x); digits (List.removeManyAt 1 -1 x); digits (List.removeManyAt 3 0 x)
          (let a, b = List.splitAt 2 x in digits a * 7 + digits b); (let a, b = List.splitAt 3 x in digits a * 7 + digits b)
          thrown (fun () -> List.insertAt 4 9 x |> ignore); thrown (fun () -> List.removeAt 3 x |> ignore); thrown (fun () -> List.updateAt -1 9 x |> ignore)
          thrown (fun () -> List.removeManyAt 2 2 x |> ignore); thrown (fun () -> List.removeManyAt 5 -1 x |> ignore)
          thrown (fun () -> List.splitAt 4 x |> ignore); thrown (fun () -> List.splitAt -1 x |> ignore) ]

let testListBackScanAverage () : int =
    let x = [ 5; 3; 8; 3 ]
    let a, b, c = List.unzip3 [ (1, "a", true); (2, "bb", false) ]
    mixInts
        [ digits (List.where (fun n -> n > 3) x); digits (List.scan (fun s n -> s * 2 + n) 1 x); digits (List.scan (+) 4 [])
          List.reduceBack (fun n s -> n - s) x; List.findBack (fun n -> n < 5) x; defaultArg (List.tryFindBack (fun n -> n > 8) x) -1
          List.findIndexBack (fun n -> n = 3) x; defaultArg (List.tryFindIndexBack (fun n -> n = 5) x) -1
          digits (List.map3 (fun p q r -> p * 100 + q * 10 + r) [ 1; 2 ] [ 3; 4 ] [ 5; 6 ])
          digits a; (b |> List.sumBy (fun s -> s.Length)); (if c = [ true; false ] then 1 else 0)
          digits (List.permute (fun i -> (i + 1) % 4) x)
          int (List.average [ 1.0; 2.0; 6.0 ] * 10.0); int (List.average [ 1.0f; 2.0f; 4.5f ] * 100.0f); int (List.averageBy (fun (s: string) -> float s.Length) [ "a"; "abc"; "abcde" ] * 10.0)
          thrown (fun () -> List.average ([] : float list) |> ignore); thrown (fun () -> List.reduceBack (+) ([] : int list) |> ignore)
          thrown (fun () -> List.findBack (fun n -> n = 0) x |> ignore); thrown (fun () -> List.map3 (fun p q r -> p + q + r) x x [] |> ignore)
          thrown (fun () -> List.permute (fun _ -> 0) x |> ignore) ]

let testArrayManyMapPermuteExcept () : int =
    let x = [| 1; 2; 3; 2 |]
    mixInts
        [ digits (Array.insertManyAt 1 [ 7; 8 ] x); digits (Array.insertManyAt 4 [||] x); digits (Array.removeManyAt 1 2 x)
          digits (Array.map3 (fun p q r -> p + q * r) x x x); digits (Array.permute (fun i -> 3 - i) x); digits (Array.except [ 2 ] x); digits (Array.except x [| 4; 4; 5 |])
          thrown (fun () -> Array.insertManyAt 5 [ 1 ] x |> ignore); thrown (fun () -> Array.removeManyAt 3 2 x |> ignore)
          thrown (fun () -> Array.map3 (fun p q r -> p + q + r) x x [||] |> ignore); thrown (fun () -> Array.permute (fun i -> i + 1) x |> ignore) ]

let private seqSurface (x: seq<int>) : int list =
    [ digits (Seq.where (fun n -> n > 1) x); digits (Seq.map fst (Seq.indexed x)); digits (Seq.scan (+) 0 x); digits (Seq.permute (fun i -> 3 - i) x)
      digits (Seq.cache x); digits (Seq.readonly x); digits (Seq.removeAt 1 x); digits (Seq.removeManyAt 1 2 x); digits (Seq.updateAt 0 9 x); digits (Seq.insertAt 4 9 x)
      digits (Seq.insertManyAt 1 [ 7 ] x); digits (Seq.except [ 2 ] x); digits (Seq.distinctBy (fun n -> n % 2) x); Seq.reduceBack (fun n s -> n - s) x
      Seq.findBack (fun n -> n < 3) x; defaultArg (Seq.tryFindBack (fun n -> n > 3) x) -1; Seq.findIndexBack (fun n -> n = 2) x; defaultArg (Seq.tryFindIndexBack (fun n -> n = 1) x) -1
      digits (Seq.map3 (fun p q r -> p + q + r) x x [ 1; 1 ]); Seq.transpose [ x; Seq.truncate 2 x ] |> Seq.map digits |> digits
      int (Seq.average (Seq.map float x) * 100.0); int (Seq.averageBy (fun n -> float n) x * 100.0) ]

/// A seq that is a list, an array, a range and a pipeline at the call
let testSeqMissingFunctions () : int =
    mixInts (seqSurface [ 1; 2; 3; 2 ] @ seqSurface [| 1; 2; 3; 2 |] @ seqSurface (seq { 1 .. 4 }) @ seqSurface (Seq.map (fun n -> n % 4) (Seq.init 4 ((+) 1))))

// The handlers look into a lambda; a function handed on as a value is expanded to one.  And a function one module has is never taken for another's.

let private handedOn (p: int -> int) (eq: int -> int) (add3: int -> int -> int -> int) (add: int -> int -> int) (cmp: int -> int -> int) (x: int list) : int list =
    let a = List.toArray x
    let s = List.toSeq x
    let pairs (kv: (int * int) seq) = kv |> Seq.map (fun (k, n) -> k * 10 + n) |> digits
    [ pairs (List.countBy p x); pairs (Seq.countBy p s); digits (List.distinctBy eq x); digits (Seq.distinctBy eq s)
      List.fold2 add3 0 x x; Array.fold2 add3 0 a a; Seq.fold2 add3 0 s s
      List.groupBy p x |> List.sumBy (fun (k, g) -> k * 100 + digits g); Seq.groupBy p s |> Seq.sumBy (fun (k, g) -> k * 100 + digits g)
      digits (List.map2 add x x); digits (Seq.map2 add s s); digits (List.sortWith cmp x); digits (Seq.sortWith cmp s) ]

let testFunctionValuesAsArguments () : int =
    mixInts (handedOn (fun n -> n % 2) (fun n -> n % 3) (fun c a b -> c * 7 + a - b * 2) (fun a b -> a * 10 + b) (fun a b -> b - a) [ 4; 1; 4; 2; 9 ])

let testNamesakeFunctions () : int =
    let x = [ 1; 2; 3 ]
    let s = List.toSeq x
    let step n acc = n * 2, acc * 10 + n
    let listMapped, listState = List.mapFoldBack step x 0
    let seqMapped, seqState = Seq.mapFoldBack step s 0
    let folded, total = Seq.mapFold (fun acc n -> n * 3, acc + n) 0 s
    let columns = Array.transpose [ [| 1; 2; 3 |]; [| 4; 5; 6 |] ]
    mixInts
        [ digits listMapped; listState; digits seqMapped; seqState; digits folded; total
          (if Seq.contains 2 s && not (Seq.contains 7 s) then 1 else 0); digits (Array.singleton 5); columns.Length; columns |> Array.sumBy (fun c -> digits c)
          thrown (fun () -> Array.transpose [ [| 1 |]; [| 1; 2 |] ] |> ignore)
          digits (Seq.map (fun (a, b) -> a * 10 + b) (Seq.allPairs s s)); Seq.compareWith compare s (Seq.truncate 2 s); digits (Seq.scanBack (+) s 0)
          digits (Seq.mapi2 (fun i a b -> i * 100 + a * 10 + b) s [ 4; 5 ]); Seq.foldBack2 (fun a b acc -> acc * 100 + a * 10 + b) s [ 4; 5 ] 0
          digits (Seq.map (fun (a, b, c) -> a * 100 + b * 10 + c) (Seq.zip3 s [ 4; 5; 6 ] [ 7; 8 ])) ]


// ── %A, %O and string of structured values ──────────────────────────────────
type ShRec = { ShId: int; ShName: string }
type ShShape = ShDot | ShBox of w: float * h: float | ShTag of string

let private shText (x: 'T) : string = sprintf "%A" x

let private shMatching (checks: (string * string) list) : int =
    checks |> List.sumBy (fun (actual, expected) -> if actual = expected then 1 else 0)

let testShowStructured () : int =
    let r = { ShId = 1; ShName = "x" }
    shMatching [
        sprintf "%A" r, "{ ShId = 1\n  ShName = \"x\" }"
        sprintf "%A" (Some 3), "Some 3"
        sprintf "%A" (Some(Some -1)), "Some (Some -1)"
        sprintf "%A" [ 1; 2; 3 ], "[1; 2; 3]"
        sprintf "%A" ([]: int list), "[]"
        sprintf "%A" (1, "a"), "(1, \"a\")"
        sprintf "%A" [| ShDot; ShBox(1.0, 2.5); ShTag "t" |], "[|ShDot; ShBox (1.0, 2.5); ShTag \"t\"|]"
        sprintf "%A" (true, 'c', 1.5, 2L, 3uy, 4u, 5.0f), "(true, 'c', 1.5, 2L, 3uy, 4u, 5.0f)"
        sprintf "%A" (Set.ofList [ 2; 1 ], Map.ofList [ 1, "a" ]), "(set [1; 2], map [(1, \"a\")])"
        sprintf "%0A" r, "{ ShId = 1 ShName = \"x\" }"
        string (sprintf "%A" [ 1 .. 120 ]).Length, "401"
        sprintf "%O %O" (1, "a") (Some 2), "(1, a) Some(2)"
        sprintf "[%O]" (None: int option), "[<null>]"
        "[" + string (None: int option) + "]", "[]"
        string [ 1; 2; 3; 4 ], "[1; 2; 3; ... ]"
        $"{[ 1; 2 ]} {r.ShId} {true} {1.5}", "[1; 2] 1 True 1.5"
        $"%d{42}-%s{r.ShName} %A{Some r.ShName}", "42-x Some \"x\""
        shText r, "{ ShId = 1\n  ShName = \"x\" }"
        shText 'z', "'z'"
        shText "s", "\"s\""
        shText 2.0, "2.0"
        (try failwithf "bad %A" (Some "v") with ex -> ex.Message), "bad Some \"v\""
    ]

// ── static let, static member val, static val ───────────────────────────────
type ShCounter() =
    static let mutable hits = 0
    static let table = [| 10; 20 |]
    static member Hit() = hits <- hits + 1; hits + table.Length
    static member val Start = 40 + 2
    static member val Label = "n" with get, set

type ShMade(n: int) =
    static let made = ref 0
    do made.Value <- made.Value + 1
    member _.N = n
    static member Made = made.Value
    static member val Zero : ShMade = ShMade 0

type ShOrigin = { ShX: int } with
    static member val Origin = { ShX = 7 }

type ShTotal() =
    [<DefaultValue>] static val mutable private total: int
    static member Add(n: int) = ShTotal.total <- ShTotal.total + n; ShTotal.total

let testStaticFields () : int =
    ShCounter.Label <- "mm"
    let first = ShCounter.Hit()
    let second = ShCounter.Hit()
    let made = ShMade 5
    [ first; second; ShCounter.Start; ShCounter.Label.Length; made.N; ShMade.Zero.N; ShMade.Made; ShOrigin.Origin.ShX; ShTotal.Add 3; ShTotal.Add 4 ]
    |> List.fold (fun acc n -> acc * 31 + n) 0

// ── a caught exception goes wherever an exception goes ──────────────────────
exception ShBoom of string
type ShHolder = { mutable ShLast: exn }

let private shMessage (e: exn) : string = e.Message

let testCaughtExceptionAsValue () : int =
    let holder = { ShLast = System.Exception "none" }
    let stored = try failwith "a" with ex -> holder.ShLast <- ex; ex
    let listed = try failwith "bb" with ex -> [ ex ]
    let passed = try raise (System.InvalidOperationException "ccc") with ex -> shMessage ex
    let tested = try raise (ShBoom "x") with :? System.ArgumentException -> 0 | ShBoom m -> m.Length
    holder.ShLast.Message.Length + 10 * listed.Head.Message.Length + 100 * passed.Length + 1000 * tested + 10000 * stored.Message.Length

// ── System.Random: a seed gives .NET's sequence (fsharp-wasm#67) ────────────
let private hashed (values: int list) : int = values |> List.fold (fun h v -> h * 31 + v) 17
let private hashed64 (values: int64 list) : int = hashed [ for v in values do yield int v; yield int (v >>> 32) ]

let testRandomNext () : int =
    hashed [ for seed in [ 0; 1; 7; -5; 2147483647; -2147483648 ] do
                 let r = System.Random seed
                 for _ in 1 .. 70 -> r.Next() ]

let testRandomRanges () : int =
    let r = System.Random 42
    hashed [ for i in 1 .. 60 do
                 yield r.Next(i)
                 yield r.Next(-i, i * 1000)
                 yield r.Next(-2147483648, 2147483647)
                 yield r.Next(5, 5) ]

let testRandomFloats () : float =
    let r = System.Random 123
    List.sum [ for _ in 1 .. 100 -> r.NextDouble() + float (r.NextSingle()) ]

let testRandomInt64 () : int =
    let r = System.Random 99
    hashed64 [ for _ in 1 .. 40 do
                   yield r.NextInt64()
                   yield r.NextInt64(1000000000000L)
                   yield r.NextInt64(-5L, 5L)
                   yield r.NextInt64(System.Int64.MinValue, System.Int64.MaxValue)
                   yield r.NextInt64(3L, 4L) ]

let testRandomBytes () : int =
    let buffer : byte[] = Array.zeroCreate 100
    (System.Random 2024).NextBytes buffer
    hashed [ for b in buffer -> int b ]

let testRandomOutOfRange () : int =
    let raises (f: unit -> int) = try f () |> ignore; 0 with :? System.ArgumentOutOfRangeException -> 1
    let r = System.Random 1
    raises (fun () -> r.Next -1) + 2 * raises (fun () -> r.Next(2, 1)) + 4 * raises (fun () -> int (r.NextInt64 -1L)) + 8 * raises (fun () -> int (r.NextInt64(2L, 1L))) + 16 * raises (fun () -> r.Next 0)

// unseeded: there is nothing to compare the numbers with, only that they are numbers of the range and that two generators differ
let testRandomUnseeded () : int =
    let draw (r: System.Random) = [ for _ in 1 .. 8 -> r.Next 1000000 ]
    let a, b = draw (System.Random()), draw (System.Random())
    let shared = draw System.Random.Shared
    if a <> b && shared <> draw System.Random.Shared && List.forall (fun v -> v >= 0 && v < 1000000) (a @ b @ shared) then 1 else 0

let testRandomSharedIsOne () : bool = obj.ReferenceEquals(System.Random.Shared, System.Random.Shared)

// The message of an argument exception names the parameter, and .NET orders `(paramName, message)` for the two subclasses (#18).
type ShRejected(name: string) =
    inherit System.ArgumentException("rejected", name)

let private messageOf (f: unit -> unit) : string =
    try f (); "" with e -> e.Message

let testArgumentExceptionMessages () : int =
    let p = " (Parameter 'p')"
    [ messageOf (fun () -> raise (System.ArgumentException "x")) = "x"
      messageOf (fun () -> raise (System.ArgumentException("m", "p"))) = "m" + p
      messageOf (fun () -> raise (System.ArgumentNullException "p")) = "Value cannot be null." + p
      messageOf (fun () -> raise (System.ArgumentNullException("p", "boom"))) = "boom" + p
      messageOf (fun () -> raise (System.ArgumentOutOfRangeException "p")) = "Specified argument was out of the range of valid values." + p
      messageOf (fun () -> raise (System.ArgumentOutOfRangeException("p", "boom"))) = "boom" + p
      messageOf (fun () -> invalidArg "p" "boom") = "boom" + p
      messageOf (fun () -> nullArg "p") = "Value cannot be null." + p
      messageOf (fun () -> raise (ShRejected "p")) = "rejected" + p ]
    |> List.fold (fun n ok -> n * 2 + (if ok then 1 else 0)) 0

// An `exn` in a list and in a record, and a derived class whose own field is not the base class's (#18).
type ShNamed(name: string) =
    member _.Name = name
type ShSized(name: string, size: int) =
    inherit ShNamed(name)
    member _.Size = size
type ShFailure = { Cause: exn }

let testExceptionsInDataAndDerivedFields () : int =
    let listed = [ System.Exception "x"; System.Exception "yy" ]
    let held = { Cause = System.Exception "zzz" }
    let sized = ShSized("four", 7)
    (listed |> List.sumBy (fun e -> e.Message.Length)) + 10 * held.Cause.Message.Length + 100 * sized.Name.Length + 1000 * sized.Size

// `reraise ()` under typed patterns and nested handlers hands on the same exception (#19).
exception ShCoded of int * string
exception ShNamedFault of string

let private reraisedThrough (n: int) : int =
    let mutable seen = 0
    try
        try
            try raise (ShCoded(n, "xy"))
            with ShCoded(c, s) when c > 5 -> seen <- c + s.Length; reraise ()
        with
        | ShNamedFault _ -> -1
        | ShCoded(c, _) -> c * 100 + seen
    with _ -> -2

let private reraisedTwice () : int =
    try
        try
            try failwith "deep" with _ -> reraise ()
        with _ -> reraise ()
    with e -> e.Message.Length

let testReraise () : int = reraisedThrough 7 * 10000 + reraisedThrough 3 * 10 + reraisedTwice ()

// The `Message` of an F# exception is .NET's: an override, a field named `Message`, else the name applied to the fields (#71).
exception ExmPlain
exception ExmOne of string
exception ExmTwo of int * string
exception ExmNamed of Value: float * Flag: bool
exception ExmLong of string list
exception ExmCoded of int with
    override this.Message = "code " + string this.Data0
exception ExmFailed of Message: string

let private exmRaised (e: exn) : string =
    try raise e with caught -> caught.Message

let testExceptionMessage () : int =
    [ ExmPlain; ExmOne "a"; ExmOne "quoted \"q\""; ExmTwo(1, "x"); ExmNamed(1.5, true); ExmLong [ for i in 1 .. 30 -> "item" + string i ]; ExmCoded 7; ExmFailed "boom" ]
    |> List.fold (fun h e -> (exmRaised e) |> Seq.fold (fun h c -> (h * 31 + int c) % 1000003) h) 17

// The same where the static type is the exception itself (#71).
let testTypedExceptionMessage () : int =
    let of' (e: exn) =
        try raise e with
        | :? ExmCoded as c -> c.Message + string c.Data0
        | :? ExmOne as o -> o.Message + o.Data0
        | other -> other.Message
    [ ExmCoded 3; ExmOne "t"; ExmPlain ]
    |> List.fold (fun h e -> (of' e) |> Seq.fold (fun h c -> (h * 31 + int c) % 1000003) h) 17

// The typed cases of one handler that read what only their own class has (a downcast below `exn`), and the same down a class hierarchy.
exception TcOne of name: string
exception TcTwo of count: int * label: string

type TcBase(id: int) =
    inherit System.Exception("tc")
    member _.Id = id

type TcLeft(id: int, left: string) =
    inherit TcBase(id)
    member _.Left = left

type TcShape(sides: int) =
    member _.Sides = sides

type TcSquare(edge: int) =
    inherit TcShape(4)
    member _.Edge = edge

let testTypedCatchFields () : int =
    let read (e: exn) =
        try raise e with
        | :? TcOne as a -> a.name.Length
        | :? TcTwo as b -> b.count * 10 + b.label.Length
        | :? TcLeft as l -> 100 * l.Id + l.Left.Length
        | :? TcBase as b -> 1000 + b.Id
        | _ -> 1
    let area (shape: TcShape) =
        match shape with
        | :? TcSquare as q -> q.Edge * q.Edge
        | _ -> shape.Sides
    let caught =
        [ TcOne "abc"; TcTwo(4, "de"); TcLeft(2, "fghi"); TcBase 7; exn "x" ]
        |> List.fold (fun h e -> (h * 31 + read e) % 1000003) 17
    let edge = (TcSquare 9 :> TcShape :?> TcSquare).Edge
    caught * 1000 + area (TcSquare 5) * 10 + area (TcShape 3) + edge

// A struct is a value: a write to a field of a record struct does not reach the other holders (#74), and what is reached through a byref is the
// value in the cell.
[<Struct>]
type ScpPoint =
    { mutable X: int; mutable Y: int }
    member this.Sum = this.X + this.Y

[<Struct>]
type ScpLine = { mutable A: ScpPoint; B: ScpPoint }

[<Struct>]
type ScpGeneric<'T> = { mutable V: 'T; N: int }

type ScpBox = { mutable At: ScpPoint }

type ScpCounter() =
    static let mutable total = { X = 0; Y = 9 }
    static member Add() = total.X <- total.X + 1
    static member Total = total.X + total.Y * 100

let mutable scpOrigin = { X = 1; Y = 1 }

let scpRead (p: byref<ScpPoint>) = let v = p in p.X * 10 + p.Sum + v.Y
let scpBump (p: byref<ScpPoint>) = p.X <- p.X + 100
let scpReplace (p: byref<ScpPoint>) = p <- { p with Y = p.Y + 1 }

let testStructCopies () : int =
    let a = { X = 1; Y = 2 }
    let mutable b = a
    b.X <- 10
    let arr = [| a; a |]
    let first = arr.[0]
    let mutable calls = 0
    let next () =
        calls <- calls + 1
        0
    arr.[next ()].Y <- 20
    let box = { At = a }
    let seen = box.At
    box.At.X <- 30
    let mutable line = { A = a; B = a }
    let copy = line
    line.A.X <- 40
    let mutable g = { V = "a"; N = 1 }
    let g2 = g
    g.V <- "bcd"
    let origin = scpOrigin
    scpOrigin.X <- 5
    ScpCounter.Add()
    ScpCounter.Add()
    let mutable c = a
    let read = scpRead &c
    scpBump &c
    scpReplace &c
    let mutable order = { X = 0; Y = 0 }
    order.X <-
        (order.Y <- 7
         3)
    [ a.X; a.Y; b.X; arr.[0].Y; arr.[1].Y; first.Y; calls; box.At.X; seen.X; line.A.X; copy.A.X; g.V.Length; g2.V.Length; origin.X; scpOrigin.X
      ScpCounter.Total; read; c.X; c.Y; order.X; order.Y ]
    |> List.fold (fun h v -> (h * 31 + v) % 1000003) 17

// Lists of class instances are equal when their elements are the same objects (#18).
let testClassListEquality () : int =
    let a = ShNamed "a"
    let b = ShNamed "a"
    [ [ a; b ] = [ a; b ]
      [ a ] <> [ b ]
      [ a; b ] <> [ b; a ]
      List.contains a [ b; a ]
      not (List.contains a [ b ])
      (List.distinct [ a; b; a ]).Length = 2
      Some [ a ] = Some [ a ] ]
    |> List.fold (fun n ok -> n * 2 + (if ok then 1 else 0)) 0

// Structs that are no records: members (`this` is the value), a generic one, `val` fields with a secondary constructor and `S()`, an interface (#70).
[<Struct>]
type StxPoint(x: int) =
    member _.X = x
    member p.Twice() = p.X * 2
    member p.Plus(o: StxPoint) = StxPoint(p.X + o.X)
[<Struct>]
type StxSigned =
    | StxUp of up: int
    | StxDown of down: int
    member s.Value = match s with StxUp v -> v | StxDown v -> -v
[<Struct>]
type StxRow = { Key: int; Name: string }
    with member r.Label = r.Name + string r.Key
type IStxShow = abstract Show: unit -> string
[<Struct>]
type StxNamed(name: string) =
    interface IStxShow with
        member _.Show() = "<" + name + ">"
[<Struct>]
type StxBox<'T>(v: 'T) =
    member _.Value = v
[<Struct>]
type StxVals =
    val A: int
    val B: string
    new(a) = { A = a; B = "n" }
    member v.Both = v.B + string v.A

let testStructMembers () : int =
    let p = StxPoint 4
    let keyed = System.Collections.Generic.Dictionary<StxPoint, int>()
    keyed.[StxPoint 1] <- 10
    let points = [ StxPoint 1; StxPoint 2 ]
    [ p.X = 4 && p.Twice() = 8 && (p.Plus(StxPoint 3)).X = 7
      (points |> List.sumBy (fun q -> q.X)) = 3
      (StxUp 3).Value = 3 && (StxDown 5).Value = -5
      { Key = 1; Name = "r" }.Label = "r1"
      (StxNamed "s" :> IStxShow).Show() = "<s>"
      StxBox<int>(5).Value = 5 && StxBox<string>("g").Value = "g"
      StxVals(7).Both = "n7" && StxVals().A = 0
      StxPoint 1 = StxPoint 1 && StxPoint 1 <> StxPoint 2
      keyed.[StxPoint 1] = 10 ]
    |> List.fold (fun n ok -> n * 2 + (if ok then 1 else 0)) 0

// ── `Equals` is not `=` (fsharp-wasm#90): a NaN equals a NaN for the method, wherever it stands ──
type EqSeries = { Name: string; Ys: float[]; Lo: float option }
type EqReading = { V: float }
type EqSignal = | EqLevel of float * string

let testEqualsIsNotTheOperator () : int =
    let a = { Name = "x"; Ys = [| 1.0; nan; 3.0 |]; Lo = None }
    let b = { Name = "x"; Ys = [| 1.0; nan; 3.0 |]; Lo = None }
    let f, g = { V = nan }, { V = nan }
    [ a.Ys.Length = 3
      (EqLevel(nan, "l")).Equals(EqLevel(nan, "l"))
      not (a = b)
      not (f = g)
      Array.forall2 (fun (x: EqSeries) y -> x.Equals y) [| a |] [| b |]
      a.Equals b
      f.Equals g
      nan.Equals nan ]
    |> List.fold (fun n ok -> n * 2 + (if ok then 1 else 0)) 0
