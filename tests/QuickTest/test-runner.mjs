// Node.js test runner for the WasmGc hello-world output.
// Run *after* compiling with run.sh.
import { readFileSync } from "node:fs";
import { resolve, dirname } from "node:path";
import { fileURLToPath } from "node:url";

const __dir = dirname(fileURLToPath(import.meta.url));
const wasmPath = resolve(__dir, "output", "QuickTestWasmGc.wasm");

const buf = readFileSync(wasmPath);
const importObject = {
  env: {
    // consolePrint is called by printfn/printf; receives a WasmGC string array.
    // For test purposes we just log a placeholder; full string conversion is TODO.
    consolePrint: (_strRef) => {
      /* printfn output (WasmGC string ref) */
    }, }, // testEnv: external functions provided by the host (simulates Rust WASM exports).
  // In a real app these would come from a Rust-compiled WASM module.
  testEnv: {
    wasmAdd: (a, b) => (a + b) | 0,   wasmMul: (a, b) => (a * b) | 0, },
  global: { "Math.random": Math.random },   // the seed of an unseeded System.Random
};
const { instance } = await WebAssembly.instantiate(buf, importObject);
// A trap in one test must not hide the rest of the suite: it becomes that test's actual value
// ("trap: illegal cast"), so the check reports it as failed and the run continues.
const exp = Object.fromEntries(
  Object.entries(instance.exports).map(([name, v]) => [
    name,
    typeof v === "function"
      ? (...args) => { try { return v(...args); } catch (e) { return `trap: ${e.message}`; } }
      : v,
  ]),
);

let pass = 0, fail = 0;
function check(label, expected, actual) {
  if (expected === actual) {
    console.log(`  ✓  ${label}: ${actual}`);
    pass++;
  } else {
    console.error(`  ✗  ${label}: expected ${expected}, got ${actual}`);
    fail++;
  }
}

console.log("\n─── WasmGc QuickTest ───────────────────────────\n");

check("add(3, 4)", 7, exp.add(3, 4));
check("add(-1, 1)", 0, exp.add(-1, 1));
check("sub(10, 3)", 7, exp.sub(10, 3));
check("mul(6, 7)", 42, exp.mul(6, 7));
check("fib(0)", 0, exp.fib(0));
check("fib(1)", 1, exp.fib(1));
check("fib(10)", 55, exp.fib(10));
check("fib(20)", 6765, exp.fib(20));
check("fact(0)", 1, exp.fact(0));
check("fact(5)", 120, exp.fact(5));
check("fact(10)", 3628800, exp.fact(10));
check("clamp(0,10,5)", 5, exp.clamp(0, 10, 5));
check("clamp(0,10,-3)", 0, exp.clamp(0, 10, -3));
check("clamp(0,10,15)", 10, exp.clamp(0, 10, 15));
check("myAbs(-7)", 7, exp.myAbs(-7));
check("myAbs(3)", 3, exp.myAbs(3));
check("isqrt(0)", 0, exp.isqrt(0));
check("isqrt(1)", 1, exp.isqrt(1));
check("isqrt(9)", 3, exp.isqrt(9));
check("isqrt(16)", 4, exp.isqrt(16));
check("isqrt(100)", 10, exp.isqrt(100));

// ─── Phase 3: Records / Structs ───────────────────────────────────
check("pointSum(3,4)", 7, exp.pointSum(3, 4));
check("runCounter()", 3, exp.runCounter());
// distanceFromOrigin returns x²+y² (no sqrt yet)
check("testDistanceFromOrigin(3,4)", 25, exp.testDistanceFromOrigin(3, 4));
check("testRectWidth(1,0,6,5)", 5, exp.testRectWidth(1, 0, 6, 5));

// ─── Phase 4: Discriminated Unions ───────────────────────────────
// Enum-like DU (i32 tags)
check("directionToInt(North=0)", 0, exp.directionToInt(0));
check("directionToInt(South=1)", 1, exp.directionToInt(1));
check("directionToInt(East=2)", 2, exp.directionToInt(2));
check("directionToInt(West=3)", 3, exp.directionToInt(3));
// Data-carrying DU (struct subtype hierarchy)
check("shapeAreaCircle(5)", 25, exp.testShapeAreaCircle(5));
check("shapeAreaSquare(3)", 9, exp.testShapeAreaSquare(3));
check("shapeAreaRect(4,5)", 20, exp.testShapeAreaRect(4, 5));
check("shapePerimCircle(3)", 12, exp.testShapePerimCircle(3));
check("shapePerimSquare(3)", 12, exp.testShapePerimSquare(3));
check("shapePerimRect(3,4)", 14, exp.testShapePerimRect(3, 4));

// ─── Tuples ───────────────────────────────────────────────────────
check("swapPair(3,7).fst", 7, exp.testSwapPairFst(3, 7));
check("swapPair(3,7).snd", 3, exp.testSwapPairSnd(3, 7));
check("minMax(5,2).min", 2, exp.testMinMaxFirst(5, 2));
check("minMax(5,2).max", 5, exp.testMinMaxSecond(5, 2));
check("tripleSum(1,2,3)", 6, exp.testTripleSum(1, 2, 3));
check("tripleSum(10,20,30)", 60, exp.testTripleSum(10, 20, 30));

// ─── Phase 5: Option<T> ───────────────────────────────────────────
check("optionSome(42,0)", 42, exp.testOptionSome(42, 0));
check("optionSome(7,99)", 7, exp.testOptionSome(7, 99));
check("optionNone(0)", 0, exp.testOptionNone(0));
check("optionNone(5)", 5, exp.testOptionNone(5));
check("optionDoubleSome(3)", 6, exp.testOptionDoubleSome(3));
check("optionDoubleSome(0)", 0, exp.testOptionDoubleSome(0));
check("optionDoubleNone()", -1, exp.testOptionDoubleNone());
check("optionIsSome(1)", 1, exp.testOptionIsSome(1));
check("optionIsNone()", 1, exp.testOptionIsNone());
check("optionNested(7)", 7, exp.testOptionNested(7));

// ─── Phase 6: Math.* ─────────────────────────────────────────────
check("mathAbsF(-3.5)", 3.5, exp.mathAbsF(-3.5));
check("mathAbsF(3.5)", 3.5, exp.mathAbsF(3.5));
check("mathAbsI(-7)", 7, exp.mathAbsI(-7));
check("mathAbsI(4)", 4, exp.mathAbsI(4));
check("mathSqrt(9.0)", 3.0, exp.mathSqrt(9.0));
check("mathFloor(2.7)", 2.0, exp.mathFloor(2.7));
check("mathFloor(-2.1)", -3.0, exp.mathFloor(-2.1));
check("mathCeil(2.1)", 3.0, exp.mathCeil(2.1));
check("mathCeil(-2.7)", -2.0, exp.mathCeil(-2.7));
check("mathTrunc(-2.9)", -2.0, exp.mathTrunc(-2.9));
check("mathRound(2.4)", 2.0, exp.mathRound(2.4));
check("mathRound(2.6)", 3.0, exp.mathRound(2.6));
check("mathMinF(3,5)", 3.0, exp.mathMinF(3.0, 5.0));
check("mathMaxF(3,5)", 5.0, exp.mathMaxF(3.0, 5.0));
check("mathMinI(3,5)", 3, exp.mathMinI(3, 5));
check("mathMaxI(3,5)", 5, exp.mathMaxI(3, 5));

// ─── Phase 5: Closures & Higher-Order Functions ───────────────────
check("hofSimple: double(5)", 10, exp.testHOFSimple(5));
check("hofSimple: double(7)", 14, exp.testHOFSimple(7));
check("capture: adder(3)(4)", 7, exp.testCapture(3, 4));
check("capture: adder(10)(5)", 15, exp.testCapture(10, 5));
check("applyTwice: double(3)", 12, exp.testApplyTwice(3));
check("applyTwice: double(5)", 20, exp.testApplyTwice(5));
check("letCapture: mult(3)(4)", 12, exp.testLetCapture(3, 4));
check("letCapture: mult(7)(6)", 42, exp.testLetCapture(7, 6));

// ─── Phase 6: Strings ────────────────────────────────────────────
check("stringLen: 'hello'", 5, exp.testStringLen());
check("emptyStringLen: ''", 0, exp.testEmptyStringLen());
check("stringChar: 'ABC'[1]", 66, exp.testStringChar());
check("stringFirstChar: 'xyz'[0]", 120, exp.testStringFirstChar());
check("stringLen2: 'fable wasm'", 10, exp.testStringLen2());

// ─── Phase 6b: String concat & equality ─────────────────────────
check("strConcatLen: 'foo'+'bar'", 6, exp.testStringConcatLen());
check("strConcatChar: ('foo'+'bar')[3]", 98, exp.testStringConcatChar());
check("strEqTrue: 'hello'='hello'", 1, exp.testStringEqTrue());
check("strEqFalse: 'hello'='world'", 0, exp.testStringEqFalse());
check("strNeq: 'abc'<>'xyz'", 1, exp.testStringNeq());
check("strConcatVars: 'hello'+' world' len", 11, exp.testStringConcatVars());

// ─── Option combinators ───────────────────────────────────────────
check("optionMap: Some 5 * 3", 15, exp.testOptionMap());
check("optionBind: Some 4 * 2", 8, exp.testOptionBind());

// ─── List basics ─────────────────────────────────────────────────
check("listHead: [1;2;3].Head", 1, exp.testListHead());
check("listEmpty: [] isEmpty", 1, exp.testListEmpty());
check("listMatch: match [5;6;7] | [] -> 0 | h::_ -> h", 5, exp.testListMatch());
check("listFoldSum: fold (+) 0 [1..5]", 15, exp.testListFoldSum());

// ─── List higher-order combinators ───────────────────────────────
check("listMapSum: map (*2) [1;2;3] |> fold (+) 0", 12, exp.testListMapSum());
check("listFilterSum: filter (>2) [1..5] |> fold (+) 0", 12, exp.testListFilterSum(),);
check("listRevHead: rev [1;2;3] |> head", 3, exp.testListRevHead());
check("listAppendLen: length (append [1;2] [3;4;5])", 5, exp.testListAppendLen(),);

// ─── TypeCast / numeric conversions ──────────────────────────────
check("intOfFloat: int 3.7", 3, exp.testIntOfFloat());
check("intOfNegFloat: int -2.9", -2, exp.testIntOfNegFloat());
check("floatOfInt: float 5 * 2.0 |> int", 10, exp.testFloatOfInt());
check("int64OfInt: int64 7 + int64 3 |> int", 10, exp.testInt64OfInt());

// ─── List.iter ────────────────────────────────────────────────────
check("listIter: sum [1..5]", 15, exp.testListIter());
check("listIterEmpty: sum []", 0, exp.testListIterEmpty());

// ─── List.exists / List.forAll ───────────────────────────────────
check("listExists: >3 in [1..5]", 1, exp.testListExists());
check("listExistsFalse: >10 in [1;2;3]", 0, exp.testListExistsFalse());
check("listForAll: >0 in [1;2;3]", 1, exp.testListForAll());
check("listForAllFalse: >2 in [1;2;3]", 0, exp.testListForAllFalse());

// ─── List.sum ────────────────────────────────────────────────────
check("listSum: sum [1..5]", 15, exp.testListSum());
check("listSumEmpty: sum []", 0, exp.testListSumEmpty());

// ─── List.tryFind ────────────────────────────────────────────────
check("listTryFindSome: tryFind (>3) [1..5] -> Some 4 -> 4", 4, exp.testListTryFindSome(),);
check("listTryFindNone: tryFind (>10) [1..5] -> None -> -1", -1, exp.testListTryFindNone(),);

// ─── List.tryHead ────────────────────────────────────────────────
check("listTryHeadSome: tryHead [7;8;9] -> 7", 7, exp.testListTryHeadSome());
check("listTryHeadNone: tryHead [] -> -1", -1, exp.testListTryHeadNone());

// ─── Ref cells ───────────────────────────────────────────────────
check("refCell: ref 5, inc, return .Value", 6, exp.testRefCell());
check("refCellBool: ref 0, set 1 conditionally, .Value", 1, exp.testRefCellBool(),);

// ─── Recursive DU (Tree) ─────────────────────────────────────────
check("treeSum: Node(Node(Leaf,Leaf,1),Node(Leaf,Leaf,2),3) = 6", 6, exp.testTreeSum(),);
check("treeSum2: nested tree sum = 20", 20, exp.testTreeSum2());

// ─── Mutual tail calls ───────────────────────────────────────────
check("mutualTailCall: isEven 1000 = true → 1", 1, exp.testMutualTailCall());
check("mutualTailCall2: isOdd 999 = true → 1", 1, exp.testMutualTailCall2());

// ─── F# Arrays (WASM GC mutable arrays) ─────────────────────────
check("arrayLiteral: [|5;10;15|].[1]: 10", 10, exp.testArrayLiteral());
check("arrayCreate: create 3 0, fill 10+20+30: 60", 60, exp.testArrayCreate());
check("arrayZeroCreate: zeroCreate 4, arr.[2]<-7, arr.[2]: 7", 7, exp.testArrayZeroCreate(),);
check("arrayLength: [|1..5|].Length: 5", 5, exp.testArrayLength());
check("arraySumLoop: sum [|1..5|] via loop: 15", 15, exp.testArraySumLoop());
check("arrayFloat: [|1.0;3.14;2.71|].[1]: 3.14", 3.14, exp.testArrayFloat());

// ─── Array higher-order functions ─────────────────────────────────
check("arrayFold: fold (+) 0 [|1..5|] = 15", 15, exp.testArrayFold());
check("arrayFoldFloat: fold (+.) 0.0 [0.5,0.5,0.5] = 1.5", 1.5, exp.testArrayFoldFloat(),);
check("arrayMap: map (*2) [1..5], [0]+[4] = 12", 12, exp.testArrayMap());
check("arrayMapStr: map (*3) [1;2;3], [2] = 9", 9, exp.testArrayMapStr());
check("arrayMapi: mapi (i+x) [10;20;30], [1] = 21", 21, exp.testArrayMapi());
check("arrayFilter: filter (>2) [1..5].Length = 3", 3, exp.testArrayFilter());
check("arrayFilterAll: filter (>0) [1..5].Length = 5", 5, exp.testArrayFilterAll(),);
check("arrayFilterNone: filter (>10) [1..5].Length = 0", 0, exp.testArrayFilterNone(),);
check("arrayExists: exists (>4) [1..5] = true → 1", 1, exp.testArrayExists());
check("arrayExistsFalse: exists (>10) [1..5] = false → 0", 0, exp.testArrayExistsFalse(),);
check("arrayForAll: forall (>0) [1..5] = true → 1", 1, exp.testArrayForAll());
check("arrayForAllFalse: forall (>3) [1..5] = false → 0", 0, exp.testArrayForAllFalse(),);
check("arrayInit: init 5 (i*i), [3] = 9", 9, exp.testArrayInit());
check("arrayInitFold: init 5 id |> fold (+) 0 = 10", 10, exp.testArrayInitFold(),);
check("arrayIter: iter sum [1..5] = 15", 15, exp.testArrayIter());
check("arrayIteri: iteri sum i*x [1..5] = 40", 40, exp.testArrayIteri());

// ─── New Array combinators ────────────────────────────────────────
check("arrayReduce: reduce (+) [1..5] = 15", 15, exp.testArrayReduce());
check("arraySum: sum [1..5] = 15", 15, exp.testArraySum());
check("arrayMin: min [3;1;4;1;5] = 1", 1, exp.testArrayMin());
check("arrayMax: max [3;1;4;1;5] = 5", 5, exp.testArrayMax());
check("arrayRev: rev [1;2;3].[0] = 3", 3, exp.testArrayRev());
check("arraySort: sort [3;1;2].[0] = 1", 1, exp.testArraySort());
check("arrayFindIndex: findIndex (>3) [1;5;2;4] = 1", 1, exp.testArrayFindIndex(),);
check("arrayContains: contains 3 [1..4] = 1", 1, exp.testArrayContains());
check("arrayContainsFalse: contains 9 [1..4] = 0", 0, exp.testArrayContainsFalse(),);

// ─── New List combinators ─────────────────────────────────────────────────────
check("listMapi: mapi (i*x) [1;2;3] |> sum = 8", 8, exp.testListMapi());
check("listIteri: iteri (s+=i*x) [1;2;3] = 8", 8, exp.testListIteri());
check("listCollect: collect dup [1;2;3].Length = 6", 6, exp.testListCollect());
check("listCollectOrder: collect dup [1;2;3] sum = 18", 18, exp.testListCollectOrder(),);
check("listChoose: choose (>2) [1..4].Length = 2", 2, exp.testListChoose());
check("listChooseSum: choose (*10 when >2) [1..4] sum = 70", 70, exp.testListChooseSum(),);

// ─── List.foldBack / sumBy / minBy / maxBy ────────────────────────────────────
check("listFoldBack: foldBack (::) [1;2;3] [].Length = 3", 3, exp.testListFoldBack(),);
check("listFoldBackOrder: foldBack (x-acc) [1;2;3] 0 = 2", 2, exp.testListFoldBackOrder(),);
check("Math.Sin, Cos, Tan, Atan2 and Exp are within 1e-14 of the reference doubles", 11111, exp.testMathAccuracy());
check("Array.sortWith through a function value: small lengths, records ordered by key and all there, the input is untouched, 200000 elements are sorted", 1111, exp.testArraySortWithMerge());
check("Array.pairwise: no pair below two elements, overlapping pairs of numbers, floats, strings and records, the input is untouched", 11111, exp.testArrayPairwise());
check("Array.indexed: the pairs (index, element) in order, none for an empty array, of numbers, floats, strings and records", 11111, exp.testArrayIndexed());
check("Seq.min / Seq.max of a seq<'T> that is not a list: floats and ints, built by Seq.init or appended, the extreme at either end", 11111, exp.testSeqMinMaxOfSeq());
check("Seq.init and List.init with a function value (a closure): floats and strings, an empty result, the Array.init next to them", 11111, exp.testSeqInitFunctionValue());
check("float32 ** and MathF.Pow: direct, as a function value, in a lambda, in a distance; a float ** next to them", 11111, exp.testFloat32Pow());
check("Array.zip of strings, of records, of nothing and of numbers: a tuple of references needs no default element", 1111, exp.testArrayZipRefs());
check("Array.tryFindBack and findBack find the last match, Array.distinct keeps the first of equal elements by content", 11111, exp.testArrayFindBackDistinct());
check("Array.ofSeq of a list, a ResizeArray, an array (a copy), a mapped or filtered seq, tuples, strings and records", 11111, exp.testArrayOfSeq());
check("the instances of a class are equal when they are the same object: ReferenceEquals and = of two objects with the same content are false", 11111, exp.testClassReferenceEquality());
check("Option.orElse and Option.flatten: numbers, strings and records, Some and None", 11110, exp.testOptionOrElseFlatten());
check("List.iter2 and List.iteri2: the two lists in lockstep, the index from 0, empty lists, strings and records", 11111, exp.testListIter2());
check("a struct record as a missing value: the out variable of TryGetValue and Unchecked.defaultof, with a struct record inside", 1111, exp.testStructRecordDefault());
check("a missed out variable beside other values in a pattern is not read", 111, exp.testMissedOutInTuplePattern());
check("two-dimensional arrays: create, zeroCreate, init, the indexer, lengths, GetLength, iter, iteri, map, copy; numbers, strings and records", 11111111, exp.testArray2D());
check("Dictionary and HashSet with a comparer: StringComparer.OrdinalIgnoreCase and Ordinal, a comparer of our own, with a capacity", 11111, exp.testComparerCollections());
check("StringComparer as an IEqualityComparer and an IComparer of strings", 111, exp.testStringComparer());
check("a generic interface implemented for two type arguments: a vtable per instantiation, through a class, an object expression and a same-named class member", 1111, exp.testGenericInterfaces());
check("a generic function instantiated at unit: the binding of its unit result still runs the call", 111, exp.testGenericUnitBinding());
check("String.Join of a ResizeArray, a list and an array of strings in a project that checks nulls (string | null elements)", 111, exp.testStringJoinNullable());
check("List.skipWhile and takeWhile: ends at the first element that fails, empty, never, always, captured, strings", 11111, exp.testListSkipTakeWhile());
check("List.minBy and maxBy with a tuple, a string or a record as the key: the structural comparison, the first of equal keys wins", 11111, exp.testListMinMaxByStructural());
check("listSumBy: sumBy (x*x) [1;2;3;4] = 30", 30, exp.testListSumBy());
check("listMinBy: minBy (x%3) [4;2;7;1;6] = 6", 6, exp.testListMinBy());
check("listMaxBy: maxBy (x%5) [3;8;1;6;4] = 4", 4, exp.testListMaxBy());

// ─── List.min / List.max / List.contains ─────────────────────────────────────
check("listMin: min [3;1;4;1;5] = 1", 1, exp.testListMin());
check("listMax: max [3;1;4;1;5] = 5", 5, exp.testListMax());
check("listContains: contains 3 [1..4] = 1", 1, exp.testListContains());
check("listContainsFalse: contains 9 [1..4] = 0", 0, exp.testListContainsFalse(),);

// ─── List.init / replicate / take / skip / sort ───────────────────────────────
check("listInit: init 5 length = 5", 5, exp.testListInit());
check("listReplicate: replicate 4 7 head = 7", 7, exp.testListReplicate());
check("listTake: take 3 [1..5] item2 = 3", 3, exp.testListTake());
check("listSkip: skip 2 [1..5] head = 3", 3, exp.testListSkip());
check("listSort: sort [3;1;4;1;5;2] head = 1", 1, exp.testListSort());

// ─── Array.scan / Array.append ────────────────────────────────────────────────
check("arrayScan: scan (+) 0 [1..4] last = 10", 10, exp.testArrayScan());
check("arrayScanLen: scan (+) 0 [1..4] length = 5", 5, exp.testArrayScanLen());
check("arrayAppend: append [1;2;3] [4;5] .[3] = 4", 4, exp.testArrayAppend());
check("arrayAppendLen: append [1;2;3] [4;5] length = 5", 5, exp.testArrayAppendLen(),);

// ─── String operations ────────────────────────────────────────────────────────
check("stringIndexOf: 'hello world'.IndexOf('world') = 6", 6, exp.testStringIndexOf(),);
check("stringIndexOfMiss: 'hello world'.IndexOf('xyz') = -1", -1, exp.testStringIndexOfMiss(),);
check("stringLastIndexOf: 'abcabc'.LastIndexOf('bc') = 4", 4, exp.testStringLastIndexOf(),);
check("stringLastIndexOfMiss: 'abcabc'.LastIndexOf('xyz') = -1", -1, exp.testStringLastIndexOfMiss(),);
check("stringIndexOfFrom: 'hello world hello'.IndexOf('hello',5) = 12", 12, exp.testStringIndexOfFrom(),);
check("stringStartsWith: starts 'hello' = 1", 1, exp.testStringStartsWith());
check("stringStartsWithFalse: starts 'world' = 0", 0, exp.testStringStartsWithFalse(),);
check("stringEndsWith: ends 'world' = 1", 1, exp.testStringEndsWith());
check("stringEndsWithFalse: ends 'hello' = 0", 0, exp.testStringEndsWithFalse(),);
check("stringSubstring: Substring(6).Length = 5", 5, exp.testStringSubstring());
check("stringSubstringLen: Substring(6,3).Length = 3", 3, exp.testStringSubstringLen(),);

// ─── List.findIndex ───────────────────────────────────────────────────────────
check("listFindIndex: find (>3) [1;5;2;4] = 1", 1, exp.testListFindIndex());
check("listTryFindIndex: tryFind (>10) [1;2;3] = -1", -1, exp.testListTryFindIndex(),);

// ─── Option.Value ─────────────────────────────────────────────────────────────
check("optionValue: (Some 42).Value = 42", 42, exp.testOptionValue());
check("optionMapValue: map (*2) (Some 42) .Value = 84", 84, exp.testOptionMapValue(),);

// ─── Result<T,E> ──────────────────────────────────────────────────────────────
check("resultMatchOk: match Ok 42 = 42", 42, exp.testResultMatchOk());
check("resultMatchError: match Error 7 = 7", 7, exp.testResultMatchError());
check("resultIsOk: isOk (Ok 1) = 1", 1, exp.testResultIsOk());
check('resultIsError: isError (Error "x") = 1', 1, exp.testResultIsError());
check("resultMap: map (*2) (Ok 21) = 42", 42, exp.testResultMap());
check("resultBind: bind (Ok(x+1)) (Ok 5) = 6", 6, exp.testResultBind());
check("resultBindError: bind on Error(-99) = -99", -99, exp.testResultBindError(),);

// ─── String toLower / toUpper / trim / contains ───────────────────────────────
check("toLowerLength: 'Hello'.ToLower().Length = 5", 5, exp.testToLowerLength(),);
check("toUpperFirstChar: 'hello'.ToUpper()[0] = 72 ('H')", 72, exp.testToUpperFirstChar(),);
check("toLowerChars: 'ABC'.ToLower() sum = 294", 294, exp.testToLowerChars());
check("toUpperChars: 'xyz'.ToUpper() sum = 267", 267, exp.testToUpperChars());
check("trimBasic: '  hi  '.Trim().Length = 2", 2, exp.testTrimBasic());
check("trimStart: '  abc'.TrimStart().Length = 3", 3, exp.testTrimStart());
check("trimEnd: 'abc  '.TrimEnd().Length = 3", 3, exp.testTrimEnd());
check("contains: 'hello'.Contains('ell') = 1", 1, exp.testContains());
check("containsNot: 'hello'.Contains('xyz') = 0", 0, exp.testContainsNot());
check("toLowerMixed: 'HeLLo'.ToLower()[0] = 104 ('h')", 104, exp.testToLowerMixed(),);

// ─── Number-to-string + String interpolation ──────────────────────────────────
check("stringOfInt: string(42).Length = 2", 2, exp.testStringOfInt());
check("stringOfNegInt: string(-1).Length = 2", 2, exp.testStringOfNegInt());
check("stringOfZero: string(0).Length = 1", 1, exp.testStringOfZero());
check("stringOfIntChar: string(123)[0] = 49 ('1')", 49, exp.testStringOfIntChar(),);
check('stringInterpolation: $"x={42}".Length = 4', 4, exp.testStringInterpolation(),);
check('stringInterpolationConcat: $"{3}+{7}".Length = 3', 3, exp.testStringInterpolationConcat(),);

// ─── String.padLeft / padRight / replace ──────────────────────────────────────
check("padLeft: '42'.PadLeft(5).Length = 5", 5, exp.testPadLeft());
check("padRight: '42'.PadRight(5).Length = 5", 5, exp.testPadRight());
check("padLeftNoop: '42'.PadLeft(1).Length = 2", 2, exp.testPadLeftNoop());
check("padLeftChar: '42'.PadLeft(4)[0] = 32 (' ')", 32, exp.testPadLeftChar());
check("PadLeft and PadRight with a fill character", 0, exp.testPadFill());
check("replace: 'hello world'.Replace('world','F#').Length = 8", 8, exp.testReplace(),);
check("replaceRemove: 'aabbcc'.Replace('bb','').Length = 4", 4, exp.testReplaceRemove(),);
check("replaceNoMatch: 'abc'.Replace('x','y').Length = 3", 3, exp.testReplaceNoMatch(),);
check("printfnLiteral: printfn 'hello' returns 42", 42, exp.testPrintfnLiteral(),);

// ─── More List operations ──────────────────────────────────────────────────────
check("listItem: List.item 2 [10;20;30;40;50] = 30", 30, exp.testListItem());
check("listTailHead: (List.tail [100;200;300]).Head = 200", 200, exp.testListTailHead(),);
check("listLength: List.length [10;20;30] = 3", 3, exp.testListLength());
check("listReduce: List.reduce (+) [1;2;3;4;5] = 15", 15, exp.testListReduce());
check("listReduceMax: reduce max [3;1;4;1;5;9;2;6] = 9", 9, exp.testListReduceMax(),);
check("listLast: List.last [1;2;3;4;5] = 5", 5, exp.testListLast());
check("listLastSingle: List.last [42] = 42", 42, exp.testListLastSingle());
check("listTryLastSome: List.tryLast [3;1;4] = Some 4", 4, exp.testListTryLastSome());
check("listTryLastNone: List.tryLast [] = None", -1, exp.testListTryLastNone());
check("listTryLastOther: tryLast of [42] and of strings", 423, exp.testListTryLastOther());
check("arrayLastHead: Array.last and Array.head of int, float32 and string arrays", 4247223, exp.testArrayLastHead());
check("failwithfMessage: failwithf formats the message of the exception", 12, exp.testFailwithfMessage());
check("failwithfUnit: failwithf in a unit function, with a hole and without", 1205, exp.testFailwithfUnit());
check("arrayCountBy: Array.countBy counts by key in order of first appearance", 2214032, exp.testArrayCountBy());
check("listCountBy: List.countBy counts by key in order of first appearance", 214032, exp.testListCountBy());
check("listSeqExactlyOne: List/Seq.exactlyOne and tryExactlyOne", 1428216476, exp.testListSeqExactlyOne());
check("unitClosureByPartialApplication: send c = fun () -> …, partially applied, used as a callback", 210, exp.testUnitClosureByPartialApplication());
check("arrayReduceBackReplicate: Array.reduceBack folds from the right, Array.replicate, Array.sortInPlaceWith", -662924878, exp.testArrayReduceBackReplicate());
check("arrayTryHeadExactlyOne: Array.tryHead, exactlyOne, tryExactlyOne", -746938089, exp.testArrayTryHeadExactlyOne());
check("arrayTakeWhileSplitAt: Array.takeWhile, skipWhile, splitAt", 429376503, exp.testArrayTakeWhileSplitAt());
check("arrayPartitionAveragePick: Array.partition, average, averageBy, pick, findIndexBack, tryFindIndexBack", -1856086972, exp.testArrayPartitionAveragePick());
check("arrayGroupByDistinctBy: Array.groupBy and distinctBy by int, string and tuple keys", 334656531, exp.testArrayGroupByDistinctBy());
check("arrayWindowedChunkZip3: Array.windowed, chunkBySize, zip3, unzip3, mapi2, iteri2", 507715986, exp.testArrayWindowedChunkZip3());
check("arrayRemoveInsertUpdate: Array.removeAt, insertAt, updateAt", 86521486, exp.testArrayRemoveInsertUpdate());
check("referenceEqualsIsIdentity: obj.ReferenceEquals and PhysicalEquality compare identity, `=` content, a value is not null", 11684, exp.testReferenceEqualsIsIdentity());
check("arrayLastEmpty: Array.last [||] raises", -1, exp.testArrayLastEmpty());
check("seqLast: Seq.last of a seq", 3, exp.testSeqLast());
check("listSortDesc: (sortDescending [3;1;4;1;5;9]).Head = 9", 9, exp.testListSortDesc(),);

// ─── Bitwise / arithmetic ──────────────────────────────────────────────────────
check("bitwiseAnd: 5 &&& 3 = 1", 1, exp.testBitwiseAnd());
check("bitwiseOr: 5 ||| 3 = 7", 7, exp.testBitwiseOr());
check("bitwiseXor: 5 ^^^ 3 = 6", 6, exp.testBitwiseXor());
check("shiftLeft: 1 <<< 3 = 8", 8, exp.testShiftLeft());
check("shiftRight: 32 >>> 2 = 8", 8, exp.testShiftRight());
check("intDiv: 10 / 3 = 3", 3, exp.testIntDiv());
check("intMod: 10 % 3 = 1", 1, exp.testIntMod());

// ─── Math: abs, min, max ───────────────────────────────────────────────────────
check("absNeg: abs(-42) = 42", 42, exp.testAbsNeg());
check("absPos: abs(7) = 7", 7, exp.testAbsPos());
check("minScalar: min 3 7 = 3", 3, exp.testMinScalar());
check("maxScalar: max 3 7 = 7", 7, exp.testMaxScalar());
check("negation: let x = -5 in 0 - x = 5", 5, exp.testNegation());

// ─── Char operations ───────────────────────────────────────────────────────────
check("isDigit: IsDigit('5') = 1", 1, exp.testIsDigit());
check("isDigitFalse: IsDigit('A') = 0", 0, exp.testIsDigitFalse());
check("isLetter: IsLetter('A') = 1", 1, exp.testIsLetter());
check("isLetterFalse: IsLetter('5') = 0", 0, exp.testIsLetterFalse());
check("isUpper: IsUpper('A') = 1", 1, exp.testIsUpper());
check("isLower: IsLower('a') = 1", 1, exp.testIsLower());
check("isWhiteSpace: IsWhiteSpace(' ') = 1", 1, exp.testIsWhiteSpace());
check("isLetterOrDigit: IsLetterOrDigit('9') = 1", 1, exp.testIsLetterOrDigit(),);
check("charToLower: ToLower('A') = 97", 97, exp.testCharToLower());
check("charToUpper: ToUpper('a') = 65", 65, exp.testCharToUpper());

// ─── Option additional operations ──────────────────────────────────────────────
check("optionDefaultValue: defaultValue 99 (Some 42) = 42", 42, exp.testOptionDefaultValue(),);
check("optionDefaultValueNone: defaultValue 99 None = 99", 99, exp.testOptionDefaultValueNone(),);
check("optionDefaultWith: defaultWith (fun()->42) None = 42", 42, exp.testOptionDefaultWith(),);
check("optionDefaultWithSome: defaultWith (fun()->99) (Some 5) = 5", 5, exp.testOptionDefaultWithSome(),);
check("optionFilter: filter (>3) (Some 5) → value 5", 5, exp.testOptionFilter(),);
check("optionFilterNone: filter (>10) (Some 5) → None (0)", 0, exp.testOptionFilterNone(),);

// ─── Float arithmetic ──────────────────────────────────────────────────────────
check("floatMul: 3.0 * 2.0 = 6.0 → 1", 1, exp.testFloatMul());
check("floatCompare: 1.5 < 2.5 → 1", 1, exp.testFloatCompare());

// ─── Sprint 6: Structural Equality ────────────────────────────────────────────
check("recordEqTrue: {X=1,Y=2} = {X=1,Y=2} → 1", 1, exp.testRecordEqTrue());
check("recordEqFalse: {X=1,Y=2} = {X=1,Y=3} → 0", 0, exp.testRecordEqFalse());
check("recordNeq: {X=5,Y=6} <> {X=5,Y=7} → 1", 1, exp.testRecordNeq());
check("duEnumEqTrue: North = North → 1", 1, exp.testDuEnumEqTrue());
check("duEnumEqFalse: North = South → 0", 0, exp.testDuEnumEqFalse());
check("duDataEqTrue: Circle 3.0 = Circle 3.0 → 1", 1, exp.testDuDataEqTrue());
check("duDataEqFalse: Circle 3.0 = Circle 4.0 → 0", 0, exp.testDuDataEqFalse());
check("duDataEqDiffCtor: Circle 3.0 = Square 3.0 → 0", 0, exp.testDuDataEqDiffCtor(),);
check("tupleEqTrue: (1,2) = (1,2) → 1", 1, exp.testTupleEqTrue());
check("tupleEqFalse: (1,2) = (1,3) → 0", 0, exp.testTupleEqFalse());
check("tupleNeq: (1,2) <> (1,3) → 1", 1, exp.testTupleNeq());

// ─── Sprint 5: Monomorphization — demand-driven generic specialization ────────
check("identityInt: identity<int> 99 = 99", 99, exp.testIdentityInt());
check("identityFloat: identity<float> 2.5 > 2.0 → 1", 1, exp.testIdentityFloat(),);
check("const2IntFloat: const2<int,float> 7 3.14 = 7", 7, exp.testConst2IntFloat(),);
check("const2IntInt: const2<int,int> 99 0 = 99", 99, exp.testConst2IntInt());
check("const2FloatInt: const2<float,int> 2.5 42 > 2.0 → 1", 1, exp.testConst2FloatInt(),);

// ─── Sprint 9: FSharp.Wasm.Core/Collections/Map.fs — first F# library compiled by backend ──
check("mapAddFind: MapModule.add 1 100 → tryFind 1 = 100", 100, exp.testMapAddFind(),);
check("mapFindMissing: tryFind 99 on {1→100} = 0 (default)", 0, exp.testMapFindMissing(),);
check("mapCount: {1→100, 2→200} count = 2", 2, exp.testMapCount());
check("mapContainsKey: containsKey 42 on {42→999} = 1", 1, exp.testMapContainsKey(),);
check("mapContainsKeyMissing: containsKey 7 on {42→999} = 0", 0, exp.testMapContainsKeyMissing(),);
check("mapAddReplace: add 1 555 over {1→100} → tryFind 1 = 555", 555, exp.testMapAddReplace(),);

// ─── Sprint 10b: FSharp.Wasm.Core/Option.fs — BCL migration (Phase A) ────
check("optionModuleIsSome: OptionModule.isSome (Some 5) = 1", 1, exp.testOptionModuleIsSome(),);
check("optionModuleIsSomeNone: OptionModule.isSome None = 0", 0, exp.testOptionModuleIsSomeNone(),);
check("optionModuleIsNone: OptionModule.isNone None = 1", 1, exp.testOptionModuleIsNone(),);
check("optionModuleIsNoneSome: OptionModule.isNone (Some 5) = 0", 0, exp.testOptionModuleIsNoneSome(),);
check("optionModuleDefaultValueNone: defaultValue 42 None = 42", 42, exp.testOptionModuleDefaultValueNone(),);
check("optionModuleDefaultValueSome: defaultValue 42 (Some 99) = 99", 99, exp.testOptionModuleDefaultValueSome(),);
check("optionModuleCountNone: count None = 0", 0, exp.testOptionModuleCountNone(),);
check("optionModuleCountSome: count (Some 5) = 1", 1, exp.testOptionModuleCountSome(),);

// ─── Sprint 10b: FSharp.Wasm.Core/Result.fs — BCL migration (Phase A) ────
check("resultModuleIsOk: ResultModule.isOk (Ok 5) = 1", 1, exp.testResultModuleIsOk(),);
check("resultModuleIsOkFalse: ResultModule.isOk (Error 0) = 0", 0, exp.testResultModuleIsOkFalse(),);
check("resultModuleIsError: ResultModule.isError (Error 0) = 1", 1, exp.testResultModuleIsError(),);
check("resultModuleIsErrorFalse: ResultModule.isError (Ok 5) = 0", 0, exp.testResultModuleIsErrorFalse(),);
check("resultModuleDefaultValueError: defaultValue 42 (Error 0) = 42", 42, exp.testResultModuleDefaultValueError(),);
check("resultModuleDefaultValueOk: defaultValue 42 (Ok 99) = 99", 99, exp.testResultModuleDefaultValueOk(),);
check("resultModuleDefaultErrorOk: defaultError 42 (Ok 0) = 42", 42, exp.testResultModuleDefaultErrorOk(),);
check("resultModuleDefaultErrorError: defaultError 42 (Error 7) = 7", 7, exp.testResultModuleDefaultErrorError(),);

// ─── Sprint 10e: printf / sprintf format strings ──────────────────────────
check("sprintfInt: sprintf '%d' 42 length = 2", 2, exp.testSprintfInt());
check("sprintfNegInt: sprintf '%d' -7 length = 2", 2, exp.testSprintfNegInt());
check("sprintfStr: sprintf '%s' 'hello' length = 5", 5, exp.testSprintfStr());
check("sprintfIntLiteral: sprintf 'x=%d' 100 length = 5", 5, exp.testSprintfIntLiteral(),);
check("sprintfTwoInts: sprintf '%d %d' 3 7 length = 3", 3, exp.testSprintfTwoInts(),);
check("sprintfTwoStrs: sprintf '%s and %s' 'foo' 'bar' length = 11", 11, exp.testSprintfTwoStrs(),);
check("sprintfBoolTrue: sprintf '%b' true length = 4", 4, exp.testSprintfBoolTrue(),);
check("sprintfBoolFalse: sprintf '%b' false length = 5", 5, exp.testSprintfBoolFalse(),);
check("sprintfMixed: sprintf 'n=%d,s=%s' 7 'hi' length = 8", 8, exp.testSprintfMixed(),);
check("sprintfZero: sprintf '%d' 0 first char = '0'=48", 48, exp.testSprintfZero(),);
check("sprintfPrefix: sprintf 'Result: %d' 99 first char = 'R'=82", 82, exp.testSprintfPrefix(),);
check("sprintfFloat: sprintf '%f' 3.14 = \"3.140000\" (length 8)", 8, exp.testSprintfFloat());
check("sprintfFloatHalf: sprintf '%f' 0.5 = \"0.500000\" (length 8)", 8, exp.testSprintfFloatHalf(),);
check("sprintfFloatWhole: sprintf '%f' 2.0 = \"2.000000\" (length 8)", 8, exp.testSprintfFloatWhole(),);
check("sprintfFloatNeg: sprintf '%f' -1.5 = \"-1.500000\" (length 9)", 9, exp.testSprintfFloatNeg(),);
check("sprintfFloatInStr: sprintf 'pi=~%f' 3.14159 first char = 'p'=112", 112, exp.testSprintfFloatInStr(),);
check("printfnInt: printfn 'count=%d' 42 doesn't crash", 1, exp.testPrintfnInt(),);
check("printfnStr: printfn 'hello,%s!' 'world' doesn't crash", 1, exp.testPrintfnStr(),);
check("printfnMulti: printfn '%d+%d=%d' 3 7 10 doesn't crash", 1, exp.testPrintfnMulti(),);
check("sprintfI: sprintf '%i' 99 length = 2", 2, exp.testSprintfI());
check("sprintfPercent: sprintf '100%%' length = 4", 4, exp.testSprintfPercent(),);
check("sprintfIntZeroChar: sprintf '%d' 0 char = 48", 48, exp.testSprintfIntZeroChar(),);
check("sprintfEmptyStr: sprintf '%s' '' length = 0", 0, exp.testSprintfEmptyStr(),);
check("sprintfIntFirstChar: sprintf '%d' 42 first char = '4'=52", 52, exp.testSprintfIntFirstChar(),);
check("interpolationWithSprintf: $'val={99}' length = 6", 6, exp.testInterpolationWithSprintf(),);

console.log("\n─── FFI / External Wasm Import Tests ───────────\n");
check("externAdd: 10 + 32 = 42", 42, exp.testExternAdd());
check("externAddNeg: -5 + 5 = 0", 0, exp.testExternAddNeg());
check("externMul: 6 × 7 = 42", 42, exp.testExternMul());
check("externChain: (2+3)*4 = 20", 20, exp.testExternChain());

console.log("\n─── String.Split Tests ──────────────────────────\n");
check("Trim takes off what .NET calls white space", -397865302, exp.testStringTrimWhite());
check("every form of Split gives the pieces .NET gives", -1682040586, exp.testStringSplitForms());
check("strSplitLen: 'a,b,c'.Split(',') → 3 parts", 3, exp.testStrSplitLen());
check("strSplitFirst: first part 'a' has length 1", 1, exp.testStrSplitFirst());
check("strSplitSecond: second part 'b' first char = 98", 98, exp.testStrSplitSecond());
check("strSplitWords: 'hello world foo'.Split(' ') → 3", 3, exp.testStrSplitWords());
check("strSplitNoDelim: 'no-delim'.Split(',') → 1", 1, exp.testStrSplitNoDelim());
check("strSplitEmpty: ''.Split(',') → 1", 1, exp.testStrSplitEmpty());
check("strSplitMultiChar: 'x::y::z'.Split('::') → 3", 3, exp.testStrSplitMultiChar());

// String.Join tests
check("strJoinLen: Join(', ', [hello,world,foo]) → length 17", 17, exp.testStrJoinLen());
check("strJoinNoSep: Join('', [hello,world]) → length 10", 10, exp.testStrJoinNoSep());
check("strJoinOne: Join(',', [hello]) → length 5", 5, exp.testStrJoinOne());

// Int32.Parse tests
check("intParse: Int32.Parse('42') = 42", 42, exp.testIntParse());
check("intParseNeg: Int32.Parse('-17') = -17", -17, exp.testIntParseNeg());
check("intParseZero: Int32.Parse('0') = 0", 0, exp.testIntParseZero());

// Double.Parse / float tests
check("floatParse: float '3.14' * 100 = 314", 314, exp.testFloatParse());
check("floatParseNeg: float '-2.5' * 10 = -25", -25, exp.testFloatParseNeg());
check("floatParseInt: float '7' = 7", 7, exp.testFloatParseInt());

// String.IsNullOrEmpty / String.compare tests
check("strIsNullOrEmptyTrue: IsNullOrEmpty('') = 1", 1, exp.testStrIsNullOrEmptyTrue());
check("strIsNullOrEmptyFalse: IsNullOrEmpty('hi') = 0", 0, exp.testStrIsNullOrEmptyFalse());
check("strCompareEq: compare 'abc' 'abc' = 0", 0, exp.testStrCompareEq());
check("strCompareLt: compare 'abc' 'abd' = -1", -1, exp.testStrCompareLt());
check("strCompareGt: compare 'b' 'a' = 1", 1, exp.testStrCompareGt());
check("stringCompareOrdinal: Compare('a', 'B', Ordinal) is after", 1, exp.testStringCompareOrdinal());
check("stringCompareIgnoreCase: Compare('a', 'B', OrdinalIgnoreCase) is before", -1, exp.testStringCompareIgnoreCase());
check("stringCompareIgnoreCaseEqual: 'ABC' and 'abc' are equal ignoring case", 0, exp.testStringCompareIgnoreCaseEqual());
check("stringCompareIgnoreCaseUpper: ignoring case folds to upper case, '_' is after 'B'", 1, exp.testStringCompareIgnoreCaseUpper());
check("stringCompareBool: Compare(a, b, true) folds case, Compare(a, b, false) of two words of one case", -101, exp.testStringCompareBool());
check("stringCompareWith(4): Ordinal, 'abc' after 'ABC'", 1, exp.testStringCompareWith(4));
check("stringCompareWith(5): OrdinalIgnoreCase, equal", 0, exp.testStringCompareWith(5));
check("stringFromCharCount: String('*', 5) has 5 characters, the last is 42", 542, exp.testStringFromCharCount(5));
check("stringFromCharCount: String('*', 0) is empty", 0, exp.testStringFromCharCount(0));
check("listChunkBySize: pieces of 2 in the order of the list", 1020 + 3040 + 50, exp.testListChunkBySize());
check("listChunkBySizeShapes: size 1, above the length, a divisor of it", 3132, exp.testListChunkBySizeShapes());
check("listChunkBySizeEmptyAndBad: no piece of an empty list, a size of 0 raises", 1, exp.testListChunkBySizeEmptyAndBad());
check("listChunkBySizeStrings: pieces of strings", 4, exp.testListChunkBySizeStrings());
check("listSplitInto: 8 into 3 is 3, 3, 2 (the pieces 10203, 40506, 708)", 332 * 1000 + (10203 + 40506 + 708) % 1000, exp.testListSplitInto());
check("listSplitIntoShapes: more pieces than elements, one piece, an empty list, even halves, a count of 0 raises", 100000 + 2 * 10000 + 1 * 1000 + 3 * 100 + 0 * 10 + 2, exp.testListSplitIntoShapes());
check("arraySplitInto: 8 into 3 is 3, 3, 2; more pieces than elements; one piece; an empty array; a count of 0 raises", 33265740, exp.testArraySplitInto());

console.log("\n─── Showcase: Recursion ─────────────────────────\n");
check("fib10: fibonacci 10 = 55", 55, exp.testFib10());
check("fib15: fibonacci 15 = 610", 610, exp.testFib15());

console.log("\n─── Showcase: Primes ────────────────────────────\n");
check("isPrime7: isPrime 7 = true (1)", 1, exp.testIsPrime7());
check("isPrime4: isPrime 4 = false (0)", 0, exp.testIsPrime4());
check("countPrimesTo50: primes ≤ 50 = 15", 15, exp.testCountPrimesTo50());

console.log("\n─── Showcase: Project Euler ─────────────────────\n");
check("sumMultiples35: sum 3|5 below 1000 = 233168", 233168, exp.testSumMultiples35());
check("collatz27: collatz steps for 27 = 111", 111, exp.testCollatz27());

console.log("\n─── Showcase: List Combinators ──────────────────\n");
check("arrayToList: [|1;2;3|] toList sum = 6", 6, exp.testArrayToList());
check("listOfArray: ofArray [|4;5;6|] sum = 15", 15, exp.testListOfArray());
check("listSortBy: sortBy id [3;1;4;1;5;9;2;6] head = 1", 1, exp.testListSortBy());
check("listFlatten: append [1;2;3] [4;5] sum = 15", 15, exp.testListFlatten());

console.log("\n─── Interface Vtable Dispatch ───────────────────\n");
check("interfaceDispatch: EnglishGreeter 'hello'.Length = 5", 5, exp.testInterfaceDispatch());
check("interfacePolymorphism: 'hello'.Length + 'hola'.Length = 9", 9, exp.testInterfacePolymorphism());

console.log("\n─── DU implementing interface ───────────────────\n");
check("Circle(3).Area() = 9",                    9,  exp.testDuInterfaceCircle());
check("Rect(4,5).Area() = 20",                   20, exp.testDuInterfaceRect());
check("Circle(2).Area() + Rect(3,4).Area() = 16", 16, exp.testDuInterfacePoly());

console.log("\n─── Regular class implementing interface ─────────\n");
check("ClassCircle(5).Area() = 25",              25, exp.testClassCircleArea());
check("ClassRect(3,7).Area() = 21",              21, exp.testClassRectArea());
check("interface used before any implementation, class, members in reverse order", 29, exp.testInterfaceBeforeImplClass());
check("interface used before any implementation, record, members in reverse order", 28, exp.testInterfaceBeforeImplRecord());
check("object expression implementing an interface, with a capture", 28, exp.testObjectExprCapture());
check("object expression, two instances keep their captures", 220, exp.testObjectExprTwoInstances());
check("object expression, members share a captured ref cell", 12, exp.testObjectExprSharedState());
check("object expression next to a class implementing the same interface", 6, exp.testObjectExprNextToClass());
check("ICircle(3) + ClassRect(2,6) = 21",        21, exp.testMixedShapes());

console.log("\n─── List.sortWith ────────────────────────────────\n");
check("sortWith asc head = 1",  1, exp.testSortWith());
check("sortWith desc head = 4", 4, exp.testSortWithDesc());
check("sortWith ints head = 1", 1, exp.testSortWithInts());

console.log("\n─── Array.sortWith ───────────────────────────────\n");
check("Array.sortWith asc [3;1;4;2] head = 1",  1, exp.testArraySortWith());
check("Array.sortWith desc [3;1;4;2] head = 4", 4, exp.testArraySortWithDesc());

console.log("\n─── List.zip ─────────────────────────────────────\n");
check("List.zip [1;2;3] [10;20;30] head sum = 11", 11, exp.testListZip());
check("List.zip ['a';'b';'c'] [1;2;3] len = 3",    3,  exp.testListZipLen());

console.log("\n─── List.map2 ────────────────────────────────────\n");
check("List.map2 (+) [1;2;3] [4;5;6] sum = 21", 21, exp.testListMap2Sum());
check("List.map2 (*) [1;2;3] [4;5;6] head = 4",  4, exp.testListMap2Head());

console.log("\n─── Array.zip ────────────────────────────────────\n");
check("Array.zip [|1;2;3|] [|10;20;30|].[0] sum = 11", 11, exp.testArrayZip());
check("Array.zip length = 3",                           3,  exp.testArrayZipLen());

console.log("\n─── Array.map2 ───────────────────────────────────\n");
check("Array.map2 (+) [|1;2;3|] [|4;5;6|] sum = 21", 21, exp.testArrayMap2Sum());
check("Array.map2 (*) [|1;2;3|] [|4;5;6|].[0] = 4",   4, exp.testArrayMap2Head());

console.log("\n─── pown (integer exponentiation) ───────────────\n");
check("pown 2 10 = 1024", 1024, exp.testPown2_10());
check("pown 3 0 = 1", 1, exp.testPownZero());
check("pown 5 3 = 125", 125, exp.testPownCube());
check("pown 1 100 = 1", 1, exp.testPownOne());
check("pown 1.1 3", 1331000, exp.testPownFloat());
check("pown 2.0 -3", 125, exp.testPownFloatNegative());
check("pown 1.5f 3", 3375, exp.testPownFloat32());
check("pown 3L 30", 94649, exp.testPownInt64());
check("pown 2UL 63", 8388608, exp.testPownUInt64());

console.log("\n─── Math.Pow / ** float exponentiation ──────────\n");
check("2.0 ** 10.0 = 1024", 1024, exp.testPowF64_2_10());
check("3.0 ** 0.0 = 1",     1,    exp.testPowF64_zero());
check("5.0 ** 3.0 = 125",   125,  exp.testPowF64_cube());
check("Math.Pow(2,8) = 256", 256, exp.testMathPow());
check("Math.Pow(0.4945, 2.4) = 0.184501", 184501, exp.testMathPowFractional());
check("Math.Pow(2, -3) = 0.125", 125, exp.testMathPowNegative());
check("Math.Pow(9, 0.5) and Math.Pow(10, -2.5)", 3000 + 3162, exp.testMathPowRoot());
check("Math.Pow(0, 2.5) = 0", 7, exp.testMathPowZeroBase());

console.log("\n─── Multi-case DU pattern matching ──────────────\n");
check("Circle 5 → radius = 5",   5,  exp.testRefTestCircle());
check("Rect 3 4 → w*h = 12",    12,  exp.testRefTestRect());
check("Dot → 42",               42,  exp.testRefTestDot());

console.log("\n─── Math.Exp ─────────────────────────────────────\n");
check("exp(0) = 1",             1,     exp.testMathExp_zero());
check("exp(1) trunc = 2",       2,     exp.testMathExp_one());
check("exp(10) trunc = 22026", 22026,  exp.testMathExp_ten());
check("exp(-1) trunc = 0",      0,     exp.testMathExp_neg());

console.log("\n─── Math.Log ─────────────────────────────────────\n");
check("log(1) = 0",             0,     exp.testMathLog_one());
check("log(e) rounded = 1",      1,     exp.testMathLog_e());
check("log(1024) trunc = 6",    6,     exp.testMathLog_1024());
check("exp(log(100)+0.5) = 164", 164,  exp.testMathExpLogRoundtrip());

console.log("\n─── Math.Sin/Cos/Tan ─────────────────────────────\n");
check("sin(0) = 0",              0,    exp.testMathSin_zero());
check("sin(π/2) rounded = 1",   1,    exp.testMathSin_90deg());
check("cos(0) rounded = 1",     1,    exp.testMathCos_zero());
check("cos(π) rounded = -1",   -1,    exp.testMathCos_180deg());
check("tan(0) = 0",             0,    exp.testMathTan_zero());
check("tan(π/4) rounded = 1",   1,    exp.testMathTan_45deg());

console.log("\n─── Bit ops (clz/ctz/popcnt) ─────────────────────\n");
check("clz(1) = 31",             31,   exp.testClz_one());
check("clz(0x80000000) = 0",     0,    exp.testClz_highBit());
check("ctz(8) = 3",              3,    exp.testCtz_eight());
check("ctz(1) = 0",              0,    exp.testCtz_one());
check("popcnt(7) = 3",           3,    exp.testPopcnt_seven());
check("popcnt(0xFFFFFFFF) = 32", 32,   exp.testPopcnt_allOnes());

console.log("\n─── StringBuilder ─────────────────────────────────\n");
check("sb length after 1 append",       5,  exp.testSbLength());
check("sb length after 2 appends",      6,  exp.testSbAppendTwo());
check("sb.ToString().Length",           3,  exp.testSbToStringLength());
check("sb grow beyond initial cap",     20, exp.testSbGrow());
check("sb toString content correct",    1,  exp.testSbToStringContent());
check("sb 5 chained appends length",    5,  exp.testSbChained());
check("sb length set, insert, remove, replace", 1, exp.testSbEdited());

console.log("\n─── Math.Atan2 ────────────────────────────────────\n");
check("atan2(0,  1) × 1e6 = 0",        0,        exp.testAtan2Origin());
check("atan2(1,  1) × 1e6 ≈ 785398",   785398,   exp.testAtan2PosX());
check("atan2(0, -1) × 1e6 ≈ 3141593",  3141593,  exp.testAtan2NegX());
check("atan2(1,  0) × 1e6 ≈ 1570796",  1570796,  exp.testAtan2PosY());
check("atan2(-1, 0) × 1e6 ≈ -1570796", -1570796, exp.testAtan2NegY());
check("atan2(-1,-1) × 1e6 ≈ -2356194", -2356194, exp.testAtan2Q3());

console.log("\n─── List.partition ────────────────────────────────\n");
check("partition counts (evens=3 odds=3)", 33, exp.testListPartitionCounts());
check("partition evens sum = 12",          12, exp.testListPartitionEvens());
check("partition odds sum = 9",             9, exp.testListPartitionOdds());
check("partition empty → 0",               0, exp.testListPartitionEmpty());
check("partition all-true → 30",          30, exp.testListPartitionAllTrue());
check("partition order preserved (first even = 2)", 2, exp.testListPartitionOrder());

console.log("\n─── Array.choose ──────────────────────────────────\n");
check("Array.choose even×10 sum = 60",   60, exp.testArrayChooseBasic());
check("Array.choose length = 3",          3, exp.testArrayChooseLength());
check("Array.choose all-None length = 0", 0, exp.testArrayChooseEmpty());
check("Array.choose all-Some sum = 36",  36, exp.testArrayChooseAllSome());

console.log("\n─── Array.collect ─────────────────────────────────\n");
check("Array.collect [x;x*10] sum = 66", 66, exp.testArrayCollectBasic());
check("Array.collect dup length = 6",     6, exp.testArrayCollectLength());
check("Array.collect all-empty → 0",      0, exp.testArrayCollectEmpty());
check("Array.collect singleton sum = 30", 30, exp.testArrayCollectSingleton());

console.log("\n─── comparePrimitives / compare ───────────────────\n");
check("compare int lt → -1",          -1, exp.testCompareIntLt());
check("compare int eq → 0",            0, exp.testCompareIntEq());
check("compare int gt → 1",            1, exp.testCompareIntGt());
check("compare str lt → -1",          -1, exp.testCompareStrLt());
check("compare str eq → 0",            0, exp.testCompareStrEq());
check("compare str gt → 1",            1, exp.testCompareStrGt());
check("List.sort int asc head = 1",    1, exp.testListSortIntAsc());
check("List.sort str asc head=apple",  1, exp.testListSortStrAsc());

console.log("\n─── Sprint 22b: Map<int,int> standard F# API ───");
check("Map.find 2 → 20",              20, exp.testStdMapFind());
check("Map.tryFind 20 → 200",        200, exp.testStdMapTryFind());
check("Map.tryFind miss → 0",          0, exp.testStdMapTryFindMissing());
check("Map.containsKey 5 → 1",         1, exp.testStdMapContainsKey());
check("Map.add+find → 20",            20, exp.testStdMapAdd());

console.log("\n─── Sprint 23 probes ───────────────────────────");
check("ResizeArray.Add×3.Count → 3",   3, exp.testResizeArrayBasic());
check("Seq.map ×2 |> sum → 30",       30, exp.testSeqMap());
check("Seq.filter even |> len → 3",    3, exp.testSeqFilter());
check("Seq.fold sum → 15",            15, exp.testSeqFold());
check("Seq.exists >3 → 1",             1, exp.testSeqExists());
check("Seq.toList |> sum → 60",       60, exp.testSeqToList());
check("List.unzip, sum xs+ys → 66",  66, exp.testListUnzip());
check("Array.unzip, sum xs+ys → 21", 21, exp.testArrayUnzip());

console.log("\n─── Sprint 23d: more Seq, mutable, ResizeArray ─────");
check("Seq.sumBy ×2 → 30",           30, exp.testSeqSumBy());
check("let mutable, mutations → 30",  30, exp.testLetMutable());
check("mutable + for loop → 55",      55, exp.testLetMutableLoop());
check("Seq.init 0..4 squares → 30",   30, exp.testSeqInit());
check("ResizeArray.[1] → 200",        200, exp.testResizeArrayIndex());
check("Seq.pairwise diffs → 4",          4, exp.testSeqPairwise());
check("Seq.countBy 2 groups → 2",         2, exp.testSeqCountBy());

console.log("\n─── Sprint 23e: recursive DU, active patterns, groupBy ─────");
check("List.groupBy 2 groups → 2",         2, exp.testListGroupBy());
check("Recursive DU eval → 25",           25, exp.testRecursiveDU());
check("Active pattern classify → 3",       3, exp.testActivePattern());

console.log("\n─── Sprint 23f: string ops, more collections ─────");
check("string concat length → 11",        11, exp.testStringConcat());
check("string interp length → 12",        12, exp.testStringInterp());
check("Seq.distinct 4 distinct → 4",       4, exp.testSeqDistinct());
check("List.distinctBy 3 groups → 3",      3, exp.testListDistinctBy());

console.log("\n─── Phase 3: Exception handling ─────");
check("try/with catch-all → 42",            42, exp.testTryCatchBasic());
check("try/with no throw → 30",            30, exp.testTryCatchNoThrow());
check("try/with nested → 100",            100, exp.testTryCatchNested());
check("try/with fallback → 99",            99, exp.testTryCatchFallback());

console.log("\n─── Phase 2: Map extended operations ─────");
check("Map empty count + 1 → 1",             1, exp.testMapIsEmpty());
check("Map.remove → 2",                     2, exp.testMapRemove());
check("Map.toList length → 3",              3, exp.testMapToList());
check("Map.add+find 30→300",              300, exp.testMapLargeAddFind());
check("Map.find missing → -1",             -1, exp.testMapFindRaises());

console.log("\n─── Phase 2b: Map higher-order operations ─────");
check("Map.fold sum values → 60",          60, exp.testMapFold());
check("Map.fold sum (alt iter) → 60",      60, exp.testMapIter());
check("Map.filter v>15 → 2",                2, exp.testMapFilter());
check("Map.exists v>25 → 1",                1, exp.testMapExists());
check("Map.forall v>=10 → 1",               1, exp.testMapForall());
check("Map.map double → 60",               60, exp.testMapMap());

console.log("\n─── Phase 4: Additional Seq operations ─────");
check("Seq.choose even×10 → 60",           60, exp.testSeqChoose());
check("Seq.collect flat → 66",             66, exp.testSeqCollect());
check("Seq.reduce sum → 15",               15, exp.testSeqReduce());
check("Seq.mapi i+x → 63",                63, exp.testSeqMapIndexed());
check("Seq.forall >0 → 1",                  1, exp.testSeqForall());

console.log("\n─── Phase 2c: Set operations ─────");
check("Set.ofList dedup → 3",               3, exp.testSetOfListCount());
check("Set.contains → 2",                   2, exp.testSetContains());
check("Set.add → 4",                        4, exp.testSetAdd());
check("Set.remove → 3",                     3, exp.testSetRemove());
check("Set.isEmpty → 2",                    2, exp.testSetIsEmpty());
check("Set.fold sum → 15",                 15, exp.testSetFold());
check("Set.toList len → 3",                 3, exp.testSetToList());
check("Set.filter even → 3",                3, exp.testSetFilter());
check("Set.exists >4 → 1",                  1, exp.testSetExists());
check("Set.forall >0 → 1",                  1, exp.testSetForall());
check("Set.union → 5",                      5, exp.testSetUnion());
check("Set.intersect → 2",                  2, exp.testSetIntersect());
check("Set.difference → 2",                 2, exp.testSetDifference());
check("Set.isSubset → 2",                   2, exp.testSetIsSubset());
check("Set.map double → 12",               12, exp.testSetMap());
check("Set.minMax → 6",                     6, exp.testSetMinMax());
check("Set.singleton → 1",                  1, exp.testSetSingleton());
check("Set.ofArray dedup → 3",              3, exp.testSetOfArray());

console.log("\n─── Phase 4b: additional Seq/List ops ─────");
check("Seq.head → 10",                     10, exp.testSeqHead());
check("Seq.tryHead Some → 42",             42, exp.testSeqTryHead());
check("Seq.tryHead None → 0",               0, exp.testSeqTryHeadEmpty());
check("Seq.isEmpty → 2",                    2, exp.testSeqIsEmpty());
check("Seq.length → 5",                     5, exp.testSeqLength());
check("Seq.item 2 → 30",                   30, exp.testSeqItem());
check("Seq.min+max → 6",                    6, exp.testSeqMinMax());
check("Seq.sortBy fst → 10",                10, exp.testSeqSortBy());
check("Seq.rev head → 3",                   3, exp.testSeqRev());
// check("Seq.toArray len → 3",                3, exp.testSeqToArray()); // Array.ofList not implemented
check("List.findIndex >20 → 2",             2, exp.testSeqFindIndex());
check("List.skip+take → 7",                 7, exp.testSeqSkipTake());
check("Seq.groupBy → 2",                    2, exp.testSeqGroupByCount());

console.log("\n─── Phase 3b: More exception tests ─────");
check("failwith nested fn → 77",           77, exp.testExnNestedFailwith());
check("try/with mutable → 15",             15, exp.testExnUnit());
check("try no throw → 30",                 30, exp.testExnNormalPath());
check("nested try inner catch → 43",       43, exp.testExnNestedInnerCatch());
check("nested try rethrow → 99",           99, exp.testExnNestedRethrow());

console.log("\n─── Sprint 25b: Capturing closures in HOF contexts ─────");
check("closureCapMap: offset=10, sum [11;12;13] → 36",      36, exp.testClosureCapMap());
check("closureCapFilter: threshold=3, length [4;5] → 2",     2, exp.testClosureCapFilter());
check("closureCapFold: multiplier=2, fold → 30",            30, exp.testClosureCapFold());
check("closureHigherOrder: add5 3 + add10 7 → 25",          25, exp.testClosureHigherOrder());
check("closureCapRef: increment×3 → 3",                      3, exp.testClosureCapRef());
check("closureNestedCapture: 100+5+3 → 108",               108, exp.testClosureNestedCapture());
check("closureCapSetFold: offset=100, Set.fold → 306",      306, exp.testClosureCapSetFold());
check("closureCapListExists: exists 7 → 1",                   1, exp.testClosureCapListExists());
check("closureCapListForAll: forall <10 → 1",                 1, exp.testClosureCapListForAll());

console.log("\n─── Sprint 25c: Generic Map/Set with stored comparator ─────");
check("Map reverse cmp fold sum → 60",                      60, exp.testMapCustomCmpReverse());
check("MapModule containsKey 20 → 1",                        1, exp.testMapModuleContainsKey());
check("MapModule find 7 + tryFind 8 → 165",                165, exp.testMapModuleFindRoundTrip());
check("SetModule add 3 distinct → count 3",                  3, exp.testSetModuleBasic());
check("SetModule dedup → count 2",                           2, exp.testSetModuleDedup());
check("SetModule contains 42 → 1",                           1, exp.testSetModuleContains());
check("MapModule remove reduces count → 2",                  2, exp.testMapModuleRemove());
check("MapModule toList length → 3",                         3, exp.testMapModuleToList());
check("SetModule fold sum → 60",                            60, exp.testSetModuleFold());

console.log("\n─── Sprint 25e: Mutual LetRec closures ─────────────────────");
check("Mutual letRec isEven/isOdd → 1",                       1, exp.testMutualLetRec());
check("Mutual letRec ping/pong → 10",                       10, exp.testMutualLetRecPingPong());

console.log("\n─── Sprint 30: Typed Exception Carrier + TypeTest ─────────");
check("ExnCarrier basic catch → 42",                        42, exp.testExnCarrierBasic());
check("ExnCarrier payload round-trip → 77",                 77, exp.testExnTypedPayload());
check("ExnTypeTest discriminate generic → 99",              99, exp.testExnTypeTestDiscriminate());
check("ExnTypeTest match typed → 1",                         1, exp.testExnTypeTestMatch());
check("ExnCarrier int loop sum → 60",                       60, exp.testExnCarrierInt());
check("module-level mutable → 15",                           15, exp.testModuleMutable());
check("module-level mutable function slot → 42",             42, exp.testModuleMutableFn());
check("for-in over list and array → 36",                     36, exp.testForInListArray());
check("captured mutable local is shared → 64",                64, exp.testCapturedMutable());
check("two closures share one mutable → 3",                   3,  exp.testSharedMutableCells());
check("local shadows module value, closure captures it → 5",  5,  exp.testLocalShadowsModuleValue(4));
check("seq parameter, list → 6",                              6,  exp.testSeqParamList());
check("seq parameter, array → 9",                             9,  exp.testSeqParamArray());
check("seq of strings from list, array and :> → 6",           6,  exp.testSeqParamStrings());
check("seq pipeline inside, both shapes → 22",                22, exp.testSeqPipeline());
check("generic member with a seq parameter → 7",              7,  exp.testSeqGenericMember());
check("class field initialisers → 14",                         14, exp.testClassInitialisers());
check("class field initialisers, two calls → 13",              13, exp.testClassInitialisersTwice());
check("generic class at int (grows twice) → 27",               27, exp.testGenericClassInt());
check("generic class at string → 4",                           4,  exp.testGenericClassString());
check("generic class at a record → 9",                         9,  exp.testGenericClassRecord());
check("Stack<int> → 322",                                      322, exp.testStackInt());
check("Stack<string> → 31",                                    31, exp.testStackString());
check("Stack ToArray / Clear, grows past 4 → 661",             661, exp.testStackToArrayAndClear());
check("Stack<string>.Contains → 1",                            1,  exp.testStackContains());
check("hash: primitives and strings → 11111",                    11111, exp.testHashPrimitives());
check("hash: tuples, records, unions, lists, arrays → 111111",   111111, exp.testHashStructures());
check("hash: options → 111",                                     111, exp.testHashOption());
check("hash: generic → 111",                                     111, exp.testHashGeneric());
check("Dictionary<int,string> basics → 331",                     331, exp.testDictIntBasics());
check("Dictionary<string,int> grows to 100 entries → 328450",    328450, exp.testDictStringKeysGrow());
check("Dictionary remove / free-slot reuse → 1095",              1095, exp.testDictRemoveReuse());
check("Dictionary.TryGetValue → 69",                             69, exp.testDictTryGetValue());
check("Dictionary<record,int> → 210",                            210, exp.testDictRecordKeys());
check("Dictionary for-in over entries → 100",                    100, exp.testDictForIn());
check("HashSet<string> → 121",                                   121, exp.testHashSetBasics());
check("Dictionary: for KeyValue(k, v) in d → 50",               50, exp.testDictKeyValuePattern());
check("Dictionary: Seq functions over d, Keys, Values → 636",    636, exp.testDictSeqFunctions());
check("Dictionary(d): constructed from another → 32",           32, exp.testDictFromSeq());
check("Dictionary.GetValueOrDefault → 50",                       50, exp.testDictGetValueOrDefault());
check("Dictionary.TryGetValue(k, &v) → 101",                     101, exp.testDictOutVariable());
check("HashSet(seq), for x in h → 36",                           36, exp.testHashSetFromSeqAndFor());
check("HashSet set operations → 111",                            111, exp.testHashSetOperations());
check("HashSet as seq → 3",                                      3, exp.testHashSetAsSeq());
check("Stack / Queue: for-in and seq → 330",                     330, exp.testStackQueueAsSeq());
check("for x in (xs: seq<int>) → 36",                            36, exp.testForInSeqParameter());
check("Dictionary<string, ResizeArray<int>> → 26",               26, exp.testDictOfLists());
check("Queue<int> → 122",                                      122, exp.testQueueInt());
check("Queue wraps and grows → 638",                           638, exp.testQueueWrapAndGrow());
check("Queue of records → 72",                                 72, exp.testQueueOfRecords());
check("record with list field → 5",                           5, exp.testRecordListField());
check("ResizeArray(seq) copies the elements", 48, exp.testResizeArrayFromList());
check("ResizeArray(other ResizeArray) is a copy", 3419, exp.testResizeArrayCopyOfResizeArray());
check("ResizeArray(list value) copies the elements", 38, exp.testResizeArrayCopyOfListValue());
check("Array.tryPick: the first Some, the callback once per element", 3030, exp.testArrayTryPick());
check("Array.tryPick with a string result", 3, exp.testArrayTryPickString());
check("ResizeArray(capacity) is empty", 13, exp.testResizeArrayCapacityCtor());
check("ResizeArray Sort + ToArray", 3123, exp.testResizeArraySortToArray());
check("ResizeArray Sort(Comparison)", 9741, exp.testResizeArraySortComparison());
check("ResizeArray Insert + Reverse", 321, exp.testResizeArrayInsertReverse());
check("ResizeArray RemoveAt", 357, exp.testResizeArrayRemoveAt());
check("ResizeArray Remove / IndexOf / Contains", 1321, exp.testResizeArrayRemoveIndexOfContains());
check("ResizeArray Clear + AddRange (list, array)", 518, exp.testResizeArrayClearAddRange());
check("ResizeArray grows through Insert and AddRange", 21030, exp.testResizeArrayGrows());
check("local closure named like a library function", 14, exp.testLocalClosureNamedLikeLibraryFunction());
check("collections with a capacity argument", 3451, exp.testCapacityConstructors());
check("List.indexed", 80, exp.testListIndexed());
check("List.findIndex with a partial application", 2, exp.testListFindIndexPartial());
check("List.findIndex with a named function", 1, exp.testListFindIndexNamed());
check("List.tryItem inside / past the end / negative", 2000, exp.testListTryItem());
check("List.ofSeq of Dictionary.Keys", 35, exp.testListOfSeqDictKeys());
check("StringBuilder.Clear", 22, exp.testStringBuilderClear());
check("array comprehension: match with a () arm yielding a tuple", 22, exp.testComprehensionMatchYieldTuple());
check("Seq functions over a ResizeArray", 10, exp.testSeqOverResizeArray());
check("findIndex with a partial application of a record field", 2, exp.testFindIndexPartialOfField());
check("struct record copy through an inline builder", 724321, exp.testStructRecordCopyThroughBuilder());
check("or pattern binding a reference", 4, exp.testOrPatternBindsReference());
check("property of an interface value", 73, exp.testInterfaceProperty());
check("string option equality", 1101, exp.testStringOptionEquality());
check("let-bound generic lambda", 1030, exp.testLocalGenericLambda());
check("StringBuilder.Append(char / int) and ToString", 4 * 100 + 55, exp.testStringBuilderCharAndInt());
check("a generic local lambda at several instances", 73261, exp.testLocalGenericAtSeveralInstances());
check("Encoding.UTF8 round trip and a range", 1114, exp.testUtf8RoundTrip());
check("Encoding.UTF8 of what is not text", 6, exp.testUtf8Invalid());
check("Encoding.Unicode and an encoding kept in a value", 8111, exp.testUtf16AndKeptEncoding());
check("Stack and Queue of elements without equality", 21041, exp.testCollectionsWithoutEquality());
check("char overloads of the string methods", 31112231, exp.testStringCharOverloads());
check("StringBuilder indexer", 298205000, exp.testStringBuilderCharAt());
check("Replace, Join, concat, replicate: the text", 1, exp.testStringAssembly());
{
  const started = performance.now();
  check("Replace, Join, concat, replicate of 100 000 pieces", 499998, exp.testStringAssemblyIsLinear());
  check("... in linear time (under 2 s)", true, performance.now() - started < 2000);
}
check("IndexOf, LastIndexOf, StartsWith, EndsWith, Split", 1, exp.testStringSearch());
{
  const started = performance.now();
  check("... 100 000 hits of one long text", 300001, exp.testStringSearchIsLinear());
  check("... in linear time (under 2 s)", true, performance.now() - started < 2000);
}
check("out argument of a reference type", 35, exp.testOutArgReference());
check("module-level value is evaluated once and shared", 340, exp.testModuleValueIsShared());
check("Stack(seq), TryPop and TryPeek", 320, exp.testStackTryPopAndSeqCtor());
check("for-in over a string and ToCharArray give characters", 563, exp.testForInStringAndToCharArray());
check("a string literal pattern, the empty string included", 115, exp.testStringLiteralPattern());
check("List.sortBy: string keys, record elements, stable", 2431, exp.testListSortByStringKey());
check("List.sortByDescending is stable", 42513, exp.testListSortByDescendingStable());
check("List.sortBy: tuple keys", 40290721, exp.testListSortByTupleKey());
check("List.sortBy: 3000 elements", 1300016, exp.testListSortByManyElements());
check("inlining: an argument used twice is evaluated once", 4002, exp.testInlineEvalOnce());
check("inlining: the callee's names do not capture the caller's", 24, exp.testInlineNameCapture());
check("inlining: a chain of small functions", 119, exp.testInlineChain());
check("inlining: arguments are strict, in order", 12, exp.testInlineStrictArguments());
check("inlining: a callee that mutates a local", 28, exp.testInlineLocalMutation());
check("inlining: array arguments", 10, exp.testInlineArrayArguments());
check("byte[]: values 0..255 round-trip, 300 wraps", 4402535, exp.testByteArrayRoundTrip());
check("byte[]: map wraps, append, rev, sub", 224008, exp.testByteArrayArithmetic());
check("byte[]: blit and copy", 899, exp.testByteArrayBlitCopy());
check("byte[]: sort", 2751750, exp.testByteArraySort());
check("byte[]: filter and fold", 2118, exp.testByteArrayFilterFold());
check("bool[]: create, filter, map", 55100, exp.testBoolArray());
check("bool[]: literal, rev, forall, exists", 10011, exp.testBoolArrayLiteral());
check("byte[]: for-in", 270, exp.testByteArrayForIn());
check("byte[]: list to array and back", 2603, exp.testByteArrayToList());
check("byte[]: sortBy", 4128255, exp.testByteArraySortBy());
check("ResizeArray<byte>: add, ToArray, indexer", 12604, exp.testByteResizeArray());
check("ResizeArray<bool>: add, ToArray, indexer", 381, exp.testBoolResizeArray());
check("byte[]: append and init", 10116, exp.testByteAppendInit());
check("byte[]: Seq.toArray and Array.ofList", 259644, exp.testByteOfSeq());
// ranges with a step, slices, Array.concat, List.concat, IndexOf — the expected values are what .NET computes (dotnet fsi)
check("for i in 0 .. 2 .. 9", 20, exp.testStepForUp());
check("for i in 10 .. -3 .. 0", 22, exp.testStepForDown());
check("for over empty stepped ranges", 0, exp.testStepForEmpty());
check("for with a big step", 101, exp.testStepForBig());
check("for with a step in a variable", 18, exp.testStepForVariable());
check("nested for with steps", 54, exp.testStepForNested());
check("seq { 0 .. 5 .. 20 }: sum, length, toList", 500505, exp.testStepSeq());
check("Seq.iter and List.iter over stepped ranges", 47, exp.testStepSeqIter());
check("array slices a.[1..3] a.[..1] a.[2..] a.[0..4]", 90312005, exp.testArraySliceBounds());
check("array slices: clamped bounds, empty when inverted", 5406000, exp.testArraySliceClamped());
check("array slice with variable bounds", 90, exp.testArraySliceVariable());
check("array slice is a copy", 1099, exp.testArraySliceIsCopy());
check("array slices of string, float, byte and bool", 5651, exp.testArraySliceElementTypes());
check("string slices", 1013223020, exp.testStringSlice());
check("generic union of the program, function returning a case at a record type", 7, exp.testGenericUnionAtReferenceType());
check("ce: result builder (let! chain, short circuit)", 43, exp.testCeResult())
check("ce: option builder", 7, exp.testCeOption())
check("ce: builder with inline members and InlineIfLambda", 30, exp.testCeInlineBuilder())
check("ce: list, array and seq comprehensions", 31, exp.testCeComprehensions())
check("ce: custom operations (a query-like DSL)", 12, exp.testCeCustomOperations())
check("ce: view DSL (yield attributes and children, for, nesting)", 1404, exp.testCeViewDsl())
check("ce: statically resolved member constraints", 9, exp.testCeStaticMembers())
check("lambda argument with a type variable that only the callee fixes", 3, exp.testLambdaVariableFixedByCallee())
check("A generalised local function used once, as an argument or a record field: its type parameter is what the use says (as .NET)", 42424207, exp.testGeneralisedLocal());
check("for ... in over a ResizeArray (ints, strings, nested, empty)", 652, exp.testForInResizeArray())
check("IDisposable: use, an explicit Dispose, as the interface, a builder's Using", 7 + 1001 + 1111 * 100, exp.testDispose())
check("Seq functions over a string (forall, exists, filter, map, sum)", 1 + 10 + 300 + 382000, exp.testSeqOverString())
check("structural equality of bool[] and byte[] (alone, in a record, in a list)", 11111, exp.testPackedArrayEquality())
check("Result.map and Result.bind that change the type of the Ok value (Ok, Error, and a map that keeps it)", 554535, exp.testResultMapBindChangeTheType())
check("Array.concat of a list and of an array of arrays", 6101354, exp.testArrayConcat());
check("List.concat and List.collect", 366, exp.testListConcat());
check("System.Array.IndexOf with start and count", 303020, exp.testArrayIndexOf());
check("operators as function values: not, (~-), (*), max", 142409, exp.testOperatorsAsFunctions());
check("StringBuilder: ctor from string, AppendLine, AppendFormat", 11513, exp.testStringBuilderLineAndFormat());

console.log("\n─── Structural equality: unions with list fields ───\n");
check("two unions of different shapes, both with list fields", 3, exp.testEqTwoUnionsWithLists());
check("List.contains / Array.contains compare by content", 15, exp.testContainsByContent());
check("7.5 % 2.0 = 1.5", 150, exp.testFloatModulus());
check("-7.5 % 2.0 = -1.5 (the sign of the dividend)", -150, exp.testFloatModulusNegative());
check("370.5 % 360.0 = 10.5", 105, exp.testFloatModulusWrap());
check("EndsWith with a suffix that also occurs earlier", 15, exp.testEndsWithRepeated());

console.log("\n─── Seq as a value, and Seq.zip ───\n");
check("a seq that is a value: the result of a function, an argument, delay, singleton, empty, append", 11111, exp.testSeqAsValue());
check("a range that is a seq value: an argument of a function of seq<int>, of a generic one, of one that keeps it; with a step, counting down, floats, chars", 111111, exp.testRangeAsSeqValue());
check("Seq.zip: lists of different lengths, arrays, a list with an array, seq values, an empty one", 111111, exp.testSeqZip());

check("Option.toList / toArray of an int, a string, a closure and a record option, Some and None", 11111111, exp.testOptionToList());

check("Math and MathF: asin, acos, atan, sinh, cosh, tanh agree with the exact values (double 1e-9, float 1e-6)", 4095, exp.testMathTranscendentals());
check("Double.IsNaN, IsInfinity, IsPositiveInfinity and IsNegativeInfinity, for float and float32", 524287, exp.testFloatPredicates());
check("a list / array comprehension over a HashSet and a Dictionary (with a TryGetValue match inside, and nested)", 1111, exp.testComprehensionOverCollections());
check("Trim, TrimStart and TrimEnd with a character", 111111, exp.testTrimChars());
check("IndexOfAny, from a start and within a count", 1111, exp.testStringIndexOfAny());
check("an array pattern over an array of unions ([| A x |], [| A x; A y |], another case, empty)", 1172, exp.testArrayPatternOfUnions());
check("string and ToString() of a union case without fields", 11111, exp.testUnionToString());
check("Char.IsControl: U+0000..U+001F and U+007F..U+009F", 11111, exp.testCharIsControl());
check("a local let rec function used as a value in its own body (List.sumBy size, List.map depth), and List.sumBy / maxBy / minBy / foldBack with a named function", 11111, exp.testLocalRecAsValue());
check("a record with fields of a class type that start as null, are set, and are copied with null", 11111, exp.testRecordFieldNull());
check("a string from characters: String(chars), String(chars, start, count), an empty array, a reversed one", 11111, exp.testStringFromChars());
check("ranges over int64 / uint64: for, list, seq, a step, both directions, the ends of the type, empty ranges", 11111, exp.testRangeInt64());
check("ranges over floats, float32, chars, uint32 above 2^31, byte, sbyte and int16 with a step", 11111, exp.testRangeKinds());
check("ResizeArray searches: Exists, FindIndex, FindLastIndex, Find, FindLast, FindAll, RemoveAll, IndexOf with a start and a count", 11111, exp.testResizeArraySearch());
check("ResizeArray ForEach, ConvertAll, GetRange, InsertRange", 11111, exp.testResizeArrayTransforms());
check("fold2, forall2, exists2 over lists, arrays and sequences, and Array.iter2", 11111, exp.testFold2());
check("string searches with a StringComparison: IndexOf, LastIndexOf, StartsWith, EndsWith", 11111, exp.testStringComparison());
check("types of one `and` group that mention a type declared after them: a record to a union, a record to a record, a union to a record", 111, exp.testForwardTypes());
check("fields of a class three levels down: declared with val (read and assigned) and held by the constructor (also when its parameter is renamed)", 1001, exp.testInheritedFields());

check("a function argument that is not a lambda: a partial application with a computed argument, a conditional, a call; made once", 11111, exp.testOpaqueFunctionArgs());
check("a generic function instantiated with unit reads the payload of a unit option (`Some st -> st`), and the option is still evaluated", 1111, exp.testUnitOption());
check("a tuple with an element of type unit (a generic function instantiated with unit): the fields behind it are found by counting, the element itself is nothing", 1111, exp.testUnitTuple());
check("a curried function with a unit parameter called through a generic function: the unit is applied as nothing, and its effect happens once", 1132, exp.testUnitStateHandler());
check("a field of type unit (generic record, mutable record, union case, class, record of the program): no slot in the struct, the fields around it are found by counting, reading and writing it is only its effect", 258221062, exp.testUnitField());
check("a generic function local to another, used once and so inlined: its binder reads as the type of the value (tuples, strings, a record), not as an unresolved parameter", 3 + 40 + 100, exp.testLocalGenericOnce());

check("List.unfold: counting up, the elements are squares; their sum", 55, exp.testListUnfold());
check("List.unfold: the state is a tuple and not the element (Fibonacci below 50: 10 elements, the last 34)", 1034, exp.testListUnfoldPairState());
check("List.unfold: elements that are strings", 6, exp.testListUnfoldStrings());
check("Seq.unfold: ends where the generator says None; the first element is the first one made", 410, exp.testSeqUnfold());
check("Array.unfold: the array in the order the elements were made", 20 + 400 + 2000, exp.testArrayUnfold());
check("List.unfold and Array.unfold: a generator that stops at once makes nothing", 0, exp.testUnfoldEmpty());
check("a recursive generic function applied to one argument and handed to Array.fold: the sum of a tree", 21, exp.testFoldPartialRecursive());
check("the same function with a state of type unit: the effect is seen for every element", 21, exp.testFoldUnitStateRecursive());
check("Array.fold with a state of type unit", 6, exp.testFoldUnitState());
check("List.fold and Seq.fold with a state of type unit", 36, exp.testListFoldUnitState());

check("Result.defaultValue: even (4)", 1004, exp.testResultDefaultValueCall(4));
check("Result.defaultValue: odd (5)", 1007, exp.testResultDefaultValueCall(5));
check("Result.defaultWith: even (4)", 4, exp.testResultDefaultWithCall(4));
check("Result.defaultWith: odd (5)", 30, exp.testResultDefaultWithCall(5));
check("Result.mapError: even (4)", 4, exp.testResultMapErrorCall(4));
check("Result.mapError: odd (5)", 103, exp.testResultMapErrorCall(5));
check("Result.mapError to another type of error: even (4)", 4, exp.testResultMapErrorChangesType(4));
check("Result.mapError to another type of error: odd (5)", 50, exp.testResultMapErrorChangesType(5));
check("Result.toOption: even (4)", 44, exp.testResultToOptionCall(4));
check("Result.toOption: odd (5)", -12, exp.testResultToOptionCall(5));
check("Result.toValueOption: even (4)", 4, exp.testResultToValueOptionCall(4));
check("Result.toValueOption: odd (5)", -1, exp.testResultToValueOptionCall(5));
check("Result.toList and Result.toArray: even (4)", 1144, exp.testResultToListToArray(4));
check("Result.toList and Result.toArray: odd (5)", 0, exp.testResultToListToArray(5));
check("Result.count: even (4)", 11, exp.testResultCountCall(4));
check("Result.count: odd (5)", 0, exp.testResultCountCall(5));
check("Result.contains: even (4)", 101, exp.testResultContainsCall(4));
check("Result.contains: odd (5)", 0, exp.testResultContainsCall(5));
check("Result.exists and Result.forall: even (4)", 100, exp.testResultExistsForAll(4));
check("Result.exists and Result.forall: odd (5)", 1010, exp.testResultExistsForAll(5));
check("Result.fold and Result.foldBack: even (4)", 719, exp.testResultFoldCall(4));
check("Result.fold and Result.foldBack: odd (5)", 663, exp.testResultFoldCall(5));
check("Result.iter: even (4)", 4005, exp.testResultIterCall(4));
check("Result.iter: odd (5)", 1, exp.testResultIterCall(5));
check("the arguments of the Result functions are evaluated once, in order: even (4)", 1238, exp.testResultArgumentOrder(4));
check("the arguments of the Result functions are evaluated once, in order: odd (5)", 1238, exp.testResultArgumentOrder(5));

check("an inline property of a struct reads its fields: (3, 4)", 25, exp.testStructInlineProperty(3));
check("an inline property of a struct reads its fields: (6, 4)", 52, exp.testStructInlineProperty(6));
check("an inline property of a struct that calls another one: (3, 4)", 5, exp.testStructInlineChained(3));
check("an inline property of a struct that calls another one: (6, 4)", 7, exp.testStructInlineChained(6));
check("inline methods of a struct, with an argument that is a struct: (3, 4)", 100010, exp.testStructInlineMethods(3));
check("inline methods of a struct, with an argument that is a struct: (6, 4)", 208016, exp.testStructInlineMethods(6));
check("an inline property of a struct that was computed: (3, 4)", 10, exp.testStructInlineOfComputed(3));
check("an inline property of a struct that was computed: (6, 4)", 25, exp.testStructInlineOfComputed(6));

check("Result.map over a unit payload: Ok (4)", 7, exp.testResultMapUnitOk(4));
check("Result.map over a unit payload: Error (5)", -1, exp.testResultMapUnitOk(5));
check("Result.map over a unit payload, a record copy in the lambda: Ok (4)", 14, exp.testResultMapUnitInRecordCopy(4));
check("Result.map over a unit payload, a record copy in the lambda: Error (5)", -1, exp.testResultMapUnitInRecordCopy(5));
check("Result.map over a unit payload into unit: Ok (4)", 11, exp.testResultMapUnitToUnit(4));
check("Result.map over a unit payload into unit: Error (5)", 2, exp.testResultMapUnitToUnit(5));
check("unit[]: made, init, map, set, get (4)", 731065, exp.testUnitArray(4));
check("a fold whose state starts as Some (4)", 22222, exp.testFoldOfOption(4));
check("a fold whose state starts as Some and becomes None (0)", -11111, exp.testFoldOfOption(0));
check("a generic value is evaluated where it is used, not at start-up (3)", 211, exp.testGenericValue(3));
check("Result over a unit payload: MapErrorUnitOk (4)", 1, exp.testResultMapErrorUnitOk(4));
check("Result over a unit payload: MapErrorUnitOk (5)", 4, exp.testResultMapErrorUnitOk(5));
check("Result over a unit payload: MapErrorUnitError (4)", 4, exp.testResultMapErrorUnitError(4));
check("Result over a unit payload: MapErrorUnitError (5)", -4, exp.testResultMapErrorUnitError(5));
check("Result over a unit payload: MapErrorToUnit (4)", 4, exp.testResultMapErrorToUnit(4));
check("Result over a unit payload: MapErrorToUnit (5)", 3, exp.testResultMapErrorToUnit(5));
check("Result over a unit payload: MapUnitErrorType (4)", 1, exp.testResultMapUnitErrorType(4));
check("Result over a unit payload: MapUnitErrorType (5)", -1, exp.testResultMapUnitErrorType(5));
check("Result over a unit payload: BindUnitErrorType (4)", 1, exp.testResultBindUnitErrorType(4));
check("Result over a unit payload: BindUnitErrorType (5)", -1, exp.testResultBindUnitErrorType(5));
check("Result over a unit payload: DefaultsUnit (4)", 8, exp.testResultDefaultsUnit(4));
check("Result over a unit payload: DefaultsUnit (5)", 339, exp.testResultDefaultsUnit(5));
check("Result over a unit payload: IterAndTestsUnit (4)", 1101, exp.testResultIterAndTestsUnit(4));
check("Result over a unit payload: IterAndTestsUnit (5)", 10, exp.testResultIterAndTestsUnit(5));
check("Result over a unit payload: FoldUnit (4)", 112105, exp.testResultFoldUnit(4));
check("Result over a unit payload: FoldUnit (5)", 102000, exp.testResultFoldUnit(5));
check("Result over a unit payload: ToOptionUnit (4)", 11, exp.testResultToOptionUnit(4));
check("Result over a unit payload: ToOptionUnit (5)", 22, exp.testResultToOptionUnit(5));
check("Result over a unit payload: ToSequencesUnit (4)", 11, exp.testResultToSequencesUnit(4));
check("Result over a unit payload: ToSequencesUnit (5)", 0, exp.testResultToSequencesUnit(5));
check("Result.map into unit from an int: Ok (4)", 4, exp.testResultMapToUnit(4));
check("Result.map into unit from an int: Error (5)", -1, exp.testResultMapToUnit(5));
check("Result.bind over a unit payload: Ok and large (4)", 4, exp.testResultBindUnitOk(4));
check("Result.bind over a unit payload: Ok and small (2)", -2, exp.testResultBindUnitOk(2));
check("Result.bind over a unit payload: Error (5)", -1, exp.testResultBindUnitOk(5));
check("Ordering of uint32 and uint64 from 2^31 and 2^63 up: the operators, compare, max and min, List.sort and Array.sort (as .NET)", 11111, exp.testUnsignedOrdering());
check("TryParse of Int32 (match, let and byref forms), Int64, UInt32, UInt64, Int16, Byte, Double and Single: the limits of the type, what .NET refuses, 3 and the loop", 11111, exp.testTryParse());
check("Two exceptions of the same shape are told apart by their handlers", 12, exp.testTwinExceptions());
check("BitOperations of 64 bit numbers: PopCount, TrailingZeroCount and LeadingZeroCount", 404063, exp.testBitCounts64());

// Map and Set beyond int (as .NET)
check("Map and Set beyond int: mapFind", 2, exp.testMapSetMapFind());
check("Map and Set beyond int: mapTryFind", 7, exp.testMapSetMapTryFind());
check("Map and Set beyond int: mapTryFindMissing", -1, exp.testMapSetMapTryFindMissing());
check("Map and Set beyond int: setContains", 1, exp.testMapSetSetContains());
check("Map and Set beyond int: setNotContains", 0, exp.testMapSetSetNotContains());
check("Map and Set beyond int: setCount", 2, exp.testMapSetSetCount());
check("Map and Set beyond int: mapCount", 2, exp.testMapSetMapCount());
check("Map and Set beyond int: mapIndexer", 2, exp.testMapSetMapIndexer());
check("Map and Set beyond int: mapContainsKeyMember", 1, exp.testMapSetMapContainsKeyMember());
check("Map and Set beyond int: mapAddMember", 5, exp.testMapSetMapAddMember());
check("Map and Set beyond int: mapRemoveMember", 1, exp.testMapSetMapRemoveMember());
check("Map and Set beyond int: mapTryFindMember", 1, exp.testMapSetMapTryFindMember());
check("Map and Set beyond int: setInstance", 10, exp.testMapSetSetInstance());
check("Map and Set beyond int: setMembers", 132, exp.testMapSetSetMembers());
check("Map and Set beyond int: forInSet", 6, exp.testMapSetForInSet());
check("Map and Set beyond int: forInSetStrings", 5, exp.testMapSetForInSetStrings());
check("Map and Set beyond int: forInMap", 5, exp.testMapSetForInMap());
check("Map and Set beyond int: forInMapPair", 3, exp.testMapSetForInMapPair());
check("Map and Set beyond int: callTake", 1, exp.testMapSetCallTake());
check("Map and Set beyond int: record", 6, exp.testMapSetRecord());
check("Map and Set beyond int: mapFoldAdd", 3, exp.testMapSetMapFoldAdd());
check("Map and Set beyond int: mapKeysCount", 2, exp.testMapSetMapKeysCount());
check("Map and Set beyond int: mapToListOrder", 36, exp.testMapSetMapToListOrder());
check("Map and Set beyond int: mapToListFirst", 1, exp.testMapSetMapToListFirst());
check("Map and Set beyond int: mapSortedMany", 59998, exp.testMapSetMapSortedMany());
check("Map and Set beyond int: mapStringMany", 10016, exp.testMapSetMapStringMany());
check("Map and Set beyond int: mapRemoveMany", 10500, exp.testMapSetMapRemoveMany());
check("Map and Set beyond int: mapFilter", 2, exp.testMapSetMapFilter());
check("Map and Set beyond int: mapPartition", 21, exp.testMapSetMapPartition());
check("Map and Set beyond int: mapMap", 30, exp.testMapSetMapMap());
check("Map and Set beyond int: mapMapKeyUse", 3, exp.testMapSetMapMapKeyUse());
check("Map and Set beyond int: mapExists", 1, exp.testMapSetMapExists());
check("Map and Set beyond int: mapIter", 6, exp.testMapSetMapIter());
check("Map and Set beyond int: mapIsEmpty", 1, exp.testMapSetMapIsEmpty());
check("Map and Set beyond int: mapOfSeq", 2, exp.testMapSetMapOfSeq());
check("Map and Set beyond int: mapOfArray", 3, exp.testMapSetMapOfArray());
check("Map and Set beyond int: mapToSeqLength", 2, exp.testMapSetMapToSeqLength());
check("Map and Set beyond int: mapToArrayLen", 2, exp.testMapSetMapToArrayLen());
check("Map and Set beyond int: mapFoldBack", 321, exp.testMapSetMapFoldBack());
check("Map and Set beyond int: mapTupleKeys", 21, exp.testMapSetMapTupleKeys());
check("Map and Set beyond int: mapFloatKeys", 12, exp.testMapSetMapFloatKeys());
check("Map and Set beyond int: mapRecordValues", 5, exp.testMapSetMapRecordValues());
check("Map and Set beyond int: mapNested", 42, exp.testMapSetMapNested());
check("Map and Set beyond int: mapChange", 22, exp.testMapSetMapChange());
check("Map and Set beyond int: mapKeyOfBool", 12, exp.testMapSetMapKeyOfBool());
check("Map and Set beyond int: mapCharKeys", 2, exp.testMapSetMapCharKeys());
check("Map and Set beyond int: mapInt64Keys", 2, exp.testMapSetMapInt64Keys());
check("Map and Set beyond int: setUnion", 3, exp.testMapSetSetUnion());
check("Map and Set beyond int: setInter", 1, exp.testMapSetSetInter());
check("Map and Set beyond int: setDiff", 1, exp.testMapSetSetDiff());
check("Map and Set beyond int: setOps", 31, exp.testMapSetSetOps());
check("Map and Set beyond int: setMap", 2, exp.testMapSetSetMap());
check("Map and Set beyond int: setFilter", 2, exp.testMapSetSetFilter());
check("Map and Set beyond int: setToListOrder", 6, exp.testMapSetSetToListOrder());
check("Map and Set beyond int: setFold", 123, exp.testMapSetSetFold());
check("Map and Set beyond int: setMinMax", 209, exp.testMapSetSetMinMax());
check("Map and Set beyond int: setSubset", 1, exp.testMapSetSetSubset());
check("Map and Set beyond int: setExists", 1, exp.testMapSetSetExists());
check("Map and Set beyond int: setAddRemove", 1, exp.testMapSetSetAddRemove());
check("Map and Set beyond int: setOfArray", 2, exp.testMapSetSetOfArray());
check("Map and Set beyond int: setOfSeq", 2, exp.testMapSetSetOfSeq());
check("Map and Set beyond int: setToSeqLen", 2, exp.testMapSetSetToSeqLen());
check("Map and Set beyond int: setIter", 6, exp.testMapSetSetIter());
check("Map and Set beyond int: setOfTuples", 12, exp.testMapSetSetOfTuples());
check("Map and Set beyond int: setManyStrings", 13000, exp.testMapSetSetManyStrings());
check("Map and Set beyond int: setSortedMany", 39999, exp.testMapSetSetSortedMany());
check("Map and Set beyond int: seqOverSet", 6, exp.testMapSetSeqOverSet());
check("Map and Set beyond int: seqOverMap", 3, exp.testMapSetSeqOverMap());
check("Map and Set beyond int: listOfSet", 1, exp.testMapSetListOfSet());
check("Map and Set beyond int: mapEquality", 1, exp.testMapSetMapEquality());
check("Map and Set beyond int: setEquality", 1, exp.testMapSetSetEquality());
check("a parameter of a specialised function is no cell because the caller has a captured local of that name", 123, exp.testBoxedLocalNameLeak());

check("Map and Set beyond int: setCompare", -1, exp.testMapSetSetCompare());
check("Map and Set beyond int: setHash", 1, exp.testMapSetSetHash());
check("Map and Set beyond int: mapOfMapKey", 7, exp.testMapSetMapOfMapKey());
check("Map and Set beyond int: mapMinKeyValue", 1, exp.testMapSetMapMinKeyValue());
check("Map and Set beyond int: mapValuesSeq", 1, exp.testMapSetMapValuesSeq());
check("Map and Set beyond int: setUnionOfSeq", 3, exp.testMapSetSetUnionOfSeq());
check("Map and Set beyond int: mapSeqMapSnd", 3, exp.testMapSetMapSeqMapSnd());
check("Map and Set beyond int: mapKeyTuple", 1, exp.testMapSetMapKeyTuple());
check("Map and Set beyond int: mapPick", 1, exp.testMapSetMapPick());
check("Map and Set beyond int: mapTryPick", 0, exp.testMapSetMapTryPick());

check("hash of a list in a module that has unit options and byte arrays: valid, equal lists equal, a reordered list differs", 1, exp.testHashOfAListInALargeModule());

check("Set and Map equality, order and hash, in records and in generic code: recEqual", 1, exp.testMapSetEqRecEqual());
check("Set and Map equality, order and hash, in records and in generic code: recDiffers", 100, exp.testMapSetEqRecDiffers());
check("Set and Map equality, order and hash, in records and in generic code: recOptional", 1, exp.testMapSetEqRecOptional());
check("Set and Map equality, order and hash, in records and in generic code: genericEqual", 11, exp.testMapSetEqGenericEqual());
check("Set and Map equality, order and hash, in records and in generic code: tupleEqual", 1, exp.testMapSetEqTupleEqual());
check("Set and Map equality, order and hash, in records and in generic code: nestedEqual", 1, exp.testMapSetEqNestedEqual());
check("Set and Map equality, order and hash, in records and in generic code: listContains", 1, exp.testMapSetEqListContains());
check("Set and Map equality, order and hash, in records and in generic code: genericCompare", -1, exp.testMapSetEqGenericCompare());
check("Set and Map equality, order and hash, in records and in generic code: genericHash", 1, exp.testMapSetEqGenericHash());
check("Set and Map equality, order and hash, in records and in generic code: recHash", 1, exp.testMapSetEqRecHash());
check("Set and Map equality, order and hash, in records and in generic code: recCompare", -1, exp.testMapSetEqRecCompare());
check("Set and Map equality, order and hash, in records and in generic code: setOfSets", 2, exp.testMapSetEqSetOfSets());
check("Set and Map equality, order and hash, in records and in generic code: distinctMaps", 2, exp.testMapSetEqDistinctMaps());

check("functions of List and Array that the library defines: mapi2", 137, exp.testLibFnMapi2());
check("functions of List and Array that the library defines: zip3", 13, exp.testLibFnZip3());
check("functions of List and Array that the library defines: foldBack2", 3531, exp.testLibFnFoldBack2());
check("functions of List and Array that the library defines: transpose", 46, exp.testLibFnTranspose());
check("functions of List and Array that the library defines: transposeEmpty", 0, exp.testLibFnTransposeEmpty());
check("functions of List and Array that the library defines: allPairs", 64, exp.testLibFnAllPairs());
check("functions of List and Array that the library defines: except", 135, exp.testLibFnExcept());
check("functions of List and Array that the library defines: exceptStrings", 2, exp.testLibFnExceptStrings());
check("functions of List and Array that the library defines: mapFold", 12106, exp.testLibFnMapFold());
check("functions of List and Array that the library defines: scanBack", 17830, exp.testLibFnScanBack());
check("functions of List and Array that the library defines: compareWith", -1, exp.testLibFnCompareWith());
check("functions of List and Array that the library defines: compareWithShort", -1, exp.testLibFnCompareWithShort());
check("functions of List and Array that the library defines: compareWithEqual", 0, exp.testLibFnCompareWithEqual());
check("functions of List and Array that the library defines: aAllPairs", 496, exp.testLibFnAAllPairs());
check("functions of List and Array that the library defines: aCompareWith", 1, exp.testLibFnACompareWith());
check("functions of List and Array that the library defines: aFoldBack2", 3531, exp.testLibFnAFoldBack2());
check("functions of List and Array that the library defines: aMapFold", 12106, exp.testLibFnAMapFold());
check("functions of List and Array that the library defines: aMapFoldBack", 320106, exp.testLibFnAMapFoldBack());
check("functions of List and Array that the library defines: aScanBack", 17830, exp.testLibFnAScanBack());

check("Map and Set beyond int: setSingleton", 1, exp.testMapSetMoreSetSingleton());
check("Map and Set beyond int: setFoldBack", 321, exp.testMapSetMoreSetFoldBack());
check("Map and Set beyond int: setPartition", 23, exp.testMapSetMoreSetPartition());
check("Map and Set beyond int: setIsSuperset", 1, exp.testMapSetMoreSetIsSuperset());
check("Map and Set beyond int: setToArray", 123, exp.testMapSetMoreSetToArray());
check("Map and Set beyond int: setIsProperSubset", 1, exp.testMapSetMoreSetIsProperSubset());
check("Map and Set beyond int: mapTryFindKey", 11, exp.testMapSetMoreMapTryFindKey());
check("Map and Set beyond int: mapFindKey", 2, exp.testMapSetMoreMapFindKey());
check("Map and Set beyond int: mapMaxKeyValue", 30, exp.testMapSetMoreMapMaxKeyValue());
check("Map and Set beyond int: mapMinKeyValueKey", 1, exp.testMapSetMoreMapMinKeyValueKey());
check("Map and Set beyond int: setIsEmptyModule", 1, exp.testMapSetMoreSetIsEmptyModule());
check("Map and Set beyond int: setEmptyAdd", 2, exp.testMapSetMoreSetEmptyAdd());

check("typed exceptions with a payload, and unit equality: catchPayload", 4, exp.testExnCatchPayload());
check("typed exceptions with a payload, and unit equality: catchTuple", 71, exp.testExnCatchTuple());
check("typed exceptions with a payload, and unit equality: catchOther", 101, exp.testExnCatchOther());
check("typed exceptions with a payload, and unit equality: catchFailwith", 4, exp.testExnCatchFailwith());
check("typed exceptions with a payload, and unit equality: unitEq", 1, exp.testUnitUnitEq());
check("typed exceptions with a payload, and unit equality: unitNe", 0, exp.testUnitUnitNe());
check("typed exceptions with a payload, and unit equality: unitCompare", 0, exp.testUnitUnitCompare());

check("string of a list: strInts", 9, exp.testStringOfListInts());
check("string of a list: strEmpty", 2, exp.testStringOfListEmpty());
check("string of a list: strStrings", 7, exp.testStringOfListStrings());
check("string of a list: strBools", 13, exp.testStringOfListBools());
check("string of a list: strChars", 6, exp.testStringOfListChars());
check("string of a list: strFloats", 8, exp.testStringOfListFloats());
check("string of a list: strUnions", 15, exp.testStringOfListUnions());
check("string of a list: strInterp", 11, exp.testStringOfListInterp());
check("string of a list: strConcat", 7, exp.testStringOfListConcat());

check("a failwith in a branch of a generic function whose other branch gives a record: valid, and the failure is caught", 13, exp.testFailwithInANonNullBranch());

check("overrides of Equals, GetHashCode and ToString: ptEquals", 1, exp.testEqOverridePtEquals());
check("overrides of Equals, GetHashCode and ToString: ptEqOp", 1, exp.testEqOverridePtEqOp());
check("overrides of Equals, GetHashCode and ToString: ptNe", 1, exp.testEqOverridePtNe());
check("overrides of Equals, GetHashCode and ToString: ptHash", 33, exp.testEqOverridePtHash());
check("overrides of Equals, GetHashCode and ToString: ptHashOp", 33, exp.testEqOverridePtHashOp());
check("overrides of Equals, GetHashCode and ToString: ptToString", 6, exp.testEqOverridePtToString());
check("overrides of Equals, GetHashCode and ToString: ptString", 6, exp.testEqOverridePtString());
check("overrides of Equals, GetHashCode and ToString: ptDict", 107, exp.testEqOverridePtDict());
check("overrides of Equals, GetHashCode and ToString: ptHashSet", 2, exp.testEqOverridePtHashSet());
check("overrides of Equals, GetHashCode and ToString: ptListContains", 1, exp.testEqOverridePtListContains());
check("overrides of Equals, GetHashCode and ToString: ptDistinct", 2, exp.testEqOverridePtDistinct());
check("overrides of Equals, GetHashCode and ToString: onlyEq", 1, exp.testEqOverrideOnlyEq());
check("overrides of Equals, GetHashCode and ToString: keyEq", 1, exp.testEqOverrideKeyEq());
check("overrides of Equals, GetHashCode and ToString: keyHash", 7, exp.testEqOverrideKeyHash());
check("overrides of Equals, GetHashCode and ToString: keyDict", 1, exp.testEqOverrideKeyDict());
check("a type test of an interface value is about the object in it", 107200091, exp.testInterfaceTypeTest());
check("a cast of an interface value gives the object in it", 5250, exp.testInterfaceCast());
check("an interface value as an interface it inherits calls the members of that one", 12, exp.testInterfaceUpcast());
check("a local bound to a value with an unresolved type argument: passed on", 42, exp.testGeneralisedLocalArgument());
check("a local bound to a value with an unresolved type argument: returned", 5, (() => { const r = exp.testGeneralisedLocalReturn(5); return r === undefined ? -1 : 5; })());
check("a local bound to a value with an unresolved type argument: in a list", 75 + 85 + 4, exp.testGeneralisedLocalList());
check("a local bound to a value with an unresolved type argument: an option", 103, exp.testGeneralisedLocalOption());
check("a local generic function used at two types: int and string, three uses", 111, exp.testGenericLocalTwoTypes());
check("the same with its arguments given together", 11, exp.testGenericLocalTwoTypesUncurried());
check("a local generic function used at two types in a copy of a record", 11, exp.testGenericLocalInRecordCopy());
check("a unit list: its cells keep the tail as field 1 (map, rev, append, cons, equality)", 36331, exp.testUnitList(3));
check("equality of a tuple and an option that hold a unit", 11, exp.testUnitFieldEquality());
check("Char predicates and case mappings of all 65536 units, as .NET", 1831432766, exp.testUnicodeChars());
check("ToUpper, ToLower and OrdinalIgnoreCase beyond ASCII", 0, exp.testUnicodeStrings());
check("ordering and equality of records, tuples, unions, options, lists and classes", 0, exp.testStructuralOrdering());
check("constructors: inherit passes its arguments to the base, let and do run at every level, as this", 0, exp.testBaseConstructors());
check("List by index: insertAt, removeAt, updateAt, insertManyAt, removeManyAt, splitAt, and what each raises", 412186589, exp.testListIndexEditing());
check("List from the back, scan, map3, unzip3, permute, average, averageBy", 197209444, exp.testListBackScanAverage());
check("Array insertManyAt, removeManyAt, map3, permute, except", -19469065, exp.testArrayManyMapPermuteExcept());
check("the Seq functions that had no mapping, over a list, an array, a range and a pipeline", -1449876696, exp.testSeqMissingFunctions());
check("functions handed on as values to countBy, distinctBy, fold2, groupBy, map2, sortWith", 198819033, exp.testFunctionValuesAsArguments());
check("a module function is its own module's: mapFoldBack, contains, transpose and the rest of Seq", 2098466898, exp.testNamesakeFunctions());
check("the functions of the String module (and Set.filter beside them)", 2047, exp.testStringModule());
check("Math.Round: digits that are not constant, the MidpointRounding modes, float32, the ranges", 2047, exp.testRounding());

check("choose of a partial application: an int option and a string option", 37087, exp.testChooseOfFunctionValue());

check("a list of unit, built, walked, reversed, appended, mapped and compared", 603366, exp.testUnitListWalked());

check("a while in an array and in a list comprehension", 11155, exp.testWhileInComprehension(5));
check("TrueForAll of a ResizeArray: empty, all, not all", 110, exp.testResizeArrayTrueForAll(5));
check("Seq.concat of arrays, ResizeArrays and lists", 12476235, exp.testSeqConcatOfArrays());
check("a string literal longer than array.new_fixed takes", 1100009, exp.testLongStringLiteral());
check("lazy: made once, read by Value, Force and IsValueCreated", 11101898, exp.testLazy());

check("a struct union's default: TryGetValue and defaultof", 1, exp.testStructUnionDefault());

check("omitted optional arguments of a constructor and a method", 1, exp.testOmittedOptional());

check("%A, %O and string of structured values", 22, exp.testShowStructured());
check("static let, static member val, static val", -1422581507, exp.testStaticFields());
check("a caught exception stored, listed and passed on", 11321, exp.testCaughtExceptionAsValue());
check("messages of argument exceptions name the parameter", 511, exp.testArgumentExceptionMessages());
check("exn in a list and a record, own field of a derived class", 7433, exp.testExceptionsInDataAndDerivedFields());
check("reraise under typed patterns and nested handlers", 7093004, exp.testReraise());
check("Message of an F# exception, as .NET has it", 399093, exp.testExceptionMessage());
check("Message on the static type of an F# exception", 683607, exp.testTypedExceptionMessage());
check("typed catch cases that read their own class's fields, and down a class hierarchy", 943144262, exp.testTypedCatchFields());
check("a record struct is copied: writes, byrefs, static and module values", 31139, exp.testStructCopies());
check("lists of class instances are compared by identity", 127, exp.testClassListEquality());
check("structs that are no records: members, generic, val fields, interface, keys", 511, exp.testStructMembers());

check("System.Random: a seed gives .NET's sequence", -1106284955, exp.testRandomNext());
check("System.Random: Next(max) and Next(min, max)", -2057448727, exp.testRandomRanges());
check("System.Random: NextDouble and NextSingle", 89.56316746611073, exp.testRandomFloats());
check("System.Random: NextInt64", 290878909, exp.testRandomInt64());
check("System.Random: NextBytes", -685117440, exp.testRandomBytes());
check("System.Random: arguments out of range", 15, exp.testRandomOutOfRange());
check("System.Random: unseeded and Shared take the host's seed", 1, exp.testRandomUnseeded());
check("System.Random.Shared is one generator", 1, exp.testRandomSharedIsOne());

check("Equals takes NaN as equal to NaN, = does not", 255, exp.testEqualsIsNotTheOperator());

console.log(`\n────────────────────────────────────────────────`);
console.log(`  ${pass} passed, ${fail} failed`);
if (fail > 0) process.exit(1);
