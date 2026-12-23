# BCL Coverage

This document lists the .NET Base Class Library (BCL) functions currently supported by fsharp-wasm.
All supported functions are implemented as **inline WasmGC IR** in `WasmGcReplacements.fs` —
they produce no runtime library dependency.

## `List<'T>`

| Function                    | Status | Notes             |
| --------------------------- | ------ | ----------------- |
| `List.map`                  | ✅     |                   |
| `List.filter`               | ✅     |                   |
| `List.fold`                 | ✅     |                   |
| `List.foldBack`             | ✅     |                   |
| `List.iter`                 | ✅     |                   |
| `List.iteri`                | ✅     |                   |
| `List.rev`                  | ✅     |                   |
| `List.length`               | ✅     |                   |
| `List.head`                 | ✅     |                   |
| `List.tail`                 | ✅     |                   |
| `List.append`               | ✅     | `@` operator      |
| `List.concat`               | ✅     |                   |
| `List.isEmpty`              | ✅     |                   |
| `List.exists`               | ✅     |                   |
| `List.forall`               | ✅     |                   |
| `List.find`                 | ✅     |                   |
| `List.tryFind`              | ✅     |                   |
| `List.item`                 | ✅     |                   |
| `List.mapi`                 | ✅     |                   |
| `List.choose`               | ✅     |                   |
| `List.collect`              | ✅     |                   |
| `List.sum`                  | ✅     | `int` and `float` |
| `List.sumBy`                | ✅     |                   |
| `List.min` / `List.max`     | ✅     | `int` and `float` |
| `List.minBy` / `List.maxBy` | ✅     |                   |
| `List.sortBy`               | ⏳     | Planned           |
| `List.distinctBy`           | ⏳     | Planned           |
| `List.groupBy`              | ⏳     | Planned           |
| `List.zip`                  | ⏳     | Planned           |
| `List.unzip`                | ⏳     | Planned           |

## `Array<'T>`

| Function                | Status | Notes              |
| ----------------------- | ------ | ------------------ |
| `Array.length`          | ✅     | `.Length` property |
| `Array.get` / `.[i]`    | ✅     |                    |
| `Array.set` / `.[i] <-` | ✅     |                    |
| `Array.map`             | ✅     |                    |
| `Array.filter`          | ✅     |                    |
| `Array.iter`            | ✅     | `forEach`          |
| `Array.exists`          | ✅     | `some`             |
| `Array.forall`          | ✅     | `every`            |
| `Array.fold`            | ✅     |                    |
| `Array.zeroCreate`      | ✅     |                    |
| `Array.create`          | ✅     |                    |
| `Array.init`            | ✅     |                    |
| `Array.copy`            | ✅     |                    |
| `Array.append`          | ✅     |                    |
| `Array.sum`             | ✅     | `int` and `float`  |
| `Array.mapi`            | ⏳     | Planned            |
| `Array.sortBy`          | ⏳     | Planned            |
| `Array.sort`            | ⏳     | Planned            |
| `Array.distinct`        | ⏳     | Planned            |

## `Option<'T>`

| Function              | Status | Notes |
| --------------------- | ------ | ----- |
| `Option.map`          | ✅     |       |
| `Option.bind`         | ✅     |       |
| `Option.filter`       | ✅     |       |
| `Option.defaultValue` | ✅     |       |
| `Option.defaultWith`  | ✅     |       |
| `Option.orElse`       | ✅     |       |
| `Option.orElseWith`   | ✅     |       |
| `Option.iter`         | ✅     |       |
| `Option.isSome`       | ✅     |       |
| `Option.isNone`       | ✅     |       |
| `Option.get`          | ✅     |       |
| `Option.toList`       | ✅     |       |
| `Option.toArray`      | ✅     |       |
| `Option.count`        | ✅     |       |
| `Option.contains`     | ✅     |       |

## `Result<'T,'E>`

| Function              | Status | Notes |
| --------------------- | ------ | ----- |
| `Result.map`          | ✅     |       |
| `Result.mapError`     | ✅     |       |
| `Result.bind`         | ✅     |       |
| `Result.isOk`         | ✅     |       |
| `Result.isError`      | ✅     |       |
| `Result.toOption`     | ✅     |       |
| `Result.defaultValue` | ✅     |       |
| `Result.defaultWith`  | ✅     |       |
| `Result.iter`         | ✅     |       |

## `String`

| Function                         | Status | Notes              |
| -------------------------------- | ------ | ------------------ |
| `String.length`                  | ✅     | `.Length` property |
| `String.concat`                  | ✅     | `+` operator       |
| `String.get`                     | ✅     | `.[i]`             |
| `String.indexOf`                 | ✅     |                    |
| `String.lastIndexOf`             | ✅     |                    |
| `String.contains`                | ✅     |                    |
| `String.startsWith`              | ✅     |                    |
| `String.endsWith`                | ✅     |                    |
| `String.toUpper`                 | ✅     |                    |
| `String.toLower`                 | ✅     |                    |
| `String.trim`                    | ✅     |                    |
| `String.trimStart`               | ✅     |                    |
| `String.trimEnd`                 | ✅     |                    |
| `String.replace`                 | ✅     |                    |
| `String.split` (char)            | ✅     |                    |
| `String.split` (string)          | ✅     |                    |
| `String.join`                    | ✅     |                    |
| `String.compare`                 | ✅     |                    |
| `String.isEmpty`                 | ✅     |                    |
| `char` → `string`                | ✅     |                    |
| `sprintf` / `printf` / `printfn` | ✅     | Format strings     |
| `$"string interpolation"`        | ✅     |                    |
| `String.padLeft`                 | ⏳     | Planned            |
| `String.padRight`                | ⏳     | Planned            |
| `String.substring`               | ⏳     | Planned            |
| `String.Format`                  | ⏳     | Planned            |

## `System.Math`

| Function                                | Status | Notes             |
| --------------------------------------- | ------ | ----------------- |
| `Math.Sin` / `Cos` / `Tan`              | ✅     |                   |
| `Math.Asin` / `Acos` / `Atan` / `Atan2` | ✅     |                   |
| `Math.Sqrt`                             | ✅     |                   |
| `Math.Pow`                              | ✅     | `**` operator     |
| `Math.Exp`                              | ✅     |                   |
| `Math.Log` / `Log10`                    | ✅     |                   |
| `Math.Abs`                              | ✅     | `int` and `float` |
| `Math.Min` / `Max`                      | ✅     | `int` and `float` |
| `Math.Floor` / `Ceiling` / `Round`      | ✅     |                   |
| `Math.Truncate`                         | ✅     |                   |
| `Math.Sign`                             | ✅     |                   |
| `Math.PI`                               | ✅     | Constant          |
| `Math.E`                                | ✅     | Constant          |

## Parsing

| Function                        | Status | Notes                |
| ------------------------------- | ------ | -------------------- |
| `int "42"` / `Int32.Parse`      | ✅     |                      |
| `float "3.14"` / `Double.Parse` | ✅     |                      |
| `Int32.TryParse`                | ⏳     | Returns `bool * int` |
| `Double.TryParse`               | ⏳     |                      |

## `Char`

| Function                        | Status | Notes   |
| ------------------------------- | ------ | ------- |
| Char comparison (`=`, `<`, `>`) | ✅     |         |
| Char → int (`int c`)            | ✅     |         |
| Char → string (`string c`)      | ✅     |         |
| `Char.IsLetter`                 | ⏳     | Planned |
| `Char.IsDigit`                  | ⏳     | Planned |
| `Char.IsWhiteSpace`             | ⏳     | Planned |
| `Char.ToUpper` / `ToLower`      | ⏳     | Planned |

## `Map<'K,'V>` and `Set<'T>`

Any key and any element type, as an F# program has them (measured 2026-12-22: 71 functions and members against the results of .NET, in `tests/QuickTest`). They are the base library's `Map.fs` and `Set.fs`
(weight-balanced trees), instantiated per type; `m.Count`, `m.[k]`, `m.ContainsKey`, `s.Contains x`, `s1 + s2`, `for x in set`, a Set or a Map as a `seq`, and `=`, `compare` and `hash` of them
(by their bindings, also as a field of a record) work.

| Function                                                                                   | Status | Notes                                         |
| ------------------------------------------------------------------------------------------ | ------ | --------------------------------------------- |
| `Map.empty`, `ofList`, `ofSeq`, `ofArray`, `add`, `remove`, `change`, `find`, `tryFind`, `containsKey`, `count`, `isEmpty` | ✅     |                                               |
| `Map.fold`, `foldBack`, `iter`, `map`, `filter`, `partition`, `exists`, `forall`, `pick`, `tryPick`, `tryFindKey`, `findKey`, `minKeyValue`, `maxKeyValue`, `toList`, `toSeq`, `toArray` | ✅     |                                               |
| `Set.empty`, `singleton`, `ofList`, `ofSeq`, `ofArray`, `add`, `remove`, `contains`, `count`, `isEmpty`, `union`, `intersect`, `difference`, `isSubset`, `isSuperset`, `minElement`, `maxElement`, `fold`, `foldBack`, `iter`, `map`, `filter`, `partition`, `exists`, `forall`, `toList`, `toSeq`, `toArray` | ✅     |                                               |
| `Map.keys`, `Map.values`, `m.TryGetValue`, `Set.unionMany`                                  | ❌     | measured 2026-12-22, see the known gaps       |
| `string` / `%A` of a Map or a Set                                                           | ❌     | the module is invalid, as for a list          |

## `Seq<'T>`

| Function                  | Status | Notes                 |
| ------------------------- | ------ | --------------------- |
| `seq { }` / `IEnumerable` | ❌     | Planned (medium-term) |

## Operators

| Operator                        | Status | Notes                |
| ------------------------------- | ------ | -------------------- |
| `+`, `-`, `*`, `/`, `%`         | ✅     | All numeric types    |
| `**` (power)                    | ✅     | `float`              |
| `=`, `<>`, `<`, `<=`, `>`, `>=` | ✅     | All comparable types |
| `&&`, `\|\|`, `not`             | ✅     | Boolean              |
| `&&&`, `\|\|\|`, `^^^`, `~~~`   | ✅     | Bitwise (int)        |
| `<<<`, `>>>`                    | ✅     | Bit shifts           |
| `@`                             | ✅     | List append          |
| `::`                            | ✅     | List cons            |
| `v`                             | ✅     | Forward pipe         |
| `<`                             | ✅     | Backward pipe        |
| `>>`                            | ✅     | Function composition |
| `<<`                            | ✅     | Backward composition |
