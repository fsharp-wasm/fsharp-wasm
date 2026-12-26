// Writes src/Bcl/UnicodeTables.fs: what `Char.IsLetter`, `IsUpper`, `IsLower`, `IsDigit` and the case mappings of a compiled program read, taken from the .NET
// that runs this script, so that a program answers as it does under `dotnet run`.   dotnet fsi tools/unicode-tables/gen.fsx
open System
open System.Globalization
open System.IO

/// 1 Lu, 2 Ll, 3 another letter (Lt, Lm, Lo), 4 Nd, 0 anything else.
let kind (c: int) =
    match Char.GetUnicodeCategory(char c) with
    | UnicodeCategory.UppercaseLetter -> 1
    | UnicodeCategory.LowercaseLetter -> 2
    | UnicodeCategory.TitlecaseLetter
    | UnicodeCategory.ModifierLetter
    | UnicodeCategory.OtherLetter -> 3
    | UnicodeCategory.DecimalDigitNumber -> 4
    | _ -> 0

/// A run is `first <<< 3 ||| kind` and reaches to the next run.  Kind 5 is Lu at even and Ll at odd code points (Latin Extended and its like), 6 the other way round.
let categoryRuns =
    let alternating (c: int) =
        match kind c with
        | 1 -> Some(if c % 2 = 0 then 5 else 6)
        | 2 -> Some(if c % 2 = 0 then 6 else 5)
        | _ -> None
    let runs = ResizeArray<int * int>()
    let mutable c = 0
    while c <= 0xFFFF do
        let start = c
        // how far the run of one kind reaches, and how far an alternation does: the longer one is taken
        let mutable plain = c + 1
        while plain <= 0xFFFF && kind plain = kind start do plain <- plain + 1
        let mutable alt = c + 1
        match alternating start with
        | Some a -> while alt <= 0xFFFF && alternating alt = Some a do alt <- alt + 1
        | None -> ()
        if alt > plain then
            runs.Add((start, (alternating start).Value))
            c <- alt
        else
            runs.Add((start, kind start))
            c <- plain
    [| for first, k in runs -> (first <<< 3) ||| k |]

/// A run is two words: `first <<< 16 ||| last` and `delta <<< 1 ||| (step - 1)`: every step-th code point from first to last moves by delta.
let caseRuns (map: char -> char) =
    let delta (c: int) = int (map (char c)) - c
    let words = ResizeArray<int>()
    let mutable c = 0
    while c <= 0xFFFF do
        let d = delta c
        if d = 0 then c <- c + 1
        else
            let continues step last =
                let next = last + step
                next <= 0xFFFF && delta next = d && (step = 1 || delta (next - 1) = 0)
            let step = if continues 1 c then 1 elif continues 2 c then 2 else 1
            let mutable last = c
            while continues step last do last <- last + step
            words.Add((c <<< 16) ||| last)
            words.Add((d <<< 1) ||| (step - 1))
            c <- last + 1
    words.ToArray()

let tables =
    [ "categoryRuns", "The classes of the code points of the BMP (`kind`): `first <<< 3 ||| kind`, ordered by first.", categoryRuns
      "upperRuns", "`Char.ToUpperInvariant`: pairs of `first <<< 16 ||| last` and `delta <<< 1 ||| (step - 1)`, ordered by first.", caseRuns Char.ToUpperInvariant
      "lowerRuns", "`Char.ToLowerInvariant`, the same shape.", caseRuns Char.ToLowerInvariant ]

let text =
    [ "// Written by tools/unicode-tables/gen.fsx — do not edit.  Taken from " + Runtime.InteropServices.RuntimeInformation.FrameworkDescription + "."
      "module internal WasmGc.Bcl.UnicodeTables"
      for name, doc, words in tables do
          ""
          "/// " + doc
          $"let {name} : int[] ="
          "    [|"
          for row in Array.chunkBySize 12 words do
              "        " + String.Join("; ", row)
          "    |]" ]

File.WriteAllLines(Path.Combine(__SOURCE_DIRECTORY__, "..", "..", "src", "Bcl", "UnicodeTables.fs"), text)
for name, _, words in tables do printfn "%s: %d words" name words.Length
