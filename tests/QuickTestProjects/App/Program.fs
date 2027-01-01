module Program

// Three files named Look.fs, two of them in referenced projects, all with a `number`: the functions of a file carry its name, and the name of the second Look.fs must not be the first one's.

let sums () : int = LibA.Look.number 4 + LibB.Look.number 4 // 5 + 40

let scales () : int = LibA.Look.scale * 100 + LibB.Look.scale // 700 + 9: module values of the two files

let onlyInA () : int = LibA.Look.only 1

let words () : int =
    let d = LibA.Look.describe 1 + LibB.Look.describe 2
    int d.[0] * 1000 + int d.[2] // 'A' and 'B'

let ofTheProgram () : int = App.Look.number 4 // 3: the program's own Look.fs

let ofThePackage () : int = Shelf.Look.shelved (Shelf.Look.number 4) // 1400: the package's Look.number, not the program's

let private counter () =
    let seen = ResizeArray<int>()
    let tell (n: int) = seen.Add n
    tell 40
    seen, tell

let callerNames () : int =
    let seen, tell = counter () // a closure of the caller's with the name of a function the library's generic names
    tell 2
    LibA.Look.differ 1 2 + seen.[0] + seen.[1] // 11 + 40 + 2
