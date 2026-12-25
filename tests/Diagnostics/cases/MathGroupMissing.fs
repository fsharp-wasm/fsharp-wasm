// expect: is in the Math group of FSharp.Wasm.Core, which this program does not compile
module MathGroupMissing

// A project of one file compiles no base library: the parse helpers that `TryParse` becomes are not there, and the module did not validate.
let parsed (s: string) : int =
    match System.Int32.TryParse s with
    | true, n -> n
    | _ -> -1
