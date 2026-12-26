// expect: is in FSharp.Wasm.Core, which this program does not compile
module HelperMissingInTailPosition

// A helper called in tail position is as missing as one called anywhere else: the module was written and did not validate, with exit code 0.
let bent (x: float) : float = tanh x
