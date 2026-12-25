/// The shape of `Browser.Dom` of the browser runtime: a file that is a module, a single case around a value of the host, and a function of it named like an F# core function.
module Fixture.Pkg.Dom

type Handle = H of string

/// A name that is also an F# core function (`List.append`, `Seq.append`): the package's own, and it takes no list.
let append (H parent) (H child) : int = if parent = child then 0 else 1
