// expect: a write to a [<Struct>] that cannot reach its holder
// A member that writes `this` would write a copy: the caller holds another value.
module StructWriteThroughThis

[<Struct>]
type Tally =
    { mutable N: int }
    member this.Reset() = this.N <- 0

let run () =
    let mutable t = { N = 1 }
    t.Reset()
    t.N
