// expect: a [<Struct>] type with a mutable field
// a copy of such a struct would share the field, so it is refused and not miscompiled
module MutableStruct
[<Struct>]
type Counter =
    val mutable N: int
    member c.Bump() = c.N <- c.N + 1
let testBump () : int =
    let mutable c = Counter()
    c.Bump()
    c.N
