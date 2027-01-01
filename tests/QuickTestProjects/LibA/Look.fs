namespace LibA

module Look =
    let number (x: int) : int = x + 1
    let only (x: int) : int = x + 100
    let scale = 7
    let describe (x: int) : string = "A" + string x

    /// Two generic functions of this file, the one naming the other: a specialisation is compiled when a caller asks for it, and must not see that caller's names.
    let tell (x: 'a) : int = 1
    let differ (a: 'a) (b: 'a) : int = if a <> b then tell a + 10 else tell b
