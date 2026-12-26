// silent: two lazy values of different types read in one function, each from a field (so each is bound to a local first)
module LazyTwoTypes
type H = { S: Lazy<string>; F: Lazy<float> }
let testTwo (n: int) : int =
    let h = { S = lazy (string n + "!"); F = lazy (float n * 2.0) }
    h.S.Value.Length * 100 + int h.F.Value
