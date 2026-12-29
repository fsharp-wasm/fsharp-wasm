module Stock

open System.Collections.Generic

/// The last two of four keys: a Dictionary, which is the base library's own type in the module.
let fill () : Dictionary<int, string> =
    let kept = Dictionary<int, string>()
    for i in 1 .. 4 do kept.[i] <- "v" + string i
    kept.Remove 1 |> ignore
    kept.Remove 2 |> ignore
    kept
