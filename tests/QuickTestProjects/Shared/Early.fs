/// Linked from outside the project like Linked.fs, but not the last file of the build: it exports what it names for the host, and nothing else (fsharp-wasm#89)
module Shared.Early

[<CompiledName("fromAnEarlyFile")>]
let early () : int = 8

/// no name for the host: no export, and the last file keeps the name for its own function
let ofALinkedFile () : int = 99
