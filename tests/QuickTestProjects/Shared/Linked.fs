/// A file from outside the project's folder that the project compiles as its own, and as its last one (`<Compile Include="../Shared/…" />`)
module Shared.Linked

let ofALinkedFile () : int = App.Look.number 4 + 4 // 7

let callsTheEarlyFile () : int = Shared.Early.early () + Shared.Early.ofALinkedFile () // 107
