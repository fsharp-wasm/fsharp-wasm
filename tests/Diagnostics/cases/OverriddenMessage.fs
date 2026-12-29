// expect: `override Message` in a class
// a member is not virtual: e.Message would give the base message, so it is refused (an F# `exception` may override it)
module OverriddenMessage
type Mine() =
    inherit System.Exception("base")
    override _.Message = "mine"
let testMine () : int = (Mine() :> exn).Message.Length
