module Consumer3

open Fixture.Tea

/// 1: `Cmd.none` at a type argument of the program's
let none () : int = match (Cmd.none : Cmd<int>) with CmdNone -> 1 | _ -> 0
/// 2: the same value at two call sites, in a list
let many () : int = match Cmd.batch [ Cmd.none; Cmd.none ] with Batch xs -> xs.Length | _ -> 0
/// 1: and at another type argument
let other () : int = match (Cmd.none : Cmd<string>) with CmdNone -> 1 | _ -> 0
