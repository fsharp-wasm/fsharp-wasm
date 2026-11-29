namespace Fixture.Tea

type Cmd<'Msg> =
    | CmdNone
    | Batch of Cmd<'Msg> list

module Cmd =
    /// A generic module VALUE (the `Cmd.none` of Elmish): compiled once per type argument, at the call, not as one global.
    let none<'Msg> : Cmd<'Msg> = CmdNone
    let batch (cmds: Cmd<'Msg> list) : Cmd<'Msg> = Batch cmds
