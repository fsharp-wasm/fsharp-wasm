// silent: one name bound at two types in two scopes of a function (the `eta0` of two method groups that are inlined) gets a local for each, and nobody is warned
module SameName

type Left = { L: int }
type Right = { R: string }

type Show =
    static member Left(x: Left) = string x.L
    static member Right(x: Right) = x.R
    static member Text(s: string) = s.Length

let methodGroups () : int =
    let left = Some { L = 12 } |> Option.map Show.Left
    let right = Some { R = "abc" } |> Option.map Show.Right
    let l = [ Some { L = 1 } ] |> List.map (Option.map Show.Left)
    let r = [ Some { R = "ab" } ] |> List.map (Option.map Show.Right)
    (defaultArg left "").Length + (defaultArg right "").Length + l.Length + r.Length

let nullability (a: string option) (b: string array option) : int =
    let x = a |> Option.map Show.Text
    let y = b |> Option.map Array.length
    defaultArg x 0 + defaultArg y 0

let sequences () : int =
    let numbers = seq { let b = 40 in yield b }
    let words = seq { let b = "ab" in yield b.Length }
    Seq.sum numbers + Seq.sum words
