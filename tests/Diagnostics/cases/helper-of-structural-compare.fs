// silent: the only string comparison of this program is inside a structural one, which has to bring its helper with it
module Case

let sorted () : string[] = [| "bb"; "a"; "ab" |] |> Array.sortBy (fun s -> s.Length, s)
