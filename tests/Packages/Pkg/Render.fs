/// A file of the package that calls `Dom.append` of another file of it, in a function that also builds a list of ints.  The call was a list `append` once: the package's files were taken for the
/// core library's, whose `append` is the list's, and an argument that is no list was taken for a list of elements of unknown type, which is what a list of ints is (2026-12-25: the newsletter
/// designer did not validate, `Browser.Html.Elements.renderInto` calling `Browser.Dom.append`).
module Fixture.Pkg.Render

open Fixture.Pkg.Dom

let all (parent: Handle) (kids: Handle list) : int =
    let weights = [ 1; 2; 3 ]
    (kids |> List.sumBy (fun k -> append parent k)) + List.length weights - 3

let one (parent: Handle) (kid: Handle) : int = append parent kid
