namespace Fixture.Top

open Fixture.Cache

/// A library above the one that names the base library as its dependency: from a program that references only this one the base library is two hops away.
/// (FSharp.Graphics.Widgets, which the widget editor references, is five hops above FSharp.Graphics.Primitives.)
module Top =
    let private fill () =
        let cache = Recent(2)
        for i in 1 .. 4 do cache.Put(i, "v" + string i)
        cache

    /// 2: the last two of four keys stay
    let count () : int = (fill ()).Count
    /// 11: key 4 is there, key 1 has gone
    let lookups () : int = (if (fill ()).TryGet 4 = Some "v4" then 10 else 0) + (if (fill ()).TryGet 1 = None then 1 else 0)
