module Consumer5

/// 2: the last two of four keys stay
let count () : int = (Stock.fill ()).Count
/// 11: key 4 is there, key 1 has gone
let lookups () : int = (if (Stock.fill ()).ContainsKey 4 then 10 else 0) + (if (Stock.fill ()).ContainsKey 1 then 0 else 1)
