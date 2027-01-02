/// .NET's two equalities (fsharp-wasm#90): the method `Equals` takes NaN as equal to NaN, the operator `=` does not.  Same rules as Props.fs.
/// `pick` puts a NaN where a generated number would stand, so that every shape meets one.
module PropsEquality

type Reading = { Value: float; Unit: string }
type Narrow = { Small: float32 }
[<Struct>]
type Spot = { Along: float; Across: float }
type Series = { Ys: float[]; Lo: float option }
type Signal =
    | Level of float * string
    | Silence
type Tree =
    | Leaf of float
    | Node of Tree * Tree
type Plain = { Id: int; Name: string }

let private pick (which: int) (bit: int) (x: float) : float = if which &&& bit <> 0 then nan else x
let private flags (results: bool list) : int = results |> List.fold (fun n ok -> n * 2 + (if ok then 1 else 0)) 0
let private same (a: 'a) (b: 'a) = a.Equals(b)
let private equal<'a when 'a: equality> (a: 'a) (b: 'a) : bool = a = b

/// Numbers, records, unions, options and tuples, by the method and by the operator.
let prop_eq_values (a: float) (b: float) (which: int) : int =
    let x, y = pick which 1 a, pick which 2 b
    let r, s = { Value = x; Unit = "m" }, { Value = y; Unit = "m" }
    flags [ x.Equals y; x = y; same x y; equal x y; obj.Equals(box x, box y)
            (float32 x).Equals(float32 y); float32 x = float32 y
            r.Equals s; r = s; r.Equals r; r = r
            { Small = float32 x }.Equals({ Small = float32 y })
            { Along = x; Across = 1.0 }.Equals({ Along = y; Across = 1.0 })
            (Level(x, "a")).Equals(Level(y, "a")); Level(x, "a") = Level(y, "a"); (Level(x, "a")).Equals Silence
            (Some x).Equals(Some y); Some x = Some y; (ValueSome x).Equals(ValueSome y)
            (x, 1).Equals((y, 1)); (x, 1) = (y, 1)
            compare r s = 0 ]

/// Arrays, lists and recursive shapes that hold the numbers.
let prop_eq_nested (a: float) (b: float) (which: int) : int =
    let x, y = pick which 1 a, pick which 2 b
    let s, t = { Ys = [| 1.0; x |]; Lo = Some x }, { Ys = [| 1.0; y |]; Lo = Some y }
    let tree, other = Node(Leaf 1.0, Node(Leaf x, Leaf 2.0)), Node(Leaf 1.0, Node(Leaf y, Leaf 2.0))
    flags [ s.Equals t; s = t; [ x ].Equals([ y ]); [ x ] = [ y ]; [ s ].Equals([ t ]); [| x |] = [| y |]
            tree.Equals other; tree = other; same s t; equal s t
            List.contains x [ y ]; (List.distinct [ x; y ]).Length = 1
            Array.forall2 (fun (u: Series) v -> u.Equals v) [| s |] [| t |]
            { Id = which; Name = "n" }.Equals({ Id = which; Name = "n" }) ]
