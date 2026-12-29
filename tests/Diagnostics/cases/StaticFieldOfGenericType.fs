// expect: in the generic type
// .NET keeps a static field per instantiation; one global cannot, so it is refused and not shared
module StaticFieldOfGenericType
type Counter<'T>() =
    static let made = ref 0
    static member Next() = made.Value <- made.Value + 1; made.Value
let testNext () : int = Counter<int>.Next() + Counter<string>.Next()
