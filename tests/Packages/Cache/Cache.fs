namespace Fixture.Cache

open System.Collections.Generic

/// A cache that keeps the last `capacity` keys: a Dictionary for the values and a Queue for the order they came in.
type Recent(capacity: int) =
    let values = Dictionary<int, string>(capacity)
    let order = Queue<int>(capacity)

    member _.Put(key: int, value: string) =
        if not (values.ContainsKey key) then
            if values.Count >= capacity && order.Count > 0 then values.Remove(order.Dequeue()) |> ignore
            order.Enqueue key
        values.[key] <- value

    member _.TryGet(key: int) : string option =
        match values.TryGetValue key with
        | true, v -> Some v
        | false, _ -> None

    member _.Count = values.Count
