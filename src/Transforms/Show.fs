/// `%A`, `%O`, `string x`, `x.ToString()` and `$"{x}"` of any value, by the F# type of the value.
///
/// A value is taken apart by its `Shape`.  What has no parts is written here; what has parts gets a function per type, which builds a layout (`%A`) or a text
/// (`ToString`) from the parts and calls the base library's `ShowHelpers` for the rest (FSharp.Core's layout to 80 columns).  Inside a generic function the F# types
/// of its type arguments are `ctx.FableSubst`: a `bool`, a `char` and an `int` are one WebAssembly type and three texts.
module WasmGc.Transforms.Show

open Fable.AST
open Fable.AST.Fable
open WasmGc.Core.AST
open WasmGc.Runtime.Types
open WasmGc.Builder
open WasmGc.Builder.Core
open WasmGc.Runtime.Locals
open WasmGc.Transforms.TransformHelpers

let private strRef = WType.Ref(StringTypeIdx, false)

let private lit = stringLiteral

let private concat (ctx: Ctx) (parts: WExpr list) =
    parts |> List.reduce (fun a b -> WExpr.Call(ctx.UseHelper "$strConcat", [ a; b ], strRef))

// ── types ───────────────────────────────────────────────────────────────────

let rec hasGenericParam (t: Type) =
    match t with
    | Type.GenericParam _ -> true
    | Type.List e | Type.Option(e, _) | Type.Array(e, _) -> hasGenericParam e
    | Type.Tuple(ts, _) | Type.DeclaredType(_, ts) | Type.AnonymousRecordType(_, ts, _) -> List.exists hasGenericParam ts
    | Type.LambdaType(a, r) -> hasGenericParam a || hasGenericParam r
    | Type.DelegateType(ts, r) -> List.exists hasGenericParam ts || hasGenericParam r
    | _ -> false

/// `t` with the type parameters that `bound` names replaced.
let rec substitute (bound: Map<string, Type>) (t: Type) : Type =
    let go = substitute bound
    match t with
    | Type.GenericParam(name, _, _) -> Map.tryFind name bound |> Option.defaultValue t
    | Type.List e -> Type.List(go e)
    | Type.Option(e, isStruct) -> Type.Option(go e, isStruct)
    | Type.Array(e, kind) -> Type.Array(go e, kind)
    | Type.Tuple(ts, isStruct) -> Type.Tuple(List.map go ts, isStruct)
    | Type.AnonymousRecordType(names, ts, isStruct) -> Type.AnonymousRecordType(names, List.map go ts, isStruct)
    | Type.DeclaredType(entity, ts) -> Type.DeclaredType(entity, List.map go ts)
    | Type.LambdaType(a, r) -> Type.LambdaType(go a, go r)
    | Type.DelegateType(ts, r) -> Type.DelegateType(List.map go ts, go r)
    | _ -> t

/// A name for an F# type: two types with one name are written the same way.
let rec typeKey (t: Type) : string =
    let all ts = ts |> List.map typeKey |> String.concat ","
    match t with
    | Type.DeclaredType(entity, ts) -> $"{entity.FullName}<{all ts}>"
    | Type.Option(e, _) -> $"option<{typeKey e}>"
    | Type.List e -> $"list<{typeKey e}>"
    | Type.Array(e, kind) -> $"array{kind}<{typeKey e}>"
    | Type.Tuple(ts, isStruct) -> $"tuple{isStruct}<{all ts}>"
    | Type.AnonymousRecordType(names, ts, _) -> $"""anon<{String.concat "," names}:{all ts}>"""
    | Type.LambdaType(a, r) -> $"({typeKey a}->{typeKey r})"
    | Type.DelegateType(ts, r) -> $"delegate<{all ts},{typeKey r}>"
    | Type.Number(_, NumberInfo.IsEnum entity) -> entity.FullName
    | Type.Number(kind, _) -> $"{kind}"
    | Type.GenericParam(name, _, _) -> "'" + name
    | _ -> $"{t}"

/// The expression under the casts to `obj` the front end puts around the values of a format: compiled as it is, it is the value itself and has its own type.
let rec unboxed (e: Expr) : Expr =
    match e with
    | Expr.TypeCast(inner, Type.Any) -> unboxed inner
    | _ -> e

let private resolve (ctx: Ctx) (t: Type) =
    if hasGenericParam t then
        ctx.UsedFableTypes.Value <- true
        substitute ctx.FableSubst t
    else t

// ── shapes ──────────────────────────────────────────────────────────────────

/// A field, an element of a tuple, what is in a `Some`: its type and how it is read from the value.
type private Part = { Type: Type; Get: WExpr -> WExpr }

/// Where the elements of a collection are: in cons cells, or in an array of which so many are in use.
type private Source =
    | Linked of list: (WExpr -> WExpr)
    | Indexed of array: (WExpr -> WExpr) * length: (WExpr -> WExpr)

type private Shape =
    | Text
    | Character
    | Boolean
    | Nothing
    | Numeral of NumberKind
    /// An enum, or a union whose cases carry nothing: the value is the number, and the text is the name it has.
    | Named of tag: (WExpr -> WExpr) * names: (int * string) list
    | Fields of (string * Part) list
    | Items of isStruct: bool * Part list
    | Cases of (int * string * Part list) list
    | Optional of Part
    /// `list`, `array`, `set`, `map` or `seq`: how many elements `%A` shows, their type and where they are.
    | Collection of name: string * shows: int * element: Type * source: Source
    /// A type parameter nothing binds: the unspecialised template of a generic function, where the stored number is all there is.
    | Erased
    | Opaque

/// A field of a struct as the type it is declared with: a reference that is stored nullable is cast.
let private field (ctx: Ctx) (typeIdx: int) (slot: int) (expected: WType) (obj: WExpr) : WExpr =
    let stored =
        match ctx.TypeDefs.[typeIdx].Def with
        | WTypeDef.Struct(fields, _) -> (List.item slot fields).Type
        | _ -> expected
    let get = WExpr.StructGet(obj, slot, stored)
    match stored, expected with
    | WType.Ref(_, true), WType.Ref(_, false) -> WExpr.Cast(get, expected)
    | _ -> get

/// The parts held by the struct `typeIdx` from the slot `first` on.  A part of type `unit` has no slot.
let private parts (ctx: Ctx) (typeIdx: int) (first: int) (obj: WExpr -> WExpr) (types: (Type * WType) list) : Part list =
    (first, types)
    ||> List.mapFold (fun slot (t, wt) ->
        match wt with
        | WType.Void -> { Type = t; Get = fun _ -> WExpr.Nop }, slot
        | _ -> { Type = t; Get = fun v -> field ctx typeIdx slot wt (obj v) }, slot + 1)
    |> fst

let private typed (ctx: Ctx) (types: Type list) = types |> List.map (fun t -> t, mapTypeKnown ctx t)

/// The members of an entity applied to `args`: their types in F# and in WebAssembly.
let private members (ctx: Ctx) (ent: Entity) (args: Type list) (fields: Field list) : (Field * (Type * WType)) list =
    let bound =
        if ent.GenericParameters.Length = args.Length then
            List.zip (ent.GenericParameters |> List.map (fun p -> p.Name)) args |> Map.ofList
        else Map.empty
    fieldTypesOf ctx ent args fields |> List.map (fun (f, wt) -> f, (substitute bound f.FieldType, wt))

let private unionShape (ctx: Ctx) (entity: EntityRef) (ent: Entity) (args: Type list) (wt: WType) : Shape =
    let cases = ent.UnionCases
    let names = cases |> List.mapi (fun i c -> i, c.Name)
    match wt with
    | WType.I32 -> Named(id, names)
    | WType.Ref _ when cases |> List.forall (fun c -> c.UnionCaseFields.IsEmpty) -> Named(WExpr.TagOf, names)
    | WType.Ref _ ->
        let instance =
            if args.IsEmpty then entity.FullName
            else
                let keys = args |> List.map (fun t -> wTypeKey (mapTypeKnown ctx t)) |> String.concat ","
                $"{entity.FullName}<{keys}>"
        let structOf (case: int) =
            let key = $"{instance}#{case}"
            match ctx.GenericDuRegistry.TryGetValue key with
            | true, idx -> Some idx
            | _ -> Map.tryFind key ctx.TypeRegistry
        let shapes =
            cases |> List.mapi (fun i case ->
                let types = members ctx ent args case.UnionCaseFields |> List.map snd
                structOf i
                |> Option.map (fun idx -> i, case.Name, parts ctx idx 1 (fun v -> WExpr.Cast(v, WType.Ref(idx, false))) types))
        if shapes |> List.forall Option.isSome then Cases(List.choose id shapes) else Opaque
    | _ -> Opaque

let private shapeOf (ctx: Ctx) (t: Type) (wt: WType) : Shape =
    // a Set or a Map is read as the list of its bindings.
    let bindings name element =
        Collection(name, 9, element, Linked(fun v -> collectionBindingsHook ctx v |> Option.defaultValue v))
    match t with
    | Type.GenericParam _ -> Erased
    | Type.String -> Text
    | Type.Char -> Character
    | Type.Boolean -> Boolean
    | Type.Unit -> Nothing
    | Type.Number(_, NumberInfo.IsEnum entity) ->
        match ctx.Compiler.TryGetEntity entity with
        | Some ent ->
            let names =
                ent.FSharpFields |> List.choose (fun f -> f.LiteralValue |> Option.map (fun v -> System.Convert.ToInt32 v, f.Name))
            Named(id, names)
        | None -> Opaque
    | Type.Number((NumberKind.BigInt | NumberKind.NativeInt | NumberKind.UNativeInt), _) -> Opaque
    | Type.Number(kind, _) -> Numeral kind
    | Type.Option(inner, _) ->
        match mapTypeKnown ctx inner, wt with
        | innerType, WType.Ref(idx, _) ->
            let get =
                match innerType with
                | WType.Void -> fun _ -> WExpr.Nop
                | _ -> fun v -> OptionResultTransforms.unwrapSome v idx innerType
            Optional { Type = inner; Get = get }
        | _ -> Opaque
    | Type.List element -> Collection("list", 100, element, Linked id)
    | Type.Array(element, ArrayKind.ResizeArray) ->
        match wt with
        | WType.Ref(idx, _) ->
            let data =
                match ctx.TypeDefs.[idx].Def with
                | WTypeDef.Struct(f :: _, _) -> f.Type
                | _ -> wt
            Collection("seq", 4, element, Indexed((fun v -> WExpr.StructGet(v, 0, data)), fun v -> WExpr.StructGet(v, 1, WType.I32)))
        | _ -> Opaque
    | Type.Array(element, _) -> Collection("array", 100, element, Indexed(id, arrayLen))
    | Type.Tuple(types, isStruct) ->
        match wt with
        | WType.Ref(idx, _) -> Items(isStruct, parts ctx idx 0 id (typed ctx types))
        | _ -> Opaque
    | Type.AnonymousRecordType(names, types, _) ->
        match wt with
        | WType.Ref(idx, _) -> Fields(List.zip (List.ofArray names) (parts ctx idx 0 id (typed ctx types)))
        | _ -> Opaque
    | Type.DeclaredType(entity, args) ->
        match entity.FullName, args with
        | "Microsoft.FSharp.Collections.FSharpSet`1", [ element ] -> bindings "set" element
        | "Microsoft.FSharp.Collections.FSharpMap`2", [ key; value ] -> bindings "map" (Type.Tuple([ key; value ], false))
        | "System.Collections.Generic.IEnumerable`1", [ element ] -> Collection("seq", 4, element, Linked id)
        | _ ->
            match ctx.Compiler.TryGetEntity entity with
            | Some ent when ent.IsFSharpUnion -> unionShape ctx entity ent args wt
            | Some ent when ent.IsFSharpRecord ->
                match wt with
                | WType.Ref(idx, _) ->
                    let fields = members ctx ent args (instanceFields ent)
                    Fields(List.zip (fields |> List.map (fun (f, _) -> f.Name)) (parts ctx idx 0 id (List.map snd fields)))
                | _ -> Opaque
            | _ -> Opaque
    | _ -> Opaque

// ── the base library ────────────────────────────────────────────────────────

let hasLibrary (ctx: Ctx) = ctx.Functions.Exists(fun f -> f.Name = "ShowHelpers_render")

let private library (ctx: Ctx) (name: string) (args: WExpr list) : WExpr =
    let func = ctx.Functions.Find(fun f -> f.Name = "ShowHelpers_" + name)
    WExpr.Call(func.Name, args, func.Result)

let private listed (ctx: Ctx) (items: WExpr list) : WExpr =
    List.foldBack (fun item rest -> library ctx "push" [ item; rest ]) items (library ctx "none" [])

/// The function `key` stands for, made once: its name is known before its body is, so that a type that holds itself can call it.
let private shared (ctx: Ctx) (key: string) (parms: (string * WType) list) (result: WType) (body: WExpr list -> WExpr) : string =
    match ctx.Shows.TryGetValue key with
    | true, name -> name
    | _ ->
        let name = $"$show_{ctx.Shows.Count}"
        ctx.Shows.[key] <- name
        let func =
            { Name = name; Params = parms; Result = result; Locals = []
              Body = body (parms |> List.map WExpr.LocalGet); Exported = false }
        ctx.Functions.Add(resolveLocals func)
        name

/// The list of what `item` gives for the elements of a collection, `count` of them at most.
let private walk (ctx: Ctx) (key: string) (collection: WExpr) (element: Type) (source: Source) (count: int) (depth: WExpr)
                 (item: WExpr -> WExpr -> WExpr) : WExpr =
    let elementType = mapTypeKnown ctx element
    let nil = library ctx "none" []
    let listType = exprWType nil
    let push head rest = library ctx "push" [ head; rest ]
    let atMost (length: WExpr) =
        WExpr.If(WExpr.Compare(WCompareOp.LtS, length, i32Const count), length, i32Const count, WType.I32)
    match source with
    | Linked list ->
        let xs = list collection
        match ctx.ListRegistry.TryGetValue(wTypeKey elementType) with
        | true, cons ->
            let cell (v: WExpr) = WExpr.Cast(v, WType.Ref(cons, false))
            let parms = [ "$xs", exprWType xs; "$n", WType.I32; "$depth", WType.I32 ]
            let name =
                shared ctx key parms listType (function
                    | [ xs; n; depth ] as locals ->
                        let self = ctx.Shows.[key]
                        let head = match elementType with WType.Void -> WExpr.Nop | _ -> WExpr.StructGet(cell xs, 0, elementType)
                        let tail = WExpr.StructGet(cell xs, 1, WType.Ref(ListBaseTypeIdx, true))
                        WExpr.If(or_ (WExpr.RefIsNull xs) (WExpr.Unary(WUnaryOp.Eqz, n, WType.I32)), nil,
                                 push (item head depth) (WExpr.Call(self, [ tail; sub n (i32Const 1); depth ], listType)), listType)
                    | _ -> nil)
            WExpr.Call(name, [ xs; i32Const count; depth ], listType)
        // no list of this element type was made anywhere: the list is empty
        | _ -> nil
    | Indexed(array, length) ->
        let items = array collection
        let parms = [ "$a", exprWType items; "$i", WType.I32; "$n", WType.I32; "$depth", WType.I32 ]
        let name =
            shared ctx key parms listType (function
                | [ a; i; n; depth ] ->
                    let self = ctx.Shows.[key]
                    let head = match elementType with WType.Void -> WExpr.Nop | _ -> arrayGet a i elementType
                    WExpr.If(WExpr.Compare(WCompareOp.LtS, i, n),
                             push (item head depth) (WExpr.Call(self, [ a; add i (i32Const 1); n; depth ], listType)), nil, listType)
                | _ -> nil)
        WExpr.Call(name, [ items; i32Const 0; atMost (length collection); depth ], listType)

// ── values ──────────────────────────────────────────────────────────────────

let private unsupported (ctx: Ctx) (what: string) (t: Type) : WExpr =
    let hint =
        if hasLibrary ctx then "Print its parts, or give the type a ToString."
        else "Take a newer FSharp.Wasm.Core: its props list Text/ShowHelpers.fs for every selection of groups."
    WasmGc.Core.Diagnostics.unsupported ctx.Diagnostics $"%s{what} of a value of type %s{typeKey t}" hint
    lit "?"

/// A number as `string` writes it, by the WebAssembly type it has.
let private numeral (ctx: Ctx) (t: Type) (v: WExpr) : WExpr =
    let unsigned = WasmGc.Util.FableQuery.isUnsignedInt t
    let float (x: WExpr) (single: int) = WExpr.Call(ctx.UseHelper "$floatToStr", [ x; i32Const single ], strRef)
    match exprWType v with
    | WType.I64 -> int64ToString ctx v unsigned
    | WType.F64 -> float v 0
    | WType.F32 -> float (WExpr.Unary(WUnaryOp.PromoteF32, v, WType.F64)) 1
    | _ -> WExpr.Call(ctx.UseHelper(if unsigned then "$uintToStr" else "$intToStr"), [ v ], strRef)

/// A number as `%A` writes it: with the suffix of its type, a float with ten digits.
let private literal (ctx: Ctx) (t: Type) (kind: NumberKind) (v: WExpr) : WExpr =
    let suffixed (text: WExpr) (suffix: string) = if suffix = "" then text else concat ctx [ text; lit suffix ]
    match kind, exprWType v with
    | NumberKind.Float64, WType.F64 -> library ctx "floatText" [ v ]
    | NumberKind.Float32, WType.F32 -> suffixed (library ctx "floatText" [ WExpr.Unary(WUnaryOp.PromoteF32, v, WType.F64) ]) "f"
    | _ ->
        let suffix =
            match kind with
            | NumberKind.Int8 -> "y"
            | NumberKind.UInt8 -> "uy"
            | NumberKind.Int16 -> "s"
            | NumberKind.UInt16 -> "us"
            | NumberKind.UInt32 -> "u"
            | NumberKind.Int64 -> "L"
            | NumberKind.UInt64 -> "UL"
            | NumberKind.Decimal -> "M"
            | _ -> ""
        suffixed (numeral ctx t v) suffix

let private nameOf (ctx: Ctx) (number: WExpr) (names: (int * string) list) : WExpr =
    let other = WExpr.Call(ctx.UseHelper "$intToStr", [ number ], strRef)
    match names with
    | [] -> other
    | _ -> WExpr.SwitchInt(number, names |> List.map (fun (value, name) -> value, lit name), other, strRef)

/// How deep into a value `%A` looks (FSharp.Core's PrintDepth).
let private printDepth = 100

/// What `%A` writes for a value that is one word whatever the width: a number, a boolean, a character, an enum.  No layout is needed for it.
let private leaf (ctx: Ctx) (t: Type) (v: WExpr) : Shape -> WExpr option = function
    | Character -> Some(concat ctx [ lit "'"; charToString v; lit "'" ])
    | Boolean -> Some(WExpr.If(v, lit "true", lit "false", strRef))
    | Numeral kind -> Some(literal ctx t kind v)
    | Named(tag, names) -> Some(nameOf ctx (tag v) names)
    | _ -> None

/// The layout of a value for `%A` (a `ShowHelpers.Shown`).
let rec private shown (ctx: Ctx) (t: Type) (v: WExpr) (depth: WExpr) : WExpr =
    let t = resolve ctx t
    let wt = mapTypeKnown ctx t
    let word (text: WExpr) = library ctx "word" [ text ]
    let ofPart (value: WExpr) (depth: WExpr) (part: Part) = shown ctx part.Type (part.Get value) depth
    let perType (body: WExpr -> WExpr -> WExpr) =
        let result = exprWType (word (lit ""))
        let name =
            shared ctx $"A|{typeKey t}|{wTypeKey wt}" [ "$v", wt; "$depth", WType.I32 ] result (function
                | [ value; depth ] ->
                    WExpr.If(WExpr.Unary(WUnaryOp.Eqz, depth, WType.I32), word (lit "..."), body value (sub depth (i32Const 1)), result)
                | _ -> word (lit "..."))
        WExpr.Call(name, [ v; depth ], result)
    let shape = shapeOf ctx t wt
    match shape with
    | Text -> library ctx "quoted" [ v ]
    | Nothing -> WExpr.Sequence [ v; word (lit "()") ]
    | Character | Boolean | Numeral _ | Named _ -> word ((leaf ctx t v shape).Value)
    | Fields fields ->
        perType (fun value depth ->
            let entries = fields |> List.map (fun (name, part) -> library ctx "field" [ lit name; ofPart value depth part ])
            library ctx "record" [ listed ctx entries ])
    | Items(isStruct, items) ->
        perType (fun value depth ->
            let entries = listed ctx (items |> List.map (ofPart value depth))
            if isStruct then library ctx "applied" [ lit "struct"; entries ] else library ctx "tupled" [ entries ])
    | Cases cases ->
        perType (fun value depth ->
            let applied (_, name: string, items: Part list) =
                library ctx "applied" [ lit name; listed ctx (items |> List.map (ofPart value depth)) ]
            let others, last = List.splitAt (cases.Length - 1) cases
            WExpr.SwitchInt(WExpr.TagOf value, others |> List.map (fun ((tag, _, _) as c) -> tag, applied c), applied last.Head,
                            exprWType (word (lit ""))))
    | Optional inner ->
        perType (fun value depth ->
            WExpr.If(WExpr.RefIsNull value, word (lit "None"),
                     library ctx "applied" [ lit "Some"; listed ctx [ ofPart value depth inner ] ],
                     exprWType (word (lit ""))))
    | Collection(name, shows, element, source) ->
        perType (fun value depth ->
            let items =
                walk ctx $"A*|{typeKey t}|{wTypeKey wt}" value element source (shows + 1) depth (fun head depth -> shown ctx element head depth)
            match name with
            | "list" -> library ctx "listOf" [ items ]
            | "array" -> library ctx "arrayOf" [ items ]
            | _ -> library ctx "collection" [ lit name; i32Const shows; items ])
    | Erased when exprWType v = WType.Ref(StringTypeIdx, false) -> word v
    | Erased -> word (numeral ctx t v)
    | Opaque -> word (unsupported ctx "`%A`" t)

/// `ToString` of a value: what `string x`, `x.ToString()`, `%O` and `$"{x}"` give.  `absent` is the text of a null (and of `None`) where the value stands.
let rec private text (ctx: Ctx) (absent: string) (t: Type) (v: WExpr) : WExpr =
    let t = resolve ctx t
    let wt = mapTypeKnown ctx t
    // what no shape covers: the value as its WebAssembly type has it.
    let asStored () =
        match exprWType v with
        | WType.Ref(idx, _) when idx = StringTypeIdx -> v
        | WType.Ref(idx, _) when idx = StringBuilderTypeIdx -> WExpr.Call(ctx.UseHelper "$sbToString", [ v ], strRef)
        | WType.Ref _ -> unsupported ctx "`ToString`" t
        | _ -> numeral ctx t v
    let perType (variant: string) (body: WExpr -> WExpr) =
        let name =
            shared ctx $"S{variant}|{typeKey t}|{wTypeKey wt}|{wTypeKey (exprWType v)}" [ "$v", exprWType v ] strRef (function
                | [ value ] -> body value
                | _ -> lit "")
        WExpr.Call(name, [ v ], strRef)
    let textOf (absent: string) (value: WExpr) (part: Part) = text ctx absent part.Type (part.Get value)
    let words (value: WExpr) (items: Part list) =
        listed ctx (items |> List.map (fun part -> library ctx "word" [ textOf "" value part ]))
    // the override of a class, a record or a union.
    let overridden =
        match t, exprWType v with
        | Type.DeclaredType(entity, _), WType.Ref _ when ctx.Functions.Exists(fun f -> f.Name = entity.FullName + "_ToString") ->
            Some(entity.FullName + "_ToString")
        | _ -> None
    match overridden with
    | Some func -> WExpr.Call(func, [ v ], strRef)
    | None ->
    match shapeOf ctx t wt with
    | Text ->
        match exprWType v with
        | WType.Ref(_, true) ->
            perType $"?{absent}" (fun s -> WExpr.If(WExpr.RefIsNull s, lit absent, WExpr.Cast(s, strRef), strRef))
        | _ -> v
    | Character -> charToString v
    | Boolean -> WExpr.If(v, lit "True", lit "False", strRef)
    | Nothing -> WExpr.Sequence [ v; lit "" ]
    | Named(tag, names) -> nameOf ctx (tag v) names
    | Numeral _ -> numeral ctx t v
    | Optional inner when hasLibrary ctx ->
        perType $"?{absent}" (fun value ->
            WExpr.If(WExpr.RefIsNull value, lit absent, concat ctx [ lit "Some("; textOf "null" value inner; lit ")" ], strRef))
    | (Fields _ | Cases _) when hasLibrary ctx ->
        perType "" (fun value -> library ctx "render" [ i32Const 80; shown ctx t value (i32Const printDepth) ])
    | Items(_, items) when hasLibrary ctx ->
        perType "" (fun value -> library ctx "joined" [ lit "("; lit ", "; lit ")"; words value items ])
    | Collection(name, _, element, source) when name <> "array" && name <> "seq" && hasLibrary ctx ->
        perType "" (fun value ->
            let items =
                walk ctx $"S*|{typeKey t}|{wTypeKey wt}" value element source 4 (i32Const printDepth) (fun head _ ->
                    library ctx "word" [ text ctx "null" element head ])
            library ctx "brief" [ lit (if name = "list" then "[" else name + " ["); items ])
    | _ -> asStored ()

/// Whether `shown` has a layout for every part of a value of this type.
let private showable (ctx: Ctx) (t: Type) : bool =
    let seen = System.Collections.Generic.HashSet<string>()
    let rec go (t: Type) =
        let t = resolve ctx t
        let parts (items: Part list) = items |> List.forall (fun p -> go p.Type)
        not (seen.Add(typeKey t))      // a recursive type is decided by its other parts
        || match shapeOf ctx t (mapTypeKnown ctx t) with
           | Opaque -> false
           | Fields fields -> parts (List.map snd fields)
           | Items(_, items) -> parts items
           | Cases cases -> cases |> List.forall (fun (_, _, items) -> parts items)
           | Optional inner -> go inner.Type
           | Collection(_, _, element, _) -> go element
           | _ -> true
    go t

/// The compiled `override this.Message` of an exception type, if it has one.
let messageOverride (ctx: Ctx) (owner: string) =
    ctx.Functions |> Seq.tryFind (fun f -> f.Name = owner + "_System.Exception.get_Message")

/// The `Message` of a new F# exception, as .NET has it: `override this.Message`, else its string field of that name, else its name applied to its fields,
/// laid out as `%A` lays out a union case.  `draft` is the exception without a message yet, for an override to read.  A message is made for every
/// exception, printed or not, so a field without a layout (a class, an `exn`) is `...` here and not an error.
let exceptionMessage (ctx: Ctx) (ent: Entity) (values: WExpr list) (draft: unit -> WExpr) : WExpr =
    let fields = List.zip (WasmGc.Runtime.Types.instanceFields ent) values
    let overridden = messageOverride ctx ent.FullName
    let named = fields |> List.tryFind (fun (f, v) -> f.Name = "Message" && exprWType v = strRef)
    let part (f: Field, v: WExpr) =
        if showable ctx f.FieldType then shown ctx f.FieldType v (i32Const printDepth) else library ctx "word" [ lit "..." ]
    match overridden, named with
    | Some get, _ -> WExpr.Call(get.Name, [ draft () ], get.Result)
    | None, Some(_, message) -> message
    | None, None when fields.IsEmpty || not (hasLibrary ctx) -> lit ent.DisplayName
    | None, None -> library ctx "render" [ i32Const 80; library ctx "applied" [ lit ent.DisplayName; listed ctx (List.map part fields) ] ]

/// `string x`, `x.ToString()`, `String(x)`.
let valueToString (ctx: Ctx) (t: Type) (v: WExpr) : WExpr = text ctx "" t v

// ── printf and interpolation holes ──────────────────────────────────────────

/// Convert one printf / interpolation hole value to a string.
///   %f %F     fixed decimals — `%.Nf`, default 6 (`$floatToFixed`)
///   %g %e     approximate: up to 6 significant digits (`$floatToStr`)
///   %b        true / false
///   %A        F#'s structured layout, to 80 columns, to the width given (`%120A`) or on no particular one (`%0A`)
///   %O, {x}   `ToString`
///   other     string as is; integers and floats by their runtime type
let private formatHole (ctx: Ctx) (spec: FormatSpec) (t: Type) (wv: WExpr) : WExpr =
    let is32 () = WExpr.Const(WConst.I32(if exprWType wv = WType.F32 then 1 else 0))
    let promote () =
        match exprWType wv with
        | WType.F64 -> wv
        | WType.F32 -> WExpr.Unary(WUnaryOp.PromoteF32, wv, WType.F64)
        | _ -> WExpr.Unary(WUnaryOp.ConvertI32S, wv, WType.F64)
    match spec.Conv with
    | 'f' | 'F' ->
        WExpr.Call(ctx.UseHelper "$floatToFixed", [ promote (); WExpr.Const(WConst.I32(defaultArg spec.Precision 6)) ], strRef)
    | 'g' | 'e' -> WExpr.Call(ctx.UseHelper "$floatToStr", [ promote (); is32 () ], strRef)
    | 'b' -> WExpr.If(wv, lit "true", lit "false", strRef)
    | 'c' -> charToString wv
    // %x %X %o: the two's-complement bits of a 32-bit integer
    | ('x' | 'X' | 'o') when exprWType wv = WType.I32 ->
        let bits, upper = (match spec.Conv with 'o' -> 3, 0 | 'X' -> 4, 1 | _ -> 4, 0)
        WExpr.Call(ctx.UseHelper "$uintToRadix", [ wv; WExpr.Const(WConst.I32 bits); WExpr.Const(WConst.I32 upper) ], strRef)
    | 'u' when exprWType wv = WType.I32 -> WExpr.Call(ctx.UseHelper "$uintToStr", [ wv ], strRef)
    | 'A' when hasLibrary ctx ->
        let t = resolve ctx t
        match leaf ctx t wv (shapeOf ctx t (mapTypeKnown ctx t)) with
        | Some word -> word
        | None ->
            let width = if spec.Width > 0 then spec.Width elif spec.Flags &&& 2 <> 0 then 0 else 80
            library ctx "render" [ i32Const width; shown ctx t wv (i32Const printDepth) ]
    | 'A' | 'O' -> text ctx "<null>" t wv
    | 'P' -> text ctx "" t wv
    | _ ->
        match exprWType wv with
        | WType.Ref(idx, _) when idx = StringTypeIdx -> wv
        | WType.Ref _ -> text ctx "" t wv
        | _ -> numeral ctx t wv

/// A printf field: the converted value, then sign flags and padding to the width (`$fmtPad`).  The width of `%A` is that of its layout.
let formatField (ctx: Ctx) (spec: FormatSpec) (t: Type) (wv: WExpr) : WExpr =
    let s = formatHole ctx spec t wv
    if spec.Conv = 'A' || (spec.Width = 0 && spec.Flags &&& 12 = 0) then s
    else
        let numeric = match spec.Conv with 's' | 'c' | 'b' | 'O' -> 0 | _ -> 16
        WExpr.Call(ctx.UseHelper "$fmtPad", [ s; WExpr.Const(WConst.I32 spec.Width); WExpr.Const(WConst.I32(spec.Flags ||| numeric)) ], strRef)
