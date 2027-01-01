/// Fable-AST normalisation — runs ONCE per declaration, before any backend transform.
///
/// Why this exists
/// ───────────────
/// The backend (Fable → WExpr) makes two assumptions that Fable's own AST does not guarantee:
///
///   1. Binder names are unique per *function*.  WASM locals are flat (name → one slot) and
///      `FreeVars.collectFreeVars` works on names.  Fable only guarantees uniqueness per *scope*,
///      so sibling/nested `x`s (pipelines, decision-tree targets, shadowing, inlined bodies) end up as
///      one local with conflicting types, or as a capture analysis that confuses two different `x`.
///
///   2. `x |> List.f g` reaches the list/seq handlers as `Call(Import f, [g; list])`.
///      Fable reaches that shape by beta-reducing `CurriedApply(Lambda x → Call(f,[g; x]), [list])`;
///      the gate disables Fable's optimiser, so the pipe survives as a lambda that is allocated,
///      lifted into `$closure_N` and applied.  Inside the lifted body the handlers no longer see the
///      call in the shape they pattern-match on → WGC002 / WGC008 for *every* pipeline stage.
///
/// What it does
/// ────────────
///   Pass 1  uniquify   alpha-rename every binder (Let, LetRec, Lambda, Delegate, ForLoop, catch ident,
///                      decision-tree target idents, object-expr member args) so that each name is
///                      bound exactly once in a declaration.  Scope-aware; references follow renames.
///   Pass 2  beta       CurriedApply(Lambda p → b, a :: rest)  ⇒  Let(p, a, b rest)
///                      CurriedApply(Let(i, v, λ…), args)       ⇒  Let(i, v, apply λ args)
///                      Because pass 1 made binders unique, this is capture-free by construction and
///                      never needs to substitute `a` into `b` (evaluation order/once-only preserved).
///   Pass 3  inline     Let(f, λ…, body) with exactly one reference to `f`  ⇒  body[f := λ…]
///                      Let(f, toConsole(printf "…"), body)                  ⇒  body[f := …]   (every use)
///                      A generalised one (`let make x = Ok x` has the error for a type parameter) moves with the types its use states.
///                      Fable builds `x |> List.sumBy (fun g -> …)` as
///                          let arg = (fun g -> …) in fun list -> List.sumBy arg list
///                      so after pass 2 the call is `List.sumBy arg list` with `arg` an identifier.
///                      The list/seq/array handlers pattern-match a *literal* lambda argument, exactly
///                      what a direct call `List.sumBy (fun g -> …) list` gives them.  Creating a lambda
///                      has no effect, so moving it to its single use site is always sound (names are
///                      unique after pass 1, so nothing can be captured).  This is the one piece of
///                      Fable's `bindingBetaReduction` the backend depends on.
///   Pass 2b beta again  The lambda that pass 3 moved to its call is now `CurriedApply(Lambda p → b, a)`: reduced to `Let(p, a, b)`,
///                      so that a local generic function used once (`let count (xs: 'a list) = … in count names`) is a binding
///                      of a value of a known type, not a closure compiled with an unresolved `'a`.
///
/// Pure Fable.AST → Fable.AST; no FCS, no backend types.
namespace WasmGc.Transforms

open System.Collections.Generic
open WasmGc.Core
open Fable.AST.Fable
open Fable.Transforms // AutoOpen `AST` module: visit, visitFromInsideOut
open WasmGc.Transforms.Show

module FableNormalize =

    module Q = WasmGc.Util.FableQuery

    // ─────────────────────────────────────────────────────────────────
    // Names already present in a declaration (so fresh names never clash)
    // ─────────────────────────────────────────────────────────────────

    let private collectNames (seed: string seq) (body: Expr) : HashSet<string> =
        let names = HashSet<string>(seed)
        let add (i: Ident) = names.Add i.Name |> ignore

        body
        |> visitFromInsideOut (fun e ->
            match e with
            | IdentExpr i -> add i
            | Let(i, _, _) -> add i
            | ForLoop(i, _, _, _, _, _) -> add i
            | LetRec(bs, _) -> bs |> List.iter (fst >> add)
            | Lambda(a, _, _) -> add a
            | Delegate(args, _, _, _) -> List.iter add args
            | TryCatch(_, Some(i, _), _, _) -> add i
            | DecisionTree(_, targets) -> targets |> List.iter (fst >> List.iter add)
            | ObjectExpr(ms, _, _) -> ms |> List.iter (fun m -> List.iter add m.Args)
            | _ -> ()

            e)
        |> ignore

        names

    // ─────────────────────────────────────────────────────────────────
    // Pass 1 — unique binders
    // ─────────────────────────────────────────────────────────────────

    type private Env = Map<string, string>

    /// `this` idents are never renamed; everything else goes through the shared UniqueNamer.
    let private bind (namer: UniqueNamer) (env: Env) (id: Ident) : Ident * Env =
        if id.IsThisArgument then
            id, env
        else
            let name, env' = namer.Bind(env, id.Name)
            (if name = id.Name then id else { id with Name = name }), env'

    let private bindAll (namer: UniqueNamer) (env: Env) (ids: Ident list) : Ident list * Env =
        let rev, env' =
            ids
            |> List.fold
                (fun (acc, env) id ->
                    let id', env' = bind namer env id
                    id' :: acc, env')
                ([], env)

        List.rev rev, env'

    let rec private uniq (namer: UniqueNamer) (env: Env) (e: Expr) : Expr =
        let go = uniq namer env

        match e with
        | IdentExpr id ->
            match Map.tryFind id.Name env with
            | Some name when name <> id.Name -> IdentExpr { id with Name = name }
            | _ -> e

        | Let(id, value, body) ->
            let value = go value
            let id, env' = bind namer env (id)
            Let(id, value, uniq namer env' body)

        | LetRec(bindings, body) ->
            let ids, env' = bindAll namer env (bindings |> List.map fst)

            let bindings =
                List.map2 (fun id (_, value) -> id, uniq namer env' value) ids bindings

            LetRec(bindings, uniq namer env' body)

        | Lambda(arg, body, name) ->
            let arg, env' = bind namer env arg
            Lambda(arg, uniq namer env' body, name)

        | Delegate(args, body, name, tags) ->
            let args, env' = bindAll namer env args
            Delegate(args, uniq namer env' body, name, tags)

        | ForLoop(id, start, limit, body, isUp, range) ->
            let start = go start
            let limit = go limit
            let id, env' = bind namer env (id)
            ForLoop(id, start, limit, uniq namer env' body, isUp, range)

        | TryCatch(body, catch, finalizer, range) ->
            let catch =
                catch
                |> Option.map (fun (id, handler) ->
                    let id, env' = bind namer env (id)
                    id, uniq namer env' handler)

            TryCatch(go body, catch, Option.map go finalizer, range)

        | DecisionTree(expr, targets) ->
            let targets =
                targets
                |> List.map (fun (ids, target) ->
                    let ids, env' = bindAll namer env ids
                    ids, uniq namer env' target)

            DecisionTree(go expr, targets)

        | ObjectExpr(members, typ, baseCall) ->
            let members =
                members
                |> List.map (fun m ->
                    let args, env' = bindAll namer env m.Args
                    { m with Args = args; Body = uniq namer env' m.Body })

            ObjectExpr(members, typ, Option.map go baseCall)

        | _ -> visit go e

    // ─────────────────────────────────────────────────────────────────
    // Pass 2 — beta reduction of applied lambdas
    // ─────────────────────────────────────────────────────────────────

    let private isOpaque (t: Type) =
        match t with
        | GenericParam _
        | Any -> true
        | _ -> false

    let private subst (replacements: Map<string, Expr>) (e: Expr) =
        if Map.isEmpty replacements then
            e
        else
            e
            |> visitFromInsideOut (function
                | IdentExpr i when Map.containsKey i.Name replacements -> replacements.[i.Name]
                | other -> other)

    /// Can `e` be applied to arguments without evaluating anything but let-bound values?
    let rec private applicable (e: Expr) =
        match e with
        | Lambda _ -> true
        | Let(_, _, inner) -> applicable inner
        | _ -> false

    /// Bind lambda parameter `p` to argument `arg` around `body`.
    let private bindArg (p: Ident) (arg: Expr) (body: Expr) : Expr =
        match p.Type, arg with
        // unit parameters have no WASM representation: keep the argument's effects, drop the binding
        | Unit, Value(UnitConstant, _) -> subst (Map [ p.Name, Value(UnitConstant, None) ]) body
        | Unit, _ -> Sequential [ arg; subst (Map [ p.Name, Value(UnitConstant, None) ]) body ]
        // `fun x -> …` from an eta-expanded generic use site can still carry 'T: prefer the argument's type
        | pt, _ when isOpaque pt && not (isOpaque arg.Type) ->
            let p' = { p with Type = arg.Type }
            Let(p', arg, subst (Map [ p.Name, IdentExpr p' ]) body)
        | _ -> Let(p, arg, body)

    /// Inside-out step: children are already reduced.
    let rec private beta (e: Expr) : Expr =
        match e with
        | CurriedApply(Lambda(p, body, _), arg :: rest, t, r) ->
            let body =
                if List.isEmpty rest then body else beta (CurriedApply(body, rest, t, r))

            bindArg p arg body
        | CurriedApply(Let(i, v, inner), args, t, r) when applicable inner ->
            Let(i, v, beta (CurriedApply(inner, args, t, r)))
        | _ -> e

    // ─────────────────────────────────────────────────────────────────
    // Pass 3 — inline effect-free let-bound values (single-use lambdas, printf formatters)
    // ─────────────────────────────────────────────────────────────────

    let private countRefs (name: string) (e: Expr) : int =
        let n = ref 0

        e
        |> visitFromInsideOut (fun x ->
            match x with
            | IdentExpr i when i.Name = name -> n.Value <- n.Value + 1
            | _ -> ()

            x)
        |> ignore

        n.Value

    let private isLambda (e: Expr) =
        match e with
        | Lambda _
        | Delegate _ -> true
        | _ -> false

    /// Constants and immutable identifiers: evaluating them has no effect and yields the same value anywhere
    /// in their scope (a mutable identifier could be reassigned between the binding and a later use).
    let private isAtom (e: Expr) =
        match e with
        | IdentExpr i -> not i.IsMutable
        | Value((NumberConstant _ | StringConstant _ | BoolConstant _ | CharConstant _ | UnitConstant), _) -> true
        | _ -> false

    /// A value made of atoms only (`(1, "a")`, `[ 1; 2 ]`, `None`, a record literal): making it later has no effect that could be seen.
    let rec private isConstruction (e: Expr) =
        isAtom e
        || match e with
           | TypeCast(inner, _) -> isConstruction inner
           | Value((Null _ | NewOption(None, _, _) | NewList(None, _)), _) -> true
           | Value(NewOption(Some v, _, _), _) -> isConstruction v
           | Value(NewList(Some(head, tail), _), _) -> isConstruction head && isConstruction tail
           | Value((NewTuple(vs, _) | NewRecord(vs, _, _) | NewUnion(vs, _, _, _) | NewArray(ArrayValues vs, _, _)), _) -> List.forall isConstruction vs
           | _ -> false

    // ─────────────────────────────────────────────────────────────
    // What the uses of a generalised local say its type parameters are (passes 0 and 3).
    // ─────────────────────────────────────────────────────────────

    let private instanceOfApply (ident: Ident) (args: Expr list) (resultType: Type) : Map<string, Type> =
        TransformDispatch.unify ident.Type (List.foldBack (fun (a: Expr) acc -> Type.LambdaType(a.Type, acc)) args resultType) Map.empty

    let private instanceOfCall (ident: Ident) (info: CallInfo) (resultType: Type) : Map<string, Type> =
        TransformDispatch.unify ident.Type (Type.DelegateType(info.Args |> List.map (fun a -> a.Type), resultType)) Map.empty

    let private instanceOfName (ident: Ident) (use': Ident) : Map<string, Type> = TransformDispatch.unify ident.Type use'.Type Map.empty

    /// One instance per place that states one, in the order of the program: a call by its arguments and result, a name by its type.
    let private instancesOf (ident: Ident) (body: Expr) : Map<string, Type> list =
        let found : Map<string, Type> list ref = ref []
        body
        |> visitFromInsideOut (fun x ->
            (match x with
             | CurriedApply(IdentExpr id, args, resultType, _) when id.Name = ident.Name -> found.Value <- instanceOfApply ident args resultType :: found.Value
             | Call(IdentExpr id, info, resultType, _) when id.Name = ident.Name -> found.Value <- instanceOfCall ident info resultType :: found.Value
             | IdentExpr id when id.Name = ident.Name -> found.Value <- instanceOfName ident id :: found.Value
             | _ -> ())
            x)
        |> ignore
        List.rev found.Value

    /// A lambda moves to its one use with the types that use states: `let make x = Ok x` has the error for a type parameter of its own, and
    /// left at it the closure is not the one the use takes (an illegal cast when it is called).
    let private atItsUse (ident: Ident) (value: Expr) (body: Expr) : Expr =
        if not (hasGenericParam ident.Type) then value
        else
            let says (name: string, t: Type) : bool =
                match t with
                | Type.Any -> false
                | Type.GenericParam(parameter, _, _) -> parameter <> name   // itself: says nothing
                | _ -> true
            let stated = instancesOf ident body |> Seq.collect Map.toSeq |> Seq.filter says |> Map.ofSeq
            if stated.IsEmpty then value else replaceGenericArgs value stated

    /// Effect-free values the handlers must see at their use site.
    ///  * a literal lambda: moved to its single use (duplicating one would duplicate code and allocation); a
    ///    recursive one (`let rec f = fun … f …`) stays bound, its body names the binding
    ///  * a printf formatter, possibly partially applied to atoms: `printfn "%d %d" a b` reaches us as
    ///        let clo = toConsole(printf "…") in let clo_1 = clo a in clo_1 b
    ///    Nothing is printed before the last argument and the format is constant, so it is safe to
    ///    substitute at every use.
    let private inlinable (i: Ident) (value: Expr) (body: Expr) =
        not i.IsMutable
        && (match value with
            // (a formatter that stays bound with a value in it would format with what it has and be called with the rest)
            | Q.PrintfApply(_, _, applied) -> List.forall isAtom applied || countRefs i.Name body = 1 && List.forall isConstruction applied
            | _ -> isLambda value && countRefs i.Name body = 1 && countRefs i.Name value = 0)   // not a `let rec`

    /// Top-down on purpose: substituting `clo` exposes `let clo_1 = <formatter> a` one level further in,
    /// which must be looked at again (a bottom-up pass would already have passed it).
    let rec private inlinePure (e: Expr) : Expr =
        match e with
        | Let(i, value, body) when inlinable i value body -> inlinePure (subst (Map [ i.Name, (if isLambda value then atItsUse i value body else value) ]) body)
        | _ -> visit inlinePure e

    // ─────────────────────────────────────────────────────────────────
    // Pass 4 — inline single-use stream intermediates:  `xs |> List.map f |> List.filter g |> List.sum`  arrives as
    //     let a = map f xs in let b = filter g a in sum b
    // which hides the pipeline from the fusion in SeqFusion.  `a` moves into its only use when that use is the FIRST
    // thing evaluated afterwards (so the order of effects is unchanged) and is a direct argument of another
    // collection call.
    // ─────────────────────────────────────────────────────────────────

    let rec private stripCasts (e: Expr) = match e with TypeCast(inner, _) -> stripCasts inner | _ -> e

    /// `seq { 0 .. 5 .. 20 }` arrives as a cast of the range call to `seq<int>`: the cast does not make it another kind of value.
    let private isCollectionCall (e: Expr) =
        match stripCasts e with
        | Call(Import({ Path = path }, _, _), _, _, _) ->
            (match System.IO.Path.GetFileNameWithoutExtension path with
             | "Seq" | "List" | "Array" | "Range" -> true
             | _ -> false)
        | _ -> false

    /// Arguments evaluated before `name` is read must not have effects: atoms and lambdas only.
    let private inertArg (e: Expr) = isAtom e || isLambda e || (match e with Value _ -> true | _ -> false)

    /// Is `name` read, exactly once, as a direct argument of the FIRST collection call `e` evaluates?
    let rec private usedFirstByCall (name: string) (e: Expr) : bool =
        match e with
        | Call(_, info, _, _) when isCollectionCall e ->
            let isName = function IdentExpr i when i.Name = name -> true | _ -> false
            let beforeIt = info.Args |> List.takeWhile (not << isName)
            info.Args |> List.exists isName && List.forall inertArg beforeIt && countRefs name e = 1
        | Let(_, value, rest) -> usedFirstByCall name value && countRefs name rest = 0
        | TypeCast(inner, _) -> usedFirstByCall name inner
        | _ -> false

    /// Does `t` mention a type parameter?
    let rec private mentionsTypeParam (t: Type) =
        match t with
        | GenericParam _ -> true
        | _ -> t.Generics |> List.exists mentionsTypeParam

    let rec private inlineStreams (e: Expr) : Expr =
        match e with
        // `let x = (let y = a in b) in c`  ⇒  `let y = a in let x = b in c`   (binder names are unique, nothing is captured)
        // Not when `y` is of a generic type (`items: 'a list`, what an inlined local generic function leaves): the backend reads the
        // type arguments off the value it is bound to, for the extent of `b` only — `c` may hold another local function whose `'a` is a different type.
        | Let(i, Let(j, a, b), body) when not (mentionsTypeParam j.Type) -> inlineStreams (Let(j, a, Let(i, b, body)))
        | Let(i, value, body) when not i.IsMutable && isCollectionCall value && usedFirstByCall i.Name body ->
            inlineStreams (subst (Map [ i.Name, value ]) body)
        | _ -> visit inlineStreams e

    // ─────────────────────────────────────────────────────────────────
    // Pass 5 — `for x in xs do body` over a list or an array.
    //     let e = getEnumerator xs in try while e.MoveNext() do (let x = e.Current in body) finally dispose e
    // is an iterator protocol the backend has no object for; as `List.iter (fun x -> body) xs` it becomes a plain loop
    // (the handlers inline the literal lambda, so mutable locals of the loop body keep working).
    // ─────────────────────────────────────────────────────────────────

    let rec private foreachLoops (e: Expr) : Expr =
        match e with
        | Let(_, Call(Import({ Selector = "getEnumerator" }, _, _), info, _, _),
              TryCatch(WhileLoop(_, Let(x, _, body), _), None, Some _, _)) when (match info.Args with [ _ ] -> true | _ -> false) ->
            let src = stripCasts info.Args.Head
            let iterate stem =
                Call(Import({ Selector = "iterate"; Path = $"./{stem}.fs"; Kind = LibraryImport(LibraryImportInfo.Create()) }, Any, None),
                     CallInfo.Create(args = [ Lambda(x, foreachLoops body, None); src ]), Unit, None)
            (match src.Type with
             | Type.List _ -> iterate "List"
             // a ResizeArray is a struct of its data and its length: ResizeArrayOps compiles this `iterate` before the array handler sees it
             | Type.Array(_, ArrayKind.ResizeArray) -> iterate "Array"
             | Type.Array _ -> iterate "Array"
             // a seq is a list here
             | Type.DeclaredType(ent, [ _ ]) when ent.FullName = "System.Collections.Generic.IEnumerable`1" -> iterate "Seq"
             // a Set or a Map: over its bindings in key order, as a list of them (a Map's are pairs, what a `KeyValuePair` is here)
             | Type.DeclaredType(ent, args) when WasmGc.Runtime.Types.libraryTypeName ent.FullName <> ent.FullName ->
                 let stem, elem = if args.Length = 2 then "Map", Type.Tuple(args, false) else "Set", args.Head
                 let bindings = Call(Import({ Selector = "toList"; Path = $"./{stem}.fs"; Kind = LibraryImport(LibraryImportInfo.Create()) }, Any, None), CallInfo.Create(args = [ src ]), Type.List elem, None)
                 Call(Import({ Selector = "iterate"; Path = "./List.fs"; Kind = LibraryImport(LibraryImportInfo.Create()) }, Any, None),
                      CallInfo.Create(args = [ Lambda(x, foreachLoops body, None); bindings ]), Unit, None)
             | _ -> visit foreachLoops e)
        | _ -> visit foreachLoops e

    // ─────────────────────────────────────────────────────────────────
    // Pass 6 — `{ s with X = x }` on a struct record: F# reads the unchanged fields through
    //     let inputRecord: byref<S, InOut> = s      (an alias of the value, not a cell holding it)
    // The backend reads a `byref` as the single-field cell of `&v`, so `inputRecord.R` found no such field.  An alias whose
    // value is no cell itself is the value: the binder takes the value's type (names are unique after pass 1).
    // ─────────────────────────────────────────────────────────────────

    let private isCellType (t: Type) =
        match t with
        | Type.DeclaredType(ent, _) -> WasmGc.Runtime.Types.isRefCellEntity ent.FullName
        | _ -> false

    let rec private unalias (e: Expr) : Expr =
        match e with
        | Let(i, value, body) when not i.IsMutable && isCellType i.Type && not (isCellType value.Type) && value.Type <> Type.Any ->
            let retype (x: Expr) =
                match x with
                | IdentExpr id when id.Name = i.Name -> IdentExpr { id with Type = value.Type }
                | _ -> x
            Let({ i with Type = value.Type }, unalias value, unalias (visitFromInsideOut retype body))
        // The other way round: the `this` of an inline member of a struct is bound to the value (`let v_1: S = v`), and its uses are typed `inref<S>`.  A cell
        // type would be read as a single-field box, so `v_1.X` found no such field and read 0.  A use of the binder as a view of its own type is the binder's type.
        | Let(i, value, body) when i.IsThisArgument && not i.IsMutable && not (isCellType i.Type) ->
            let isView (t: Type) =
                match t with
                | Type.DeclaredType(_, inner :: _) -> isCellType t && inner = i.Type
                | _ -> false
            let retype (x: Expr) =
                match x with
                | IdentExpr id when id.Name = i.Name && isView id.Type -> IdentExpr { id with Type = i.Type }
                | _ -> x
            Let(i, unalias value, unalias (visitFromInsideOut retype body))
        | _ -> visit unalias e

    // ─────────────────────────────────────────────────────────────────
    // Pass 7 — a tuple that is only taken apart:
    //     let matchValue = (d.TryGetValue(k, &outArg), outArg) in … matchValue.Item1 … matchValue.Item2 …
    // is `match d.TryGetValue k with | true, v -> … | _ -> …`.  Nobody needs the tuple: each element becomes a binding of
    // its own, and an element that is a variable nobody assigns afterwards is read in place — so `outArg`, which holds
    // null after a miss, is only read in the arm that has it (a null cannot be stored in a tuple of non-null references,
    // and the allocation is saved too).
    // ─────────────────────────────────────────────────────────────────

    let private assignedNames (e: Expr) : Set<string> =
        let names = HashSet<string>()
        e
        |> visitFromInsideOut (fun x ->
            (match x with
             | Expr.Set(IdentExpr i, _, _, _, _) -> names.Add i.Name |> ignore
             | _ -> ())
            x)
        |> ignore
        Set.ofSeq names

    let rec private scalarTuples (e: Expr) : Expr =
        match e with
        | Let(tup, (Value(NewTuple(elems, _), _) as tuple), body) when not tup.IsMutable ->
            // the body first: a pattern over several values binds a tuple of them that nobody reads, and its mention of this one must not keep this one
            let body = scalarTuples body
            let isElementGet (x: Expr) = match x with Get(IdentExpr i, TupleIndex _, _, _) -> i.Name = tup.Name | _ -> false
            let gets = ref 0
            body |> visitFromInsideOut (fun x -> (if isElementGet x then gets.Value <- gets.Value + 1); x) |> ignore
            if countRefs tup.Name body <> gets.Value then Let(tup, visit scalarTuples tuple, body)   // the tuple itself is used: keep it
            else
                let assigned = assignedNames body
                // (element, the name it is read by, whether it needs a binding of its own)
                let slots =
                    elems
                    |> List.mapi (fun k el ->
                        match el with
                        | IdentExpr x when not (assigned.Contains x.Name) -> x, None
                        | _ ->
                            let id = { tup with Name = sprintf "%s$%d" tup.Name k; Type = el.Type }
                            id, Some el)
                let read (x: Expr) =
                    match x with
                    | Get(IdentExpr i, TupleIndex k, _, _) when i.Name = tup.Name && k < slots.Length -> IdentExpr(fst slots.[k])
                    | _ -> x
                let body' = body |> visitFromInsideOut read
                List.foldBack (fun (id, bound) acc -> match bound with Some el -> Let(id, scalarTuples el, acc) | None -> acc) slots body'
        | _ -> visit scalarTuples e

    // ─────────────────────────────────────────────────────────────────
    // Entry points
    // ─────────────────────────────────────────────────────────────────

    /// `Option.toList o` reaches the backend as `List.ofArray (Option.toArray o)`, and Fable types that inner call as an array of the
    /// whole result (`int list array` for an `int option`).  The array a call of `Option.toArray` gives is of the option's element
    /// type, whoever calls it; the conversion to a list reads the element type off the array it is given.
    let private optionToArrayType (e: Expr) : Expr =
        match e with
        | Call(Import({ Selector = "toArray"; Path = path } as imp, importType, importRange), ({ Args = [ arg ] } as info), Type.Array(_, kind), range)
            when System.IO.Path.GetFileNameWithoutExtension path = "Option" ->
            match arg.Type with
            | Type.Option(elemT, _) -> Call(Import(imp, importType, importRange), info, Type.Array(elemT, kind), range)
            | _ -> e
        | _ -> e

    // ─────────────────────────────────────────────────────────────
    // Pass 8 — a local whose type has an unresolved type argument.
    //     let r = Ok n          // F# generalises it: `Result<int, 'e>`
    //     g r                   // the use is the instance it asks for: `Result<int, string>`
    // Fable gives the binder `Any` for the `'e`, the use says `string`, and the backend builds the struct of `Result<int, Any>` for the value and passes it where the struct of
    // `Result<int, string>` is expected: a module that does not validate.  The binder and the value that makes it take the type that their uses state (when all of them state the
    // same one).  Only a value that says its type arguments itself (a union case, a record, an option, a list) can be given them.
    // ─────────────────────────────────────────────────────────────

    /// `b` (the type of a binder) with each `Any` that is a type argument replaced by what `u` (the type of a use) has there; `None` when the two do not have the same shape.
    let rec private refineType (top: bool) (b: Type) (u: Type) : Type option =
        let all (pairs: (Type * Type) list) : Type list option =
            let refined = pairs |> List.map (fun (x, y) -> refineType false x y)
            if refined |> List.forall Option.isSome then Some(refined |> List.map Option.get) else None
        match b, u with
        | Type.Any, Type.Any -> Some b
        | Type.Any, _ -> if top then None else Some u
        | Type.DeclaredType(e1, a1), Type.DeclaredType(e2, a2) when e1.FullName = e2.FullName && a1.Length = a2.Length ->
            all (List.zip a1 a2) |> Option.map (fun args -> Type.DeclaredType(e1, args))
        | Type.Option(x, k), Type.Option(y, _) -> refineType false x y |> Option.map (fun t -> Type.Option(t, k))
        | Type.List x, Type.List y -> refineType false x y |> Option.map Type.List
        | Type.Array(x, k), Type.Array(y, _) -> refineType false x y |> Option.map (fun t -> Type.Array(t, k))
        | Type.Tuple(xs, k), Type.Tuple(ys, _) when xs.Length = ys.Length -> all (List.zip xs ys) |> Option.map (fun ts -> Type.Tuple(ts, k))
        | _ -> if b = u then Some b else None

    /// The value with the type `t` that it makes, when it is a constructor that says its type arguments (`None` for any other expression).
    let private retype (value: Expr) (t: Type) : Expr option =
        match value, t with
        | Value(NewUnion(vals, tag, ent, genArgs), r), Type.DeclaredType(_, args) when args.Length = genArgs.Length -> Some(Value(NewUnion(vals, tag, ent, args), r))
        | Value(NewRecord(vals, ent, genArgs), r), Type.DeclaredType(_, args) when args.Length = genArgs.Length -> Some(Value(NewRecord(vals, ent, args), r))
        | Value(NewOption(v, _, isStruct), r), Type.Option(elem, _) -> Some(Value(NewOption(v, elem, isStruct), r))
        | Value(NewList(ht, _), r), Type.List elem -> Some(Value(NewList(ht, elem), r))
        | _ -> None

    let rec private hasAnyArg (t: Type) : bool =
        match t with
        | Type.DeclaredType(_, args) -> args |> List.exists (fun a -> a = Type.Any || hasAnyArg a)
        | Type.Option(x, _) | Type.List x | Type.Array(x, _) -> x = Type.Any || hasAnyArg x
        | Type.Tuple(xs, _) -> xs |> List.exists (fun a -> a = Type.Any || hasAnyArg a)
        | _ -> false

    let private refineLocal (e: Expr) : Expr =
        match e with
        | Let(ident, value, body) when not ident.IsMutable && hasAnyArg ident.Type && hasAnyArg value.Type ->
            let uses : Type list ref = ref []
            body |> visitFromInsideOut (fun x -> (match x with IdentExpr id when id.Name = ident.Name -> uses.Value <- id.Type :: uses.Value | _ -> ()); x) |> ignore
            let refined = uses.Value |> List.map (refineType true ident.Type)
            match refined with
            | Some first :: rest when first <> ident.Type && rest |> List.forall (fun r -> r = Some first) ->
                match retype value first with
                | Some value' -> Let({ ident with Type = first }, value', body)
                | None -> e
            | _ -> e
        | _ -> e

    // ─────────────────────────────────────────────────────────────
    // Pass 0 — a local generic function used at several types.
    //     let delayed (k: 'a -> unit) = fun r -> queue.Add(fun () -> k r)
    //     delayed f1   // f1 : int -> unit
    //     delayed f2   // f2 : string -> unit
    // The backend compiles a local generic lambda once, with the instance that its uses state, so two instances are one closure signature that fits neither (an illegal cast when the
    // first is called with the second's closure).  Each distinct instance gets a copy of the function with a name of its own, and its uses call that copy; run before the uniquify pass,
    // which gives the binders inside each copy their own names.  A function used at one instance, or at none that is known, is left as it is.
    // ─────────────────────────────────────────────────────────────

    let private specialiseLocal (e: Expr) : Expr =
        match e with
        | Let(ident, (Lambda _ | Delegate _ as value), body) when not ident.IsMutable && hasGenericParam ident.Type ->
            // a use that states every type parameter it has (and not by naming a parameter of the function it is in)
            let known (m: Map<string, Type>) : bool = not m.IsEmpty && m |> Map.forall (fun _ t -> t <> Type.Any && not (hasGenericParam t))
            let distinct = instancesOf ident body |> List.filter known |> List.distinct
            if distinct.Length < 2 then e
            else
                let names = distinct |> List.mapi (fun i m -> m, (if i = 0 then ident.Name else ident.Name + "$s" + string (i + 1)))
                let renamed (id: Ident) (m: Map<string, Type>) : Ident option =
                    if not (known m) then None
                    else
                        match names |> List.tryFind (fun (k, _) -> k = m) with
                        | Some(_, name) when name <> id.Name -> Some { id with Name = name }
                        | _ -> None
                let rewritten =
                    body
                    |> visitFromInsideOut (fun x ->
                        match x with
                        | CurriedApply(IdentExpr id, args, resultType, range) when id.Name = ident.Name ->
                            (match renamed id (instanceOfApply ident args resultType) with
                             | Some id' -> CurriedApply(IdentExpr id', args, resultType, range)
                             | None -> x)
                        | Call(IdentExpr id, info, resultType, range) when id.Name = ident.Name ->
                            (match renamed id (instanceOfCall ident info resultType) with
                             | Some id' -> Call(IdentExpr id', info, resultType, range)
                             | None -> x)
                        | IdentExpr id when id.Name = ident.Name ->
                            (match renamed id (instanceOfName ident id) with
                             | Some id' -> IdentExpr id'
                             | None -> x)
                        | _ -> x)
                // each copy has the types of its instance in place of the type parameters (a parameter has one name in the whole function: two copies that kept it would be told apart by nothing)
                let copy (name: string, m: Map<string, Type>) (inner: Expr) : Expr =
                    Let({ ident with Name = name; Type = resolveInlineType m ident.Type }, replaceGenericArgs value m, inner)
                names |> List.rev |> List.fold (fun inner (m, name) -> copy (name, m) inner) rewritten
        | _ -> e

    // ─────────────────────────────────────────────────────────────────
    // Omitted optional arguments
    // ─────────────────────────────────────────────────────────────────

    /// Fable drops the trailing `None`s of omitted optional arguments (`Page text` for `Page(text, ?pictures)`), since JavaScript fills a missing argument with `undefined`.  A WebAssembly call
    /// takes every parameter: the signature the call carries says which are missing, and they are written back.  A host import keeps the arguments the program gave.
    let private restoreOmitted =
        visitFromInsideOut (function
            | Call(callee, info, typ, range) as call when info.SignatureArgTypes.Length > info.Args.Length ->
                let isHost = match callee with Import(import, _, _) -> Q.isHostImport import | _ -> false
                let missing = info.SignatureArgTypes |> List.skip info.Args.Length
                let none = missing |> List.choose (function Type.Option(inner, isStruct) -> Some(Value(NewOption(None, inner, isStruct), None)) | _ -> None)
                if isHost || none.Length <> missing.Length then call
                else Call(callee, { info with Args = info.Args @ none }, typ, range)
            | e -> e)

    /// Normalise one function body. `paramNames` are bound by the caller (function arguments).
    let normalizeBody (paramNames: string list) (body: Expr) : Expr =
        let body = body |> restoreOmitted |> visitFromInsideOut specialiseLocal
        let namer = UniqueNamer.Create(collectNames paramNames body, paramNames)

        body
        |> uniq namer Map.empty
        |> visitFromInsideOut beta
        |> inlinePure
        // moving a single-use lambda to its call (`let f = fun x -> … in f a`) makes a redex that the first pass has already gone past
        |> visitFromInsideOut beta
        |> unalias
        |> visitFromInsideOut optionToArrayType
        |> visitFromInsideOut refineLocal

    /// Apply `f paramNames body` to every function body of a declaration.
    let rec private mapBodies (f: string list -> Expr -> Expr) (decl: Declaration) : Declaration =
        let member' (m: MemberDecl) = { m with Body = f (m.Args |> List.map (fun a -> a.Name)) m.Body }
        match decl with
        | ModuleDeclaration m -> ModuleDeclaration { m with Members = List.map (mapBodies f) m.Members }
        | ActionDeclaration a -> ActionDeclaration { a with Body = f [] a.Body }
        | MemberDeclaration m -> MemberDeclaration(member' m)
        | ClassDeclaration c ->
            ClassDeclaration
                { c with
                    Constructor = Option.map member' c.Constructor
                    BaseCall = Option.map (f []) c.BaseCall
                    AttachedMembers = List.map member' c.AttachedMembers }

    let normalizeDeclaration (decl: Declaration) : Declaration = mapBodies normalizeBody decl

    /// Runs AFTER Fable's uncurrying (the calls have their final shape then): single-use stream intermediates move
    /// into the call that consumes them, which is what exposes a pipeline to the fusion.  Twice: `for x in 0 .. 2 .. 9`
    /// becomes `Seq.iterate f range` only in the middle, and then the range moves into it.
    /// Tuples that are only taken apart go away here too: `d.TryGetValue(k, &v)` becomes the tuple `(found, v)` only in
    /// Fable's own transforms.
    let finishDeclaration (decl: Declaration) : Declaration = mapBodies (fun _ -> inlineStreams >> foreachLoops >> inlineStreams >> scalarTuples) decl

    /// The `this` of a member (and of the constructor) of a struct is typed as a reference to it (`byref<S>`), which the back end reads as a
    /// ref cell, while a caller hands over the value.  A struct is a reference here already, so `this` is the value.  Other byrefs are cells.
    let structThis (isStruct: EntityRef -> bool) (decls: Declaration list) : Declaration list =
        let value (t: Type) =
            match t with
            | Type.DeclaredType(cell, (Type.DeclaredType(entity, _) as inner) :: _)
                when WasmGc.Runtime.Types.isRefCellEntity cell.FullName && isStruct entity -> Some inner
            | _ -> None
        let ident (id: Ident) =
            match value id.Type with
            | Some inner when id.IsThisArgument -> { id with Type = inner }
            | _ -> id
        let retype =
            visitFromInsideOut (function
                | IdentExpr id -> IdentExpr(ident id)
                | Value(ThisValue t, range) as e -> value t |> Option.fold (fun _ inner -> Value(ThisValue inner, range)) e
                | e -> e)
        let member' (m: MemberDecl) = { m with Args = List.map ident m.Args; Body = retype m.Body }
        let rec declaration = function
            | ModuleDeclaration m -> ModuleDeclaration { m with Members = List.map declaration m.Members }
            | ActionDeclaration a -> ActionDeclaration { a with Body = retype a.Body }
            | MemberDeclaration m -> MemberDeclaration(member' m)
            | ClassDeclaration c ->
                ClassDeclaration { c with Constructor = Option.map member' c.Constructor; AttachedMembers = List.map member' c.AttachedMembers }
        List.map declaration decls

    /// What the back end knows about the structs of a program.
    type Structs =
        { IsStruct: EntityRef -> bool
          /// The entity, type arguments and fields of a record struct that has a mutable field: what a write to it copies
          Copied: Type -> (EntityRef * Type list * (string * Type) list) option
          Refuse: string -> unit }

    /// A struct is a value: .NET copies it, so a write to a field must not reach the other holders of the same value.  A record struct is a
    /// reference here, so `x.F <- v` makes the new value and puts it where the old one was (`x <- { x with F = v }`): a mutable binding or
    /// module value, a field, an array element, a byref.  And a member or a field of a struct that is reached through a byref is that of the
    /// value in the cell (Fable names it on the reference itself, as an address).  Run after `structThis`.
    let structValues (structs: Structs) (decls: Declaration list) : Declaration list =
        let contents = FieldInfo.Create "contents"
        let isCell = function
            | Type.DeclaredType(cell, _) -> WasmGc.Runtime.Types.isRefCellEntity cell.FullName
            | _ -> false
        // the object of a field or of a member: the value, not the address of the place that holds it
        let value (e: Expr) =
            match e with
            // `&total` of a static or module value, `&x.Inner` of a field: the address is read as what it reads
            | Call(Import(info, _, _), { Args = [ (Delegate(_, held, _, _) | Lambda(_, held, _)); _ ] }, _, _)
                when info.Selector = "FSharpRef" && (match held.Type with Type.DeclaredType(t, _) -> structs.IsStruct t | _ -> false) -> held
            | _ ->
            match e.Type with
            | Type.DeclaredType(_, (Type.DeclaredType(entity, _) as inner) :: _) when isCell e.Type && structs.IsStruct entity ->
                Get(e, contents, inner, None)
            | _ -> e
        let isElement (callee: Expr) =
            match callee with
            | Import(info, _, _) -> info.Selector = "item" && info.Path.EndsWith "Array.fs"
            | _ -> false

        let temps = ref 0
        let once (e: Expr) (use': Expr -> Expr) =
            match e with
            | IdentExpr _ | Value((ThisValue _ | NumberConstant _ | BoolConstant _), _) -> use' e
            | _ ->
                temps.Value <- temps.Value + 1
                let id =
                    { Name = $"copy${temps.Value}"; Type = e.Type; IsMutable = false; IsThisArgument = false; IsCompilerGenerated = true; Range = None; IsInlineIfLambda = false }
                Let(id, e, use' (IdentExpr id))

        // `location` with what it is made of evaluated once: the same place, safe to read and then to write
        let rec settle (location: Expr) (use': Expr -> Expr) : Expr =
            match location with
            | IdentExpr _ -> use' location
            | Get(owner, FieldGet info, typ, range) when (structs.Copied owner.Type).IsSome -> settle owner (fun o -> use' (Get(o, FieldGet info, typ, range)))
            | Get(owner, FieldGet info, typ, range) -> once owner (fun o -> use' (Get(o, FieldGet info, typ, range)))
            | Get(array, ExprGet index, typ, range) -> once array (fun a -> once index (fun i -> use' (Get(a, ExprGet i, typ, range))))
            | Call(item, ({ Args = [ index; array ] } as call), typ, range) when isElement item ->
                once array (fun a -> once index (fun i -> use' (Call(item, { call with Args = [ i; a ] }, typ, range))))
            | _ -> once location use'

        let rec store (location: Expr) (v: Expr) : Expr option =
            match location with
            // only a mutable binding holds what is written; a temporary, or an element read through a call (`grid.[i,j]`), has no place to write back to
            | IdentExpr id when id.IsMutable && not id.IsThisArgument -> Some(Set(location, ValueSet, location.Type, v, None))
            | Get(owner, FieldGet info, typ, _) when info.Name = "contents" && isCell owner.Type -> Some(Set(owner, FieldSet info.Name, typ, v, None))
            | Get(owner, FieldGet info, typ, _) -> Some(setField owner info.Name typ v)
            | Get(array, ExprGet index, typ, _) -> Some(Set(array, ExprSet index, typ, v, None))
            | Call(item, { Args = [ index; array ] }, typ, _) when isElement item -> Some(Set(array, ExprSet index, typ, v, None))
            | _ -> None

        and setField (owner: Expr) (name: string) (typ: Type) (v: Expr) : Expr =
            let inPlace = Set(owner, FieldSet name, typ, v, None)
            match structs.Copied owner.Type with
            | None -> inPlace
            | Some(entity, args, fields) ->
                let written =
                    settle owner (fun place ->
                        once v (fun v ->
                            let values = [ for field, t in fields -> if field = name then v else Get(place, FieldInfo.Create field, t, None) ]
                            match store place (Value(NewRecord(values, entity, args), None)) with
                            | Some stored -> stored
                            | None ->
                                structs.Refuse entity.FullName
                                inPlace))
                written

        let rewrite =
            visitFromInsideOut (function
                | Get(owner, FieldGet info, typ, range) when info.Name <> "contents" -> Get(value owner, FieldGet info, typ, range)
                | Set(owner, FieldSet name, typ, v, _) when name <> "contents" -> setField (value owner) name typ v
                // `this <- …` in a member of a struct would only rebind the parameter
                | Set(IdentExpr id, ValueSet, _, _, _) as e when id.IsThisArgument && (match id.Type with Type.DeclaredType(t, _) -> structs.IsStruct t | _ -> false) ->
                    structs.Refuse(match id.Type with Type.DeclaredType(t, _) -> t.FullName | _ -> id.Name)
                    e
                | Call(callee, ({ ThisArg = Some self } as call), typ, range) -> Call(callee, { call with ThisArg = Some(value self) }, typ, range)
                | e -> e)

        List.map (mapBodies (fun _ -> rewrite)) decls

    /// A static field of a type (`static let`, `static member val`, `static val`) is a module value under another name.  Fable reads and
    /// writes it as a field of the type's name (`H.Count@`); here it becomes the mutable value `<file>_H_Count@`, so that globals,
    /// initialisation order and closures treat it like any other.  Returns the declarations, the fields of each type (by its
    /// declaration name), and the generic types among them: .NET keeps a field per instantiation, which one global cannot do.
    let staticFields (file: string) (isGeneric: EntityRef -> bool) (decls: Declaration list) : Declaration list * Map<string, (string * Type) list> * string list =
        let rec classes decls =
            decls |> List.collect (function
                | ClassDeclaration c -> [ c.Name, c.Entity ]
                | ModuleDeclaration m -> classes m.Members
                | _ -> [])
        let owners = Map.ofList (classes decls)
        let fields = System.Collections.Generic.Dictionary<string, string * Type>()   // global name → (type's name, field type)
        let generic = System.Collections.Generic.HashSet<string>()

        let field (owner: Ident) (name: string) (typ: Type) =
            let entity = owners.[owner.Name]
            if isGeneric entity then generic.Add entity.FullName |> ignore
            let id = { owner with Name = $"{file}_{owner.Name}_{name}"; Type = typ; IsMutable = true }
            fields.TryAdd(id.Name, (owner.Name, typ)) |> ignore
            id

        let isOwner (i: Ident) = i.Type = Type.Any && owners.ContainsKey i.Name
        let rewrite =
            visitFromInsideOut (function
                | Get(IdentExpr owner, FieldGet info, typ, _) when isOwner owner ->
                    if typ = Type.Unit then Value(UnitConstant, None) else IdentExpr(field owner info.Name typ)
                | Set(IdentExpr owner, FieldSet name, typ, value, range) when isOwner owner ->
                    if typ = Type.Unit then value else Set(IdentExpr(field owner name typ), ValueSet, typ, value, range)
                | e -> e)

        let decls = if owners.IsEmpty then decls else List.map (mapBodies (fun _ -> rewrite)) decls
        let byType =
            (Map.empty, fields)
            ||> Seq.fold (fun m (KeyValue(name, (owner, typ))) -> Map.add owner ((name, typ) :: (Map.tryFind owner m |> Option.defaultValue [])) m)
        decls, byType, List.ofSeq generic

    /// Is the mutable local `name` both assigned and used inside a closure within `body`? (The analysis is in FreeVars, which the fusion of comprehensions needs as well.)
    let capturedAndAssigned (name: string) (body: Expr) : bool = WasmGc.Runtime.FreeVars.capturedAndAssigned name body

    /// Names that are assigned (`x <- …` on an identifier) anywhere in the declaration.  A module-level value
    /// among them is a mutable variable: it lives in a wasm global instead of being recomputed at every reference.
    let assignedIdents (decl: Declaration) : Set<string> =
        let names = System.Collections.Generic.HashSet<string>()
        let scan (_: string list) (body: Expr) : Expr =
            body
            |> visitFromInsideOut (fun x ->
                (match x with
                 | Expr.Set(IdentExpr i, ValueSet, _, _, _) -> names.Add i.Name |> ignore
                 | _ -> ())
                x)
            |> ignore
            body
        mapBodies scan decl |> ignore
        Set.ofSeq names
