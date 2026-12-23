module WasmGc.Transforms.TransformMemberDecl

open Fable
open Fable.AST
open Fable.AST.Fable
open WasmGc.Core.AST
open WasmGc.Runtime.Types
open WasmGc.Builder.Core

// ─────────────────────────────────────────────────────────────────
// Declaration translation
// ─────────────────────────────────────────────────────────────────

/// Transform a single Fable member declaration into a WasmIR function
let transformMemberDecl
    (ctx: Ctx)
    (eval: Ctx -> Fable.Expr -> WExpr)
    (decl: MemberDecl) : WFuncDecl =
    // Filter out unit parameters — WASM has no void param type.
    // Use mapTypeKnown to resolve record/DU params to GC struct refs.
    // The `obj` of `override x.Equals(o: obj)` is the other object itself: an `eqref`, so that `:? T as q` can test it (an `obj` elsewhere is a number here).
    let isObj (t: Fable.Type) = (match t with Fable.Type.Any -> true | Fable.Type.DeclaredType(e, _) -> e.FullName = "System.Object" | _ -> false)
    let isObjectEquals = (decl.Name = "Equals" || decl.Name.EndsWith "_Equals") && (match decl.Args with [ _; o ] -> isObj o.Type | _ -> false)
    let typeOf (a: Fable.Ident) =
        if isObjectEquals && isObj a.Type then WType.EqRef else mapTypeKnown ctx a.Type
    let params' =
        decl.Args
        |> List.choose (fun a ->
            let ty = typeOf a
            if ty = WType.Void then None
            else Some(a.Name, ty))
    let ctx' =
        (ctx, decl.Args)
        ||> List.fold (fun c a -> c.WithLocal(a.Name, typeOf a))
    let ctx' = { ctx' with CurrentFunc = Some decl.Name }
    let wBody = eval ctx' decl.Body // TODO: we should do this before we enter?!
    // Compute resultType AFTER body translation — the body may register DU types on-demand
    // (e.g. NewUnion for Result<T,E>) that must be visible for mapResultTypeKnown to return
    // the correct Ref type rather than the i32 fallback.
    let resultType = mapResultTypeKnown ctx decl.Body.Type

    // Tail call optimization: rewrite Call(f, args, t) in tail position to TailCall.
    // return_call reuses the current stack frame — critical for mutual recursion and
    // any deep call chain that Fable didn't already convert to a loop.
    // Only applies to non-void functions (void functions use return with no value).
    let wBody =
        if resultType <> WType.Void
        then WasmGc.Core.Traverse.markTailCalls resultType wBody
        else wBody
    {
        Name = decl.Name
        Params = params'
        Result = resultType
        Locals = [] // filled in later by local collection pass
        Body = wBody
        Exported = ctx.ExportFunctions
    }

