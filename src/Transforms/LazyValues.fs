/// `lazy e`, `Lazy<'T>(factory)` and `Lazy.CreateFromValue`: a struct of the value and the function that still has to make it, null once it has.
///
/// As on .NET the function runs once.  Unlike .NET an exception it raises is not kept: the next read runs it again.
module WasmGc.Transforms.LazyValues

open Fable
open WasmGc.Core.AST
open WasmGc.Runtime.Types

let private factoryType = WType.Ref(AnyFnTypeIdx, true)

let private structOf (lazyType: WType) : int =
    match lazyType with
    | WType.Ref(idx, _) -> idx
    | other -> failwithf "LazyValues: a lazy value is a struct, not %A" other

/// A lazy value that will call `factory`.
let create (ctx: Ctx) (lazyType: WType) (factory: WExpr) : WExpr =
    let idx = structOf lazyType
    let empty =
        match ctx.TypeDefs.[idx].Def with
        | WTypeDef.Struct(value :: _, _) when value.Type <> WType.Void ->
            FSharpCoreReplacements.tryHandleDefaultOf ctx [] value.Type |> Option.defaultValue WExpr.Nop
        | _ -> WExpr.Nop
    WExpr.StructNew(idx, [ empty; factory ], lazyType)

/// A lazy value that already has its value.
let ofValue (lazyType: WType) (value: WExpr) : WExpr =
    WExpr.StructNew(structOf lazyType, [ value; WExpr.Const(WConst.Null factoryType) ], lazyType)

let isValueCreated (lazyValue: WExpr) : WExpr = WExpr.RefIsNull(WExpr.StructGet(lazyValue, 1, factoryType))

/// `.Value` and `.Force()`.
let force (ctx: Ctx) (lazyValue: WExpr) (valueType: Fable.AST.Fable.Type) : WExpr =
    let inner = mapTypeKnown ctx valueType
    let lazyType = exprWType lazyValue
    // a local of its own for every read: two lazy values of different types in one function are two locals
    let local = WasmGc.Builder.Core.freshName ()
    let self = WExpr.LocalGet(local, lazyType)
    let factory = WExpr.StructGet(self, 1, factoryType)
    let call =
        ClosureBuilder.applyClosure
            ctx (Fable.AST.Fable.LambdaType(Fable.AST.Fable.Unit, valueType)) (WExpr.Cast(factory, WType.Ref(AnyFnTypeIdx, false))) [ Fable.AST.Fable.Unit ] [ WExpr.Nop ] inner
    let keep = if inner = WType.Void then call else WExpr.StructSet(self, 0, call)
    let fill = WExpr.Sequence [ keep; WExpr.StructSet(self, 1, WExpr.Const(WConst.Null factoryType)) ]
    let read = if inner = WType.Void then WExpr.Nop else cellGet self inner
    WExpr.Let(local, lazyValue, WExpr.Sequence [ WExpr.If(WExpr.RefIsNull factory, WExpr.Nop, fill, WType.Void); read ])
