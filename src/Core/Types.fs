/// WasmGC context, type mapping, and exprWType utilities.
/// Extracted from Fable2Wasm.fs to keep concerns separated.
module WasmGc.Runtime.Types

open Fable
open Fable.AST
open Fable.AST.Fable
open WasmGc.Core.AST

// module Fable = Fable.AST.Fable

// ─────────────────────────────────────────────────────────────────
// Constants — pre-registered type indices (always the same)
// ─────────────────────────────────────────────────────────────────


/// Type index 2 is always $ListBase — the common supertype of all per-element list cons structs.
[<Literal>]
let ListBaseTypeIdx = 2

/// Type index 3 is always $StringBuilder — struct(data: mut ref $WasmStr, length: mut i32, capacity: mut i32).
[<Literal>]
let StringBuilderTypeIdx = 3

// ─────────────────────────────────────────────────────────────────
// Context — threaded through the translation
// ─────────────────────────────────────────────────────────────────

/// Selects how F# strings are stored in the WasmGC (array) type.
/// I32 (default): each slot is a 32-bit integer — UTF-16 code units stored wide.
/// I16: each slot is a packed 16-bit integer — 50 % smaller for ASCII-heavy workloads;
///      reads use array.get_s (sign-extend). Not all Wasm runtimes support i16 arrays yet.
type StringMode = I32 | I16

/// How a string crosses the boundary to the host (an extern's string argument or result).
/// Builtins (default): a JS string, converted by the JS String Builtins (`wasm:js-string`); the host must compile the module with
///      `{ builtins: ["js-string"] }` (V8 13+: Node 24, Deno 2.1, Chrome 130, Firefox 120).
/// Exports: an opaque reference to the module's own string.  The host reads it through the exports `__str_len` / `__str_at` and
///      builds one for the module with `__str_new` / `__str_set`; nothing else is needed from the engine, so the module also runs
///      where modules are precompiled without builtins (Cloudflare Workers, Vercel Edge).  Chosen with WASMGC_STRING_ABI=exports.
type StringAbi = Builtins | Exports

/// Scope classification for identifier resolution in Phase 3.
type ScopeKind =
    | Local
    | FreeVar
    | ModuleValue
    | KnownFunc

/// Scope entry metadata for one identifier.
type ScopeEntry =
    {
        Kind: ScopeKind
        WType: WType
        Depth: int
    }

/// Per-function scope map: identifier name -> scope metadata.
type ScopeMap = Map<string, ScopeEntry>

type Ctx =
    {
        /// Currently known local variable types
        Locals: Map<string, WType>

        /// Phase 1 scope analysis result: function name -> scope map.
        ScopeMaps: Map<string, ScopeMap>

        /// Accumulated type definitions for the module
        TypeDefs: ResizeArray<WTypeDeclEntry>

        /// Accumulated function definitions
        Functions: ResizeArray<WFuncDecl>

        /// Currently processing function name (for recursion detection)
        CurrentFunc: string option

        /// Map of known functions and their wasm types
        KnownFuncs: Map<string, WType list * WType>

        /// Entity FullName → WASM struct type index (for records, DUs)
        TypeRegistry: Map<string, int>

        /// Tuple element-type signature → WASM struct type index
        TupleRegistry: System.Collections.Generic.Dictionary<string, int>

        /// Option inner WType → WASM struct type index for the { value: T } box struct.
        OptionRegistry: System.Collections.Generic.Dictionary<string, int>

        /// List element WType key → WASM struct type index for the $ListCons_T struct.
        ListRegistry: System.Collections.Generic.Dictionary<string, int>

        /// F# array element WType key → WASM (array (mut T)) type index.
        ArrayRegistry: System.Collections.Generic.Dictionary<string, int>

        /// FSharpRef inner WType key → WASM struct type index for the mutable single-field box.
        RefRegistry: System.Collections.Generic.Dictionary<string, int>

        /// On-demand generic DU instantiation key → base type index.
        /// Key format: "FullName<WType1,WType2>" e.g. "FSharpResult`2<I32,I32>".
        /// Used for built-in generic DUs (Result<T,E>, Choice<T,U>, etc.) not emitted via ClassDeclaration.
        GenericDuRegistry: System.Collections.Generic.Dictionary<string, int>

        /// FuncType signature → WTypeDef.Func type index (in TypeDefs).
        FuncTypeRegistry: System.Collections.Generic.Dictionary<string, int>

        /// funcName → (closureTypeIdx, funcTypeIdx, captureCount)
        ClosureRegistry: System.Collections.Generic.Dictionary<string, int * int * int>

        /// funcTypeIdx → closureTypeIdx
        FuncTypeToClosureMap: System.Collections.Generic.Dictionary<int, int>

        /// funcTypeIdx → base closure type index (struct with only the code field, sub $AnyFn).
        /// Used for ref.cast in library functions that accept closure parameters.
        ClosureBaseTypeMap: System.Collections.Generic.Dictionary<int, int>

        /// Runtime helpers actually used in this module — demand-driven emission.
        UsedHelpers: System.Collections.Generic.HashSet<string>

        /// Structural equality functions generated on-demand.
        /// Key: typeIdx (in TypeDefs); Value: generated function name ($equals_N).
        /// Pre-registered before body generation to allow recursive types.
        EqualityRegistry: System.Collections.Generic.Dictionary<int, string>

        /// The same for the method `Equals` (a NaN equals a NaN), by type index: only types that can hold a float have an entry of their own.
        ReflexiveEqualityRegistry: System.Collections.Generic.Dictionary<int, string>
        /// Structural ordering functions (`$compare_N`), by struct / DU type index.
        CompareRegistry: System.Collections.Generic.Dictionary<int, string>
        /// Structural hash functions (`$hash_N`), by struct / DU / array type index — consistent with EqualityRegistry.
        HashRegistry: System.Collections.Generic.Dictionary<int, string>

        /// Generic MemberDecl bodies, pre-scanned before translation.
        /// Key: fully-qualified F# function name (e.g. "MyModule.swap")
        /// Value: (per-file Compiler instance, Fable MemberDecl as obj)
        /// The per-file Compiler is needed for cross-file entity lookups during specialization.
        // NOTE: Ctx must reference ICompiler for `com.GetImportedModule` and error reporting.
        // To reduce this coupling, extract a minimal ICompilerServices interface from ICompiler
        // and depend on that instead. Track in issue: decouple-ctx-from-compiler.
        // TODO: we shouldn't reference the full Compiler
        GenericFuncRegistry: System.Collections.Generic.Dictionary<string, ICompilerCore * obj>
        /// The names of the functions of the file that declares a generic function (its `FuncNameAlias`): a specialisation is compiled at the call, in
        /// another file, but its body refers to the functions of the declaring file, which a library file prefixes with its name.
        GenericFuncAliases: System.Collections.Generic.Dictionary<string, Map<string, string>>
        /// The same functions keyed by (the file that declares them, name): the plain name is not unique across files (a private `show` in two files), the
        /// declaring file is known at a call (the file itself, or the path of the import).  Value: the declaring compiler, the declaration, the names of that file.
        GenericDeclsByFile: System.Collections.Generic.Dictionary<string * string, ICompilerCore * obj * Map<string, string>>

        /// Cache of already-emitted or in-progress specializations.
        /// Key = mangled name (e.g. "MyModule.swap|i32,ref1"); Value = the declaration it was made from (set before its body is compiled, for recursion).
        MonoCache: System.Collections.Generic.Dictionary<string, obj>

        /// Active type substitution during specialized translation.
        /// Empty outside generic function bodies.
        /// Key: F# generic param name ("T", "U", ...); Value: concrete WType.
        TypeSubst: Map<string, WType>
        /// The same parameters as F# types: what `TypeSubst` does not tell (`bool`, `char` and `int` are one WebAssembly type) and `%A` and `ToString` have to know.
        FableSubst: Map<string, Fable.Type>
        /// Set when the specialisation being compiled read `FableSubst`: its code is for these F# types, not only for their WebAssembly types.
        UsedFableTypes: bool ref
        /// Such a specialisation (by name) → the F# types it was made for.
        FableSpecs: System.Collections.Generic.Dictionary<string, string>
        /// The static fields of the types of the file being compiled, by the type's declaration name (FableNormalize.staticFields)
        StaticFields: System.Collections.Generic.Dictionary<string, (string * Fable.AST.Fable.Type) list>
        /// The functions that show the parts of a value (`Show.fs`): what each is for → its name.
        Shows: System.Collections.Generic.Dictionary<string, string>
        /// Mutable locals that a closure captures AND something assigns: name → the type of the value.  They live in a
        /// shared ref cell (`Locals` holds the cell), read through `struct.get` and written through `struct.set`.
        BoxedLocals: Map<string, WType>

        /// Compiler reference for diagnostics
        Compiler: ICompilerCore

        // ── Multi-file / library-compilation support ──────────────────────────
        /// True when compiling a non-last file (library context).
        /// Library functions get module-qualified names and are not exported.
        IsLibraryContext: bool
        /// Top-level functions of the file being compiled are wasm exports.  False for the files of a referenced
        /// project (a runtime library): their functions are internal, and are dropped when unreachable.
        ExportFunctions: bool

        /// Filename stem of the current source file (e.g. "Map" for Map.fs).
        /// Used to key KnownFuncsByPath for cross-file import resolution.
        CurrentFileStem: string

        /// Current module name prefix (e.g. "MapModule") set while processing a
        /// ModuleDeclaration inside a library file. Empty for non-library files.
        NamePrefix: string

        /// Short name → qualified WAsmGC function name within the current library module.
        /// Populated before compiling each library module so recursive calls resolve correctly.
        FuncNameAlias: Map<string, string>

        /// (fileStem, selector) → qualified WasmGC function name.
        /// Enables cross-file import dispatch to resolve the correct qualified name.
        KnownFuncsByPath: Map<string * string, string>

        /// Full path of a source file → the key its functions carry in their names (see `FileKeys`).  Empty for a program of one file.
        FileKeys: Map<string, string>

        /// External Wasm function imports declared via [<Import("name","module")>] on nativeOnly funcs.
        /// Key = internal call-name "$ext$module$name"; Value = WImport to be emitted in import section.
        ExternImports: System.Collections.Concurrent.ConcurrentDictionary<string, WImport>

        /// String storage mode: I32 (default, wide) or I16 (packed, 50 % smaller for ASCII).
        StringMode: StringMode

        /// How strings cross the boundary to the host: the JS String Builtins (default) or the module's own accessor exports.
        StringAbi: StringAbi

        // ── Interface vtable support ───────────────────────────────────────
        /// Interface full name → (vtableTypeIdx, boxTypeIdx, methodFuncTypeIndices, orderedMethodNames).
        /// Populated on first encounter of an interface being implemented.
        VTableRegistry: System.Collections.Generic.Dictionary<string, int * int * int list * string list>

        /// (implTypeName, ifaceName) → vtable global name ($ImplType_IFace_vtable).
        VTableImplRegistry: System.Collections.Generic.Dictionary<string * string, string>

        /// Accumulated vtable globals to emit in the final WModule.
        VTableGlobals: ResizeArray<WGlobalDecl>

        /// Module-level `let mutable x = …`: qualified name → declared (non-null) WType.  Kept in a wasm global; the
        /// initialisers run, in declaration order, in the start function `$__init`.
        MutableGlobals: System.Collections.Generic.Dictionary<string, WType>
        GlobalDecls: ResizeArray<WGlobalDecl>
        InitSteps: ResizeArray<WExpr>
        /// Names assigned anywhere (`x <- …` on an identifier): a module value among them is a mutable global.
        AssignedIdents: System.Collections.Generic.HashSet<string>

        /// Constructors of generic classes (ctor function name → declaring compiler, class declaration): a generic class is
        /// instantiated per type-argument list, its constructor included.
        GenericCtors: System.Collections.Generic.Dictionary<string, ICompilerCore * Fable.ClassDecl>

        /// The types the programs of the project declare, by full name (the entity a name stands for): the F# `Map` and `Set` are the base library's
        /// `MapHandle` and `SetHandle`, which the program does not mention, so their entities are found here.
        DeclaredTypes: System.Collections.Generic.Dictionary<string, Fable.EntityRef>

        /// The `Set` and `Map` instantiations that were mapped, by the index of their struct: the library's type name and the type arguments as WebAssembly types.  What the structural `=`, `compare`
        /// and `hash` need to turn such a value into its bindings, where no F# type is at hand (a field of a record, an `'a` that is a Map).
        CollectionTypes: System.Collections.Generic.Dictionary<int, string * WType list>

        /// The base structs of the unions that carry data.  A class with subclasses has the same shape of types; only a union is equal, ordered and hashed case by case.
        UnionBases: System.Collections.Generic.HashSet<int>

        /// The classes a subclass can initialise, by full name: the function that runs the constructor on an object that exists (`$this`, then these parameters).
        ClassInits: System.Collections.Generic.Dictionary<string, string * WType list>

        /// The types that override `Equals` and `GetHashCode`, by the index of their struct: the compiled functions (`Equals(self, other: eqref)`, `GetHashCode(self)`).  `=`, `hash`, a Dictionary key,
        /// `List.contains` and the fields of a record that is compared use them in place of the structure of the type.
        EqualityOverrides: System.Collections.Generic.Dictionary<int, string option * string option>

        /// Host callbacks (function-typed arguments of JS imports): signature key → index into `CallbackTramps`.
        CallbackSigs: System.Collections.Generic.Dictionary<string, int>
        /// Per callback signature: (trampoline function name, number of boxed JS arguments it takes).
        CallbackTramps: ResizeArray<string * int>

        /// ResizeArray element WType key → (arrTypeIdx, ravTypeIdx).
        /// ravTypeIdx: index of struct { data: (mut ref? $Arr_T); len: (mut i32) }.
        ResizeArrayRegistry: System.Collections.Generic.Dictionary<string, int * int>

        /// Two-dimensional array element WType key → (arrTypeIdx, array2DTypeIdx).
        /// array2DTypeIdx: index of struct { data: ref $Arr_T; rows: i32; cols: i32 }, the elements row by row.
        Array2DRegistry: System.Collections.Generic.Dictionary<string, int * int>

        /// Monotonically increasing counter for generating globally-unique decision-tree target labels.
        /// Shared (mutable ref cell) so nested transformDecisionTree calls don't collide.
        DecisionTreeCounter: int ref

        /// The base offset for the current DecisionTree being translated.
        /// Set by transformDecisionTree before processing matchExpr so that
        /// DecisionTreeSuccess(localIdx) → JoinApply("$target_{TargetBase + localIdx}").
        /// Saved/restored around nested DecisionTree calls (LIFO via mutable mutation).
        TargetBase: int ref
        /// The parameter types of each join point (`$target_N`): what the success node passes to it is cast to them where its own type is wider
        /// (the exception a handler caught is an anyref, and the target that binds it as `e` declares `System.Exception`).
        JoinParamTypes: System.Collections.Generic.Dictionary<string, WType list>

        /// Set to true when any wasm:memory intrinsic is lowered in this compilation.
        /// Controls whether a linear memory section is emitted in the output.
        HasLinearMemory: bool ref

        /// Monotonically increasing counter for generating globally-unique closure names.
        /// Shared (mutable ref cell) so multiple closure variants don't get duplicate names.
        ClosureCounter: int ref

        /// Structured diagnostic accumulator — collect errors/warnings with source locations.
        /// Replaces scattered eprintfn calls. Flushed and checked before WASM emit.
        Diagnostics: WasmGc.Core.Diagnostics.DiagnosticBag
    }

    static member Create(com: ICompilerCore, ?stringMode: StringMode, ?stringAbi: StringAbi) =
        let stringMode = defaultArg stringMode I32
        let stringAbi = defaultArg stringAbi Builtins
        let typeDefs = new ResizeArray<WTypeDeclEntry>()
        let functions = new ResizeArray<WFuncDecl>()
        // Pre-register $AnyFn = struct {} (index 0)
        typeDefs.Add({ Name = "$AnyFn"; Def = WTypeDef.Struct([], None) })
        // Pre-register $WasmStr — element type depends on StringMode:
        //   I32 (default): (array (mut i32)) — wide UTF-16 code units
        //   I16:           (array (mut i16)) — packed UTF-16, saved 50% memory; reads use array.get_s
        let strElemType = match stringMode with I32 -> WType.I32 | I16 -> WType.I16
        typeDefs.Add({ Name = "$WasmStr"; Def = WTypeDef.Array(strElemType, true) })
        // Pre-register $ListBase = struct {} (index 2)
        typeDefs.Add({ Name = "$ListBase"; Def = WTypeDef.Struct([], None) })
        // Pre-register $StringBuilder = struct { data: (mut ref $WasmStr), length: (mut i32), capacity: (mut i32) } (index 3)
        typeDefs.Add({ Name = "$StringBuilder"
                       Def = WTypeDef.Struct([
                           { Name = "data";     Type = WType.Ref(StringTypeIdx, false); Mutable = true }
                           { Name = "length";   Type = WType.I32;                       Mutable = true }
                           { Name = "capacity"; Type = WType.I32;                       Mutable = true }
                       ], None) })
        // Pre-register $Utf16 = (array (mut i16)) (index 4): the `wasm:js-string` builtins take exactly this type, and it is that type only while it is alone in its recursion
        // group.  Registered where it is first needed, it could end up between a type and one it refers forward to, and the imports did not link.  With StringMode.I16 it is $WasmStr.
        let arrays = System.Collections.Generic.Dictionary<string, int>()
        let utf16 =
            match stringMode with
            | I16 -> StringTypeIdx
            | I32 ->
                typeDefs.Add({ Name = "$Utf16"; Def = WTypeDef.Array(WType.I16, true) })
                typeDefs.Count - 1
        arrays.["GcArr_" + wTypeKey WType.I16] <- utf16
        {
            Locals = Map.empty
            ScopeMaps = Map.empty
            TypeDefs = typeDefs
            Functions = functions
            CurrentFunc = None
            KnownFuncs = Map.empty
            TypeRegistry = Map.empty
            TupleRegistry = System.Collections.Generic.Dictionary<string, int>()
            OptionRegistry = System.Collections.Generic.Dictionary<string, int>()
            ListRegistry = System.Collections.Generic.Dictionary<string, int>()
            ArrayRegistry = arrays
            RefRegistry = System.Collections.Generic.Dictionary<string, int>()
            GenericDuRegistry = System.Collections.Generic.Dictionary<string, int>()
            FuncTypeRegistry = System.Collections.Generic.Dictionary<string, int>()
            ClosureRegistry = System.Collections.Generic.Dictionary<string, int * int * int>()
            FuncTypeToClosureMap = System.Collections.Generic.Dictionary<int, int>()
            ClosureBaseTypeMap = System.Collections.Generic.Dictionary<int, int>()
            UsedHelpers = System.Collections.Generic.HashSet<string>()
            EqualityRegistry = System.Collections.Generic.Dictionary<int, string>()
            ReflexiveEqualityRegistry = System.Collections.Generic.Dictionary<int, string>()
            CompareRegistry = System.Collections.Generic.Dictionary<int, string>()
            UnionBases = System.Collections.Generic.HashSet<int>()
            ClassInits = System.Collections.Generic.Dictionary<string, string * WType list>()
            HashRegistry = System.Collections.Generic.Dictionary<int, string>()
            GenericFuncRegistry = System.Collections.Generic.Dictionary<string, ICompilerCore * obj>()
            GenericFuncAliases = System.Collections.Generic.Dictionary<string, Map<string, string>>()
            GenericDeclsByFile = System.Collections.Generic.Dictionary<string * string, ICompilerCore * obj * Map<string, string>>()
            MonoCache = System.Collections.Generic.Dictionary<string, obj>()
            TypeSubst = Map.empty
            FableSubst = Map.empty
            UsedFableTypes = ref false
            FableSpecs = System.Collections.Generic.Dictionary<string, string>()
            StaticFields = System.Collections.Generic.Dictionary<string, (string * Fable.AST.Fable.Type) list>()
            Shows = System.Collections.Generic.Dictionary<string, string>()
            BoxedLocals = Map.empty
            Compiler = com
            IsLibraryContext = false
            ExportFunctions = true
            CurrentFileStem = ""
            NamePrefix = ""
            FuncNameAlias = Map.empty
            KnownFuncsByPath = Map.empty
            FileKeys = Map.empty
            ExternImports = System.Collections.Concurrent.ConcurrentDictionary<string, WImport>()
            StringMode = stringMode
            StringAbi = stringAbi
            VTableRegistry = System.Collections.Generic.Dictionary<string, int * int * int list * string list>()
            VTableImplRegistry = System.Collections.Generic.Dictionary<string * string, string>()
            VTableGlobals = new ResizeArray<WGlobalDecl>()
            MutableGlobals = System.Collections.Generic.Dictionary<string, WType>()
            GlobalDecls = new ResizeArray<WGlobalDecl>()
            InitSteps = new ResizeArray<WExpr>()
            AssignedIdents = System.Collections.Generic.HashSet<string>()
            GenericCtors = System.Collections.Generic.Dictionary<string, ICompilerCore * Fable.ClassDecl>()
            DeclaredTypes = System.Collections.Generic.Dictionary<string, Fable.EntityRef>()
            CollectionTypes = System.Collections.Generic.Dictionary<int, string * WType list>()
            EqualityOverrides = System.Collections.Generic.Dictionary<int, string option * string option>()
            CallbackSigs = System.Collections.Generic.Dictionary<string, int>()
            CallbackTramps = new ResizeArray<string * int>()
            ResizeArrayRegistry = System.Collections.Generic.Dictionary<string, int * int>()
            Array2DRegistry = System.Collections.Generic.Dictionary<string, int * int>()
            DecisionTreeCounter = ref 0
            TargetBase = ref 0
            JoinParamTypes = System.Collections.Generic.Dictionary<string, WType list>()
            HasLinearMemory = ref false
            ClosureCounter = ref 0
            Diagnostics     = WasmGc.Core.Diagnostics.DiagnosticBag()
        }

    member this.WithLocal(name: string, ty: WType) =
        { this with Locals = Map.add name ty this.Locals }

    member this.WithTypeEntry(fullName: string, typeIdx: int) =
        { this with TypeRegistry = Map.add fullName typeIdx this.TypeRegistry }

    /// Mark a runtime helper as needed and return its name (for use in WExpr.Call).
    member this.UseHelper(name: string) : string =
        this.UsedHelpers.Add(name) |> ignore
        name

    /// Register an external Wasm import (from [<Import("name","module")>] on nativeOnly).
    /// Returns the internal call-name to use in WExpr.Call.
    member this.RegisterExternFunc(moduleName: string, funcName: string, parms: WType list, result: WType) : string =
        // callName is the internal identifier used at call sites and in the funcIndex.
        // WImport.Name stays as the external name (visible to the Wasm runtime/JS host).
        // WImport.CallName = callName (disambiguates if two modules export same funcName).
        let callName = $"{moduleName}_{funcName}"
        this.ExternImports.TryAdd(callName, { ModuleName = moduleName; Name = funcName; CallName = callName; Desc = ImportFunc(parms, result) }) |> ignore
        callName

    /// Get or create a WTypeDef.Func typeIdx for the given signature.
    member this.GetOrAddFuncType(paramTypes: WType list, resultType: WType) : int =
        let resultTypes = match resultType with | WType.Void -> [] | t -> [t]
        let key = $"{wTypesKey paramTypes}->{wTypesKey resultTypes}"
        match this.FuncTypeRegistry.TryGetValue(key) with
        | true, idx -> idx
        | false, _ ->
            let idx = this.TypeDefs.Count
            this.TypeDefs.Add(
                { Name = $"FuncType_{idx}"
                  Def = WTypeDef.Func(paramTypes, resultType) })
            this.FuncTypeRegistry.[key] <- idx
            idx

// ─────────────────────────────────────────────────────────────────
// Type mapping: Fable.Type → WType
// ─────────────────────────────────────────────────────────────────

let mapType (t: Fable.Type) : WType =
    match t with
    | Fable.Type.Unit -> WType.Void
    | Fable.Type.Boolean -> WType.I32
    | Fable.Type.Char -> WType.I32
    | Fable.Type.String -> WType.Ref(StringTypeIdx, false)
    | Fable.Type.Number(kind, _) ->
        match kind with
        | Int8 | UInt8 | Int16 | UInt16 | Int32 | UInt32 -> WType.I32
        | Int64 | UInt64 | BigInt -> WType.I64
        | Float32 -> WType.F32
        | Float64 -> WType.F64
        | NativeInt | UNativeInt -> WType.I32
        | _ -> WType.I32
    | Fable.Type.LambdaType _ -> WType.Ref(AnyFnTypeIdx, false)
    | Fable.Type.DelegateType _ -> WType.Ref(AnyFnTypeIdx, false)
    | Fable.Type.Tuple _ -> WType.I32
    | Fable.Type.Option _ -> WType.I32
    | Fable.Type.List _ -> WType.I32
    | Fable.Type.Array _ -> WType.I32
    | Fable.Type.DeclaredType(entRef, _) when entRef.FullName = "Fable.Core.JsObj" -> WType.Externref
    | Fable.Type.DeclaredType _ -> WType.I32
    | Fable.Type.Any -> WType.I32
    | Fable.Type.GenericParam _ -> WType.I32
    | _ -> WType.I32

/// Produce a deterministic, collision-free mangled name for a generic specialization.
/// Uses wTypeKey (already stable) for type argument encoding.
/// "|" separates the base name from type args; "~" separates individual type args.
/// Both "|" and "~" are valid WAT identifier characters, so the result is WAT-safe.
/// Example: mangleGenericName "MyMod.swap" [WType.I32; WType.Ref(1,false)] = "MyMod.swap|i32~ref1"
let mangleGenericName (baseName: string) (typeArgs: WType list) : string =
    match typeArgs with
    | [] -> baseName
    | _  ->
        let suffix = typeArgs |> List.map wTypeKey |> String.concat "~"
        $"{baseName}|{suffix}"

let mapResultType (t: Fable.Type) : WType =
    match t with
    | Fable.Type.Unit -> WType.Void
    | _ -> mapType t

/// Is `path` under the directory the compiler was given as its core library (FSharp.Wasm.Core)?
/// (`LibraryDir` is relative to the directory of the file being compiled, hence the `CurrentFile`.)
let private fullPath (p: string) : string = (try System.IO.Path.GetFullPath p with _ -> p).Replace('\\', '/')

/// Is `path` under the directory the compiler was given as its core library, and nothing else (a package's files are not)?
let isInLibraryDir (com: ICompilerCore) (path: string) : bool =
    let full = fullPath
    let libraryDir =
        if System.String.IsNullOrEmpty com.LibraryDir || com.LibraryDir = "." then ""
        else full (System.IO.Path.Combine(System.IO.Path.GetDirectoryName com.CurrentFile, com.LibraryDir))
    libraryDir <> "" && (full path).StartsWith(libraryDir.TrimEnd('/') + "/", System.StringComparison.OrdinalIgnoreCase)

/// Is `path` a source file of a package that was fetched for the program (`fable_modules`)?  Its functions are the program's libraries, not
/// the core library's: they are compiled like the files of a referenced project (prefixed with the file's name, specialised at the call).
let isPackageFile (com: ICompilerCore) (path: string) : bool =
    (fullPath path).Contains("fable_modules", System.StringComparison.OrdinalIgnoreCase) && not (isInLibraryDir com path)

/// Is `path` inside an extracted NuGet package (NuGet writes `.nupkg.metadata` into each)?  Asked of a file under the program's folder: a package cache kept
/// there (`NUGET_PACKAGES` in a repository, as CI does) does not make the packages' sources the program's.
let private extractedPackages = System.Collections.Concurrent.ConcurrentDictionary<string, bool>()
let rec isInNuGetPackage (path: string) : bool =
    match System.IO.Path.GetDirectoryName path with
    | null | "" -> false
    | dir -> extractedPackages.GetOrAdd(dir, fun d -> System.IO.File.Exists(System.IO.Path.Combine(d, ".nupkg.metadata")) || isInNuGetPackage d)

/// Is `path` a source file of the core library (FSharp.Wasm.Core, the directory the compiler was given as its library) or of
/// a package that was fetched for the program (`fable_modules`)?  Such files are compiled like the program's but are not
/// its exports, and the program's own functions must not capture their names.
let isCoreLibraryFile (com: ICompilerCore) (path: string) : bool =
    isPackageFile com path || isInLibraryDir com path

/// Full type name for FSharpRef (used to detect ref cell types)
/// The base struct of a union with data: its tag.  The case structs follow it at the next indices.
let addUnionBase (ctx: Ctx) (name: string) =
    ctx.UnionBases.Add ctx.TypeDefs.Count |> ignore
    ctx.TypeDefs.Add({ Name = name; Def = WTypeDef.Struct([ { Name = "tag"; Type = WType.I32; Mutable = false } ], None) })

/// The case structs of the union whose base is at `typeIdx`, by tag; None when it is not a union.
let unionCases (ctx: Ctx) (typeIdx: int) : int list option =
    if not (ctx.UnionBases.Contains typeIdx) then None
    else
        let isCase i = i < ctx.TypeDefs.Count && (match ctx.TypeDefs.[i].Def with WTypeDef.Struct(_, Some parent) -> parent = typeIdx | _ -> false)
        Some(Seq.initInfinite ((+) (typeIdx + 1)) |> Seq.takeWhile isCase |> List.ofSeq)

/// Whether a struct type has subtypes declared right after it (a class hierarchy, or a union).
let hasSubtypes (ctx: Ctx) (typeIdx: int) =
    typeIdx + 1 < ctx.TypeDefs.Count && (match ctx.TypeDefs.[typeIdx + 1].Def with WTypeDef.Struct(_, Some parent) -> parent = typeIdx | _ -> false)

let [<Literal>] FSharpRefFullName = "Microsoft.FSharp.Core.FSharpRef`1"

/// A ref cell or a byref / outref / inref to one: all are the same single-field box (`d.TryGetValue(k, &v)` hands over
/// the cell of `v`).
let isRefCellEntity (fullName: string) =
    fullName = FSharpRefFullName
    || fullName.StartsWith("Microsoft.FSharp.Core.byref`", System.StringComparison.Ordinal)
    || fullName.StartsWith("Microsoft.FSharp.Core.outref`", System.StringComparison.Ordinal)
    || fullName.StartsWith("Microsoft.FSharp.Core.inref`", System.StringComparison.Ordinal)

let isLazyEntity (fullName: string) = fullName = "System.Lazy`1"

/// Get or create the struct type of a `Lazy<T>`: the value (a reference is stored nullable, as in a ref cell) and the function that makes it (LazyValues).
let getOrAddLazyType (ctx: Ctx) (innerWType: WType) : int =
    let stored = match innerWType with WType.Ref(i, _) -> WType.Ref(i, true) | t -> t
    let key = "lazy:" + wTypeKey stored
    match ctx.RefRegistry.TryGetValue(key) with
    | true, idx -> idx
    | false, _ ->
        let idx = ctx.TypeDefs.Count
        ctx.TypeDefs.Add(
            { Name = $"Lazy_{idx}"
              Def =
                WTypeDef.Struct(
                    [ { Name = "value"; Type = stored; Mutable = true }
                      { Name = "factory"; Type = WType.Ref(AnyFnTypeIdx, true); Mutable = true } ], None) })
        ctx.RefRegistry.[key] <- idx
        idx

/// Get or create the mutable 1-field box struct type for FSharpRef<T>.  A cell of references stores them nullable: a
/// cell exists before it is assigned (an `out` argument starts as null), so `T` and `T | null` share one cell type and
/// a read of a non-nullable `T` is a cast (`cellGet`).
let getOrAddRefCellType (ctx: Ctx) (innerWType: WType) : int =
    let stored = match innerWType with WType.Ref(i, _) -> WType.Ref(i, true) | t -> t
    let key = wTypeKey stored
    match ctx.RefRegistry.TryGetValue(key) with
    | true, idx -> idx
    | false, _ ->
        let idx = ctx.TypeDefs.Count
        ctx.TypeDefs.Add(
            { Name = $"RefCell_{idx}"
              Def = WTypeDef.Struct([{ Name = "contents"; Type = stored; Mutable = true }], None) })
        ctx.RefRegistry.[key] <- idx
        idx

/// The struct type of a tuple whose elements have these WTypes: one type per shape, whoever asks first registers it.
/// An element without a value (unit) has no field, as it has no value on the stack; a reader finds the field of element `i` by counting the elements with a value before it.
let getOrAddTupleType (ctx: Ctx) (wTypes: WType list) : int =
    let key = wTypesKey wTypes
    match ctx.TupleRegistry.TryGetValue key with
    | true, idx -> idx
    | false, _ ->
        let idx = ctx.TypeDefs.Count
        let fields =
            wTypes
            |> List.mapi (fun i ft -> { Name = $"Item{i + 1}"; Type = ft; Mutable = false })
            |> List.filter (fun f -> f.Type <> WType.Void)
        ctx.TypeDefs.Add({ Name = $"Tuple_{idx}"; Def = WTypeDef.Struct(fields, None) })
        ctx.TupleRegistry.[key] <- idx
        idx

/// The contents of a ref cell of `inner`.
let cellGet (cell: WExpr) (inner: WType) : WExpr =
    match inner with
    | WType.Ref(i, false) -> WExpr.Cast(WExpr.StructGet(cell, 0, WType.Ref(i, true)), inner)
    | _ -> WExpr.StructGet(cell, 0, inner)

/// Get or create a mutable GC array type for the given element WType.
let getOrAddArrayType (ctx: Ctx) (elemType: WType) : int =
    // reference elements are stored nullable: an array can be created before its elements exist
    let elemT = match elemType with WType.Ref(idx, _) -> WType.Ref(idx, true) | t -> t
    let key = $"GcArr_{wTypeKey elemT}"
    match ctx.ArrayRegistry.TryGetValue(key) with
    | true, idx -> idx
    | false, _ ->
        let idx = ctx.TypeDefs.Count
        ctx.TypeDefs.Add({ Name = $"GcArray_{idx}"; Def = WTypeDef.Array(elemT, true) })
        ctx.ArrayRegistry.[key] <- idx
        idx

/// `bool[]`, `byte[]` and their ResizeArrays are arrays of 8-bit elements (`(array (mut i8))`, read with array.get_u) instead of 32-bit ones:
/// a quarter of the memory, and the sieve of the benchmark (a `bool[]` written with a stride) runs in 44 ms instead of 69.  WASMGC_PACKED_BYTES=0
/// switches it off (every element of such an array then takes four bytes, as before).
let packedBytes = System.Environment.GetEnvironmentVariable "WASMGC_PACKED_BYTES" <> "0"

/// The GC array type of the elements of the Fable type `elementType` (`elemT`: what it maps to).  The one place that knows which
/// elements are stored packed: every array of such elements has to come from here, or two arrays of one F# type differ in the module.
let getOrAddArrayTypeFor (ctx: Ctx) (elementType: Fable.Type) (elemT: WType) : int =
    match elementType with
    | Fable.Type.Boolean | Fable.Type.Number(NumberKind.UInt8, _) when packedBytes -> getOrAddArrayType ctx WType.I8
    | _ -> getOrAddArrayType ctx elemT

/// Resolve a generic DU instance key to its registered GC type index.
/// Key format: "FullName<wTypeKey1,wTypeKey2,...>" — built in mapTypeKnown for generic args.
let getOrAddOptionType (ctx: Ctx) (elemT: WType) =
    let key = wTypeKey elemT
    match ctx.OptionRegistry.TryGetValue(key) with
    | true, idx -> idx
    | false, _ ->
        let idx = ctx.TypeDefs.Count
        // a `unit option` has no value to hold: its Some is the struct, its None is null (a field of no type is no valid type)
        let fields = if elemT = WType.Void then [] else [ { Name = "value"; Type = elemT; Mutable = false } ]
        ctx.TypeDefs.Add({ Name = $"Option_{idx}"; Def = WTypeDef.Struct(fields, None) })
        ctx.OptionRegistry.[key] <- idx
        idx

/// How an option of `elemT` is represented → (option type, `Some`, `None`).
/// A non-null reference is its own Some (None = null); everything else — numbers, nullable references, nested
/// options — is boxed in `Option_N { value }` (None = null box).
let optionRepr (ctx: Ctx) (elemT: WType) : WType * (WExpr -> WExpr) * WExpr =
    match elemT with
    | WType.Ref(idx, false) ->
        let t = WType.Ref(idx, true)
        t, id, WExpr.Const(WConst.Null t)
    | _ ->
        let idx = getOrAddOptionType ctx elemT
        let t = WType.Ref(idx, true)
        t, (fun v -> WExpr.StructNew(idx, [ v ], t)), WExpr.Const(WConst.Null t)

/// Register (if needed) a $ResizeArray_T struct:
///   struct { data: (mut ref? $Arr_T); len: (mut i32) }
/// Returns (arrTypeIdx, ravTypeIdx).
let getOrAddResizeArrayTypeFor (ctx: Ctx) (elementType: Fable.Type) (elemT: WType) : int * int =
    // a ResizeArray of packed elements has its own data array type, so it has its own struct: the key says so
    let packed = (getOrAddArrayTypeFor ctx elementType elemT) <> (getOrAddArrayType ctx elemT)
    let key = wTypeKey elemT + (if packed then "+packed" else "")
    match ctx.ResizeArrayRegistry.TryGetValue(key) with
    | true, pair -> pair
    | false, _ ->
        let arrTypeIdx = getOrAddArrayTypeFor ctx elementType elemT
        let ravTypeIdx = ctx.TypeDefs.Count
        ctx.TypeDefs.Add({ Name = $"$ResizeArray_{ravTypeIdx}"
                           Def = WTypeDef.Struct([
                               { Name = "data"; Type = WType.Ref(arrTypeIdx, true); Mutable = true }
                               { Name = "len";  Type = WType.I32;                   Mutable = true }
                           ], None) })
        ctx.ResizeArrayRegistry.[key] <- (arrTypeIdx, ravTypeIdx)
        (arrTypeIdx, ravTypeIdx)

/// The ResizeArray type for elements that are never packed (a temporary of a library routine, where no F# type is at hand).
let getOrAddResizeArrayType (ctx: Ctx) (elemT: WType) : int * int = getOrAddResizeArrayTypeFor ctx Fable.Type.Any elemT

/// Register (if needed) the struct of a two-dimensional array (`'T[,]`) of `elemT`:
///   struct { data: ref $Arr_T; rows: i32; cols: i32 }, the element (r, c) at `data.[r * cols + c]`.
/// Returns (arrTypeIdx, array2DTypeIdx).  The sizes are immutable, as in .NET; the elements are the data array's.
let getOrAddArray2DTypeFor (ctx: Ctx) (elementType: Fable.Type) (elemT: WType) : int * int =
    let packed = (getOrAddArrayTypeFor ctx elementType elemT) <> (getOrAddArrayType ctx elemT)
    let key = wTypeKey elemT + (if packed then "+packed" else "")
    match ctx.Array2DRegistry.TryGetValue(key) with
    | true, pair -> pair
    | false, _ ->
        let arrTypeIdx = getOrAddArrayTypeFor ctx elementType elemT
        let idx = ctx.TypeDefs.Count
        ctx.TypeDefs.Add({ Name = $"$Array2D_{idx}"
                           Def = WTypeDef.Struct([
                               { Name = "data"; Type = WType.Ref(arrTypeIdx, false); Mutable = false }
                               { Name = "rows"; Type = WType.I32;                    Mutable = false }
                               { Name = "cols"; Type = WType.I32;                    Mutable = false }
                           ], None) })
        ctx.Array2DRegistry.[key] <- (arrTypeIdx, idx)
        (arrTypeIdx, idx)

// ─────────────────────────────────────────────────────────────────
// Closure ABI — single source of truth
// ─────────────────────────────────────────────────────────────────
//
// Every closure value is a struct that is a subtype of `$AnyFn` and has the code
// pointer in field 0.  The code pointer has the func type
//
//        (self: ref $AnyFn, a1: T1, ..., an: Tn) -> R          (void Ti dropped)
//
// ONE `ClosureBase_k` struct (code: ref $FT) exists per func type `$FT`; every
// concrete closure struct of that signature is a subtype of it, so a single
// `ref.cast (ref $ClosureBase_k)` is valid for ALL closures of that signature.

/// The `self` parameter type of every closure function.
let closureSelfTy = WType.Ref(AnyFnTypeIdx, false)

/// Func type of a closure with the given (possibly void-containing) args and result.
let closureFuncType (ctx: Ctx) (argTys: WType list) (ret: WType) : int =
    ctx.GetOrAddFuncType(closureSelfTy :: (argTys |> List.filter (fun t -> t <> WType.Void)), ret)

/// Get or create the ClosureBase struct for a func type.
let getOrAddClosureBase (ctx: Ctx) (funcTypeIdx: int) : int =
    match ctx.ClosureBaseTypeMap.TryGetValue funcTypeIdx with
    | true, idx -> idx
    | false, _ ->
        let idx = ctx.TypeDefs.Count
        ctx.TypeDefs.Add
            { Name = $"ClosureBase_{idx}"
              Def =
                WTypeDef.Struct(
                    [ { Name = "code"; Type = WType.Ref(funcTypeIdx, false); Mutable = false } ],
                    Some AnyFnTypeIdx
                ) }
        ctx.ClosureBaseTypeMap.[funcTypeIdx] <- idx
        ctx.FuncTypeToClosureMap.[funcTypeIdx] <- idx
        idx

/// Register an interface in the vtable system under `ifaceKey`: its vtable struct and its box struct (idempotent).  The key is the
/// interface's full name, or, for a generic interface, the full name with the instantiation (`I<i32,ref12>`): every instantiation has
/// its own slots, as every instantiation of a generic record has its own fields.  `methodSigs` are (method name, parameter types
/// without self, result type); the vtable's function types take `eqref` self first.  Returns (vtableTypeIdx, boxTypeIdx).
let registerInterfaceVTable (ctx: Ctx) (ifaceKey: string) (methodSigs: (string * WType list * WType) list) : int * int =
    match ctx.VTableRegistry.TryGetValue(ifaceKey) with
    | true, (vtableTypeIdx, boxTypeIdx, _, _) -> vtableTypeIdx, boxTypeIdx
    | false, _ ->
        let funcTypeIndices =
            methodSigs |> List.map (fun (_, paramTypes, retType) ->
                ctx.GetOrAddFuncType(WType.EqRef :: paramTypes, retType))
        let vtableFields =
            methodSigs |> List.mapi (fun i (name, _, _) ->
                { Name = name; Type = WType.Ref(funcTypeIndices.[i], false); Mutable = false })
        let vtableTypeIdx = ctx.TypeDefs.Count
        ctx.TypeDefs.Add({ Name = $"$vtbl_{ifaceKey}"; Def = WTypeDef.Struct(vtableFields, None) })
        let boxFields =
            [ { Name = "vtable"; Type = WType.Ref(vtableTypeIdx, false); Mutable = false }
              { Name = "self";   Type = WType.EqRef;                      Mutable = false } ]
        let boxTypeIdx = ctx.TypeDefs.Count
        ctx.TypeDefs.Add({ Name = $"$box_{ifaceKey}"; Def = WTypeDef.Struct(boxFields, None) })
        ctx.VTableRegistry.[ifaceKey] <- (vtableTypeIdx, boxTypeIdx, funcTypeIndices, methodSigs |> List.map (fun (n, _, _) -> n))
        vtableTypeIdx, boxTypeIdx

/// The instantiations of generic interfaces being registered right now: an interface whose member mentions the interface itself
/// (`abstract Next: unit -> I<'T>`) would otherwise register itself without end.
let private interfacesInProgress = System.Collections.Generic.HashSet<string>()

/// Type mapping that resolves declared (record/DU) types via the context's type registry.
/// What turns a Set or a Map (a value of a type in `CollectionTypes`) into the list of its bindings: the dispatch sets it, because it is the one that has the specialiser; the structural
/// `=`, `compare` and `hash` of the builder (Equality.fs) ask it for the fields of a record and the elements of a tuple that are collections.
let mutable collectionBindingsHook : Ctx -> WExpr -> WExpr option = fun _ _ -> None

/// The F# `Map<'K,'V>` and `Set<'T>` are, for this target, the base library's `MapHandle<'K,'V>` and `SetHandle<'T>` (FSharp.Wasm.Core/Collections): the name
/// the library's type is declared by.  Any other name is its own.
let libraryTypeName (fullName: string) : string =
    if fullName.StartsWith "Microsoft.FSharp.Collections.FSharpMap" then "MapModule.MapHandle`2"
    elif fullName.StartsWith "Microsoft.FSharp.Collections.FSharpSet" then "SetModule.SetHandle`1"
    else fullName

/// How many fields the struct `typeIdx` takes from a base class.  An instance of a generic class is declared
/// a subtype of the class itself where their layouts agree (`registerGenericClass`), and inherits nothing from it.
let inheritedFieldCount (ctx: Ctx) (typeIdx: int) : int =
    match ctx.TypeDefs.[typeIdx].Def with
    | WTypeDef.Struct(_, Some parent) when not (ctx.TypeDefs.[typeIdx].Name.StartsWith(ctx.TypeDefs.[parent].Name + "<")) ->
        (match ctx.TypeDefs.[parent].Def with WTypeDef.Struct(fields, _) -> fields.Length | _ -> 0)
    | _ -> 0

/// The fields an object of this type holds.  Its static fields are listed among the entity's fields too, but live in globals.
let instanceFields (ent: Fable.Entity) : Fable.Field list =
    ent.FSharpFields |> Seq.filter (fun f -> not f.IsStatic) |> List.ofSeq

let rec mapTypeKnown (ctx: Ctx) (t: Fable.Type) : WType =
    match t with
    // Resolve generic parameters from active type substitution (Sprint 5: monomorphization)
    | Fable.Type.GenericParam(name, _, _) ->
        match Map.tryFind name ctx.TypeSubst with
        | Some wty -> wty
        | None -> WType.I32  // unresolved — not inside a specialized body
    | Fable.Type.DeclaredType(entRef, genericArgs) when isRefCellEntity entRef.FullName ->
        // `FSharpRef<T>`, `inref<T>`, `outref<T>` hold T; `byref<T, kind>` has the access kind as a second argument
        let innerT = match genericArgs with | t :: _ -> mapTypeKnown ctx t | [] -> WType.I32
        WType.Ref(getOrAddRefCellType ctx innerT, false)
    | Fable.Type.DeclaredType(entRef, [ valueType ]) when isLazyEntity entRef.FullName ->
        WType.Ref(getOrAddLazyType ctx (mapTypeKnown ctx valueType), false)
    // `Map<'K,'V>` and `Set<'T>`: the instantiation of the base library's handle, when the project has it
    | Fable.Type.DeclaredType(entRef, genericArgs) when libraryTypeName entRef.FullName <> entRef.FullName && ctx.DeclaredTypes.ContainsKey(libraryTypeName entRef.FullName) ->
        let libName = libraryTypeName entRef.FullName
        let mapped = mapTypeKnown ctx (Fable.Type.DeclaredType(ctx.DeclaredTypes.[libName], genericArgs))
        match mapped with
        | WType.Ref(idx, _) when not (ctx.CollectionTypes.ContainsKey idx) -> ctx.CollectionTypes.[idx] <- (libName, genericArgs |> List.map (mapTypeKnown ctx))
        | _ -> ()
        mapped
    // KeyValuePair<'K,'V> is a pair, like in Fable (`kv.Key` / `kv.Value` read the items; the constructor makes the tuple)
    | Fable.Type.DeclaredType(entRef, [ k; v ]) when entRef.FullName = "System.Collections.Generic.KeyValuePair`2" ->
        mapTypeKnown ctx (Fable.Type.Tuple([ k; v ], false))
    // `'T[,]`: a struct of the data array and the two sizes (the front end types it as System.Array`2)
    | Fable.Type.DeclaredType(entRef, [ elementType ]) when entRef.FullName = "System.Array`2" ->
        let elemT = mapTypeKnown ctx elementType
        let (_, idx) = getOrAddArray2DTypeFor ctx elementType elemT
        WType.Ref(idx, false)
    // `JsObj`: a value of the host that the program cannot look into (an element, a 2D context, an event) is the host's own, an `externref`, and crosses the boundary as it is
    | Fable.Type.DeclaredType(entRef, _) when entRef.FullName = "Fable.Core.JsObj" -> WType.Externref
    // StringBuilder: always maps to the pre-registered $StringBuilder struct
    | Fable.Type.DeclaredType(entRef, _) when entRef.FullName = "System.Text.StringBuilder" ->
        WType.Ref(StringBuilderTypeIdx, false)
    // `seq<'T>` is a (strict) list: the Seq handlers already read a seq-typed value as a list, a list is a seq as is, and
    // an array or other collection passed as a seq is converted where it is coerced (`toSeqList`)
    | Fable.Type.DeclaredType(entRef, [ elem ]) when entRef.FullName = "System.Collections.Generic.IEnumerable`1" ->
        mapTypeKnown ctx (Fable.Type.List elem)
    | Fable.Type.DeclaredType(entRef, genericArgs) ->
        // Try the generic instance key first (for on-demand registered DUs like Result<T,E>)
        if not genericArgs.IsEmpty then
            let argKeys = genericArgs |> List.map (fun t -> wTypeKey (mapTypeKnown ctx t)) |> String.concat ","
            let instKey = $"{entRef.FullName}<{argKeys}>"
            match ctx.GenericDuRegistry.TryGetValue(instKey) with
            | true, idx -> WType.Ref(idx, false)
            | false, _ ->
                // A generic RECORD gets one struct per instantiation (Box<int>, Box<float>, … differ in their fields)
                match registerGenericRecord ctx entRef genericArgs instKey with
                | Some idx -> WType.Ref(idx, false)
                | None ->
                match registerGenericClass ctx entRef genericArgs instKey with
                | Some idx -> WType.Ref(idx, false)
                | None ->
                // A union gets the structs of an instantiation here, the first time its type is mapped: a closure signature
                // `Result<int,string> -> …` is mapped before any case is constructed.  Also a union declared in the program
                // (`Cmd<'Msg>`): its constructors and matches use the instantiation (TransformConstruct, TransformExpr), so the
                // signatures must too — a function returning `CmdNone` at a record type built one instantiation and declared
                // another, which only validated while the structs of a union were canonical by shape.
                match registerGenericUnion ctx entRef genericArgs instKey with
                | Some idx -> WType.Ref(idx, false)
                | None ->
                // An interface of the program or of the base library with type arguments (`IEqualityComparer<string>`): the vtable
                // and the box of this instantiation
                match registerGenericInterface ctx entRef genericArgs instKey with
                | Some boxIdx -> WType.Ref(boxIdx, false)
                | None ->
                // Fall back to non-generic key (ClassDeclaration-registered types)
                match Map.tryFind entRef.FullName ctx.TypeRegistry with
                | Some idx -> WType.Ref(idx, false)
                | None -> WType.I32
        else
            match Map.tryFind entRef.FullName ctx.TypeRegistry with
            | Some idx -> WType.Ref(idx, false)
            | None ->
                // Check if it's a registered interface (vtable box struct).
                // VTableRegistry is populated when a ClassDeclaration implementing
                // the interface is processed, which always precedes function bodies.
                let ifaceName = entRef.FullName
                if ctx.VTableRegistry.ContainsKey(ifaceName) then
                    let _, boxTypeIdx, _, _ = ctx.VTableRegistry.[ifaceName]
                    WType.Ref(boxTypeIdx, false)
                else WType.I32
    // an anonymous record is a tuple of its fields (F# keeps them sorted by name, so the order is canonical)
    | Fable.Type.AnonymousRecordType(_, fieldTypes, isStruct) -> mapTypeKnown ctx (Fable.Type.Tuple(fieldTypes, isStruct))
    | Fable.Type.Tuple(elementTypes, _) ->
        WType.Ref(getOrAddTupleType ctx (elementTypes |> List.map (mapTypeKnown ctx)), false)
    | Fable.Type.Option(innerType, _) ->
        let innerWType = mapTypeKnown ctx innerType
        match innerWType with
        | WType.Ref(innerIdx, false) ->
            // Non-null inner ref → no wrapper struct needed.
            // A nullable ref (ref null $T) directly encodes the option:
            //   null  = None
            //   non-null ptr = Some value
            // Non-nullable inner is required: nullable inners (lists, nested options)
            // would make None ≡ Some(empty/None), breaking the encoding.
            WType.Ref(innerIdx, true)
        | _ ->
            // Primitive inner type (I32/I64/F64), unit or already-nullable ref → wrapper struct.
            WType.Ref(getOrAddOptionType ctx innerWType, true)
    | Fable.Type.List(elementType) ->
        let elemWType = mapTypeKnown ctx elementType
        let key = wTypeKey elemWType
        if not (ctx.ListRegistry.ContainsKey(key)) then
            let typeIdx = ctx.TypeDefs.Count
            ctx.TypeDefs.Add(
                { Name = $"ListCons_{typeIdx}"
                  Def = WTypeDef.Struct(
                    [ { Name = "head"; Type = elemWType; Mutable = false }
                      { Name = "tail"; Type = WType.Ref(ListBaseTypeIdx, true); Mutable = true } ],
                    Some ListBaseTypeIdx) })
            ctx.ListRegistry.[key] <- typeIdx
        WType.Ref(ListBaseTypeIdx, true)
    | Fable.Type.Array(elementType, Fable.ArrayKind.ResizeArray) ->
        // ResizeArray<T> is backed by a growable struct { data; len }.
        let elemT = mapTypeKnown ctx elementType
        let (_, ravTypeIdx) = getOrAddResizeArrayTypeFor ctx elementType elemT
        WType.Ref(ravTypeIdx, false)
    | Fable.Type.Array(elementType, _) ->
        let elemT = mapTypeKnown ctx elementType
        WType.Ref(getOrAddArrayTypeFor ctx elementType elemT, false)
    | _ -> mapType t


/// The mapped types of `fields` (the fields of a record or class, or of one union case) of `ent` instantiated with `genericArgs`: the entity's
/// type parameters are bound to the (already mapped) arguments, and a use site with another binding in scope sees the entity's own.  A field of type
/// `unit` (also `'T` bound to unit) maps to `Void`, which a struct does not keep: whoever lays out or indexes a struct skips those.
and fieldTypesOf (ctx: Ctx) (ent: Fable.Entity) (genericArgs: Fable.Type list) (fields: Fable.Field list) : (Fable.Field * WType) list =
    let inner =
        if ent.GenericParameters.Length <> genericArgs.Length then ctx
        else
            let subst =
                (ent.GenericParameters |> List.map (fun p -> p.Name), genericArgs |> List.map (mapTypeKnown ctx))
                ||> List.zip |> Map.ofList
            { ctx with TypeSubst = if subst.IsEmpty then ctx.TypeSubst else subst }
    fields |> List.map (fun f -> f, mapTypeKnown inner f.FieldType)

/// On-demand struct for ONE instantiation of a generic class (`Stack<'T>`), when the class was compiled from source: its
/// fields with the class's type parameters bound to the (already mapped) type arguments.  Reference fields are stored
/// nullable and every field is mutable — the constructor body assigns them.  `None` for anything else.
and registerGenericClass (ctx: Ctx) (entRef: Fable.EntityRef) (genericArgs: Fable.Type list) (instKey: string) : int option =
    if not (Map.containsKey entRef.FullName ctx.TypeRegistry) then None else
    let ent = try Some(ctx.Compiler.GetEntity entRef) with _ -> None
    match ent with
    | Some ent when not ent.IsFSharpRecord && not ent.IsFSharpUnion && not ent.IsInterface
                    && ent.GenericParameters.Length = genericArgs.Length
                    && (match ent.BaseType with None -> true | Some b -> b.Entity.FullName = "System.Object" || b.Entity.FullName = "System.ValueType") ->
        let idx = ctx.TypeDefs.Count
        ctx.GenericDuRegistry.[instKey] <- idx
        ctx.TypeDefs.Add({ Name = instKey; Def = WTypeDef.Struct([], None) })   // slot, filled below
        let fields =
            fieldTypesOf ctx ent genericArgs (instanceFields ent)
            |> List.filter (fun (_, t) -> t <> WType.Void)
            |> List.map (fun (f, t) ->
                let ty = match t with WType.Ref(i, _) -> WType.Ref(i, true) | t -> t
                { Name = f.Name; Type = ty; Mutable = true })
        // An instance with the layout of the generic class is declared as its subtype: the constructor that a class inheriting `Box<int>`
        // calls is compiled for the generic class, the members for the instance, and an object of the heir must be both.
        let generic =
            Map.tryFind entRef.FullName ctx.TypeRegistry
            |> Option.filter (fun g ->
                g < idx && (match ctx.TypeDefs.[g].Def with WTypeDef.Struct(inner, None) -> inner = fields | _ -> false))
        ctx.TypeDefs.[idx] <- { Name = instKey; Def = WTypeDef.Struct(fields, generic) }
        Some idx
    | _ -> None

/// On-demand base + case structs for ONE instantiation of a union (`Result<int,string>`): `{ tag }` and one `{ tag; fields… }`
/// subtype per case, at consecutive indices after the base (`GenericDuRegistry["<key>"]`, `["<key>#<case>"]`).  The fields are
/// mapped with the union's type parameters bound to the (already mapped) type arguments, so a nested `'T option` or `'T list` is
/// the instantiated one.  `None` when `entRef` is not a union of that many type parameters.  Registered already → its base index.
and registerGenericUnion (ctx: Ctx) (entRef: Fable.EntityRef) (genericArgs: Fable.Type list) (instKey: string) : int option =
    match ctx.GenericDuRegistry.TryGetValue(instKey) with
    | true, idx -> Some idx
    | false, _ ->
    match Map.tryFind instKey ctx.TypeRegistry with
    | Some idx -> Some idx
    | None ->
    let ent = try Some(ctx.Compiler.GetEntity entRef) with _ -> None
    match ent with
    | Some ent when ent.IsFSharpUnion && ent.GenericParameters.Length = genericArgs.Length ->
        let baseIdx = ctx.TypeDefs.Count
        let cases = ent.UnionCases
        // pre-register every index: a field can mention this union (a recursive type) or register further types
        ctx.GenericDuRegistry.[instKey] <- baseIdx
        for i in 0 .. cases.Length - 1 do
            ctx.GenericDuRegistry.[$"{instKey}#{i}"] <- baseIdx + 1 + i
        addUnionBase ctx instKey
        // reserve ALL case slots first (baseIdx + 1 + i): mapping a field type can register further types (a list of this very
        // union, …) and would otherwise push the later cases off their indices
        for i in 0 .. cases.Length - 1 do
            ctx.TypeDefs.Add({ Name = $"{instKey}#{i}"; Def = WTypeDef.Struct([], Some baseIdx) })
        for i in 0 .. cases.Length - 1 do
            let dataFields =
                fieldTypesOf ctx ent genericArgs cases.[i].UnionCaseFields
                |> List.map (fun (f, t) -> { Name = f.Name; Type = t; Mutable = false })
                |> List.filter (fun f -> f.Type <> WType.Void)
            ctx.TypeDefs.[baseIdx + 1 + i] <-
                { Name = $"{instKey}#{i}"
                  Def = WTypeDef.Struct({ Name = "tag"; Type = WType.I32; Mutable = false } :: dataFields, Some baseIdx) }
        Some baseIdx
    | _ -> None

/// On-demand struct for ONE instantiation of a generic record: the fields are mapped with the record's type
/// parameters bound to the (already mapped) type arguments.  `None` when `entRef` is not a generic record.
and registerGenericRecord (ctx: Ctx) (entRef: Fable.EntityRef) (genericArgs: Fable.Type list) (instKey: string) : int option =
    let ent = try Some(ctx.Compiler.GetEntity entRef) with _ -> None
    match ent with
    | Some ent when ent.IsFSharpRecord && ent.GenericParameters.Length = genericArgs.Length ->
        let idx = ctx.TypeDefs.Count
        ctx.GenericDuRegistry.[instKey] <- idx                         // first: a recursive field finds itself
        ctx.TypeDefs.Add({ Name = instKey; Def = WTypeDef.Struct([], None) })   // slot, filled below
        let fields =
            fieldTypesOf ctx ent genericArgs (instanceFields ent)
            |> List.map (fun (f, t) -> { Name = f.Name; Type = t; Mutable = f.IsMutable })
            |> List.filter (fun f -> f.Type <> WType.Void)
        ctx.TypeDefs.[idx] <- { Name = instKey; Def = WTypeDef.Struct(fields, None) }
        Some idx
    | _ -> None

/// The vtable slots of an interface, in declaration order, derived from its abstract members: (member name, parameter types
/// without self, result type), the interface's own type parameters mapped through `ctx.TypeSubst`.  None when the declaration
/// alone does not determine them (inherited interfaces, generic members, overloaded names, no members): the first
/// implementation registers the interface instead.
and interfaceSlotsKnown (ctx: Ctx) (ent: Fable.Entity) : (string * WType list * WType) list option =
    let members =
        ent.MembersFunctionsAndValues
        |> Seq.filter (fun m -> m.IsDispatchSlot && not m.IsProperty)
        |> List.ofSeq
    let determined =
        not members.IsEmpty
        && Seq.isEmpty ent.DeclaredInterfaces
        && members |> List.forall (fun m -> m.GenericParameters.IsEmpty)
        && (members |> List.map (fun m -> m.CompiledName) |> List.distinct).Length = members.Length
    if not determined then None
    else
        members
        |> List.map (fun m ->
            let args =
                m.CurriedParameterGroups
                |> List.concat
                |> List.map (fun p -> mapTypeKnown ctx p.Type)
                |> List.filter (fun t -> t <> WType.Void)
            let result = match m.ReturnParameter.Type with Fable.Type.Unit -> WType.Void | t -> mapTypeKnown ctx t
            m.CompiledName, args, result)
        |> Some

/// The vtable and box of ONE instantiation of a generic interface declared in source (the program's or the base library's):
/// the slots are computed with the interface's type parameters bound to the (already mapped) type arguments, as for a generic
/// record.  Returns the box type's index.  `None` for an interface of the BCL, for one that is not generic, and for one whose
/// declaration does not determine its slots.
and registerGenericInterface (ctx: Ctx) (entRef: Fable.EntityRef) (genericArgs: Fable.Type list) (instKey: string) : int option =
    match ctx.VTableRegistry.TryGetValue instKey with
    | true, (_, boxIdx, _, _) -> Some boxIdx
    | false, _ ->
    // an argument that is a type parameter nothing binds (the placeholder struct of an open generic class mapping its fields) is no instantiation
    let rec unbound (t: Fable.Type) : bool =
        match t with
        | Fable.Type.GenericParam(name, _, _) -> not (Map.containsKey name ctx.TypeSubst)
        | Fable.Type.List e | Fable.Type.Option(e, _) | Fable.Type.Array(e, _) -> unbound e
        | Fable.Type.Tuple(ts, _) -> List.exists unbound ts
        | Fable.Type.LambdaType(a, r) -> unbound a || unbound r
        | Fable.Type.DelegateType(ts, r) -> List.exists unbound ts || unbound r
        | Fable.Type.DeclaredType(_, ts) -> List.exists unbound ts
        | _ -> false
    match entRef.Path with
    | Fable.SourcePath _ when not (List.exists unbound genericArgs) && not (interfacesInProgress.Contains instKey) ->
        let ent = try Some(ctx.Compiler.GetEntity entRef) with _ -> None
        match ent with
        | Some ent when ent.IsInterface && ent.GenericParameters.Length = genericArgs.Length ->
            interfacesInProgress.Add instKey |> ignore
            try
                let subst =
                    (ent.GenericParameters |> List.map (fun p -> p.Name), genericArgs |> List.map (mapTypeKnown ctx))
                    ||> List.zip |> Map.ofList
                match interfaceSlotsKnown { ctx with TypeSubst = subst } ent with
                | Some slots -> Some(snd (registerInterfaceVTable ctx instKey slots))
                | None -> None
            finally
                interfacesInProgress.Remove instKey |> ignore
        | _ -> None
    | _ -> None

/// The key under which the vtable of the interface type `entRef<genericArgs>` is registered: its full name, or, for an
/// interface with type arguments, the full name with the instantiation — the key of the generic instantiation of any type.
and interfaceKeyOf (ctx: Ctx) (entRef: Fable.EntityRef) (genericArgs: Fable.Type list) : string =
    if genericArgs.IsEmpty then entRef.FullName
    else
        let argKeys = genericArgs |> List.map (fun t -> wTypeKey (mapTypeKnown ctx t)) |> String.concat ","
        let instKey = $"{entRef.FullName}<{argKeys}>"
        // the instantiation is registered when its type is mapped; one that is not (an interface of the BCL, say) keeps the plain name
        match registerGenericInterface ctx entRef genericArgs instKey with
        | Some _ -> instKey
        | None -> entRef.FullName

/// Struct type index of a declared (record / class) type — of its INSTANTIATION when it is generic.
let declaredStructIdx (ctx: Ctx) (t: Fable.Type) : int option =
    match t with
    | Fable.Type.DeclaredType(entRef, _) when Map.containsKey entRef.FullName ctx.TypeRegistry ->
        (match mapTypeKnown ctx t with WType.Ref(idx, _) -> Some idx | _ -> None)
    | _ -> None

let mapResultTypeKnown (ctx: Ctx) (t: Fable.Type) : WType =
    match t with
    | Fable.Type.Unit -> WType.Void
    | _ -> mapTypeKnown ctx t

/// Function type alias used to pass `transformExpr` into replacement modules.
/// Breaking the mutual recursion via higher-order parameter.
type TransformFn = Ctx -> Fable.Expr -> WExpr



/// The key a source file carries in the names of its functions (`Look_number` for `number` of Look.fs).  It is the file's stem, and for the second and later files of a compilation that share a stem
/// (`Look.fs` of two referenced projects, `Types.fs` of a library and of a program) `Look~2`, `Look~3` in the order of compilation: the stem alone names the functions of both alike, and the second
/// `number` would silently be the first.  The first file of a stem keeps the plain stem, so the names of a program that has no clash do not change.
module FileKeys =
    let private full (path: string) : string =
        try System.IO.Path.GetFullPath path with _ -> path

    let private stemOf (path: string) : string = System.IO.Path.GetFileNameWithoutExtension path

    /// The keys of the files of a compilation, in the order they are compiled.
    let assign (paths: string list) : Map<string, string> =
        paths
        |> List.map full
        |> List.distinct
        |> List.fold
            (fun (keys, seen: Map<string, int>) path ->
                let stem = stemOf path
                let n = (Map.tryFind stem seen |> Option.defaultValue 0) + 1
                Map.add path (if n = 1 then stem else sprintf "%s~%d" stem n) keys, Map.add stem n seen)
            (Map.empty, Map.empty)
        |> fst

    /// The key of the file at `path` (absolute); a file that is not part of the compilation keeps its stem.
    let keyOf (ctx: Ctx) (path: string) : string =
        match Map.tryFind (full path) ctx.FileKeys with
        | Some key -> key
        | None -> stemOf path

    /// The key of a file that an import names: the import's path is relative to the file that is being compiled.
    let keyOfImport (ctx: Ctx) (importPath: string) : string =
        let resolved =
            try System.IO.Path.Combine(System.IO.Path.GetDirectoryName ctx.Compiler.CurrentFile, importPath)
            with _ -> importPath
        keyOf ctx resolved
