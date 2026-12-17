/// Builtin functions for building the CLI itself
/// (as opposed to functions CLI programs call, which live in packages)
module Builtins.CliHost.Libs.Cli

open System.Threading.Tasks


open Prelude
open LibExecution.RuntimeTypes
open LibExecution.Builtin.Shortcuts
open LibExecution.Effects

module PT = LibExecution.ProgramTypes
module RT = LibExecution.RuntimeTypes
module NR = LibExecution.RuntimeTypes.NameResolution
module VT = LibExecution.ValueType
module AT = LibExecution.AnalysisTypes
module Dval = LibExecution.Dval
module PT2RT = LibExecution.ProgramTypesToRuntimeTypes
module RT2DT = LibExecution.RuntimeTypesToDarkTypes
module PT2DT = LibExecution.ProgramTypesToDarkTypes
module PTAst = LibExecution.ProgramTypesAst
module Exe = LibExecution.Execution
module Pending = LibExecution.Pending
module Scheduler = LibExecution.Scheduler
module PackageRefs = LibExecution.PackageRefs
module Json = Builtins.Pure.Libs.Json
module C2DT = LibExecution.CommonToDarkTypes
module D = LibExecution.DvalDecoder
module Utils = Builtins.CliHost.Utils
module Tracing = LibDB.Tracing
module P = LibParser.Parser
module WT = LibParser.WrittenTypes
module WT2PT = LibParser.WrittenTypesToProgramTypes
module WTSourceFile = LibParser.SourceFile
module Validation = LibParser.Validation
module NRslv = LibParser.NameResolver
module HashStabilization = LibDB.HashStabilization
module AstTransformer = LibDB.AstTransformer
module ItemLocation = LibDB.ItemLocation
module PolicyStore = LibDB.PolicyStore
module Permission = LibExecution.Permissions
module PolicyDT = LibExecution.PermissionsToDarkTypes


module ScriptOrEvalInput = LibDB.Traces.ScriptOrEvalInput


module ParseError =
  type ParseError = Message of string

  let fqTypeName () =
    FQTypeName.fqPackage (
      PackageRefs.Type.LanguageTools.Parser.CliScript.parseError ()
    )

  let toDT (err : ParseError) : Dval =
    let typeName = fqTypeName ()
    let (caseName, fields) =
      match err with
      | Message msg -> "Message", [ DString msg ]
    DEnum(typeName, typeName, [], caseName, fields)

  let fromDT (d : Dval) : ParseError =
    match d with
    | DEnum(_, _, _, "Message", [ DString msg ]) -> Message msg
    | _ -> Exception.raiseInternal "Invalid ParseError Dval" [ "dval", d ]

/// Lower a script's source items to a PTCliScriptModule. CLI execution identifies
/// the script by owner/scriptName; nested `module` blocks only affect the package
/// module path used when lowering declarations. `WTSourceFile.items` provides the
/// shared flat view over the parser's nested module tree.
///
/// Two passes: lower once against the base package manager, add the script's own
/// declarations to a package-manager overlay, then re-lower so declarations can
/// refer to siblings in the same script (for example, `main` calling `helper`).
/// The two passes are inherent: pass 1 cannot resolve those sibling references
/// because the declarations are not in the PM yet.
///
let private declarationsToModule
  (state : RT.ExecutionState)
  (owner : string)
  (scriptName : string)
  (parameters : List<string>)
  (validated : Validation.ValidatedSourceFile)
  : Utils.CliScript.PTCliScriptModule =
  let sourceItems =
    validated |> Validation.ValidatedSourceFile.toWrittenTypes |> WTSourceFile.items
  let builtins = state.builtins
  let baseModules = if scriptName = "" then [] else [ scriptName ]

  // Build WT package declarations + top-level expressions.
  let fnList =
    sourceItems
    |> List.choose (function
      | WTSourceFile.Fn(declPath, fn) ->
        Some(WT.packageFn owner (baseModules @ declPath) fn)
      | _ -> None)
  let typeList =
    sourceItems
    |> List.choose (function
      | WTSourceFile.Type(declPath, t) ->
        Some(WT.packageType owner (baseModules @ declPath) t)
      | _ -> None)
  let valueList =
    sourceItems
    |> List.choose (function
      | WTSourceFile.Value(declPath, v) ->
        Some(WT.packageValue owner (baseModules @ declPath) v)
      | _ -> None)
  let traitList =
    sourceItems
    |> List.choose (function
      | WTSourceFile.Trait(declPath, t) ->
        Some(WT.packageTrait owner (baseModules @ declPath) t)
      | _ -> None)
  let implList =
    sourceItems
    |> List.choose (function
      | WTSourceFile.Impl(memberPath, impl) ->
        Some(WT.packageImpl owner (baseModules @ memberPath) impl)
      | _ -> None)
  // Each trailing expr keeps its module path, so an expr inside `module M =`
  // can still resolve M's declarations by short name. Test decls are produced only by
  // test-mode parsing, not the CLI path, so `Test` and `Assertion` items are not collected.
  let wtExprs =
    sourceItems
    |> List.choose (function
      | WTSourceFile.Expr(declPath, e) -> Some(baseModules @ declPath, e)
      | _ -> None)

  let onMissing = NRslv.OnMissing.Allow

  // Graft locations are derived from names only, so they're identical across
  // both lowering passes (pass 2 keeps each decl's name, changing only body/hash).
  let fnLocations =
    fnList |> List.map (fun f -> WT2PT.PackageFn.Name.toLocation f.name)
  let typeLocations =
    typeList |> List.map (fun t -> WT2PT.PackageType.Name.toLocation t.name)
  let valueLocations =
    valueList |> List.map (fun v -> WT2PT.PackageValue.Name.toLocation v.name)
  let traitLocations =
    traitList |> List.map (fun t -> WT2PT.Trait.Name.toLocation t.name)
  let implLocations =
    implList |> List.map (fun i -> WT2PT.TraitImpl.Name.toLocation i.name)

  // Where each node starts in the source, by node id, so the checker's findings can give a
  // line. The final lowering of the functions and of the expressions fills it.
  let sourceRanges = System.Collections.Generic.Dictionary<id, WT.Range>()

  let lowerFns ranges pm =
    fnList
    |> List.map (fun fn ->
      WT2PT.PackageFn.toPTWithRanges
        builtins
        pm
        onMissing
        (WT2PT.PackageFn.Name.toModules fn.name)
        ranges
        fn)
  let lowerTypes pm =
    typeList
    |> List.map (fun t ->
      WT2PT.PackageType.toPT
        pm
        onMissing
        (WT2PT.PackageType.Name.toModules t.name)
        t)
  let lowerValues pm =
    valueList
    |> List.map (fun v ->
      WT2PT.PackageValue.toPT
        builtins
        pm
        onMissing
        (WT2PT.PackageValue.Name.toModules v.name)
        v)
  let lowerTraits pm =
    traitList
    |> List.map (fun t ->
      WT2PT.Trait.toPT pm onMissing (t.name.owner :: t.name.modules) t)
  let lowerImpls pm =
    implList
    |> List.map (fun i ->
      WT2PT.TraitImpl.toPT
        builtins
        pm
        onMissing
        (i.name.owner :: i.name.modules @ [ i.name.name ])
        i)

  // WT2PT leaves each declaration with an empty `Hash ""`, and the graft below
  // keys declarations by hash, so each needs a distinct one before it can be
  // grafted. Use a location placeholder, not a content hash: a hash taken
  // before resolution is computed over unresolved references, which serialise
  // without their names, so two declarations differing only in which sibling
  // they mention would hash the same and the graft would keep one of them.
  let stampFn (f : PT.PackageFn.PackageFn) loc =
    { f with hash = ItemLocation.placeholderHash loc }
  let stampType (t : PT.PackageType.PackageType) loc =
    { t with hash = ItemLocation.placeholderHash loc }
  let stampValue (v : PT.PackageValue.PackageValue) loc =
    { v with hash = ItemLocation.placeholderHash loc }
  let stampTrait (t : PT.Trait.Trait) loc =
    { t with hash = ItemLocation.placeholderHash loc }
  let stampImpl (i : PT.TraitImpl.TraitImpl) loc =
    { i with hash = ItemLocation.placeholderHash loc }

  // Pass 1: lower against the base pm (intra-script refs unresolved, allowed).
  //
  // `ptForBranch`: names resolve as the run's branch sees them. A branch's own content is in the
  // shared content tables, so what a name resolves to runs by hash on any branch.
  //
  // Approvals authorize an exact version; they never select which code runs.
  let pm0 = LibDB.PackageManager.ptForBranch state.branchId
  let fns1 = lowerFns None pm0 |> (fun fns -> List.map2 stampFn fns fnLocations)
  let types1 = lowerTypes pm0 |> (fun ts -> List.map2 stampType ts typeLocations)
  let values1 = lowerValues pm0 |> (fun vs -> List.map2 stampValue vs valueLocations)
  let traits1 = lowerTraits pm0 |> (fun ts -> List.map2 stampTrait ts traitLocations)
  let impls1 = lowerImpls pm0 |> (fun is -> List.map2 stampImpl is implLocations)

  // Graft the script's own declarations into the pm, keyed by location.
  let pm1 =
    pm0
    |> PT.PackageManager.withExtras
      (List.zip types1 typeLocations)
      (List.zip values1 valueLocations)
      (List.zip fns1 fnLocations)
      (List.zip traits1 traitLocations)
      (List.zip impls1 implLocations)

  // Pass 2: re-lower with the grafted pm so intra-script references resolve.
  let fns2 =
    lowerFns (Some sourceRanges) pm1
    |> (fun fns -> List.map2 stampFn fns fnLocations)
  let types2 = lowerTypes pm1 |> (fun ts -> List.map2 stampType ts typeLocations)
  let values2 = lowerValues pm1 |> (fun vs -> List.map2 stampValue vs valueLocations)
  let traits2 = lowerTraits pm1 |> (fun ts -> List.map2 stampTrait ts traitLocations)
  let impls2 = lowerImpls pm1 |> (fun is -> List.map2 stampImpl is implLocations)

  // References are resolved now, so hash for real. That keeps script
  // declarations content-addressed: one structurally identical to a package
  // declaration lands on the same hash, and a rename changes nothing.
  //
  // Pass-2 bodies still reference siblings by placeholder, so the hashes have
  // to be computed in dependency order with each sibling's real hash
  // substituted in. Stabilization does exactly that, batching SCCs, so
  // mutually recursive script declarations work too.
  let stabilization =
    HashStabilization.stabilize
      AstTransformer.emptyMapping
      { types =
          List.map2
            (fun (t : PT.PackageType.PackageType) loc ->
              ItemLocation.toFQN loc, (t, t.hash, loc))
            types2
            typeLocations
          |> Map.ofList
        fns =
          List.map2
            (fun (f : PT.PackageFn.PackageFn) loc ->
              ItemLocation.toFQN loc, (f, f.hash, loc))
            fns2
            fnLocations
          |> Map.ofList
        values =
          List.map2
            (fun (v : PT.PackageValue.PackageValue) loc ->
              ItemLocation.toFQN loc, (v, v.hash, loc))
            values2
            valueLocations
          |> Map.ofList
        traits =
          List.map2
            (fun (t : PT.Trait.Trait) loc ->
              ItemLocation.toFQN loc, (t, t.hash, loc))
            traits2
            traitLocations
          |> Map.ofList
        impls =
          List.map2
            (fun (i : PT.TraitImpl.TraitImpl) loc ->
              ItemLocation.toFQN loc, (i, i.hash, loc))
            impls2
            implLocations
          |> Map.ofList }

  let finalHash (current : PT.Hash) (loc : PT.ItemLocation) : PT.Hash =
    Map.tryFind (ItemLocation.toFQN loc) stabilization.fqnHashes
    |> Option.defaultValue current

  // Rewrite each body so its sibling references point at the final hashes.
  let fns =
    List.map2
      (fun (f : PT.PackageFn.PackageFn) loc ->
        { AstTransformer.transformFn stabilization.mapping f with
            hash = finalHash f.hash loc })
      fns2
      fnLocations
  let types =
    List.map2
      (fun (t : PT.PackageType.PackageType) loc ->
        { AstTransformer.transformType stabilization.mapping t with
            hash = finalHash t.hash loc })
      types2
      typeLocations
  let values =
    List.map2
      (fun (v : PT.PackageValue.PackageValue) loc ->
        { AstTransformer.transformValue stabilization.mapping v with
            hash = finalHash v.hash loc })
      values2
      valueLocations
  let traits =
    List.map2
      (fun (t : PT.Trait.Trait) loc ->
        { AstTransformer.transformTrait stabilization.mapping t with
            hash = finalHash t.hash loc })
      traits2
      traitLocations
  let impls =
    List.map2
      (fun (i : PT.TraitImpl.TraitImpl) loc ->
        { AstTransformer.transformImpl stabilization.mapping i with
            hash = finalHash i.hash loc })
      impls2
      implLocations

  // Graft the final declarations for the expressions' lowering, so their refs
  // match the returned decls exactly.
  let pm2 =
    pm0
    |> PT.PackageManager.withExtras
      (List.zip types typeLocations)
      (List.zip values valueLocations)
      (List.zip fns fnLocations)
      (List.zip traits traitLocations)
      (List.zip impls implLocations)

  // Register the same declarations so a runtime error can still name them. The
  // error outlives this graft: the CLI renders it once execution has returned,
  // and the pretty-printer turns hashes back into names by asking where a hash
  // is bound.
  LibDB.EphemeralPackages.register
    (List.map2
      (fun (t : PT.PackageType.PackageType) loc -> t.hash, loc)
      types
      typeLocations)
    (List.map2
      (fun (v : PT.PackageValue.PackageValue) loc -> v.hash, loc)
      values
      valueLocations)
    (List.map2 (fun (f : PT.PackageFn.PackageFn) loc -> f.hash, loc) fns fnLocations)
    (List.map2 (fun (t : PT.Trait.Trait) loc -> t.hash, loc) traits traitLocations)
    (List.map2
      (fun (i : PT.TraitImpl.TraitImpl) loc -> i.hash, loc)
      impls
      implLocations)

  // Script expressions take `args` as a parameter; eval expressions run directly.
  let expressionContext =
    { WT2PT.Context.currentFnName = None
      WT2PT.Context.argMap =
        parameters |> List.mapi (fun index name -> name, index) |> Map.ofList
      WT2PT.Context.localBindings = Set.empty
      WT2PT.Context.sourceRanges = Some sourceRanges }
  let exprs =
    wtExprs
    |> List.map (fun (modules, e) ->
      let expr =
        WT2PT.Expr.toPT
          builtins
          pm2
          onMissing
          (owner :: modules)
          expressionContext
          e
      match parameters with
      | [] -> expr
      | first :: rest ->
        let parameter name = PT.LPVariable(gid (), name)
        let lambdaId = gid ()
        sourceRanges[lambdaId] <- WT.exprRange e
        PT.ELambda(
          lambdaId,
          NEList.ofList (parameter first) (List.map parameter rest),
          expr
        ))

  let emptyDefs : Utils.CliScript.Definitions = { types = []; values = []; fns = [] }
  { Utils.CliScript.PTCliScriptModule.types = types
    values = values
    fns = fns
    traits = traits
    impls = impls
    submodules = emptyDefs
    exprs = exprs
    sourceRanges = sourceRanges }

/// In a script, a top-level `let` value is a statement, so every function after it is nested in
/// it, and a nested function can't call one defined below it. Caught here, where the run would
/// only say the later function was not found.
let private callsToLaterNestedFns
  (parameters : List<string>)
  (m : Utils.CliScript.PTCliScriptModule)
  : List<P.Diagnostic> =
  let rangeOf (id : id) = m.sourceRanges.TryGetValue id
  // the nearest expression around the use that has a source range: a called name has none
  let rec firstUse (name : string) (e : PT.Expr) : Option<id> =
    match e with
    | PT.EVariable(id, n) when n = name -> Some id
    | _ ->
      PTAst.subExprs e
      |> List.tryPick (firstUse name)
      |> Option.map (fun id ->
        if m.sourceRanges.ContainsKey id then id else PT.Expr.toID e)
  let rec nestedFns (e : PT.Expr) : List<string * PT.Expr> =
    match e with
    | PT.ELet(_, PT.LPVariable(_, name), _, PT.ELambda(_, _, body), rest) ->
      (name, body) :: nestedFns rest
    | PT.ELet(_, _, _, _, rest)
    | PT.EStatement(_, _, rest) -> nestedFns rest
    | _ -> []
  let rec firstLaterCall (fns : List<string * PT.Expr>) =
    match fns with
    | [] -> None
    | (caller, body) :: later ->
      later
      |> List.tryPick (fun (callee, _) ->
        firstUse callee body |> Option.map (fun id -> (caller, callee, id)))
      |> Option.orElse (firstLaterCall later)
  m.exprs
  |> List.choose (fun e ->
    let e =
      match parameters, e with
      | _ :: _, PT.ELambda(_, _, body) -> body
      | _ -> e
    match e with
    | PT.ELet(letId, pat, _, value, rest) ->
      match value, firstLaterCall (nestedFns rest) with
      | PT.ELambda _, _
      | _, None -> None
      | _, Some(caller, callee, useId) ->
        match rangeOf useId, rangeOf letId with
        | (true, useRange), (true, letRange) ->
          let hint =
            match pat with
            | PT.LPVariable(_, name) ->
              $"write `val {name} = ...` if it is a constant, or move the `let` below the functions and pass the value in"
            | _ -> "move the `let` below the functions and pass the value in"
          Some(
            { code = "SCRIPT-NESTED-FORWARD-CALL"
              severity = P.DiagError
              range = useRange
              message =
                $"`{caller}` calls `{callee}`, which is defined below it. The `let` on line {letRange.start.row + 1} is a statement, so the functions after it are nested, and a nested function can only call the ones above it."
              related = []
              hint = Some hint }
            : P.Diagnostic
          )
        | _ -> None
    | _ -> None)


/// Parse a whole CLI script with the hand-written parser, lowering `WT → PT`. One
/// parser feeds both the editor (WrittenTypes directly) and execution (via this
/// lowering).
let private parseCliSource
  (state : RT.ExecutionState)
  (owner : string)
  (scriptName : string)
  (parameters : List<string>)
  (code : string)
  : Result<Utils.CliScript.PTCliScriptModule, List<P.Diagnostic>> =
  match P.parseFor Validation.Script code with
  | Error diagnostics -> Error diagnostics
  | Ok validated ->
    // Reserve `args` at the script root. Module members such as `Util.args`
    // do not conflict with the script input.
    let reservedDeclarations =
      validated
      |> Validation.ValidatedSourceFile.toWrittenTypes
      |> WTSourceFile.items
      |> List.choose (function
        | WTSourceFile.Value([], value) -> Some(value.name, "value")
        | WTSourceFile.Fn([], fn) -> Some(fn.name, "function")
        | _ -> None)
      |> List.choose (fun (name, kind) ->
        if List.contains name.name parameters then
          Some(
            { code = "SCRIPT-RESERVED-NAME"
              severity = P.DiagError
              range = name.range
              message =
                $"`{name.name}` contains script arguments; choose another name for this {kind}."
              related = []
              hint =
                Some
                  "Read command-line arguments from `args`, or rename your declaration." }
            : P.Diagnostic
          )
        else
          None)
    match reservedDeclarations with
    | _ :: _ -> Error reservedDeclarations
    | [] ->
      let m = declarationsToModule state owner scriptName parameters validated
      // Report unresolved traits and methods here; dispatch would otherwise skip
      // these impls and fail later at the call.
      let implDecls =
        validated
        |> Validation.ValidatedSourceFile.toWrittenTypes
        |> WTSourceFile.items
        |> List.choose (function
          | WTSourceFile.Impl(_, impl) -> Some impl
          | _ -> None)
      let unresolved =
        List.zip implDecls m.impls
        |> List.collect (fun (decl, impl) ->
          let traitProblem =
            match impl.trait_.resolved with
            | Error _ ->
              let written = String.concat "." impl.trait_.originalName
              [ ({ code = "RESOLVE-TRAIT"
                   severity = P.DiagError
                   range = decl.trait_.range
                   message = $"Trait `{written}` couldn't be found"
                   related = []
                   hint =
                     Some
                       "name the trait in full, e.g. `Stdlib.Add`, or declare it above" }
                : P.Diagnostic) ]
            | Ok _ -> []
          let methodProblems =
            impl.methods
            |> List.choose (fun (m, nr) ->
              match nr.resolved with
              | Error _ ->
                let written = String.concat "." nr.originalName
                Some(
                  { code = "RESOLVE-IMPL-METHOD"
                    severity = P.DiagError
                    range = decl.range
                    message =
                      $"Method `{m}` names `{written}`, which couldn't be found"
                    related = []
                    hint = None }
                  : P.Diagnostic
                )
              | Ok _ -> None)
          traitProblem @ methodProblems)
      match unresolved @ callsToLaterNestedFns parameters m with
      | [] -> Ok m
      | diagnostics -> Error diagnostics

/// Parse a script with `args` available in top-level expressions.
let parseCliScript
  (state : RT.ExecutionState)
  (owner : string)
  (scriptName : string)
  (code : string)
  : Result<Utils.CliScript.PTCliScriptModule, List<P.Diagnostic>> =
  parseCliSource state owner scriptName [ "args" ] code


/// Parse a single expression (the `eval` path): the script lowering with no
/// module, so `let x = … in x` and short statement sequences also work; a
/// bare expression is just `exprs`.
let parseCliExpr
  (state : RT.ExecutionState)
  (expression : string)
  : Result<Utils.CliScript.PTCliScriptModule, List<P.Diagnostic>> =
  parseCliSource state "" "" [] expression


/// Parse the saved input as eval code or a script.
let parseScriptOrEvalInput
  (state : RT.ExecutionState)
  (input : LibDB.Traces.ScriptOrEvalInput)
  =
  match input with
  | LibDB.Traces.EvalExpression(source, _) -> parseCliExpr state source
  | LibDB.Traces.RunScript(_, source, _, _) ->
    parseCliScript state "CliScript" "" source


module ExecutionError =
  let fqTypeName () = FQTypeName.fqPackage (PackageRefs.Type.Cli.executionError ())
  let typeRef () = TCustomType(NR.ok (fqTypeName ()), [])

  let unhandledTypeName () = FQTypeName.fqPackage (PackageRefs.Type.Cli.unhandled ())

  type Unhandled = { message : string; metadata : List<string * string> }

  let permissionDeniedTypeName () =
    FQTypeName.fqPackage (PackageRefs.Type.Cli.permissionDenied ())

  /// Details for a run stopped by a policy denial: the runtime error and the
  /// resource, suggested rule, and call stack needed to show it or retry.
  type PermissionDenied =
    {
      error : RT.RuntimeError.Error
      /// What was attempted, e.g. "reading `/etc/hosts`".
      resource : string
      /// The exact rule that would cover it, when one exists.
      rule : Option<string>
      /// For a process, the rule allowing that program with any arguments.
      anyArgsRule : Option<string>
      /// The function whose approval was checked; None for the instance policy.
      entry : Option<string>
      callStack : RT.CallStack
    }

  type ExecutionError =
    | Parse of ParseError.ParseError
    /// The error, its call stack, and the 1-based line each lambda in the stack starts on,
    /// by the lambda's node id, when the script's source has it.
    | Runtime of RT.RuntimeError.Error * RT.CallStack * List<id * int>
    /// The Dark checker report, kept structured for CLI rendering, and where in the
    /// source each node it names starts: (node id, line, column), both 1-based.
    | TypeCheck of Dval * List<id * int * int>
    /// A runtime error reclassified after the run (see `classify`), carrying
    /// what the retry prompt needs. Deliberately not a RuntimeError case: the
    /// classification and the suggested rule are CLI presentation.
    | Denied of PermissionDenied
    /// The user cancelled a permission prompt.
    | Cancelled
    | Unhandled of Unhandled

  /// A runtime error is a `Denied` when the run recorded an instance-layer
  /// denial, or a function-approval denial with a rule that would cover it:
  /// Dark cannot catch runtime errors, so the last denial recorded under the
  /// guest state is the one that ended the run. Any other denial stays a
  /// plain `Runtime` error.
  let classify
    (denied : ResizeArray<RT.PermissionDenialRecord>)
    (rte : RT.RuntimeError.Error)
    : ExecutionError =
    if denied.Count = 0 then
      Runtime(rte, [], [])
    else
      let last = denied[denied.Count - 1]
      let denial entry =
        Denied
          { error = rte
            resource = last.resource
            rule = last.suggestion
            anyArgsRule = last.anyArgsRule
            entry = entry
            callStack = [] }
      match last.layer, last.suggestion with
      | LibExecution.Permissions.Layer.Instance, _ -> denial None
      | LibExecution.Permissions.Layer.Package name, Some _ -> denial (Some name)
      | _ -> Runtime(rte, [], [])

  let withCallStack (stack : RT.CallStack) (error : ExecutionError) =
    match error with
    | Runtime(rte, _, lines) -> Runtime(rte, stack, lines)
    | Denied denial -> Denied { denial with callStack = stack }
    | _ -> error

  let withLambdaLines
    (ranges : System.Collections.Generic.Dictionary<id, WT.Range>)
    (error : ExecutionError)
    =
    match error with
    | Runtime(rte, stack, _) ->
      let lines =
        stack
        |> List.choose (fun point ->
          match point with
          | RT.ExecutionPoint.Lambda(_, lambdaId, _) ->
            match ranges.TryGetValue lambdaId with
            | true, range -> Some(lambdaId, range.start.row + 1)
            | false, _ -> None
          | _ -> None)
        |> List.distinct
      Runtime(rte, stack, lines)
    | _ -> error

  let private callStackToDT (stack : RT.CallStack) =
    stack
    |> List.map RT2DT.ExecutionPoint.toDT
    |> Dval.list (RT2DT.ExecutionPoint.knownType ())

  /// Capture an exception's message and metadata for the `Unhandled` case.
  /// Metadata values are `obj`, flattened to text because this metadata is only ever
  /// displayed.
  let unhandledFromExn (e : exn) : Unhandled =
    { message = Exception.getMessages e |> String.concat "\n"
      metadata =
        Exception.toMetadata e
        |> List.map (fun (k, v) -> (k, Exe.metadataValueString v)) }

  let private unhandledToDT (u : Unhandled) : Dval =
    let typeName = unhandledTypeName ()
    let pairKT = KTTuple(VT.string, VT.string, [])
    let metadataDval =
      u.metadata
      |> List.map (fun (k, v) -> DTuple(DString k, DString v, []))
      |> fun items -> DList(VT.known pairKT, Items(items))
    let fields = [ "message", DString u.message; "metadata", metadataDval ]
    DRecord(typeName, typeName, [], RecordFields.ofList fields)

  let private permissionDeniedToDT (d : PermissionDenied) : Dval =
    let typeName = permissionDeniedTypeName ()
    let fields =
      [ "error", RT2DT.RuntimeError.toDT d.error
        "resource", DString d.resource
        "rule", (d.rule |> Option.map DString |> Dval.option KTString)
        "anyArgsRule", (d.anyArgsRule |> Option.map DString |> Dval.option KTString)
        "entry", (d.entry |> Option.map DString |> Dval.option KTString)
        "callStack", callStackToDT d.callStack ]
    DRecord(typeName, typeName, [], RecordFields.ofList fields)

  let toDT (err : ExecutionError) : Dval =
    let typeName = fqTypeName ()
    let (caseName, fields) =
      match err with
      | Parse pe -> "Parse", [ ParseError.toDT pe ]
      | Runtime(rte, stack, lines) ->
        let lineKT = KTTuple(VT.uint64, VT.int64, [])
        let lines =
          lines
          |> List.map (fun (lambdaId, line) ->
            DTuple(DUInt64 lambdaId, Dval.dint64 (int64 line), []))
          |> Dval.list lineKT
        "Runtime", [ RT2DT.RuntimeError.toDT rte; callStackToDT stack; lines ]
      | TypeCheck(report, locations) ->
        let locationKT = KTTuple(VT.uint64, VT.int64, [ VT.int64 ])
        let locations =
          locations
          |> List.map (fun (nodeId, line, column) ->
            DTuple(
              DUInt64 nodeId,
              Dval.dint64 (int64 line),
              [ Dval.dint64 (int64 column) ]
            ))
          |> Dval.list locationKT
        "TypeCheck", [ report; locations ]
      | Denied d -> "Denied", [ permissionDeniedToDT d ]
      | Cancelled -> "Cancelled", []
      | Unhandled u -> "Unhandled", [ unhandledToDT u ]
    DEnum(typeName, typeName, [], caseName, fields)



/// Why replay stopped; Dark formats the reason for display.
module ReplayStop =
  let fqTypeName () = FQTypeName.fqPackage (PackageRefs.Type.Tracing.replayStop ())
  let typeRef () = TCustomType(NR.ok (fqTypeName ()), [])

  type ReplayStop =
    | Raised of RT.RuntimeError.Error
    | InvalidId
    | TraceNotFound
    | InputNoLongerParses
    | MissingHandler
    | HostFailure of string

  let toDT (stop : ReplayStop) : Dval =
    let typeName = fqTypeName ()
    let (caseName, fields) =
      match stop with
      | Raised rte -> "Raised", [ RT2DT.RuntimeError.toDT rte ]
      | InvalidId -> "InvalidId", []
      | TraceNotFound -> "TraceNotFound", []
      | InputNoLongerParses -> "InputNoLongerParses", []
      | MissingHandler -> "MissingHandler", []
      | HostFailure message -> "HostFailure", [ DString message ]
    DEnum(typeName, typeName, [], caseName, fields)


/// Never stored or bound: it only names the top-level code inside one check, and a report
/// item with no location is printed as "Top-level expression".
let private topLevelHash = PT.Hash "script-top-level"

/// A report's definite findings.
let private reportedDiagnostics (report : Dval) : List<Dval> =
  let field name (d : Dval) =
    match d with
    | DRecord(_, _, _, fields) -> RecordFields.tryFind name fields
    | _ -> None
  let list d =
    match d with
    | Some(DList(_, Items(items))) -> items
    | _ -> []
  list (field "items" report)
  |> List.collect (fun item -> list (field "diagnostics" item))

/// The node ids a report's definite findings point at.
let private reportedNodeIds (report : Dval) : List<id> =
  reportedDiagnostics report
  |> List.choose (fun issue ->
    match issue with
    | DRecord(_, _, _, fields) ->
      match RecordFields.tryFind "nodeId" fields with
      | Some(DEnum(_, _, _, "Some", [ DUInt64 nodeId ])) -> Some nodeId
      | _ -> None
    | _ -> None)

let rec private sequence (exprs : List<PT.Expr>) : PT.Expr =
  match exprs with
  | [] -> PT.EUnit(gid ())
  | [ last ] -> last
  | first :: rest -> PT.EStatement(gid (), first, sequence rest)

/// Whether a report says a bare number doesn't fit its type: refused even in a single
/// expression, since running it could only fail the same way, less clearly.
let private numberOutOfRange (report : Dval) : bool =
  reportedDiagnostics report
  |> List.exists (fun issue ->
    match issue with
    | DRecord(_, _, _, fields) ->
      match RecordFields.tryFind "code" fields with
      | Some(DEnum(_, _, _, "NumberOutOfRange", [])) -> true
      | _ -> false
    | _ -> false)

/// Type-check a parsed script or eval expression without running any of it. Returns the
/// checker's report when it found a definite error, which stops the run before its first
/// effect; otherwise None, and the run goes ahead with its runtime checks. Also returns the
/// type each number written without a suffix takes, by node, as a save would store it.
///
/// The top-level expressions become the body of one temporary function, in order, so each
/// one but the last must return Unit exactly as it must when they run, and a branch or a
/// lambda is checked whether or not it would run. A script's `args` is that function's
/// `List<String>` parameter. Its return type is left undeclared, so the last expression may
/// be anything and a top-level `?` is not judged against a type nobody wrote. The script's
/// own declarations go in the same batch, so calls to them are checked against them.
///
/// Only a Failed verdict refuses: Incomplete means the checker lacked evidence, not that the
/// code is wrong, and a checker that cannot answer lets the run go ahead.
let private checkGuest
  (state : RT.ExecutionState)
  (input : LibDB.Traces.ScriptOrEvalInput)
  (script : Utils.CliScript.PTCliScriptModule)
  : Task<Option<ExecutionError.ExecutionError * bool> * Map<id, PT.TypeReference>> =
  task {
    let isScript =
      match input with
      | LibDB.Traces.RunScript _ -> true
      | LibDB.Traces.EvalExpression _ -> false
    // A script's expressions arrive as lambdas over `args`; check what they run.
    let bodies =
      script.exprs
      |> List.map (fun expr ->
        match expr with
        | PT.ELambda(_, _, body) when isScript -> body
        | _ -> expr)
    let parameter : PT.PackageFn.Parameter =
      if isScript then
        { name = "args"; typ = PT.TList PT.TString; description = "" }
      else
        { name = "unit"; typ = PT.TUnit; description = "" }
    let topLevel : PT.PackageFn.PackageFn =
      { hash = topLevelHash
        body = sequence bodies
        typeParams = []
        parameters = NEList.singleton parameter
        returnType = PT.TVariable "result"
        description = ""
        bounds = [] }
    let ops =
      List.concat
        [ (script.types @ script.submodules.types) |> List.map PT.PackageOp.AddType
          (script.values @ script.submodules.values)
          |> List.map PT.PackageOp.AddValue
          (script.fns @ script.submodules.fns) |> List.map PT.PackageOp.AddFn
          script.traits |> List.map PT.PackageOp.AddTrait
          script.impls |> List.map PT.PackageOp.AddTraitImpl
          [ PT.PackageOp.AddFn topLevel ] ]
    try
      // Converted one by one: an op nested too deeply to convert is left out rather than
      // losing the whole check.
      let converted =
        ops
        |> List.choose (fun op ->
          try
            Some(PT2DT.PackageOp.toDT op)
          with :? System.InsufficientExecutionStackException ->
            None)
      let fnName =
        FQFnName.fqPackage (
          PackageRefs.Fn.LanguageTools.AtRestTypeChecker.checkPackageOpsOn ()
        )
      let args =
        NEList.ofList
          (DUuid state.branchId.Guid)
          [ DList(VT.customType (PT2DT.PackageOp.typeName ()) [], Items(converted)) ]
      match! Exe.executeFunction state fnName [] args with
      | Ok(DRecord(_, _, _, fields) as report) ->
        let literals = Builtins.Matter.Libs.PM.TraitCalls.literalTypesIn report
        match RecordFields.tryFind "verdict" fields with
        | Some(DEnum(_, _, _, "Failed", [])) ->
          let locations =
            reportedNodeIds report
            |> List.distinct
            |> List.choose (fun nodeId ->
              match script.sourceRanges.TryGetValue nodeId with
              | true, range ->
                Some(nodeId, range.start.row + 1, range.start.column + 1)
              | false, _ -> None)
          return
            (Some(
              ExecutionError.TypeCheck(report, locations),
              numberOutOfRange report
             ),
             literals)
        | _ -> return (None, literals)
      | _ -> return (None, Map.empty)
    with _ ->
      return (None, Map.empty)
  }

/// The script's code with each bare number written as the type <param literals> gives it.
let private withLiteralTypes
  (literals : Map<id, PT.TypeReference>)
  (script : Utils.CliScript.PTCliScriptModule)
  : Utils.CliScript.PTCliScriptModule =
  if Map.isEmpty literals then
    script
  else
    let mapping = { LibDB.AstTransformer.emptyMapping with literalTypes = literals }
    let fns = List.map (LibDB.AstTransformer.transformFn mapping)
    let values = List.map (LibDB.AstTransformer.transformValue mapping)
    { script with
        exprs =
          script.exprs |> List.map (LibDB.AstTransformer.transformBareExpr mapping)
        fns = fns script.fns
        values = values script.values
        submodules =
          { script.submodules with
              fns = fns script.submodules.fns
              values = values script.submodules.values } }

/// The bodies of the script's own fns and values.
let private declaredBodies
  (script : Utils.CliScript.PTCliScriptModule)
  : List<PT.Expr> =
  ((script.fns @ script.submodules.fns)
   |> List.map (fun (fn : PT.PackageFn.PackageFn) -> fn.body))
  @ ((script.values @ script.submodules.values)
     |> List.map (fun (value : PT.PackageValue.PackageValue) -> value.body))

/// Whether a bare number in the code could take a type other than Int64 or Float64: any in a
/// declaration, whose declared type is a slot, and one in the top-level code next to anything but
/// other bare numbers and operators. `1 + 2` is an Int64 whatever happens.
let private needsLiteralTypes (script : Utils.CliScript.PTCliScriptModule) : bool =
  let rec arithmetic (expr : PT.Expr) =
    match expr with
    | PT.EInt64 _
    | PT.EFloat64 _ -> true
    | PT.EInfix(_, _, lhs, rhs, _) -> arithmetic lhs && arithmetic rhs
    | _ -> false
  List.exists LibDB.AstTransformer.hasBareNumber (declaredBodies script)
  || script.exprs
     |> List.exists (fun e ->
       LibDB.AstTransformer.hasBareNumber e && not (arithmetic e))

/// What the code could meet besides a bare number: a declaration, an expression, or a type.
type private Reachable =
  | Declared of PT.TypeReference
  | Code of PT.Expr
  | NamedType of PT.FQTypeName.Package

/// Whether a number type the checker could give a bare number, other than Int64 and Float64,
/// appears anywhere the script's code could get a type from: a suffixed number, an annotation,
/// its own signatures and types, the signatures of the fns and trait methods it calls, and every
/// type those name.
/// Without one, each bare number is an Int64 or a Float64 whatever its slot, and the check that
/// would say so is most of a short script's run. Anything it can't look into counts as one.
let meetsOtherNumbers
  (state : RT.ExecutionState)
  (script : Utils.CliScript.PTCliScriptModule)
  : bool =
  let pm = LibDB.PackageManager.ptForBranch state.branchId
  let types = script.types @ script.submodules.types
  let fns = script.fns @ script.submodules.fns
  let values = script.values @ script.submodules.values
  let ownTypes = types |> List.map _.hash |> Set.ofList
  let ownFns = fns |> List.map _.hash |> Set.ofList
  let ofDefinition (d : PT.TypeDeclaration.Definition) =
    match d with
    | PT.TypeDeclaration.Alias t -> [ Declared t ]
    | PT.TypeDeclaration.Record fields ->
      fields |> NEList.toList |> List.map (fun f -> Declared f.typ)
    | PT.TypeDeclaration.Enum cases ->
      cases
      |> NEList.toList
      |> List.collect (fun c -> c.fields |> List.map (fun f -> Declared f.typ))
  let ofSignature (fn : PT.PackageFn.PackageFn) =
    Declared fn.returnType
    :: (fn.parameters |> NEList.toList |> List.map (fun p -> Declared p.typ))
  // None: something it can't look into
  let ofTypeName (name : PT.NameResolution<PT.FQTypeName.FQTypeName>) typeArgs =
    match name.resolved with
    | Ok { name = PT.FQTypeName.Package h } ->
      Some(NamedType h :: List.map Declared typeArgs)
    | Error _ -> None
  let ofFnName (name : PT.NameResolution<PT.FQFnName.FQFnName>) typeArgs =
    match name.resolved with
    | Ok { name = PT.FQFnName.Package h } when Set.contains h ownFns ->
      Some(List.map Declared typeArgs)
    | Ok { name = PT.FQFnName.Package h } ->
      pm.getFn h
      |> Option.map (fun fn -> ofSignature fn @ List.map Declared typeArgs)
    // `$"{n}"` calls `Display.display`, so most scripts reach one of these
    | Ok { name = PT.FQFnName.TraitMethod m } ->
      pm.getTrait m.trait_
      |> Option.bind (fun t ->
        t.methods |> NEList.toList |> List.tryFind (fun x -> x.name = m.method_))
      |> Option.map (fun method_ ->
        Declared method_.returnType
        :: (method_.parameters
            |> NEList.toList
            |> List.map (fun p -> Declared p.typ))
        @ List.map Declared typeArgs)
    | _ -> None
  let ofExpr (expr : PT.Expr) : Option<List<Reachable>> =
    let inner = PTAst.subExprs expr |> List.map Code
    let more found = found |> Option.map (fun found -> found @ inner)
    match expr with
    | PT.EInt8 _
    | PT.EUInt8 _
    | PT.EInt16 _
    | PT.EUInt16 _
    | PT.EInt32 _
    | PT.EUInt32 _
    | PT.EUInt64 _
    | PT.EInt128 _
    | PT.EUInt128 _
    | PT.EBigInt _
    | PT.EFloat32 _ -> None
    | PT.EValue(_, name) ->
      match name.resolved with
      | Ok { name = PT.FQValueName.Package h } ->
        pm.getValue h
        |> Option.map (fun v ->
          match v.typ with
          | Some t -> [ Declared t ]
          | None -> [ Code v.body ])
      | _ -> None
    | PT.ELet(_, _, Some t, _, _) -> Some(Declared t :: inner)
    | PT.EFnName(_, name, _, typeArgs) -> ofFnName name typeArgs |> more
    | PT.EApply(_, _, typeArgs, _) -> Some(List.map Declared typeArgs @ inner)
    | PT.ERecord(_, name, typeArgs, _)
    | PT.EEnum(_, name, typeArgs, _, _) -> ofTypeName name typeArgs |> more
    | PT.EPipe(_, _, parts) ->
      parts
      |> List.fold
        (fun found part ->
          match found, part with
          | None, _ -> None
          | Some found, PT.EPipeFnCall(_, name, typeArgs, _, _) ->
            ofFnName name typeArgs |> Option.map (fun more -> found @ more)
          | Some found, PT.EPipeEnum(_, name, _, _) ->
            ofTypeName name [] |> Option.map (fun more -> found @ more)
          | found, _ -> found)
        (Some inner)
    | _ -> Some inner
  let rec go (seen : Set<PT.FQTypeName.Package>) (pending : List<Reachable>) : bool =
    match pending with
    | [] -> false
    | Code expr :: rest ->
      match ofExpr expr with
      | Some found -> go seen (found @ rest)
      | None -> true
    | Declared t :: rest ->
      match t with
      | PT.TInt8
      | PT.TUInt8
      | PT.TInt16
      | PT.TUInt16
      | PT.TInt32
      | PT.TUInt32
      | PT.TUInt64
      | PT.TInt128
      | PT.TUInt128
      | PT.TBigInt
      | PT.TFloat32 -> true
      | PT.TStream t
      | PT.TList t -> go seen (Declared t :: rest)
      | PT.TTuple(a, b, more) -> go seen (List.map Declared (a :: b :: more) @ rest)
      | PT.TDict(k, v) -> go seen (Declared k :: Declared v :: rest)
      | PT.TFn(args, ret) ->
        go seen (Declared ret :: List.map Declared (NEList.toList args) @ rest)
      | PT.TCustomType(name, typeArgs) ->
        match ofTypeName name typeArgs with
        | Some found -> go seen (found @ rest)
        | None -> true
      | _ -> go seen rest
    | NamedType h :: rest when Set.contains h seen || Set.contains h ownTypes ->
      go seen rest
    | NamedType h :: rest ->
      match pm.getType h with
      | Some t -> go (Set.add h seen) (ofDefinition t.declaration.definition @ rest)
      | None -> true
  not (List.isEmpty script.traits && List.isEmpty script.impls)
  || go
    Set.empty
    (List.concat
      [ types |> List.collect (fun t -> ofDefinition t.declaration.definition)
        fns |> List.collect (fun fn -> Code fn.body :: ofSignature fn)
        values
        |> List.collect (fun v ->
          Code v.body :: (v.typ |> Option.map Declared |> Option.toList))
        script.exprs |> List.map Code ])

/// Whether one statement runs before another: more than one top-level expression, or a
/// statement anywhere in the top-level code or the script's own declarations. Only then can an
/// effect run before an error that was in the code all along; a single expression is left to
/// the runtime checks. The check costs about 60ms however small the code (building the
/// checker's trait tables is most of it), which a one-line `eval` should not pay.
let private hasStatements (script : Utils.CliScript.PTCliScriptModule) : bool =
  let rec go (pending : List<PT.Expr>) : bool =
    match pending with
    | [] -> false
    | PT.EStatement _ :: _ -> true
    | expr :: rest -> go (PTAst.subExprs expr @ rest)
  List.length script.exprs > 1 || go script.exprs || go (declaredBodies script)

/// Whether the code annotates a let, as in `let x: UInt8 = 1`. Only the check sees an
/// annotation: nothing at run time would notice `let x: String = 1`.
let private hasLetAnnotation (script : Utils.CliScript.PTCliScriptModule) : bool =
  let rec go (pending : List<PT.Expr>) : bool =
    match pending with
    | [] -> false
    | PT.ELet(_, _, Some _, _, _) :: _ -> true
    | expr :: rest -> go (PTAst.subExprs expr @ rest)
  go script.exprs || go (declaredBodies script)

/// Parse guest source, then type-check it before any of it runs.
let private prepareGuest
  (state : RT.ExecutionState)
  (input : LibDB.Traces.ScriptOrEvalInput)
  (parse : Result<Utils.CliScript.PTCliScriptModule, List<P.Diagnostic>>)
  (source : string)
  : Task<Result<Utils.CliScript.PTCliScriptModule, ExecutionError.ExecutionError>> =
  task {
    match parse with
    | Ok script ->
      let strict = hasStatements script || hasLetAnnotation script
      if strict || (needsLiteralTypes script && meetsOtherNumbers state script) then
        let! (refusal, literals) = checkGuest state input script
        match refusal with
        | Some(refusal, outOfRange) when strict || outOfRange -> return Error refusal
        | _ -> return Ok(withLiteralTypes literals script)
      else
        return Ok script
    | Error diagnostics ->
      let message =
        match diagnostics with
        | [] -> "Parse error"
        | _ -> P.renderDiagnostics source diagnostics
      return Error(ExecutionError.Parse(ParseError.Message message))
  }

/// Run a guest entry point (`run`/`eval`), turning an escaping exception into
/// the builtin's error result. Runtime errors raised via `raiseRTE`
/// (e.g. `NoExpressionsToExecute`) escape as `RuntimeErrorException` rather
/// than returning through the normal `Error(rte, _)` channel, so they are
/// classified `Runtime`, not `Unhandled`.
let private guestTry
  (resultError : Dval -> Dval)
  (toError : RT.RuntimeError.Error -> ExecutionError.ExecutionError)
  (body : unit -> Task<Dval>)
  : Task<Dval> =
  task {
    try
      let! result = body ()
      return result
    with
    | RuntimeErrorException(rte) ->
      return resultError (ExecutionError.toDT (toError rte))
    // e.g. storing a deep result in the trace, which happens after the run
    | e when Exe.isOutOfStack e ->
      let rte = RT.RuntimeError.UncaughtException(Exe.outOfStackMessage, [])
      return resultError (ExecutionError.toDT (toError rte))
    | e ->
      // A store condition raised before the run starts (the approved-version check sits in
      // lowering) is the same refusal it would be during the run, not an `Unhandled` crash.
      match Exception.findStoreCondition e with
      | Some condition ->
        return
          resultError (
            ExecutionError.toDT (
              toError (RT.RuntimeError.Condition condition.Message)
            )
          )
      | None ->
        return
          resultError (
            ExecutionError.toDT (
              ExecutionError.Unhandled(ExecutionError.unhandledFromExn e)
            )
          )
  }


let pmRT = LibDB.PackageManager.rt

// Child states for `cliEvaluateExpression`/`cliParseAndExecuteScript` derive from
// `parentState` rather than a fresh `createState`: that would cycle into `fns ()`
// below, and the parent (built by Cli/Cli.fs) already carries our builtins, so
// nested eval/run dispatches.

let childState
  (parentState : RT.ExecutionState)
  (pm : RT.PackageManager)
  (tracing : RT.Tracing.Tracing)
  : RT.ExecutionState =
  { parentState with
      tracing = tracing
      types = RT.Types.ofPackage pm.getType
      // The script's own traits are grafted onto `pm` too; dispatch reads them here.
      traits = { trait_ = pm.getTrait }
      values =
        { parentState.values with
            package = Exe.packageValues parentState.builtins pm parentState.host
            secret = pm.getSecret }
      fns =
        { parentState.fns with
            package = pm.getFn
            isHarmful = pm.isHarmful
            implCandidates = pm.implCandidates
            implCandidatesByMethod = pm.implCandidatesByMethod
            implSelectionMemo = pm.implSelectionMemo
            implGeneration = pm.implGeneration }
      blobs = { get = pm.getBytes; persist = pm.persistBytes } }


/// The script's expressions, awaited in order; the first error ends the script.
let rec private runInOrder
  (executeExpression : Option<id> -> RT.Instructions -> Task<RT.ExecutionResult>)
  (instrs : List<id * RT.Instructions>)
  : Task<RT.ExecutionResult> =
  task {
    match instrs with
    | [] -> return Ok DUnit
    | [ (_, last) ] -> return! executeExpression None last
    | (exprId, instr) :: rest ->
      // Separate top-level expressions obey the same sequencing rule as
      // EStatement inside a block, including its runtime error and trace.
      match! executeExpression (Some exprId) instr with
      | Error _ as failed -> return failed
      | Ok _ -> return! runInOrder executeExpression rest
  }

/// How a run is recorded: under which id, and what to print on stderr if it is still going
/// after a second. `asking` says a prompt is waiting for the person, and the notice waits too.
type Recording =
  { traceID : AT.TraceID.T; slowNotice : Option<string>; asking : unit -> bool }

/// A fresh id, and nothing printed.
let unannounced () : Recording =
  { traceID = AT.TraceID.create (); slowNotice = None; asking = fun () -> false }

/// Write a recorded run's log as it goes, once a second, so `dark traces follow` and
/// `traces show` can read a long run before it ends, and print <param slowNotice> at the first
/// second, unless a terminal UI holds the screen by then. A run under a second writes and prints
/// nothing until it ends. Answers what stops it, which waits for a write in progress and answers
/// how many calls are stored.
let private flushWhileRunning
  (tracer : Tracing.T)
  (slowNotice : Option<string>)
  (asking : unit -> bool)
  : unit -> Task<int> =
  let flushing = new System.Threading.CancellationTokenSource()
  let tuiHoldsScreen = Builtins.Cli.Libs.Terminal.TerminalRestoreGuard.isArmed
  let rec flushEverySecond (from : int) (notice : Option<string>) : Task<int> =
    Task
      .Delay(1000, flushing.Token)
      .ContinueWith(
        (fun (waited : Task) ->
          if waited.IsCanceled then
            Task.FromResult from
          else
            // under the lock that stopping takes, so nothing prints once the run has ended
            let notice =
              match notice with
              | Some _ when asking () -> notice
              // a line in a terminal UI's frame shifts it a row
              | Some _ when tuiHoldsScreen () -> None
              | _ ->
                notice
                |> Option.iter (fun text ->
                  lock flushing (fun () ->
                    if not flushing.IsCancellationRequested then
                      NonBlockingConsole.writeErrLine text))
                None
            flushEverySecond (tracer.flushSoFar from) notice),
        TaskContinuationOptions.ExecuteSynchronously
      )
      .Unwrap()
  let flusher = flushEverySecond 0 slowNotice
  fun () ->
    lock flushing (fun () -> flushing.Cancel())
    flusher


/// `execute`, with the tracer handed in rather than chosen here.
///
/// A view supplies one (`cliViewTrace`): it answers every effect from a recorded trace's log,
/// performs none, records nothing, and is not itself a run -- which is exactly what a supplied,
/// disabled tracer gives, since `executionId` then stays `None` and the row, the foreground
/// registration and the status updates are all skipped.
let executeWith
  (parentState : RT.ExecutionState)
  (mod' : Utils.CliScript.PTCliScriptModule)
  (input : LibDB.Traces.ScriptOrEvalInput)
  (recording : Recording)
  (suppliedTracer : Option<Tracing.T>)
  : Task<RT.ExecutionResult> =
  task {
    // a run reads the store's caps and trace settings as they are now, not as they were at start
    let parentState = LibDB.RunSettings.refreshed parentState
    let traceID = recording.traceID
    let types =
      List.concat
        [ mod'.types |> List.map PT2RT.PackageType.toRT
          mod'.submodules.types |> List.map PT2RT.PackageType.toRT ]

    let values = mod'.values @ mod'.submodules.values

    let fns =
      List.concat
        [ mod'.fns |> List.map PT2RT.PackageFn.toRT
          mod'.submodules.fns |> List.map PT2RT.PackageFn.toRT ]

    let traits = mod'.traits |> List.map PT2RT.Trait.toRT

    // TODO we should probably use LibPM's in-memory grafting thing instead of this
    // (no need for RT.PM.withExtras to exist, I think)
    // The script's own `impl` blocks are items the store has no row for; offer them
    // as candidates ahead of the store's. (The branch's impls the branch's package
    // manager serves itself.)
    let scriptImpls = mod'.impls |> List.choose PT2RT.ImplCandidate.ofImpl
    // The script's values are not among the extras: they have no result until they are
    // evaluated, which `getValue` below does.
    let pm =
      pmRT
      |> PackageManager.withExtras types [] fns traits
      |> PackageManager.withExtraImpls scriptImpls

    let (traceDesc, inputName, inputValue) = ScriptOrEvalInput.toTraceParams input

    // A run IS a trace: one durable row, so it can be listed, suspended by Ctrl-C, resumed and
    // forked (`LibDB.Traces`). A run recorded under the id of one that exists is a resume
    // (`dark traces resume`): it replays that run's log. Anything else records afresh. Without a recording tracer (recording off) there is no log,
    // so no row either.
    // `priorStatus`: what the row said before a resume set it running, put back if the resume
    // is refused at a step it cannot reproduce.
    let tracer, executionId, priorStatus =
      match suppliedTracer with
      | Some t -> t, None, None
      | None ->

        match LibDB.Traces.Replay.load (AT.TraceID.toUUID traceID) with
        | Some resume ->
          let e = resume.run
          let recordedAt =
            match
              System.DateTime.TryParse(
                resume.recordedAt,
                null,
                System.Globalization.DateTimeStyles.RoundtripKind
              )
            with
            | true, t -> Some(t.ToUniversalTime())
            | _ -> None
          let tracer =
            Tracing.createReplayTracer
              parentState.traceCaps
              (AT.TraceID.fromUUID e.id)
              traceDesc
              inputName
              inputValue
              resume.log
              recordedAt
          LibDB.Traces.setStatus e.id LibDB.Traces.Running
          tracer, Some e.id, Some e.status
        | None ->
          let tracer =
            Tracing.createCliTracer
              parentState.traceCaps
              traceID
              traceDesc
              inputName
              inputValue
          if tracer.enabled then
            // The row goes in now, at the run's start, so `dark traces` shows a run while it is
            // still going and Ctrl-C has something to mark suspended. The recorder upserts the
            // input and the calls onto this same row when the run ends.
            let id = AT.TraceID.toUUID traceID
            LibDB.Traces.create
              id
              parentState.branchId
              traceDesc
              inputName
              inputValue
              (Some input)
              LibDB.Traces.Running
              None
            tracer, Some id, None
          else
            tracer, None, None

    // A script's values are evaluated when they are first read, even inside functions, the same
    // way a saved value is: once, and with no effects.
    let definitions =
      values
      |> List.map (fun value ->
        let name =
          match LibDB.EphemeralPackages.valueLocations value.hash with
          | location :: _ -> location.name
          | [] ->
            let (PT.Hash h) = value.hash
            h
        PT2RT.Hash.toRT value.hash, (name, value.body))
      |> Map.ofList

    let stateWith getValue : RT.ExecutionState =
      childState parentState { pm with getValue = getValue } tracer.executionTracing
    let getValue =
      Exe.evaluatingValueReader
        (fun hash -> Map.tryFind hash definitions)
        pm.getValue
        stateWith
    let scriptState () = stateWith getValue

    let state = scriptState ()

    executionId
    |> Option.iter (fun id ->
      LibDB.Traces.Foreground.set
        { id = id; flush = fun () -> tracer.storeTraceResults state })

    let stopFlushing =
      match executionId with
      | Some _ -> flushWhileRunning tracer recording.slowNotice recording.asking
      | None -> fun () -> Task.FromResult 0

    match mod'.exprs with
    | [] ->
      return RuntimeError.CLIs.NoExpressionsToExecute |> RuntimeError.CLI |> raiseRTE
    | exprs ->
      // Each with the id of what it runs (a script's lambda body), so a top-level statement
      // that returns something other than Unit is named the way a nested one is.
      let exprInstrs =
        exprs
        |> List.map (fun expr ->
          let ran =
            match expr with
            | PT.ELambda(_, _, body) -> body
            | _ -> expr
          PT.Expr.toID ran, PT2RT.Expr.toRT Map.empty 0 None expr)
      // Initialize values before top-level expressions. Dependencies may run first.
      let valueInstrs =
        values
        |> List.map (fun value ->
          PT.ELet(
            gid (),
            PT.LPWildcard(gid ()),
            None,
            PT.EValue(
              gid (),
              PT.NameResolution.ok (PT.FQValueName.Package value.hash)
            ),
            PT.EUnit(gid ())
          )
          |> fun expr -> PT.Expr.toID expr, PT2RT.Expr.toRT Map.empty 0 None expr)

      // Under the scheduler each expression is its own process, spawned from the CLI's
      // process and awaited: it budget-yields, `ps` lists it, and a `readKey` in it parks
      // instead of holding the thread. Without one (tests, the LSP) it runs inline.
      // `statement` is the id of an expression that must return Unit, because another follows it.
      let runOne
        (statement : Option<id>)
        (instr : RT.Instructions)
        : Task<RT.ExecutionResult> =
        let instr =
          match statement with
          | Some exprId ->
            { instr with
                instructions =
                  instr.instructions
                  @ [ RT.CheckIfFirstExprIsUnit(exprId, instr.resultIn) ] }
          | None -> instr
        match Scheduler.Scheduler.Current, Scheduler.Scheduler.CurrentProcess with
        | Some s, Some parent ->
          let child =
            s.Spawn(
              state,
              (None, instr),
              Scheduler.EntryExpr,
              Some parent.id,
              keepResult = false
            )
          task { return! s.Await child }
        | _ -> task { return! Exe.executeExpr state instr }

      let runEntry =
        match input with
        | LibDB.Traces.EvalExpression _ -> runOne
        | LibDB.Traces.RunScript(_, _, args, _) ->
          let argument =
            Dval.list KTString (List.map (String.normalizeOutside >> DString) args)
          fun statement entry ->
            task {
              // This creates the function; the script body runs in runOne below.
              match! Exe.executeExpr state entry with
              | Error _ as failed -> return failed
              | Ok(DApplicable callable) ->
                return!
                  Exe.instructionsForApply callable argument |> runOne statement
              | Ok value ->
                return
                  Exception.raiseInternal
                    "A compiled script entry did not produce a function"
                    [ "value", value ]
            }

      let! result =
        task {
          try
            match! runInOrder runOne valueInstrs with
            | Error _ as failed -> return failed
            | Ok _ -> return! runInOrder runEntry exprInstrs
          with ex ->
            let! _ = stopFlushing ()
            executionId
            |> Option.iter (fun id ->
              if LibDB.Traces.Foreground.clear id then
                let status =
                  match
                    LibExecution.Interpreter.ReplayPolicy.takeRefusal (),
                    priorStatus
                  with
                  | Some _, Some prior -> prior
                  | _ -> LibDB.Traces.Failed
                LibDB.Traces.setStatus id status)
            return raise ex
        }
      let! stored = stopFlushing ()
      // A run a suspend took out of the foreground stores nothing more: the log and the row are
      // what the suspend left, for `resume`. A resume refused at a step it cannot reproduce is
      // left as it was too, log and status: storing would write the replayed prefix over the
      // whole log.
      let stillOurs =
        match executionId with
        | Some id -> LibDB.Traces.Foreground.clear id
        | None -> true
      let refused = LibExecution.Interpreter.ReplayPolicy.takeRefusal ()
      if stillOurs then
        match refused, executionId, priorStatus with
        | Some _, Some id, Some prior -> LibDB.Traces.setStatus id prior
        | _ ->
          tracer.storeAfter stored state
          // What it answered, beside what it was given: the two halves a run's row is
          // for. A run that failed has no answer to record. Prepared first, like everything
          // else stored: a script can hand back an ephemeral blob.
          match executionId, result with
          | Some id, Ok dv ->
            let prepared =
              Tracing.prepareDvalForStorage (Tracing.TraceStorage.keepBytesIn id) dv
            LibDB.Traces.setResult id prepared
            LibDB.Traces.setStatus id LibDB.Traces.Done
          | Some id, Error _ -> LibDB.Traces.setStatus id LibDB.Traces.Failed
          | None, _ -> ()
      return result
  }

/// The ordinary path: the tracer is chosen here, from whether the run's id names a run to resume
/// and what the recording level says.
let execute
  (parentState : RT.ExecutionState)
  (mod' : Utils.CliScript.PTCliScriptModule)
  (input : LibDB.Traces.ScriptOrEvalInput)
  : Task<RT.ExecutionResult> =
  executeWith parentState mod' input (unannounced ()) None

/// Create a branch-specific execution state for parsing.
///
/// `allowHarmful` is passed in rather than inherited from `parentState` so
/// callers can turn on the escape hatch per-invocation (e.g. when Dark-side
/// `run --allow-harmful` reaches `cliParseAndExecuteScript`).
/// The trusted UI callback asked about <param rules> for the script <param name>: as a process of
/// its own when there is a scheduler, so a key or a budget wake-up resumes the prompt and never
/// the suspended guest.
let private askThrough
  (branchState : RT.ExecutionState)
  (callerAccess : Permission.Access)
  (name : string)
  (callback : RT.Applicable)
  (rules : List<string>)
  : Task<int64> =
  let argument =
    DTuple(DString name, DList(VT.string, Items(List.map DString rules)), [])
  let answer =
    match Scheduler.Scheduler.Current, Scheduler.Scheduler.CurrentProcess with
    | Some scheduler, Some parent ->
      let state = { branchState with access = callerAccess }
      let instructions = Exe.instructionsForApply callback argument
      let child =
        scheduler.Spawn(
          state,
          (None, instructions),
          Scheduler.EntryExpr,
          Some parent.id,
          keepResult = false
        )
      scheduler.Await child
    | _ ->
      Exe.executeApplicable
        branchState
        callerAccess
        callback
        (NEList.singleton argument)
  task {
    match! answer with
    | Ok(DInt64 choice) -> return choice
    | _ -> return 0L
  }


let createBranchState (parentState : RT.ExecutionState) (allowHarmful : bool) =
  let state = childState parentState pmRT Exe.noTracing
  { state with allowHarmful = allowHarmful }


/// The script's (or expression's) own compiled fns, by hash: the root the
/// invoker explicitly asked to run (see [PolicyStore.guestState]).
let private ownFns (mod' : Utils.CliScript.PTCliScriptModule) : List<RT.Hash> =
  List.append mod'.fns mod'.submodules.fns
  |> List.map (fun (fn : PT.PackageFn.PackageFn) -> PT2RT.Hash.toRT fn.hash)

/// Apply the run's permission and deprecation options.
let private createGuestState
  (parentState : RT.ExecutionState)
  (callerAccess : Permission.Access)
  (mod' : Utils.CliScript.PTCliScriptModule)
  (input : LibDB.Traces.ScriptOrEvalInput)
  : RT.ExecutionState =
  let options = ScriptOrEvalInput.options input
  let guest =
    PolicyStore.guestState
      parentState.accountID
      (ownFns mod')
      { parentState with allowHarmful = options.allowHarmful }
  if parentState.canManagePolicies then
    guest
  else
    { guest with
        access =
          guest.access
          |> Permission.Access.constrainBy (
            parentState.permissionAccess callerAccess
          ) }

/// Dark wraps scripts in a function that receives their arguments.
/// Look inside that wrapper for upfront checks. Leave functions returned
/// by user code for later, when they are actually called.
let private scriptEntryBodies (mod' : Utils.CliScript.PTCliScriptModule) =
  mod'.exprs
  |> List.map (function
    | PT.ELambda(_, _, body) -> body
    | expr -> expr)

/// Approvals identify either the named function being run, or the script's
/// path, source and dependency versions.
let private reviewIdentity filename code (mod' : Utils.CliScript.PTCliScriptModule) =
  let named =
    match scriptEntryBodies mod' with
    | [ PT.EApply(_, PT.EFnName(_, nr, _, _), _, _) ] ->
      match nr.resolved with
      | Ok { name = PT.FQFnName.Package(PT.Hash hash); location = Some loc } ->
        let name = String.concat "." (loc.owner :: loc.modules @ [ loc.name ])
        if name = filename then Some(name, hash, false) else None
      | _ -> None
    | _ -> None
  match named with
  | Some identity -> identity
  | None ->
    // The code identity includes the versions of functions, values, types and
    // traits it refers to. Changing any of them invalidates the saved approval,
    // even if the script itself has not changed.
    use bytes = new System.IO.MemoryStream()
    use writer = new System.IO.BinaryWriter(bytes)
    writer.Write(code : string)
    let mode = LibSerialization.Hashing.Canonical.Normal
    for expr in mod'.exprs do
      LibSerialization.Hashing.Canonical.writeExpr mode writer expr
    for fn in mod'.fns @ mod'.submodules.fns do
      LibSerialization.Hashing.Canonical.writeFn mode writer fn
    for value in mod'.values @ mod'.submodules.values do
      LibSerialization.Hashing.Canonical.writeValue mode writer value
    for typ in mod'.types @ mod'.submodules.types do
      LibSerialization.Hashing.Canonical.writeType mode writer typ
    for traitDef in mod'.traits do
      LibSerialization.Hashing.Canonical.writeTrait mode writer traitDef
    for impl in mod'.impls do
      LibSerialization.Hashing.Canonical.writeImpl mode writer impl
    writer.Flush()
    let hash =
      System.Convert
        .ToHexString(System.Security.Cryptography.SHA256.HashData(bytes.ToArray()))
        .ToLowerInvariant()
    "script:" + System.IO.Path.GetFullPath filename, hash, true

/// Runs a parsed script under its guest state: `dark run` and `eval` start from the host's
/// configured deny-by-default policy. Missing or corrupt state remains locked down (see
/// PolicyStore.instancePolicy).
let private runGuest
  (exeState : RT.ExecutionState)
  (callerAccess : Permission.Access)
  (branchState : RT.ExecutionState)
  (runGrants : Permission.Policy)
  (denied : ResizeArray<RT.PermissionDenialRecord>)
  (ask : Option<RT.Applicable>)
  (filename : string)
  (code : string)
  (input : LibDB.Traces.ScriptOrEvalInput)
  (resultOk : Dval -> Dval)
  (resultError : Dval -> Dval)
  (recording : Recording)
  (mod' : Utils.CliScript.PTCliScriptModule)
  : Task<Dval> =
  let guest = createGuestState exeState callerAccess mod' input
  let exeState =
    { guest with
        deniedRequests = denied
        runGrants = runGrants
        access = Permission.Access.grantRun runGrants guest.access }
  let name, hash, script = reviewIdentity filename code mod'
  let localFns = mod'.fns @ mod'.submodules.fns
  let load hash =
    match localFns |> List.tryFind (fun fn -> fn.hash = hash) with
    | Some fn -> Some fn
    | None -> LibDB.PackagePermissions.Load.fromStore.fn hash
  let known =
    LibDB.PermissionReview.preflight
      load
      exeState.values.secret
      exeState.packagePolicy
      (scriptEntryBodies mod')
  let waiting = ref 0
  let ask =
    ask
    |> Option.map (fun callback rules ->
      task {
        System.Threading.Interlocked.Increment(&waiting.contents) |> ignore<int>
        try
          return! askThrough branchState callerAccess name callback rules
        finally
          System.Threading.Interlocked.Decrement(&waiting.contents) |> ignore<int>
      })
  let recording = { recording with asking = fun () -> waiting.Value > 0 }
  let cancelledResult = resultError (ExecutionError.toDT ExecutionError.Cancelled)
  let finish cancelled execResult =
    match execResult with
    | Ok result -> resultOk (RT2DT.Dval.toDT result)
    | Error _ when cancelled () -> cancelledResult
    | Error(e, callStack) ->
      ExecutionError.classify denied e
      |> ExecutionError.withCallStack callStack
      |> ExecutionError.withLambdaLines mod'.sourceRanges
      |> ExecutionError.toDT
      |> resultError
  task {
    let! configured =
      LibDB.PermissionReview.configure exeState name hash script known ask
    let exeState, cancelled = configured
    if cancelled () then
      return cancelledResult
    else
      let! execResult = executeWith exeState mod' input recording None
      return finish cancelled execResult
  }


/// How a caller asked a run to be recorded: under its id or a fresh one, with its notice.
let private recordingOf (traceID : Dval) (slowNotice : Dval) : Recording =
  { traceID =
      match C2DT.Option.fromDT D.uuid traceID with
      | Some id -> AT.TraceID.fromUUID id
      | None -> AT.TraceID.create ()
    slowNotice = C2DT.Option.fromDT D.string slowNotice
    asking = fun () -> false }

/// The body of `cliParseAndExecuteScript`.
let private runScript
  (exeState : RT.ExecutionState)
  (callerAccess : Permission.Access)
  (resultOk : Dval -> Dval)
  (resultError : Dval -> Dval)
  (accountIDDval : Dval)
  (branchId : System.Guid)
  (filename : string)
  (code : string)
  (scriptArgs : List<Dval>)
  (allowHarmful : bool)
  (runGrantsValue : Dval)
  (askValue : Dval)
  (traceIDValue : Dval)
  (slowNoticeValue : Dval)
  : Task<Dval> =
  task {
    let ask =
      match askValue with
      | DEnum(_, _, _, "None", []) -> None
      | DEnum(_, _, _, "Some", [ DApplicable callback ]) -> Some callback
      | _ -> incorrectArgs ()
    let runGrants = PolicyDT.Policy.fromDT runGrantsValue
    let grants, denies = Permission.Policy.rules runGrants
    if
      (ask.IsSome || not (List.isEmpty grants && List.isEmpty denies))
      && not exeState.canManagePolicies
    then
      RT.RuntimeError.TrustedCommandOnly RT.RuntimeError.TrustedCommands.RunApprovals
      |> RT.raiseRTE
    // Attribute the run to the calling account so the trace
    // insert can stamp `traces.account_id`. None passes through
    // (anonymous runs, tests).
    let accountID = C2DT.Option.fromDT D.uuid accountIDDval
    // `allowHarmful` belongs on the state the BODY runs under, not only on the parse state below:
    // the Harmful gate fires in the interpreter, so setting it on a state that never executes
    // leaves `--allow-harmful` parsed, threaded, and inert.
    let branchId = PT.BranchId.Id branchId

    let exeState =
      { exeState with
          accountID = accountID
          branchId = branchId
          allowHarmful = allowHarmful }
    // Use branch-specific state for parsing so name resolution uses the right branch.
    // Parsing keeps the host's access (`run` and `eval` alike): it is
    // host-side name resolution over the package store, done by the
    // trusted CLI on the user's behalf before any guest code runs, so it
    // must not depend on what the operator granted the guest. With a
    // deny-all instance policy (a deleted policy file) the script must
    // still parse and then have its body denied with an actionable
    // message, not fail opaquely at parse. Only the script *body* runs
    // under the guest state built below.
    let branchState = createBranchState exeState allowHarmful
    // Denials raised under the guest state land here; a run that ends
    // on one is reported as `Denied` so the CLI can offer the rule.
    let denied = ResizeArray<RT.PermissionDenialRecord>()

    return!
      guestTry resultError (ExecutionError.classify denied) (fun () ->
        task {
          // No module for the script's own declarations. A module named
          // after the file put the whole path into every name the
          // runtime prints back (`CliScript.rundir/tmp/x.dark.Celsius`),
          // and it buys nothing: one script runs per process, and two
          // that declare the same thing share a hash anyway. The
          // filename reaches traces via `RunScript`.
          let input =
            LibDB.Traces.RunScript(
              filename,
              code,
              List.map D.string scriptArgs,
              { allowHarmful = allowHarmful }
            )
          let! parsedScript =
            prepareGuest
              branchState
              input
              (parseScriptOrEvalInput branchState input)
              code

          match parsedScript with
          | Ok mod' ->
            return!
              runGuest
                exeState
                callerAccess
                branchState
                runGrants
                denied
                ask
                filename
                code
                input
                resultOk
                resultError
                (recordingOf traceIDValue slowNoticeValue)
                mod'
          | Error pe -> return resultError (ExecutionError.toDT pe)
        })
  }


/// The body of `testRunIsolated`.
let private runIsolated
  (state : RT.ExecutionState)
  (vm : RT.VMState)
  (branch : Dval)
  (timeout : int64)
  (columns : int64)
  (rows : int64)
  (callback : RT.ApplicableNamedFn)
  (argument : Dval)
  (workerHash : string)
  : Task<Dval> =
  let wrap caseName value =
    DEnum(
      Dval.resultType (),
      Dval.resultType (),
      [ ValueType.Unknown; ValueType.Known KTString ],
      caseName,
      [ value ]
    )
  let fail message = Task.FromResult(wrap "Error" (DString message))
  let target =
    match callback.name, callback.argsSoFar, callback.typeArgs with
    | FQFnName.Package(Hash hash), [], [] -> Some hash
    | _ -> None
  if not state.test.isPackageTest then
    fail "Test.Process.run is only available inside a package test"
  elif
    timeout < 1L
    || timeout > 600000L
    || columns < 1L
    || columns > 10000L
    || rows < 1L
    || rows > 10000L
  then
    fail
      "Invalid isolated test options: timeout must be 1..600000 ms and dimensions 1..10000"
  else
    match target with
    | None ->
      fail "Isolated tests require an unapplied, non-generic package function"
    | Some hash ->
      let branchId =
        match branch with
        | DEnum(_, _, _, "Some", [ DUuid id ]) -> id
        | _ -> state.branchId.Guid
      let request : LibDB.TestProcess.Request =
        { accountID = state.accountID
          target = LibDB.TestProcess.Target.TestCallback(hash, argument) }
      let access =
        match callback.access with
        | None -> vm.activeAccess
        | Some captured ->
          vm.activeAccess |> LibExecution.Permissions.Access.constrainBy captured
      let shape (output : LibDB.TestProcess.Outcome) =
        let result =
          output.result
          |> Dval.option (
            KTCustomType(Dval.resultType (), [ ValueType.Unknown; VT.string ])
          )
        wrap
          "Ok"
          (DTuple(
            result,
            DString(String.normalizeOutside output.stdout),
            [ DString(String.normalizeOutside output.stderr)
              Dval.dint64 (int64 output.exitCode)
              DList(VT.string, Items(List.map DString output.cleanupErrors)) ]
          ))
      task {
        let! outcome =
          LibDB.TestProcess.run
            (LibDB.TestProcess.Own(
              LibDB.Sqlite.Backup.toTestBaseline LibDB.Sqlite.currentDbPath
            ))
            state
            vm
            access
            branchId
            workerHash
            request
            (int timeout)
            (int columns)
            (int rows)
        return
          match outcome with
          | Error message -> wrap "Error" (DString message)
          | Ok output -> shape output
      }


/// Replay a recorded run with today's code, every effect answered by `tracer` from the run's
/// log, and hand back what the replay answered or why it stopped.
let replayRun
  (exeState : RT.ExecutionState)
  (callerAccess : Permission.Access)
  (branchId : PT.BranchId)
  (run : LibDB.Traces.Trace)
  (tracer : Tracing.T)
  : Task<Result<Dval, ReplayStop.ReplayStop>> =
  let finish (execute : unit -> Task<RT.ExecutionResult>) =
    task {
      try
        match! execute () with
        | Ok dv -> return Ok dv
        | Error(rte, _) -> return Error(ReplayStop.Raised rte)
      with e ->
        return Error(ReplayStop.HostFailure e.Message)
    }
  match run.cli with
  | Some input ->
    let exeState = { exeState with branchId = branchId }
    let branchState = createBranchState exeState false
    match parseScriptOrEvalInput branchState input with
    | Error _ -> Task.FromResult(Error ReplayStop.InputNoLongerParses)
    | Ok mod' ->
      let viewState = createGuestState exeState callerAccess mod' input
      finish (fun () ->
        executeWith viewState mod' input (unannounced ()) (Some tracer))
  | None ->
    // A served request: its input is a record, so there is no source to re-run. The handler
    // that served it was recorded on the row, so the replay applies that to the request.
    match run.entryHash with
    | None -> Task.FromResult(Error ReplayStop.MissingHandler)
    | Some hash ->
      let applicable =
        AppNamedFn
          { name = FQFnName.Package(Hash hash)
            typeSymbolTable = TST.empty
            typeArgs = []
            approvalName = None
            access = None
            argsSoFar = []
            boundImpls = [] }
      let viewState =
        { PolicyStore.rootState exeState exeState.access [ Hash hash ] with
            tracing = tracer.executionTracing }
      finish (fun () ->
        Exe.executeApplicable
          viewState
          viewState.access
          applicable
          (NEList.singleton run.input))


let fns () : List<BuiltInFn> =
  [ { name = fn "testRunIsolated" 0
      typeParams = [ "a"; "b" ]
      parameters =
        [ Param.make "branch" (TypeReference.option TUuid) ""
          Param.make "timeoutMs" TInt64 ""
          Param.make "columns" TInt64 ""
          Param.make "rows" TInt64 ""
          Param.makeWithArgs
            "callback"
            (TFn(NEList.singleton (TVariable "a"), TVariable "b"))
            ""
            [ "argument" ]
          Param.make "argument" (TVariable "a") ""
          Param.makeWithArgs
            "worker"
            (TFn(NEList.singleton (TList TString), TInt64))
            "The worker entry point"
            [ "args" ] ]
      returnType =
        TypeReference.result
          (TTuple(
            TypeReference.option (TypeReference.result (TVariable "b") TString),
            TString,
            [ TString; TInt64; TList TString ]
          ))
          TString
      description =
        "Execute a named test callback in a disposable process and store, with a separate result channel."
      fn =
        (function
        | state,
          vm,
          _,
          [| branch
             DInt64 timeout
             DInt64 columns
             DInt64 rows
             DApplicable(AppNamedFn callback)
             argument
             DApplicable(AppNamedFn { name = FQFnName.Package(Hash workerHash)
                                      argsSoFar = []
                                      typeArgs = [] }) |] ->
          runIsolated
            state
            vm
            branch
            timeout
            columns
            rows
            callback
            argument
            workerHash
          |> LibExecution.Pending.ofTask
        | _, _, _, _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Native ]
      deprecated = NotDeprecated }

    { name = fn "cliParseAndExecuteScript" 0
      typeParams = []
      parameters =
        [ Param.make "accountID" (TypeReference.option TUuid) ""
          Param.make
            "branchId"
            TUuid
            "the branch to resolve names against (main is `SCM.Branch.mainBranchId`). A parameter rather than ambient state so a caller can parse against a branch it isn't sitting on"
          Param.make "filename" TString ""
          Param.make "code" TString ""
          Param.make "args" (TList TString) ""
          Param.make
            "allowHarmful"
            TBool
            "Opt out of Harmful-deprecation halting (see docs/deprecation)"
          Param.make
            "runGrants"
            (TCustomType(NR.ok (PolicyDT.Policy.typeName ()), []))
            "Access approved by the user for this run only"
          Param.make
            "askPermission"
            (TypeReference.option (
              TFn(NEList.singleton (TTuple(TString, TList TString, [])), TInt64)
            ))
            "Trusted UI callback: cancel, allow this run, or remember"
          Param.make
            "traceID"
            (TypeReference.option TUuid)
            "the id to record this run under; None picks one. An existing run's id resumes it"
          Param.make
            "slowNotice"
            (TypeReference.option TString)
            "printed on stderr if the run is still going after a second, while recording" ]
      returnType =
        TypeReference.result
          (TCustomType(NR.ok (RT2DT.Dval.typeName ()), []))
          (ExecutionError.typeRef ())
      description = "Parses and executes a Dark script under its permissions"
      fn =
        let errType = KTCustomType(ExecutionError.fqTypeName (), [])
        let okKT = RT2DT.Dval.knownType ()
        let resultOk = Dval.resultOk okKT errType
        let resultError = Dval.resultError okKT errType
        (function
        | exeState,
          callerVM,
          [],
          [| accountIDDval
             DUuid branchId
             DString filename
             DString code
             DList(_vtTODO, Items(scriptArgs))
             DBool allowHarmful
             runGrantsValue
             askValue
             traceID
             slowNotice |] ->
          runScript
            exeState
            callerVM.activeAccess
            resultOk
            resultError
            accountIDDval
            branchId
            filename
            code
            scriptArgs
            allowHarmful
            runGrantsValue
            askValue
            traceID
            slowNotice
          |> LibExecution.Pending.ofTask
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Native ]
      deprecated = NotDeprecated }


    { name = fn "cliViewTrace" 0
      typeParams = []
      parameters =
        [ Param.make
            "accountID"
            (TypeReference.option TUuid)
            "the account whose approvals apply"
          Param.make "branchId" TUuid "the branch to resolve names against"
          Param.make "traceID" TString "the run to view"
          Param.make
            "focus"
            (TList(TTuple(TInt64, TInt64, [])))
            "extra iterations to keep, as (site, which one), empty for an ordinary view" ]
      returnType =
        TTuple(
          TList(TTuple(TInt64, TCustomType(NR.ok (RT2DT.Dval.typeName ()), []), [])),
          TList(
            TTuple(
              TString,
              TString,
              [ TInt64
                TString
                TString
                TInt64
                TList(TCustomType(NR.ok (RT2DT.Dval.typeName ()), [])) ]
            )
          ),
          [ TList(
              TTuple(
                TString,
                TInt64,
                [ TCustomType(NR.ok (RT2DT.Dval.typeName ()), []) ]
              )
            )
            TypeReference.option (ReplayStop.typeRef ()) ]
        )
      description =
        "Replay a recorded run for VIEWING: every effectful call is answered from that run's "
        + "log by name and arguments, none is performed, and every expression's value is "
        + "collected. Nothing is recorded: a view is not a run.\n\n"
        + "Four things come back. The VALUES, keyed by source expression id, one per "
        + "expression, the last one executed: that is what puts `// = 140` beside a line. The "
        + "FRAMES the replay walked, each as (frame, parent, site, kind, callee, order), "
        + "which is the tree a reader navigates: a loop's iterations are the frames sharing a "
        + "SITE, numbered in the order they ran -- a lambda's own expression id, or a hash of "
        + "a function's name, so a recursion counts the same way a `List.map` does. The values again "
        + "keyed by (FRAME, expression), which is what tells pass 3 from pass 7. And why the "
        + "replay stopped early, if it did.\n\n"
        + "This is classic's Preview. One call rather than an armed mode, so two of them at "
        + "once cannot take each other's log."
      fn =
        (function
        | exeState,
          callerVM,
          _,
          [| accountIDDval
             DUuid branchId
             DString traceID
             DList(_, Items(focusRows)) |] ->
          task {
            // Parsing and replay must use the same account as the invoking CLI or editor.
            let exeState =
              { exeState with accountID = C2DT.Option.fromDT D.uuid accountIDDval }
            // A view keeps the first and last few iterations of every site. Asking for one in
            // between is this: the same view again, keeping that one as well.
            let focus =
              focusRows
              |> List.choose (fun row ->
                match row with
                | DTuple(DInt64 site, DInt64 at, []) -> Some(struct (site, int at))
                | _ -> None)
            let kt =
              KTTuple(
                ValueType.Known KTInt64,
                ValueType.Known(RT2DT.Dval.knownType ()),
                []
              )
            let noValues = Dval.list kt []
            // (frame, parent, call site, pass, kind, callee)
            let frameKt =
              KTTuple(
                ValueType.Known KTString,
                ValueType.Known KTString,
                [ ValueType.Known KTInt64
                  ValueType.Known KTString
                  ValueType.Known KTString
                  ValueType.Known KTInt64
                  ValueType.Known(KTList(ValueType.Known(RT2DT.Dval.knownType ()))) ]
              )
            let frameValueKt =
              KTTuple(
                ValueType.Known KTString,
                ValueType.Known KTInt64,
                [ ValueType.Known(RT2DT.Dval.knownType ()) ]
              )
            let noFrames = Dval.list frameKt []
            let noFrameValues = Dval.list frameValueKt []
            let stopKt = KTCustomType(ReplayStop.fqTypeName (), [])
            let answer
              (values : Dval)
              (frames : Dval)
              (frameValues : Dval)
              (problem : Option<ReplayStop.ReplayStop>)
              =
              DTuple(
                values,
                frames,
                [ frameValues
                  (match problem with
                   | Some stop -> Dval.optionSome stopKt (ReplayStop.toDT stop)
                   | None -> Dval.optionNone stopKt) ]
              )
            let emptyAnswer (problem : Option<ReplayStop.ReplayStop>) =
              answer noValues noFrames noFrameValues problem

            /// The frame tree and the per-frame values, as Dark sees them. Every read in them
            /// has finished (`answerOf`); one that failed is left out, and so are the arguments
            /// of a frame it was handed to.
            let treeOf
              (frames : System.Collections.Generic.Dictionary<_, Tracing.ViewFrame>)
              (collected :
                System.Collections.Generic.Dictionary<struct (System.Guid * int64), RT.Dval>)
              =
              let argsOf (f : Tracing.ViewFrame) =
                let args = List.map Pending.finished f.args
                if List.forall ValueOption.isSome args then
                  List.map (ValueOption.get >> RT2DT.Dval.toDT) args
                else
                  []
              let frameRows =
                frames
                |> Seq.map (fun kv ->
                  let f = kv.Value
                  // A root frame's parent is itself, which is how the interpreter starts; an
                  // empty string is what Dark reads as "no parent".
                  let parent = if f.parent = kv.Key then "" else string f.parent
                  let kind, callee =
                    match f.executionPoint with
                    | RT.ExecutionPoint.Source -> "source", ""
                    | RT.ExecutionPoint.Lambda _ -> "lambda", ""
                    // The HASH for a package function, not `string name`, which is the F#
                    // structural form (`Package (Hash "0528ba...")`). The trace already records
                    // hash-to-name for every function it went through, so the readable name is
                    // one lookup away on the Dark side and does not need a package read here.
                    | RT.ExecutionPoint.Function name ->
                      let callee =
                        match name with
                        | RT.FQFnName.Package h -> string h
                        | RT.FQFnName.Builtin b -> b.name
                        // Not reached: a frame runs the impl fn dispatch picked, never the
                        // method itself. Named the way the tracer names one.
                        | RT.FQFnName.TraitMethod tm ->
                          $"{string tm.trait_}.{tm.method_}"
                      "function", callee
                  DTuple(
                    DString(string kv.Key),
                    DString parent,
                    [ DInt64(Tracing.siteKeyOf f.executionPoint)
                      DString kind
                      DString callee
                      DInt64(int64 f.ord)
                      Dval.list (RT2DT.Dval.knownType ()) (argsOf f) ]
                  ))
                |> List.ofSeq
                |> Dval.list frameKt
              let valueRows =
                collected
                |> Seq.choose (fun kv ->
                  let struct (frameId, exprId) = kv.Key
                  Pending.finished kv.Value
                  |> ValueOption.map (fun dv ->
                    DTuple(
                      DString(string frameId),
                      DInt64 exprId,
                      [ RT2DT.Dval.toDT dv ]
                    ))
                  |> ValueOption.toOption)
                |> List.ofSeq
                |> Dval.list frameValueKt
              frameRows, valueRows

            /// What the replay collected, as Dark sees it: the values, the frame tree and the
            /// per-frame values.
            ///
            /// A value can still be a read in flight when the replay has returned
            /// (`Pending.allFinished` says why), so this waits for every one to finish first.
            let answerOf
              (frames : System.Collections.Generic.Dictionary<_, Tracing.ViewFrame>)
              (collected :
                System.Collections.Generic.Dictionary<struct (System.Guid * int64), RT.Dval>)
              (lastByExpr : System.Collections.Generic.Dictionary<int64, RT.Dval>)
              (problem : Option<ReplayStop.ReplayStop>)
              : Task<Dval> =
              task {
                do!
                  Pending.allFinished (
                    seq {
                      yield! lastByExpr.Values
                      yield! collected.Values
                      for f in frames.Values do
                        yield! f.args
                    }
                  )
                let values =
                  lastByExpr
                  |> Seq.choose (fun kv ->
                    Pending.finished kv.Value
                    |> ValueOption.map (fun dv ->
                      DTuple(DInt64 kv.Key, RT2DT.Dval.toDT dv, []))
                    |> ValueOption.toOption)
                  |> List.ofSeq
                  |> Dval.list kt
                let frameRows, valueRows = treeOf frames collected
                return answer values frameRows valueRows problem
              }
            match System.Guid.TryParse traceID with
            | false, _ -> return emptyAnswer (Some(ReplayStop.InvalidId))
            | true, id ->
              match LibDB.Traces.get id with
              | None -> return emptyAnswer (Some(ReplayStop.TraceNotFound))
              | Some run ->
                let collected =
                  System.Collections.Generic.Dictionary<struct (System.Guid * int64), RT.Dval>()
                let frames =
                  System.Collections.Generic.Dictionary<System.Guid, Tracing.ViewFrame>()
                let lastByExpr =
                  System.Collections.Generic.Dictionary<int64, RT.Dval>()
                let tracer =
                  Tracing.createViewTracer
                    (LibDB.Traces.viewLog id)
                    collected
                    frames
                    lastByExpr
                    focus
                    (run.status = LibDB.Traces.Done
                     || run.status = LibDB.Traces.Failed)
                let! replayed =
                  replayRun
                    exeState
                    callerVM.activeAccess
                    (PT.BranchId.Id branchId)
                    run
                    tracer
                let problem =
                  match replayed with
                  | Ok _ -> None
                  | Error stop -> Some stop
                return! answerOf frames collected lastByExpr problem
          }
          |> LibExecution.Pending.ofTask
        | _ -> incorrectArgs ())
      previewable = Impure
      // Reading a recorded run, and running pure code over it: the effects it would have made
      // are answered from the log, never performed.
      callEffects = set [ LibExecution.Effects.Effect.TraceRead ]
      deprecated = NotDeprecated }


    // Hands back the value itself, not its printed text: printing is the caller's (`Cli.Eval`),
    // and so is "Unit prints nothing". A caller that holds a fn's name as a string (`dark serve`'s
    // router) evaluates the name and gets the fn.
    { name = fn "cliEvaluateExpression" 0
      typeParams = []
      parameters =
        [ Param.make "accountID" (TypeReference.option TUuid) ""
          Param.make
            "branchId"
            TUuid
            "the branch to resolve names against (main is `SCM.Branch.mainBranchId`). A parameter rather than ambient state so a caller can parse against a branch it isn't sitting on"
          Param.make "expression" TString ""
          Param.make
            "allowHarmful"
            TBool
            "Opt out of Harmful-deprecation halting (see docs/deprecation)"
          Param.make
            "runGrants"
            (TCustomType(NR.ok (PolicyDT.Policy.typeName ()), []))
            "Access approved by the user for this evaluation only"
          Param.make
            "traceID"
            (TypeReference.option TUuid)
            "the id to record this run under; None picks one. An existing run's id resumes it"
          Param.make
            "slowNotice"
            (TypeReference.option TString)
            "printed on stderr if the run is still going after a second, while recording" ]
      // Any type: the value is only known once the expression has run.
      returnType = TypeReference.result (TVariable "a") (ExecutionError.typeRef ())
      description =
        "Evaluates an expression and returns its value. A bare package fn name evaluates to "
        + "that fn, which runs under the access of whoever applies it."
      fn =
        let errType = KTCustomType(ExecutionError.fqTypeName (), [])
        let result (okType : ValueType) (case : string) (value : Dval) =
          DEnum(
            Dval.resultType (),
            Dval.resultType (),
            [ okType; ValueType.Known errType ],
            case,
            [ value ]
          )
        let resultOk (value : Dval) = result (Dval.toValueType value) "Ok" value
        let resultError = result ValueType.Unknown "Error"
        (function
        | exeState,
          callerVM,
          [],
          [| accountIDDval
             DUuid branchId
             DString expression
             DBool allowHarmful
             runGrantsValue
             traceID
             slowNotice |] ->
          let runGrants = PolicyDT.Policy.fromDT runGrantsValue
          let grants, denies = Permission.Policy.rules runGrants
          if
            not (List.isEmpty grants && List.isEmpty denies)
            && not exeState.canManagePolicies
          then
            RT.RuntimeError.TrustedCommandOnly
              RT.RuntimeError.TrustedCommands.EvalApprovals
            |> RT.raiseRTE
          task {
            // Attribute the run to the calling account so the trace
            // insert can stamp `traces.account_id`.
            let accountID = C2DT.Option.fromDT D.uuid accountIDDval
            let branchId = PT.BranchId.Id branchId
            let exeState =
              { exeState with
                  accountID = accountID
                  branchId = branchId
                  // The guest executes from this state, not the parsing state.
                  allowHarmful = allowHarmful }
            // Branch-specific state for parsing, under the host's access — see
            // the note in `cliParseAndExecuteScript`.
            let branchState = createBranchState exeState allowHarmful
            let denied = ResizeArray<RT.PermissionDenialRecord>()

            return!
              guestTry resultError (ExecutionError.classify denied) (fun () ->
                task {
                  // Parsing can raise (e.g. deep VM failures); keep it inside
                  // guestTry so its exceptions hit the Unhandled net. `eval` is
                  // single-expression only; parse failures surface a precise
                  // diagnostic (no fallback).
                  let input = LibDB.Traces.EvalExpression(expression, allowHarmful)
                  let! parsedScript =
                    prepareGuest
                      branchState
                      input
                      (parseScriptOrEvalInput branchState input)
                      expression

                  match parsedScript with
                  | Ok mod' ->
                    // The expression runs under the host's configured
                    // deny-by-default policy; missing or corrupt policy state
                    // remains locked down.
                    let guest =
                      createGuestState exeState callerVM.activeAccess mod' input
                    let exeState =
                      { guest with
                          deniedRequests = denied
                          runGrants = runGrants
                          access = Permission.Access.grantRun runGrants guest.access }
                    match!
                      executeWith
                        exeState
                        mod'
                        input
                        (recordingOf traceID slowNotice)
                        None
                    with
                    // A bare package fn name escaped the guest's frame, so it captured the
                    // guest's access. It carries nothing else from the guest: drop the capture,
                    // and whoever applies it supplies the access, as for any fn reference it
                    // names itself. A partial application or a lambda keeps the guest's.
                    | Ok(DApplicable(AppNamedFn({ name = FQFnName.Package _
                                                  argsSoFar = [] } as named))) when
                      branchState.canManagePolicies
                      ->
                      return
                        resultOk (
                          DApplicable(AppNamedFn { named with access = None })
                        )
                    | Ok result -> return resultOk result
                    | Error(e, callStack) ->
                      return
                        ExecutionError.classify denied e
                        |> ExecutionError.withCallStack callStack
                        |> ExecutionError.withLambdaLines mod'.sourceRanges
                        |> ExecutionError.toDT
                        |> resultError
                  | Error pe -> return resultError (ExecutionError.toDT pe)
                })
          }
          |> LibExecution.Pending.ofTask
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Native ]
      deprecated = NotDeprecated }


    ]


/// All builtins the outer CLI execution state needs: this module's own
/// fns (so nested `eval`/`run` dispatches recursively) plus every
/// `Builtins.*` library the CLI surface depends on.
///
/// Guest HTTP runs under `HostHttp`'s default guest configuration: SSRF
/// guards on (loopback / RFC1918 / metadata blocked). A host that must reach
/// private targets replaces it through `LibExecution.Host.Config.guestHttp`.
let builtinsToUse () : RT.Builtins =
  let ptPM = LibDB.PackageManager.pt
  LibExecution.Builtin.combine
    [ Builtins.Pure.Builtin.builtins ()
      Builtins.Http.Client.Builtin.builtins ()
      Builtins.Language.Builtin.builtins ()
      Builtins.Cli.Builtin.builtins ()
      Builtins.Time.Builtin.builtins ()
      Builtins.Random.Builtin.builtins ()
      Builtins.Matter.Builtin.builtins ptPM
      Builtins.Http.Server.Builtin.builtins ()
      LibExecution.Builtin.make [] (fns ()) ]
    []


let builtins () = LibExecution.Builtin.make [] (fns ())
