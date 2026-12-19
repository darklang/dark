/// Builtin functions for working with the dev-time Package Manager
///   (_not_ the run-time PM)
///
/// The PM is taken as a parameter so each runtime supplies its own. It backs the
/// parser flow and pretty-printing, which run constantly, so lookups need to be
/// reasonably fast.
module Builtins.Matter.Libs.PM.Packages

open Prelude
open LibExecution.RuntimeTypes
open LibExecution.Builtin.Shortcuts
open LibExecution.Effects

module Dval = LibExecution.Dval
module PT = LibExecution.ProgramTypes
module PT2RT = LibExecution.ProgramTypesToRuntimeTypes
module PT2DT = LibExecution.ProgramTypesToDarkTypes
module RT2DT = LibExecution.RuntimeTypesToDarkTypes
module VT = LibExecution.ValueType
module NR = LibExecution.RuntimeTypes.NameResolution
module RTPM = LibDB.RuntimeTypes
module PMPT = LibDB.ProgramTypes
module Execution = LibExecution.Execution
module PackageRefs = LibExecution.PackageRefs
module Pending = LibExecution.Pending


let private repointListKT =
  KTList(ValueType.Known(PT2DT.PropagateRepoint.knownType ()))


/// `SCM.Deps.ReadError`
let private readErrorName () =
  FQTypeName.fqPackage (PackageRefs.Type.SCM.readError ())

let private readErrorType () = TCustomType(NR.ok (readErrorName ()), [])

let private readErrorKT () = KTCustomType(readErrorName (), [])

let private readErrorToDT (error : LibDB.ReferenceDependencies.ReadError) : Dval =
  let caseName =
    match error with
    | LibDB.ReferenceDependencies.StoredDeclarationMissing ->
      "StoredDeclarationMissing"
  DEnum(readErrorName (), readErrorName (), [], caseName, [])


/// A branch parameter as the PM layer wants it.
///
/// The branch is a PARAMETER here rather than process state, so a caller can ask about a branch it isn't
/// sitting on -- which is what the LSP and any daemon need, and what stops a reader assuming the ambient
/// branch is the one they meant. Dark hands over a `Uuid`, so there is nothing to parse and nothing that
/// can arrive here not being an id; main is main's own uuid, like everywhere else.
let private branchOfParam (branchId : System.Guid) : PT.BranchId =
  PT.BranchId.Id branchId

/// The `branchId` parameter every branch-scoped builtin here takes.
let private branchParam : Param =
  Param.make
    "branchId"
    TUuid
    "the branch to resolve against; main is `SCM.Branch.mainBranchId`. Passed rather than ambient, so a caller can ask about a branch it is not sitting on"


/// Shared decoding for dependency reads, snapshots, and review seeds.
let private referenceSourcesFromDT (sources : List<Dval>) =
  sources
  |> List.map (function
    | DTuple(location, target, []) ->
      PT2DT.ItemLocation.fromDT location, PT2DT.Reference.fromDT target
    | value -> Exception.raiseInternal "Invalid reference source" [ "value", value ])

let private cutoffFromDT (value : Dval) =
  match value with
  | DEnum(_, _, _, "Some", [ DString stamp ]) -> Some stamp
  | DEnum(_, _, _, "None", []) -> None
  | value -> Exception.raiseInternal "Invalid history cutoff" [ "value", value ]

/// Persist a computed cascade on its branch, marked as PROPAGATED, not authored: it's the only
/// point at which the difference is known.
let persistPropagation
  (store : Store)
  (branch : PT.BranchId)
  (ops : List<PT.PackageOp>)
  : unit =
  LibDB.Queries.ensureAuthoringClockIsCurrent store
  let names = LibDB.ReferenceNames.captureForStorage store branch ops
  let ops = ops @ names
  let _ = LibDB.Inserts.authorOn store branch "propagation" ops
  ()


/// The `kind` parameter of `pmFind`, `pmLocations` and `pmGet`. A function, not a value: its type
/// is a package ref, which is not resolved yet when this module initializes.
let private kindParam () : Param =
  Param.make
    "kind"
    (TCustomType(NR.ok (PT2DT.ItemKind.typeName ()), []))
    "fn, type, value, trait, impl, test or secret"


/// What <param location> resolves to on <param branch>, for an item of <param kind>.
let findOn
  (store : Store)
  (branch : PT.BranchId)
  (kind : PT.ItemKind)
  (location : PT.ItemLocation)
  : Option<PT.Hash> =
  let pm = LibDB.PackageManager.ptForBranch store branch
  match kind with
  | PT.ItemKind.Type -> pm.findType location
  | PT.ItemKind.Value -> pm.findValue location
  | PT.ItemKind.Fn -> pm.findFn location
  | PT.ItemKind.Trait -> pm.findTrait location
  | PT.ItemKind.TraitImpl -> pm.findTraitImpl location
  | PT.ItemKind.Test -> pm.findTest location
  | PT.ItemKind.Secret -> pm.findSecret location


/// Bind <param location> to content already in the store, as a `Decision`/`Override` authored onto
/// the branch's draft with source 'resolution'. Refuses content that is not there,
/// since a dangling binding fails at CALL time, far from the cause.
let rebind
  (store : Store)
  (branch : PT.BranchId)
  (loc : PT.ItemLocation)
  (kind : PT.ItemKind)
  (hash : PT.Hash)
  : Result<unit, string> =
  let exists =
    match kind with
    | PT.ItemKind.Type ->
      let t = (LibDB.PackageManager.pt store).getType hash
      Option.isSome t
    | PT.ItemKind.Fn ->
      let f = (LibDB.PackageManager.pt store).getFn hash
      Option.isSome f
    | PT.ItemKind.Value ->
      let v = (LibDB.PackageManager.pt store).getValue hash
      Option.isSome v
    | PT.ItemKind.Trait ->
      let t = (LibDB.PackageManager.pt store).getTrait hash
      Option.isSome t
    | PT.ItemKind.TraitImpl ->
      let i = (LibDB.PackageManager.pt store).getTraitImpl hash
      Option.isSome i
    | PT.ItemKind.Test ->
      let test = (LibDB.PackageManager.pt store).getTest hash
      Option.isSome test
    | PT.ItemKind.Secret ->
      let secret = (LibDB.PackageManager.pt store).getSecret hash
      Option.isSome secret

  if not exists then
    Error "no item with that hash in the store"
  else
    let reference = PT.Reference.fromHashAndKind (hash, kind)

    // A repeated restore is a new binding decision, even if its hash existed before.
    let decisionId =
      let mods = String.concat "." loc.modules
      let now = System.DateTime.UtcNow.ToString("o")
      $"rebind:{loc.owner}.{mods}.{loc.name}:{hash}:{now}"

    let ops =
      [ PT.PackageOp.Decision(
          decisionId,
          loc,
          "restore version",
          PT.DecisionKind.Override reference
        ) ]

    // A rebind a person forced.
    let _ = LibDB.Inserts.authorOn store branch "resolution" ops

    Ok()


/// Repoint every caller of one of <param fromHashes> at <param toHash>, on <param branch>, persist
/// the repoints, and say which names moved. Then reassert any repointed binding that replaying an
/// existing op did not actually move: a repoint that dedupes into an op the log already holds folds
/// nothing, and the name would be left where it was.
let repoint
  (store : Store)
  (retype : List<PT.PackageOp> -> List<PT.PackageOp>)
  (branch : PT.BranchId)
  (location : PT.ItemLocation)
  (kind : PT.ItemKind)
  (fromHashes : List<PT.Hash>)
  (toHash : PT.Hash)
  : Result<List<PT.PropagateRepoint>, string> =
  let result =
    LibDB.Propagation.propagate store retype branch location kind fromHashes toHash
  match result with
  | Error e -> Error e
  | Ok None -> Ok []
  | Ok(Some(propagationResult, ops)) ->
    persistPropagation store branch ops
    let moved = propagationResult.repoints
    LibDB.Inserts.carryDependencyNames
      store
      (fromHashes |> List.map (fun h -> (location, kind, h, toHash)))
      moved
    let failure =
      moved
      |> List.fold
        (fun failure r ->
          match failure with
          | Some _ -> (failure)
          | None ->
            let now = findOn store branch r.toRef.kind r.location
            if now <> Some r.toRef.hash then
              let rebound = rebind store branch r.location r.toRef.kind r.toRef.hash
              match rebound with
              | Error e -> Some e
              | Ok() -> None
            else
              None)
        None
    match failure with
    | Some e -> Error e
    | None -> Ok moved


/// `pmLocations`: every name a hash of <param kind> is bound to, seen from <param branchId>.
///
/// Two answers, in order, because a hash with no live name still has to render as something better
/// than `<hash:d6f972b3>`:
///
/// 1. the names the branch binds it at, main's first;
/// 2. a name it USED to have. Reached when viewing a superseded version, whose live name has moved
///    on to the newer one.
let private locationsFn (pmOf : ExecutionState -> PT.PackageManager) : BuiltInFn =
  { name = fn "pmLocations" 0
    typeParams = []
    parameters =
      [ branchParam
        kindParam ()
        Param.make "hash" (TCustomType(NR.ok (PT2DT.Hash.typeName ()), [])) "" ]
    returnType = TList(TCustomType(NR.ok (PT2DT.ItemLocation.typeName ()), []))
    description =
      "Returns all locations of a package item of the given kind, by its hash"
    fn =
      (function
      | exeState, _, _, [| DUuid branchId; kindDval; hashDval |] ->
        let pm = pmOf exeState
        let branch = branchOfParam branchId
        let kind = PT2DT.ItemKind.fromDT kindDval
        let hash = PT2DT.Hash.fromDT hashDval

        // The caller's own manager first: it knows a script's declarations, which the store does
        // not, and main's names come before a branch's. Then the names the branch adds.
        let fromPm, onBranch, everNamed =
          match kind with
          | PT.ItemKind.Type ->
            pm.getTypeLocations,
            PMPT.Type.getLocations exeState.store branch,
            PMPT.Type.getLocationsEverNamed exeState.store branch
          | PT.ItemKind.Value ->
            pm.getValueLocations,
            PMPT.Value.getLocations exeState.store branch,
            PMPT.Value.getLocationsEverNamed exeState.store branch
          | PT.ItemKind.Fn ->
            pm.getFnLocations,
            PMPT.Fn.getLocations exeState.store branch,
            PMPT.Fn.getLocationsEverNamed exeState.store branch
          | PT.ItemKind.Trait ->
            pm.getTraitLocations,
            PMPT.Trait.getLocations exeState.store branch,
            PMPT.Trait.getLocationsEverNamed exeState.store branch
          | PT.ItemKind.TraitImpl ->
            pm.getTraitImplLocations,
            PMPT.TraitImpl.getLocations exeState.store branch,
            PMPT.TraitImpl.getLocationsEverNamed exeState.store branch
          | PT.ItemKind.Test ->
            pm.getTestLocations,
            PMPT.Test.getLocations exeState.store branch,
            PMPT.Test.getLocationsEverNamed exeState.store branch
          | PT.ItemKind.Secret ->
            pm.getSecretLocations,
            PMPT.Secret.getLocations exeState.store branch,
            PMPT.Secret.getLocationsEverNamed exeState.store branch

        let first = fromPm hash
        let more = if branch.IsMain then [] else onBranch hash
        let named =
          first @ (more |> List.filter (fun l -> not (List.contains l first)))
        let result = if List.isEmpty named then everNamed hash else named

        result
        |> List.map PT2DT.ItemLocation.toDT
        |> Dval.list (KTCustomType((PT2DT.ItemLocation.typeName ()), []))
      | _ -> incorrectArgs ())
    previewable = Impure
    callEffects = set [ Effect.PackageRead ]
    deprecated = NotDeprecated }


/// `pmFind`: location -> hash for an item of <param kind>, resolved against <param branchId>.
///
/// Read in the branch's view through its package manager's finders, which remember hits and misses
/// until the store changes (`Caching.invalidateAll`).
let private findFn () : BuiltInFn =
  { name = fn "pmFind" 0
    typeParams = []
    parameters =
      [ branchParam
        kindParam ()
        Param.make
          "location"
          (TCustomType(NR.ok (PT2DT.ItemLocation.typeName ()), []))
          "" ]
    returnType =
      TypeReference.option (TCustomType(NR.ok (PT2DT.Hash.typeName ()), []))
    description =
      "Tries to find a package item of the given kind, by location, and returns its hash if it exists"
    fn =
      (function
      | exeState, _, _, [| DUuid branchId; kindDval; location |] ->
        let kind = PT2DT.ItemKind.fromDT kindDval
        let location = PT2DT.ItemLocation.fromDT location
        let branch = branchOfParam branchId
        let result = findOn exeState.store branch kind location
        result |> Option.map PT2DT.Hash.toDT |> Dval.option (PT2DT.Hash.knownType ())
      | _ -> incorrectArgs ())
    previewable = Impure
    callEffects = set [ Effect.PackageRead ]
    deprecated = NotDeprecated }


/// `pmBindingsNamed`: every binding <param branchId> sees whose name is in <param names>, and the
/// kind of item each holds. `pmFind` for a set of names in one read of the store.
let private bindingsNamedFn () : BuiltInFn =
  { name = fn "pmBindingsNamed" 0
    typeParams = []
    parameters = [ branchParam; Param.make "names" (TList TString) "" ]
    returnType =
      TList(
        TTuple(
          TCustomType(NR.ok (PT2DT.ItemLocation.typeName ()), []),
          TCustomType(NR.ok (PT2DT.ItemKind.typeName ()), []),
          []
        )
      )
    description =
      "Every binding whose name is one of <param names>, with the kind of item it holds"
    fn =
      (function
      | exeState, _, _, [| DUuid branchId; DList(_, Items names) |] ->
        let names =
          names
          |> List.choose (function
            | DString n -> Some n
            | _ -> None)
        let found = PMPT.bindingsNamed exeState.store (branchOfParam branchId) names
        found
        |> List.map (fun (location, kind) ->
          DTuple(PT2DT.ItemLocation.toDT location, PT2DT.ItemKind.toDT kind, []))
        |> Dval.list (
          KTTuple(
            ValueType.Known(PT2DT.ItemLocation.knownType ()),
            ValueType.Known(PT2DT.ItemKind.knownType ()),
            []
          )
        )
      | _ -> incorrectArgs ())
    previewable = Impure
    callEffects = set [ Effect.PackageRead ]
    deprecated = NotDeprecated }


/// `pmResolve`: everything a dotted path names on <param branchId>, as `LibDB.ProgramTypes.resolve`.
let private resolveFn () : BuiltInFn =
  { name = fn "pmResolve" 0
    typeParams = []
    parameters = [ branchParam; Param.make "path" (TList TString) "" ]
    returnType = TList(TCustomType(NR.ok (PT2DT.PackageLocation.typeName ()), []))
    description =
      "Everything <param path> names: the module it is, and the item bound there. A path can be both."
    fn =
      (function
      | exeState, _, _, [| DUuid branchId; DList(_, Items path) |] ->
        let path =
          path
          |> List.map (function
            | DString s -> s
            | _ -> incorrectArgs ())
        PMPT.resolve exeState.store (branchOfParam branchId) path
        |> List.map PT2DT.PackageLocation.toDT
        |> Dval.list (PT2DT.PackageLocation.knownType ())
      | _ -> incorrectArgs ())
    previewable = Impure
    callEffects = set [ Effect.PackageRead ]
    deprecated = NotDeprecated }


/// An item read by hash, as the Dark-side type <param typeName> names.
let private foundItem
  (typeName : FQTypeName.FQTypeName)
  (toDT : 'a -> Dval)
  (item : Option<'a>)
  : Dval =
  item |> Option.map toDT |> Dval.option (KTCustomType(typeName, []))


/// `pmGet`: hash -> the stored item of <param kind>, decoded to its Dark-side type.
let private getFn (pmOf : ExecutionState -> PT.PackageManager) : BuiltInFn =
  { name = fn "pmGet" 0
    typeParams = [ "a" ]
    parameters =
      [ kindParam ()
        Param.make "hash" (TCustomType(NR.ok (PT2DT.Hash.typeName ()), [])) "" ]
    // The kind decides the item's type; each Dark wrapper names it.
    returnType = TypeReference.option (TVariable "a")
    description = "Returns a package item of the given kind, by hash, if it exists"
    fn =
      (function
      | exeState, _, _, [| kindDval; hashDval |] ->
        let pm = pmOf exeState
        let hash = PT2DT.Hash.fromDT hashDval
        match PT2DT.ItemKind.fromDT kindDval with
        | PT.ItemKind.Type ->
          let item = pm.getType hash
          foundItem (PT2DT.PackageType.typeName ()) PT2DT.PackageType.toDT item
        | PT.ItemKind.Value ->
          let item = pm.getValue hash
          foundItem (PT2DT.PackageValue.typeName ()) PT2DT.PackageValue.toDT item
        | PT.ItemKind.Fn ->
          let item = pm.getFn hash
          foundItem (PT2DT.PackageFn.typeName ()) PT2DT.PackageFn.toDT item
        | PT.ItemKind.Trait ->
          let item = pm.getTrait hash
          foundItem (PT2DT.Trait.typeName ()) PT2DT.Trait.toDT item
        | PT.ItemKind.TraitImpl ->
          let item = pm.getTraitImpl hash
          foundItem (PT2DT.TraitImpl.typeName ()) PT2DT.TraitImpl.toDT item
        | PT.ItemKind.Test ->
          let item = pm.getTest hash
          foundItem (PT2DT.PackageTest.typeName ()) PT2DT.PackageTest.toDT item
        | PT.ItemKind.Secret ->
          let item = pm.getSecret hash
          foundItem (PT2DT.PackageSecret.typeName ()) PT2DT.PackageSecret.toDT item
      | _ -> incorrectArgs ())
    previewable = Impure
    callEffects = set [ Effect.PackageRead ]
    deprecated = NotDeprecated }


/// Strings as a Dark `List<String>`.
let private toDList (xs : List<string>) : Dval =
  xs |> List.map DString |> Dval.list KTString


let fns (pmOf : ExecutionState -> PT.PackageManager) : List<BuiltInFn> =
  [ // location -> hash, hash -> every location, and hash -> item, for any item kind
    findFn ()
    bindingsNamedFn ()
    resolveFn ()
    locationsFn pmOf
    getFn pmOf

    { name = fn "pmFindValuesByValueType" 0
      typeParams = []
      parameters =
        [ Param.make
            "valueType"
            (TCustomType(NR.ok (RT2DT.ValueType.typeName ()), []))
            "The ValueType to search for" ]
      returnType = TList(TCustomType(NR.ok (PT2DT.Hash.typeName ()), []))
      description =
        "Returns a list of value hashes that have the given ValueType. "
        + "Uses exact match on the serialized type for efficient lookup."
      fn =
        (function
        | exeState, _, _, [| valueTypeDval |] ->
          // A value's type is known once it has a result, so every value gets one first. One
          // that fails has no type, and is not found.
          RTPM.Value.unevaluated exeState.store
          |> List.iter (fun hash ->
            try
              exeState.values.package hash
              |> ignore<Option<PackageValue.PackageValue>>
            with RuntimeErrorException _ ->
              ())
          let vt = RT2DT.ValueType.fromDT valueTypeDval
          let valueIds = RTPM.Value.findByValueType exeState.store vt
          DList(
            VT.known (PT2DT.Hash.knownType ()),
            Items(valueIds |> List.map RT2DT.Hash.toDT)
          )
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.PackageRead ]
      deprecated = NotDeprecated }


    // Every impl of a trait visible on a branch, as dispatch sees them
    { name = fn "pmImplCandidates" 0
      typeParams = []
      parameters =
        [ Param.make
            "branchId"
            TUuid
            "The branch whose bindings decide what is visible"
          Param.make
            "traitHash"
            (TCustomType(NR.ok (PT2DT.Hash.typeName ()), []))
            "The trait" ]
      returnType = TList(TCustomType(NR.ok (RT2DT.ImplCandidate.typeName ()), []))
      description =
        "Returns the impls of a trait that are bound on the given branch: what "
        + "`Trait.method x` can dispatch to."
      fn =
        (function
        | exeState, _, _, [| DUuid branchId; traitHash |] ->
          let (PT.Hash h) = PT2DT.Hash.fromDT traitHash
          let candidates =
            exeState.fns.implCandidates
              (LibExecution.Branching.BranchId.Id branchId)
              (LibExecution.RuntimeTypes.Hash h)
          DList(
            VT.known (RT2DT.ImplCandidate.knownType ()),
            Items(candidates |> List.map RT2DT.ImplCandidate.toDT)
          )
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.PackageRead ]
      deprecated = NotDeprecated }


    // The trait an operator IS, and the method it maps to. Its impls are `pmImplCandidates`.
    //
    // One table, in `NumericTraits`, which is also what the lowering uses: the at-rest
    // checker asking a second copy "which types support `+`" is how the checker and the runtime
    // come to disagree about what an operator means. Same reason `Lww` has exactly one copy.
    { name = fn "pmOperatorTrait" 0
      typeParams = []
      parameters =
        [ Param.make
            "operator"
            (TCustomType(NR.ok (PT2DT.Operator.typeName ()), []))
            "The operator: any infix one, unary minus, or `~`" ]
      returnType =
        TypeReference.option (
          TTuple(TCustomType(NR.ok (PT2DT.Hash.typeName ()), []), TString, [])
        )
      description =
        "The trait an operator is and the method it maps to. None for an operator that is "
        + "not a trait: `==` and `!=` are structural equality, and `++` is no longer in the "
        + "language. Also None while the trait hashes are not generated."
      fn =
        (function
        | _, _, _, [| operator |] ->
          let innerType =
            KTTuple(
              VT.known (KTCustomType(PT2DT.Hash.typeName (), [])),
              VT.known KTString,
              []
            )
          LibExecution.NumericTraits.ofOperator (PT2DT.Operator.fromDT operator)
          |> Option.map (fun (traitHash, methodName) ->
            DTuple(PT2DT.Hash.toDT (PT.Hash traitHash), DString methodName, []))
          |> Dval.option innerType
        | _ -> incorrectArgs ())
      previewable = Pure
      callEffects = Set.empty
      deprecated = NotDeprecated }


    // Evaluate a package value by its UUID
    { name = fn "pmEvaluateValue" 0
      typeParams = []
      parameters =
        [ Param.make
            "valueHash"
            (TCustomType(NR.ok (PT2DT.Hash.typeName ()), []))
            "Hash of the package value to evaluate" ]
      returnType = TypeReference.option (TVariable "a")
      description =
        "Evaluates a package value by its hash and returns the result. "
        + "Returns None if the value doesn't exist or fails to evaluate."
      fn =
        (function
        | exeState, _, _, [| hashDval |] ->
          let (PT.Hash hash) = PT2DT.Hash.fromDT hashDval
          let valueName = FQValueName.Package(Hash hash)
          let instrs : Instructions =
            { registerCount = 1
              instructions = [ LoadValue(0, valueName) ]
              resultIn = 0 }

          Execution.executeExpr exeState instrs
          |> Pending.map (fun result ->
            match result with
            | Ok dval ->
              match Dval.toValueType dval with
              | ValueType.Known kt -> Dval.optionSome kt dval
              | ValueType.Unknown -> Dval.optionSome KTUnit dval
            | Error _ -> Dval.optionNone KTUnit)
        | _ -> incorrectArgs ())
      previewable = Impure
      // a value is evaluated with no effects, so this only reads packages
      callEffects = set [ Effect.PackageRead ]
      deprecated = NotDeprecated }


    { name = fn "pmValueCost" 0
      typeParams = []
      parameters =
        [ Param.make
            "valueHash"
            (TCustomType(NR.ok (PT2DT.Hash.typeName ()), []))
            "Hash of the package value" ]
      returnType = TypeReference.option (TTuple(TInt64, TInt64, []))
      description =
        "What the kept result of a package value cost: the interpreter steps its evaluation "
        + "took, and the bytes it takes written out as a literal. None when it has no result yet."
      fn =
        (function
        | exeState, _, _, [| hashDval |] ->
          let (PT.Hash hash) = PT2DT.Hash.fromDT hashDval
          let kt = KTTuple(VT.int64, VT.int64, [])
          match RTPM.Value.cost exeState.store (Hash hash) with
          | Some(steps, size) ->
            DTuple(DInt64 steps, DInt64 size, []) |> Dval.optionSome kt
          | None -> Dval.optionNone kt
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.PackageRead ]
      deprecated = NotDeprecated }


    // The same fn with its body left out, before it becomes a Dark value: for a caller that reads
    // only the signature, which is how the at-rest checker loads a declaration's dependencies.
    { name = fn "pmGetFnSignature" 0
      typeParams = []
      parameters =
        [ Param.make "hash" (TCustomType(NR.ok (PT2DT.Hash.typeName ()), [])) "" ]
      returnType =
        TypeReference.option (TCustomType(NR.ok (PT2DT.PackageFn.typeName ()), []))
      description =
        "Returns a package function, without its body, by hash, if it exists"
      fn =
        (function
        | exeState, _, _, [| hashDval |] ->
          let item = (pmOf exeState).getFn (PT2DT.Hash.fromDT hashDval)
          foundItem
            (PT2DT.PackageFn.typeName ())
            (fun fn -> PT2DT.PackageFn.toDT { fn with body = PT.EUnit 0UL })
            item
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.PackageRead ]
      deprecated = NotDeprecated }


    // A package fn by hash, for a host that follows edits (`LanguageTools.Live`). A name, which eval
    // resolves, is whatever is bound NOW; a host that wants to keep running the last version that
    // passed its checks while a broken edit sits at the name needs to call by hash. Every version is
    // still in the store, so this is a lookup, not a resurrection.
    { name = fn "applicableByHash" 0
      typeParams = []
      parameters =
        [ Param.make
            "hash"
            TString
            "a package fn's content hash, as `Hash` carries it"
          Param.make "name" TString "The logical entry point being followed" ]
      // Any arity: the function is only known once the store answers.
      returnType = TypeReference.result (TVariable "f") TString
      description =
        "Resolves a package function by its content <param hash> to a callable value, "
        + "as a Result -- Error if no function has that hash."
      fn =
        (function
        | exeState, _, _, [| DString hash; DString entryName |] ->
          let okKT = KTFn(NEList.singleton ValueType.Unknown, ValueType.Unknown)
          let err (msg : string) = Dval.resultError okKT KTString (DString msg)
          match (pmOf exeState).getFn (PT.Hash hash) with
          | Some _ ->
            let namedFn : ApplicableNamedFn =
              { name = FQFnName.Package(Hash hash)
                typeSymbolTable = TST.empty
                typeArgs = []
                // Whoever applies this supplies the frame access.
                approvalName = Some entryName
                access = None
                argsSoFar = []
                boundImpls = [] }
            Dval.resultOk okKT KTString (DApplicable(AppNamedFn namedFn))
          | None -> err $"No function with hash {hash}"
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.PackageRead ]
      deprecated = NotDeprecated }


    // Apply a fn a host resolved live, and get its failure back as a value. A host loop that shows
    // the last good frame with the error under it cannot let an RTE from user code unwind the loop;
    // this is the one place an RTE from an applied fn becomes a `Result`.
    //
    // The fn is the APPROVAL ROOT of the call, as a router handed to `serve` is: the host chose it
    // by name. A new version needs review before it can use the named grant.
    // The caller's restrictions and explicit instance denies still apply. A lambda has no root
    // and runs under the caller's policies alone.
    { name = fn "applicableTryApply" 0
      typeParams = [ "a"; "b" ]
      parameters =
        [ Param.makeWithArgs
            "fn"
            (TFn(NEList.singleton (TVariable "a"), TVariable "b"))
            "what to call"
            [ "arg" ]
          Param.make "arg" (TVariable "a") "" ]
      returnType = TypeReference.result (TVariable "b") TString
      description =
        "Calls <param fn> with <param arg>; `Error` with the failure's message instead of "
        + "raising, whatever the failure was."
      fn =
        (function
        | exeState, vm, _, [| DApplicable applicable; arg |] ->
          let asRoot =
            LibDB.PolicyStore.rootState
              exeState
              vm.activeAccess
              (LibDB.PolicyStore.rootOf applicable)
          let ok (dv : Dval) =
            DEnum(
              Dval.resultType (),
              Dval.resultType (),
              [ ValueType.Unknown; ValueType.Known KTString ],
              "Ok",
              [ dv ]
            )
          let err (message : string) =
            DEnum(
              Dval.resultType (),
              Dval.resultType (),
              [ ValueType.Unknown; ValueType.Known KTString ],
              "Error",
              [ DString message ]
            )
          // Two kinds of failure, and both have to come back as a value. A runtime error is
          // the expected one. An F#-side raise -- `Exception.raiseInternal` from a builtin,
          // say, reporting a store that cannot answer -- is not, and it used to unwind
          // whoever called this: a live view whose `update` hit one lost the whole host loop
          // and the terminal with it, instead of showing the error in a band. The callers of
          // this builtin are precisely the ones that cannot let user code unwind them
          // (`LanguageTools.Live.call`), so `applyCatching` catches both. Running out of memory is
          // the exception: it exits, as everywhere else in the runtime.
          Execution.applyCatching asRoot asRoot.access applicable arg
          |> Pending.map (fun caught ->
            match caught with
            | Ok dv -> ok dv
            | Error Execution.OutOfStack ->
              Execution.runtimeErrorMessage
                asRoot
                (RuntimeError.UncaughtException(Execution.outOfStackMessage, []))
              |> Pending.map err
            | Error(Execution.Failed message) -> err message)
        | _ -> incorrectArgs ())
      previewable = Pure
      callEffects = Set.empty
      deprecated = NotDeprecated }


    { name = fn "pmSecrets" 0
      typeParams = []
      parameters = [ branchParam ]
      returnType =
        TList(
          TTuple(
            TCustomType(NR.ok (PT2DT.ItemLocation.typeName ()), []),
            TCustomType(NR.ok (PT2DT.Hash.typeName ()), []),
            []
          )
        )
      description = "Every secret declared on <param branchId>: where, and its hash."
      fn =
        function
        | exeState, _, _, [| DUuid branchId |] ->
          PMPT.Secret.all exeState.store (branchOfParam branchId)
          |> List.map (fun (location, hash) ->
            DTuple(PT2DT.ItemLocation.toDT location, PT2DT.Hash.toDT hash, []))
          |> Dval.list (
            KTTuple(
              ValueType.Known(PT2DT.ItemLocation.knownType ()),
              ValueType.Known(PT2DT.Hash.knownType ()),
              []
            )
          )
        | _ -> incorrectArgs ()
      previewable = Impure
      callEffects = set [ Effect.PackageRead ]
      deprecated = NotDeprecated }


    { name = fn "pmSearch" 0
      typeParams = []
      parameters =
        [ branchParam
          Param.make
            "query"
            (TCustomType(NR.ok (PT2DT.Search.SearchQuery.typeName ()), []))
            "" ]
      returnType = TCustomType(NR.ok (PT2DT.Search.SearchResults.typeName ()), [])
      description = "Search for packages based on the given query."
      fn =
        function
        | exeState, _, _, [| DUuid branchId; query as DRecord(_, _, _, _fields) |] ->
          let searchQuery = PT2DT.Search.SearchQuery.fromDT query
          // Through the branch's view, so a branch's items show up in ls/view/tree/search, not just
          // eval.
          let pm =
            LibDB.PackageManager.ptForBranch exeState.store (branchOfParam branchId)
          let results = pm.search searchQuery
          PT2DT.Search.SearchResults.toDT results
        | _ -> incorrectArgs ()
      previewable = Impure
      callEffects = set [ Effect.PackageRead ]
      deprecated = NotDeprecated }


    { name = fn "pmSearchNamesAndHashes" 0
      typeParams = []
      parameters =
        [ branchParam
          Param.make
            "query"
            (TCustomType(NR.ok (PT2DT.Search.SearchQuery.typeName ()), []))
            ""
          Param.make
            "withSubmoduleItems"
            TBool
            "also read the items directly in each submodule" ]
      returnType =
        let nameAndHash =
          TList(TTuple(TString, TCustomType(NR.ok (PT2DT.Hash.typeName ()), []), []))
        TTuple(
          TList(TTuple(TString, nameAndHash, [])),
          nameAndHash,
          [ nameAndHash; nameAndHash; nameAndHash; nameAndHash; nameAndHash ]
        )
      description =
        "Search, returning (direct submodules, types, values, fns, traits, impls, "
        + "tests) "
        + "as (name, hash) pairs. Submodules are already reduced to the direct "
        + "children of the query's module and sorted. Each comes with the (name, hash) "
        + "pairs of the items directly in it when <param withSubmoduleItems> is set, "
        + "and with none otherwise."
      fn =
        function
        | exeState,
          _,
          _,
          [| DUuid branchId
             query as DRecord(_, _, _, _fields)
             DBool withSubmoduleItems |] ->
          let searchQuery = PT2DT.Search.SearchQuery.fromDT query
          // Through the branch's view, not a scope to walk up. Straight to the store rather than
          // through `ptForBranch`'s `search`: that one reads and decodes every matched item's
          // definition and patches its docs, and this answer is names and hashes, which are the same
          // either way.
          let results =
            PMPT.searchNamesAndHashes
              exeState.store
              (branchOfParam branchId)
              searchQuery
              withSubmoduleItems


          let pairKT =
            KTTuple(VT.string, ValueType.Known(PT2DT.Hash.knownType ()), [])

          let pairs (items : List<string * PT.Hash>) =
            items
            |> List.map (fun (name, hash) ->
              DTuple(DString name, PT2DT.Hash.toDT hash, []))
            |> Dval.list pairKT

          let submodules =
            results.submodules
            |> List.map (fun (name, items) -> DTuple(DString name, pairs items, []))
            |> Dval.list (KTTuple(VT.string, VT.list (ValueType.Known pairKT), []))

          DTuple(
            submodules,
            pairs results.types,
            [ pairs results.values
              pairs results.fns
              pairs results.traits
              pairs results.impls
              pairs results.tests ]
          )
        | _ -> incorrectArgs ()
      previewable = Impure
      callEffects = set [ Effect.PackageRead ]
      deprecated = NotDeprecated }


    // Dependency queries and propagation must agree on who calls what after a rename.
    // Share that logic here and fetch only the callers of the requested items.
    { name = fn "pmDependents" 0
      typeParams = []
      parameters =
        [ branchParam
          Param.make
            "targets"
            (TList(
              TTuple(
                TCustomType(NR.ok (PT2DT.ItemLocation.typeName ()), []),
                TCustomType(NR.ok (PT2DT.ItemKind.typeName ()), []),
                []
              )
            ))
            "Names to find callers for" ]
      returnType =
        TypeReference.result
          (TList(
            TTuple(
              TCustomType(NR.ok (PT2DT.Hash.typeName ()), []),
              TCustomType(NR.ok (PT2DT.ItemLocation.typeName ()), []),
              [ TCustomType(NR.ok (PT2DT.ItemKind.typeName ()), []) ]
            )
          ))
          (readErrorType ())
      description = "Find callers using this branch's reference names."
      fn =
        (function
        | exeState, _, _, [| DUuid branchGuid; DList(_, Items(targets)) |] ->
          let branch = branchOfParam branchGuid
          let targets : List<LibDB.Queries.LocationTarget> =
            targets
            |> List.map (function
              | DTuple(location, kind, []) ->
                { location = PT2DT.ItemLocation.fromDT location
                  itemKind = PT2DT.ItemKind.fromDT kind
                  hashes = [] }
              | v ->
                Exception.raiseInternal "Invalid dependency target" [ "value", v ])
          let state = LibDB.ReferenceNames.load exeState.store branch
          let tupleKT =
            KTTuple(
              VT.known (PT2DT.Hash.knownType ()),
              VT.known (PT2DT.ItemLocation.knownType ()),
              [ VT.known (PT2DT.ItemKind.knownType ()) ]
            )
          let listKT = KTList(VT.known tupleKT)
          match
            LibDB.ReferenceDependencies.dependents
              exeState.store
              state
              branch
              targets
          with
          | Error error ->
            Dval.resultError listKT (readErrorKT ()) (readErrorToDT error)
          | Ok dependents ->
            dependents
            |> List.map (fun d ->
              DTuple(
                PT2DT.Hash.toDT d.itemHash,
                PT2DT.ItemLocation.toDT d.itemLocation,
                [ PT2DT.ItemKind.toDT d.itemKind ]
              ))
            |> Dval.list tupleKT
            |> Dval.resultOk listKT (readErrorKT ())
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.PackageRead ]
      deprecated = NotDeprecated }

    { name = fn "pmLiveReferenceSources" 0
      typeParams = []
      parameters = [ branchParam ]
      returnType =
        TList(
          TTuple(
            TCustomType(NR.ok (PT2DT.ItemLocation.typeName ()), []),
            TCustomType(NR.ok (PT2DT.Reference.typeName ()), []),
            []
          )
        )
      description = "Read the declarations visible on a branch, including its draft."
      fn =
        (function
        | exeState, _, _, [| DUuid branch |] ->
          let bindings =
            LibDB.ReferenceDependencies.liveBindings
              exeState.store
              (branchOfParam branch)
          bindings
          |> Map.toList
          |> List.map (fun (location, target) ->
            DTuple(
              PT2DT.ItemLocation.toDT location,
              PT2DT.Reference.toDT target,
              []
            ))
          |> Dval.list (
            KTTuple(
              VT.known (PT2DT.ItemLocation.knownType ()),
              VT.known (PT2DT.Reference.knownType ()),
              []
            )
          )
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.PackageRead ]
      deprecated = NotDeprecated }

    // Read the graph in one native batch so status and commit avoid per-reference interpreter work.
    { name = fn "pmNamedReferences" 0
      typeParams = []
      parameters =
        [ branchParam
          Param.make
            "sources"
            (TList(
              TTuple(
                TCustomType(NR.ok (PT2DT.ItemLocation.typeName ()), []),
                TCustomType(NR.ok (PT2DT.Reference.typeName ()), []),
                []
              )
            ))
            "Callers to read, or an empty list for all visible callers" ]
      returnType =
        TypeReference.result
          (TList(
            TTuple(
              TCustomType(NR.ok (PT2DT.ItemLocation.typeName ()), []),
              TCustomType(NR.ok (PT2DT.Reference.typeName ()), []),
              [ TCustomType(NR.ok (PT2DT.Reference.typeName ()), [])
                TCustomType(NR.ok (PT2DT.ItemLocation.typeName ()), []) ]
            )
          ))
          (readErrorType ())
      description = "Read callers' dependencies using this branch's reference names."
      fn =
        (function
        | exeState, _, _, [| DUuid branch; DList(_, Items(sources)) |] ->
          let sources = referenceSourcesFromDT sources
          let edges =
            LibDB.ReferenceDependencies.namedReferences
              exeState.store
              (branchOfParam branch)
              sources
          let edgeKT =
            KTTuple(
              VT.known (PT2DT.ItemLocation.knownType ()),
              VT.known (PT2DT.Reference.knownType ()),
              [ VT.known (PT2DT.Reference.knownType ())
                VT.known (PT2DT.ItemLocation.knownType ()) ]
            )
          let listKT = KTList(VT.known edgeKT)
          match edges with
          | Error error ->
            Dval.resultError listKT (readErrorKT ()) (readErrorToDT error)
          | Ok edges ->
            let values =
              edges
              |> List.map (fun (location, caller, target, name) ->
                DTuple(
                  PT2DT.ItemLocation.toDT location,
                  PT2DT.Reference.toDT caller,
                  [ PT2DT.Reference.toDT target; PT2DT.ItemLocation.toDT name ]
                ))
            Dval.resultOk listKT (readErrorKT ()) (Dval.list edgeKT values)
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.PackageRead ]
      deprecated = NotDeprecated }

    { name = fn "pmDependencyReview" 0
      typeParams = []
      parameters =
        [ branchParam
          Param.make
            "changed"
            (TList(
              TTuple(
                TCustomType(NR.ok (PT2DT.ItemLocation.typeName ()), []),
                TCustomType(NR.ok (PT2DT.Reference.typeName ()), []),
                []
              )
            ))
            "Changed names and their current versions, in review order" ]
      returnType =
        let location = TCustomType(NR.ok (PT2DT.ItemLocation.typeName ()), [])
        let reference = TCustomType(NR.ok (PT2DT.Reference.typeName ()), [])
        TypeReference.result
          (TTuple(
            TList(TTuple(location, reference, [ reference; location; reference ])),
            TList(TTuple(location, location, [])),
            []
          ))
          (readErrorType ())
      description =
        "Review stale references and reachable caller updates using one branch snapshot."
      fn =
        (function
        | exeState, _, _, [| DUuid branch; DList(_, Items(changed)) |] ->
          let changed = referenceSourcesFromDT changed
          let result =
            LibDB.ReferenceDependencies.dependencyReview
              exeState.store
              (branchOfParam branch)
              changed
          let location = VT.known (PT2DT.ItemLocation.knownType ())
          let reference = VT.known (PT2DT.Reference.knownType ())
          let staleKT =
            KTTuple(location, reference, [ reference; location; reference ])
          let repointKT = KTTuple(location, location, [])
          let resultKT =
            KTTuple(
              VT.known (KTList(VT.known staleKT)),
              VT.known (KTList(VT.known repointKT)),
              []
            )
          match result with
          | Error error ->
            Dval.resultError resultKT (readErrorKT ()) (readErrorToDT error)
          | Ok(stale, repoints) ->
            let stale =
              stale
              |> List.map (fun ((usage, caller, target, dependency), current) ->
                DTuple(
                  PT2DT.ItemLocation.toDT usage,
                  PT2DT.Reference.toDT caller,
                  [ PT2DT.Reference.toDT target
                    PT2DT.ItemLocation.toDT dependency
                    PT2DT.Reference.toDT current ]
                ))
              |> Dval.list staleKT
            let repoints =
              repoints
              |> List.map (fun (usage, dependency) ->
                DTuple(
                  PT2DT.ItemLocation.toDT usage,
                  PT2DT.ItemLocation.toDT dependency,
                  []
                ))
              |> Dval.list repointKT
            Dval.resultOk resultKT (readErrorKT ()) (DTuple(stale, repoints, []))
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.PackageRead ]
      deprecated = NotDeprecated }

    { name = fn "pmRevisionOperations" 0
      typeParams = []
      parameters =
        [ branchParam
          Param.make "inherited" TBool "Read only committed ancestor history"
          Param.make
            "before"
            (TypeReference.option TString)
            "Optional history cutoff" ]
      returnType =
        TList(
          TTuple(
            TString,
            TString,
            [ TCustomType(NR.ok (PT2DT.PackageOp.typeName ()), []) ]
          )
        )
      description = "Read one branch's operations for undo history."
      fn =
        (function
        | exeState, _, _, [| DUuid branchGuid; DBool inherited; before |] ->
          let before = cutoffFromDT before
          let operations =
            LibDB.OpHistory.revisionOperations
              exeState.store
              (branchOfParam branchGuid)
              inherited
              before
          operations
          |> List.map (fun (id, stamp, op) ->
            DTuple(DString id, DString stamp, [ PT2DT.PackageOp.toDT op ]))
          |> Dval.list (
            KTTuple(
              VT.known KTString,
              VT.known KTString,
              [ VT.known (KTCustomType(PT2DT.PackageOp.typeName (), [])) ]
            )
          )
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.PackageRead ]
      deprecated = NotDeprecated }

    { name = fn "pmReferenceNameOverrides" 0
      typeParams = []
      parameters =
        [ branchParam
          Param.make
            "targets"
            (TList(TCustomType(NR.ok (PT2DT.Reference.typeName ()), [])))
            "Declaration versions to read saved reference names for"
          Param.make
            "before"
            (TypeReference.option TString)
            "Read names as they were at this timestamp, or use None for current names"
          Param.make
            "draft"
            TBool
            "Include the branch's draft; false reads its committed view" ]
      returnType =
        TList(TCustomType(NR.ok (PT2DT.ReferenceNamesSnapshot.typeName ()), []))
      description = "Read this branch's saved reference names."
      fn =
        (function
        | exeState,
          _,
          _,
          [| DUuid branchGuid; DList(_, Items(targets)); before; DBool draft |] ->
          let before = cutoffFromDT before
          let snapshots =
            LibDB.ReferenceNames.overrides
              exeState.store
              (branchOfParam branchGuid)
              (List.map PT2DT.Reference.fromDT targets)
              before
              draft
          snapshots
          |> List.map PT2DT.ReferenceNamesSnapshot.toDT
          |> Dval.list (PT2DT.ReferenceNamesSnapshot.knownType ())
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.PackageRead ]
      deprecated = NotDeprecated }

    { name = fn "pmStoredReferenceSnapshots" 0
      typeParams = []
      parameters =
        [ Param.make
            "sources"
            (TList(
              TTuple(
                TCustomType(NR.ok (PT2DT.ItemLocation.typeName ()), []),
                TCustomType(NR.ok (PT2DT.Reference.typeName ()), []),
                []
              )
            ))
            "Locations and versions of the declarations to read" ]
      returnType =
        TList(TCustomType(NR.ok (PT2DT.ReferenceNamesSnapshot.typeName ()), []))
      description = "Read the reference names from stored declarations."
      fn =
        (function
        | exeState, _, _, [| DList(_, Items(sources)) |] ->
          let sources = referenceSourcesFromDT sources
          let snapshots =
            LibDB.ReferenceNamesContent.storedSnapshots exeState.store sources
          snapshots
          |> List.map PT2DT.ReferenceNamesSnapshot.toDT
          |> Dval.list (PT2DT.ReferenceNamesSnapshot.knownType ())
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.PackageRead ]
      deprecated = NotDeprecated }

    // Execute propagation of an update to all dependents
    { name = fn "pmPropagate" 0
      typeParams = []
      parameters =
        [ branchParam
          Param.make
            "sourceLocation"
            (TCustomType(NR.ok (PT2DT.ItemLocation.typeName ()), []))
            "Location of the updated item"
          Param.make
            "sourceItemKind"
            (TCustomType(NR.ok (PT2DT.ItemKind.typeName ()), []))
            "fn, type, value, trait, impl, test or secret"
          Param.make
            "fromSourceHashes"
            (TList(TCustomType(NR.ok (PT2DT.Hash.typeName ()), [])))
            "All deprecated hashes at this location"
          Param.make
            "toSourceHash"
            (TCustomType(NR.ok (PT2DT.Hash.typeName ()), []))
            "New hash of the source item" ]
      returnType =
        TypeReference.result
          (TList(TCustomType(NR.ok (PT2DT.PropagateRepoint.typeName ()), [])))
          TString
      description =
        "Propagates an update to all dependents, creating new versions with updated references, and reasserts any repointed binding that replaying an existing op left where it was. Evaluates the new versions of values. Returns the repoints it made."
      fn =
        (function
        | exeState,
          _,
          _,
          [| DUuid branchId
             sourceLocation
             sourceItemKindDval
             DList(_, Items(fromSourceHashDvals))
             toSourceHashDval |] ->
          let sourceLocation = PT2DT.ItemLocation.fromDT sourceLocation
          let sourceItemKind = PT2DT.ItemKind.fromDT sourceItemKindDval
          let fromSourceHashes = fromSourceHashDvals |> List.map PT2DT.Hash.fromDT

          // The branch this propagation runs on, from the caller. Every Dark call site passes
          // `state.currentBranchId`, which is what keeps a branch's cascade off main.
          let branch = branchOfParam branchId
          let result =
            repoint
              exeState.store
              (TraitCalls.retype exeState branch (pmOf exeState))
              branch
              sourceLocation
              sourceItemKind
              fromSourceHashes
              (PT2DT.Hash.fromDT toSourceHashDval)

          match result with
          | Ok repoints ->
            let repointsDval =
              repoints
              |> List.map PT2DT.PropagateRepoint.toDT
              |> Dval.list (PT2DT.PropagateRepoint.knownType ())
            Dval.resultOk repointListKT KTString repointsDval
          | Error errMsg -> Dval.resultError repointListKT KTString (DString errMsg)
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects =
        set
          [ Effect.PackageRead
            Effect.PackageWrite
            // Generates a revert id via Guid.NewGuid (non-deterministic).
            Effect.Random ]
      deprecated = NotDeprecated }

    // Deprecation info used by ls/tree/search in a single DB round-trip:
    // (allDeprecatedHashes, hiddenHashes). Hidden = deprecated AND has no
    // live direct caller (a caller is "live" iff it's not itself deprecated).
    { name = fn "pmGetDeprecationSets" 0
      typeParams = []
      parameters =
        [ Param.make
            "branchId"
            TUuid
            "the branch to read as; main is `SCM.Branch.mainBranchId`" ]
      returnType =
        TTuple(
          TList(TCustomType(NR.ok (PT2DT.Hash.typeName ()), [])),
          TList(TCustomType(NR.ok (PT2DT.Hash.typeName ()), [])),
          [ TList TString ]
        )
      description =
        "Tuple (allDeprecated, hidden, names) as <param branchId> sees them, the first two of "
        + "package hashes: "
        + "main's deprecations with the branch chain's own Deprecate/Undeprecate ops "
        + "layered over them. A deprecation is said at a name, so a hash counts here only "
        + "when no name holds it undeprecated. `hidden` is a subset of `allDeprecated`: the "
        + "deprecated items with no live direct caller. `names` is every deprecated name, as "
        + "`Owner.Modules.name#hash`."
      fn =
        (function
        | exeState, _, _, [| DUuid branchId |] ->
          let sets =
            LibDB.Queries.getDeprecationSetsFor
              exeState.store
              (PT.BranchId.Id branchId)
          let hashListDval (hashes : Set<PT.Hash>) =
            hashes
            |> Set.toList
            |> List.map PT2DT.Hash.toDT
            |> Dval.list (PT2DT.Hash.knownType ())
          DTuple(
            hashListDval sets.allDeprecated,
            hashListDval sets.hidden,
            [ sets.names |> Set.toList |> List.map DString |> Dval.list KTString ]
          )
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.PackageRead ]
      deprecated = NotDeprecated }


    { name = fn "pmImplPathsBelow" 0
      typeParams = []
      parameters =
        [ branchParam
          Param.make "modulePath" (TList TString) "the module to look below" ]
      returnType = TList TString
      description =
        "The full path of every impl at or below <param modulePath>, such as "
        + "`Darklang.Json.ParseError.Display`, without reading any definition."
      fn =
        (function
        | exeState, _, _, [| DUuid branchId; DList(_, Items(modulePath)) |] ->
          let modulePath =
            modulePath
            |> List.map (function
              | DString s -> s
              | _ -> incorrectArgs ())
          let paths =
            PMPT.implPathsBelow exeState.store (branchOfParam branchId) modulePath
          toDList paths
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.PackageRead ]
      deprecated = NotDeprecated }


    { name = fn "pmCallerCounts" 0
      typeParams = []
      parameters =
        [ Param.make
            "hashes"
            (TList(TCustomType(NR.ok (PT2DT.Hash.typeName ()), [])))
            "the items to count callers of" ]
      returnType =
        TList(TTuple(TCustomType(NR.ok (PT2DT.Hash.typeName ()), []), TInt64, []))
      description =
        "How many items call each of <param hashes>: (hash, callers) pairs, leaving out "
        + "the hashes nothing calls. A caller counts when a name holds it now and it is "
        + "not a test or in a `Tests` module. Search ranks by it."
      fn =
        (function
        | exeState, _, _, [| DList(_, Items(hashes)) |] ->
          let counts =
            hashes
            |> List.map PT2DT.Hash.fromDT
            |> LibDB.Queries.callerCounts exeState.store
          counts
          |> List.map (fun (hash, n) -> DTuple(PT2DT.Hash.toDT hash, DInt64 n, []))
          |> Dval.list (KTTuple(VT.known (PT2DT.Hash.knownType ()), VT.int64, []))
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.PackageRead ]
      deprecated = NotDeprecated }


    // Some (kind, message) returns the Dark-side DeprecationKind enum, so callers
    // format it however they want rather than parsing a string tag.
    { name = fn "pmGetCurrentDeprecation" 0
      typeParams = []
      parameters =
        [ Param.make
            "branchId"
            TUuid
            "the branch to read as; main is `SCM.Branch.mainBranchId`"
          Param.make
            "location"
            (TCustomType(NR.ok (PT2DT.PackageLocation.typeName ()), []))
            "the name deprecated"
          Param.make
            "held"
            (TypeReference.option (TCustomType(NR.ok (PT2DT.Hash.typeName ()), [])))
            "the content the name holds; None for a module" ]
      returnType =
        TypeReference.option (
          TTuple(
            TCustomType(NR.ok (PT2DT.DeprecationKind.typeName ()), []),
            TString,
            []
          )
        )
      description =
        "Current deprecation state at a name, as <param branchId> sees it: main's "
        + "state with the branch chain's own Deprecate/Undeprecate ops layered over it. "
        + "Deprecation is said at a name, so another name holding the same content has its "
        + "own answer. None = not deprecated; Some (kind, message) otherwise."
      fn =
        (function
        | exeState, _, _, [| DUuid branchId; locationDval; heldDval |] ->
          let held =
            LibExecution.CommonToDarkTypes.Option.fromDT PT2DT.Hash.fromDT heldDval
          let result =
            LibDB.Queries.getCurrentDeprecationFor
              exeState.store
              (PT.BranchId.Id branchId)
              (PT2DT.PackageLocation.fromDT locationDval)
              held
          let tupleKT =
            KTTuple(
              VT.known (PT2DT.DeprecationKind.knownType ()),
              VT.known KTString,
              []
            )
          match result with
          | None -> Dval.optionNone tupleKT
          | Some(kind, message) ->
            Dval.optionSome
              tupleKT
              (DTuple(PT2DT.DeprecationKind.toDT kind, DString message, []))
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.PackageRead ]
      deprecated = NotDeprecated }


    { name = fn "pmDocsAt" 0
      typeParams = []
      parameters =
        [ branchParam
          Param.make
            "location"
            (TCustomType(NR.ok (PT2DT.PackageLocation.typeName ()), []))
            ""
          Param.make
            "draft"
            TBool
            "Include the branch's draft; false reads its committed view" ]
      returnType =
        TList(
          TTuple(TCustomType(NR.ok (PT2DT.DocPart.typeName ()), []), TString, [])
        )
      description =
        "Every doc this NAME has of its own, by part. Empty for a name that has never had one "
        + "edited, which is most of them: the text a reader sees then comes from the declaration."
      fn =
        (function
        | exeState, _, _, [| DUuid branchId; location; DBool draft |] ->
          let location = PT2DT.PackageLocation.fromDT location
          let docs =
            LibDB.Docs.docsAt exeState.store (branchOfParam branchId) location draft

          let partKT = VT.known (PT2DT.DocPart.knownType ())

          docs
          |> List.map (fun (part, text) ->
            DTuple(PT2DT.DocPart.toDT part, DString text, []))
          |> fun rows -> DList(VT.tuple partKT VT.string [], Items(rows))
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.PackageRead ]
      deprecated = NotDeprecated } ]


let builtins pmOf = LibExecution.Builtin.make [] (fns pmOf)
