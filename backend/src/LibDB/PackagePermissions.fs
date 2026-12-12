/// Transitive permission requirements for package functions.
///
/// The package body is content-addressed, but builtin metadata is supplied by
/// the running host and can change between releases. Analysis therefore runs
/// against the current builtin map instead of reading a hash-only cache that
/// could contain a stale, narrower result.
module LibDB.PackagePermissions

open Prelude

module PT = LibExecution.ProgramTypes
module P = LibExecution.Permissions
module RT = LibExecution.RuntimeTypes
module Calls = LibExecution.CallGraph
module Requirements = LibExecution.CallGraph.Requirements

type CallEffectsFor = string * int -> Option<Set<LibExecution.Effects.Effect>>

/// How a package fn is fetched by hash. A parameter (rather than the package
/// DB directly) so review logic is testable against in-memory fns.
type LoadFn = PT.Hash -> Option<PT.PackageFn.PackageFn>

/// How a package value's body is fetched by hash. `None` when there is no such
/// value or it could not be read, which leaves a reference to it incomplete.
type LoadValue = PT.Hash -> Option<PT.Expr>

/// Everything the analysis reads from the store.
type Load = { fn : LoadFn; value : LoadValue }

module Load =
  /// The package store. Definitions use the package manager's shared cache.
  let fromStore : Load =
    { fn = LibDB.PackageManager.pt.getFn
      value =
        fun hash ->
          try
            LibDB.PackageManager.pt.getValue hash |> Option.map (fun v -> v.body)
          with _ ->
            None }

/// The package values <param expr> reaches, directly or through other values'
/// bodies, and the analysis of those bodies. A value runs with no effects, but what it
/// hands back can call anything its body names, so a reference to it is analyzed as its
/// body, without evaluating it. Bodies are read through <param cache>, which comes back
/// with this expression's values added.
let private valuesIn
  (load : Load)
  (cache : Map<PT.Hash, Option<PT.Expr>>)
  (expr : PT.Expr)
  : Set<PT.Hash> * List<Calls.Analysis> * Map<PT.Hash, Option<PT.Expr>> =
  let rec reach cache reached pending =
    match pending with
    | [] -> cache, reached
    | value :: rest when Set.contains value reached -> reach cache reached rest
    | value :: rest ->
      let body, cache =
        match Map.tryFind value cache with
        | Some body -> body, cache
        | None ->
          let body = load.value value
          body, Map.add value body cache
      let more =
        body |> Option.map (Calls.valueRefs >> Set.toList) |> Option.defaultValue []
      reach cache (Set.add value reached) (more @ rest)
  let cache, reached = reach cache Set.empty (Calls.valueRefs expr |> Set.toList)
  let bodyOf v = Map.tryFind v cache |> Option.flatten
  let bodies = reached |> Set.toList |> List.choose bodyOf
  let followed = reached |> Set.filter (bodyOf >> Option.isSome)
  followed, bodies |> List.map (Calls.analyze Set.empty followed), cache

/// What `loadClosureFrom` has seen so far. `visited` also holds hashes that
/// failed to load, so a missing dependency shared by several members is fetched
/// once; `valueBodies` holds each value body read so far.
type private Walk =
  { loaded : Requirements.Closure
    visited : Set<PT.Hash>
    valueBodies : Map<PT.Hash, Option<PT.Expr>> }

/// Load every package function reachable from the given roots, analyzing each
/// body once. Missing functions remain absent so requirements stay incomplete.
/// A fn in `stopAt` is loaded but not followed: it stands in as calling nothing.
let private loadClosureFrom
  (load : Load)
  (stopAt : Set<PT.Hash>)
  (roots : List<PT.Hash>)
  : Requirements.Closure =
  let rec loadMember (walk : Walk) (h : PT.Hash) : Walk =
    if Set.contains h walk.visited then
      walk
    else
      let walk = { walk with visited = Set.add h walk.visited }
      match load.fn h with
      | None -> walk
      | Some fn when Set.contains h stopAt ->
        let nothing : Calls.Analysis =
          { calls = []
            returnValue = Calls.Argument.Unknown
            complete = true
            escapesOwnCallback = false
            defersToTypeParam = false
            calledWithoutBounds = Set.empty }
        { walk with loaded = Map.add h (fn, nothing) walk.loaded }
      | Some fn ->
        let followed, values, valueBodies = valuesIn load walk.valueBodies fn.body
        let calls = Calls.withValues (Calls.analyzeFn followed fn) values
        let walk =
          { walk with
              loaded = Map.add h (fn, calls) walk.loaded
              valueBodies = valueBodies }
        calls.names
        |> List.fold
          (fun walk callee ->
            match callee with
            | PT.FQFnName.Package dependency -> loadMember walk dependency
            | PT.FQFnName.Builtin _ -> walk
            // CallGraph reports a trait call as the implementation it resolved
            // to, or marks the analysis incomplete; none reach here.
            | PT.FQFnName.TraitMethod _ -> walk)
          walk

  roots
  |> List.fold
    loadMember
    { loaded = Map.empty; visited = Set.empty; valueBodies = Map.empty }
  |> (fun walk -> walk.loaded)

/// Load every package function reachable from `root`, analyze each body once,
/// and return the closure keyed by hash. Approval covers this whole closure so
/// dependencies remain available when entered at runtime.
let loadClosure (load : Load) (root : PT.Hash) : Requirements.Closure =
  loadClosureFrom load Set.empty [ root ]

/// Each body's own call analysis, in order, and the closure they share: every package fn any of
/// them reaches, loaded and analyzed once however many of them call it.
let analyzeExpressions
  (load : Load)
  (bodies : List<PT.Expr>)
  : List<Calls.Analysis> * Requirements.Closure =
  let analyses, _ =
    bodies
    |> List.fold
      (fun (analyses, valueBodies) body ->
        let followed, values, valueBodies = valuesIn load valueBodies body
        (Calls.withValues (Calls.analyze Set.empty followed body) values :: analyses,
         valueBodies))
      ([], Map.empty)
  let analyses = List.rev analyses
  let roots =
    analyses
    |> List.collect (fun calls ->
      calls.names
      |> List.choose (function
        | PT.FQFnName.Package hash -> Some hash
        | PT.FQFnName.Builtin _
        | PT.FQFnName.TraitMethod _ -> None))
  let closure = loadClosureFrom load Set.empty roots
  analyses, closure

/// Check whether a passing test has no effects, unresolved calls, or known
/// branch-dependent calls. Assertion helpers are analyzed like any other call:
/// a passing test can inspect an assertion's failure message.
let cacheSafetyForExpression
  (load : Load)
  (callEffectsFor : CallEffectsFor)
  (body : PT.Expr)
  : Requirements.Result =
  analyzeExpressions load [ body ]
  |> (fun (analyses, closure) ->
    Requirements.forExpression callEffectsFor closure (List.exactlyOne analyses))

/// Analyze one immutable function using the explicit effect vocabulary.
let permissionRequirements
  (load : Load)
  (callEffectsFor : CallEffectsFor)
  (hashStr : string)
  : Requirements.Result =
  let root = PT.Hash hashStr
  let closure = loadClosure load root
  Requirements.forFunction callEffectsFor closure root

/// `permissionRequirements` for each hash, from one shared closure, so the functions they have in
/// common are loaded and analyzed once.
let permissionRequirementsOfEach
  (load : Load)
  (callEffectsFor : CallEffectsFor)
  (hashes : List<string>)
  : List<Requirements.Result> =
  let roots = List.map PT.Hash hashes
  let closure = loadClosureFrom load Set.empty roots
  roots |> List.map (Requirements.forFunction callEffectsFor closure)

/// Whether a package fn is pure for a list op deciding to spread it (`RT.Purity`), over its
/// whole closure: impure if anything it can reach is a builtin `Interpreter.spreadRefuses`, pure
/// if nothing is and the analysis is complete, unknown otherwise. The same classifier the spread
/// chunk refuses by, so a prediction and the refusal under it cannot disagree.
///
/// Its fn parameters do not make it unknown (`forFunctionWith true`): the list op checks the
/// arguments it applies the fn to.
///
/// Answered against this host's builtins and memoised by hash for the life of the process. Not
/// stored with the item, for the reason at the top of this module: a host upgrade can change a
/// builtin, and a verdict hashed into the item would go stale.
let purity
  (load : Load)
  (builtins :
    System.Collections.Generic.Dictionary<RT.FQFnName.Builtin, RT.BuiltInFn>)
  (counts : RT.SpreadCounts)
  : RT.FQFnName.Package -> RT.Purity =
  let memo =
    System.Collections.Concurrent.ConcurrentDictionary<RT.FQFnName.Package, RT.Purity>()
  // Any non-empty set stands for "refused"; which effect it names is not the question here.
  let refused = Set.singleton LibExecution.Effects.Effect.Native
  let classify (name : string, version : int) =
    let key : RT.FQFnName.Builtin = { name = name; version = version }
    match Lookup.tryFindV key builtins with
    | ValueSome found ->
      Some(
        if LibExecution.Interpreter.spreadRefuses found then refused else Set.empty
      )
    | ValueNone -> None
  fun (RT.Hash h as hash) ->
    match memo.TryGetValue hash with
    | true, known -> known
    | false, _ ->
      let root = PT.Hash h
      let answer =
        try
          let closure = loadClosure load root
          let result = Requirements.forFunctionWith true classify closure root
          if not (Set.isEmpty result.requiredEffects) then RT.Purity.Impure
          elif result.complete then RT.Purity.Pure
          else RT.Purity.Unknown
        with _ ->
          counts.Add RT.SpreadCount.PredictionFailures
          RT.Purity.Unknown
      memo[hash] <- answer
      answer

/// One root's closure, analyzed: what an approval reviews.
type ClosureAnalysis =
  { root : PT.PackageFn.PackageFn; rootRequirements : Requirements.Result }

/// Analyze every member of a root's closure from one load. `None` when the
/// root itself does not exist.
let analyzeClosure
  (load : Load)
  (callEffectsFor : CallEffectsFor)
  (rootHash : string)
  : Option<ClosureAnalysis> =
  let root = PT.Hash rootHash
  let closure = loadClosure load root
  match Map.tryFind root closure with
  | None -> None
  | Some(rootFn, _) ->
    let rootRequirements = Requirements.forFunction callEffectsFor closure root
    Some { root = rootFn; rootRequirements = rootRequirements }


// ── upgrade contracts ─────────────────────────────────────────────────────────

[<RequireQualifiedAccess>]
type ContractComparison =
  /// Callable type and complete transitive
  /// permission requirements all match.
  | Match
  /// Differences that need review, including incomplete permission analysis.
  | Changed of List<P.ApprovalReviewReason>

let private signatureOf (fn : PT.PackageFn.PackageFn) =
  (fn.typeParams,
   fn.parameters |> NEList.toList |> List.map (fun p -> p.name, p.typ),
   fn.returnType)

let private permissionEffects (result : Requirements.Result) =
  LibExecution.Effects.permissionEffects result.requiredEffects

/// Compare the previously approved version (`oldHash`) with the new version.
/// Check their input and return types and permission requirements, including
/// those of their dependencies. Both analyses must be complete to report a match.
/// Each hash identifies fixed code, so the versions being compared cannot change.
let compareContracts
  (load : Load)
  (callEffectsFor : CallEffectsFor)
  (oldHash : string)
  (candidate : ClosureAnalysis)
  : ContractComparison =
  let oldRoot = PT.Hash oldHash
  let oldClosure = loadClosure load oldRoot
  match Map.tryFind oldRoot oldClosure with
  | None ->
    ContractComparison.Changed
      [ P.ApprovalReviewReason.ApprovedVersionUnavailable oldHash ]
  | Some(oldFn, _) ->
    let oldRequirements = Requirements.forFunction callEffectsFor oldClosure oldRoot
    let newRequirements = candidate.rootRequirements
    let differences =
      [ if signatureOf oldFn <> signatureOf candidate.root then
          P.ApprovalReviewReason.FunctionTypeChanged
        if not (oldRequirements.complete && newRequirements.complete) then
          P.ApprovalReviewReason.PermissionAnalysisIncomplete
        else
          let before = permissionEffects oldRequirements
          let after = permissionEffects newRequirements
          if before <> after then
            P.ApprovalReviewReason.RequiredPermissionsChanged(
              Set.toList before,
              Set.toList after
            ) ]
    if List.isEmpty differences then
      ContractComparison.Match
    else
      ContractComparison.Changed differences

/// What reviewing a candidate version found, before anything is stored.
[<RequireQualifiedAccess>]
type Review =
  /// The version may be approved: this is the entry policy to install
  /// together with its reviewed code identity.
  | Approvable of policies : List<string * P.Policy>
  /// The type or permissions changed, or analysis is incomplete.
  /// The caller must review these differences before anything is saved.
  | ContractChanged of List<P.ApprovalReviewReason>

/// Analyze `hash`, reject unacknowledged incomplete analysis, and compare it
/// with `previousApproval` when replacing an approval. Explicit rules grant
/// exactly what the user requested, even when narrower than inferred effects.
let reviewVersion
  (load : Load)
  (callEffectsFor : CallEffectsFor)
  (previousApproval : Option<string>)
  (hash : string)
  (explicitPolicy : Option<P.Policy>)
  (acknowledgeIncomplete : bool)
  (acknowledgeContractChange : bool)
  : Result<Review, string> =
  match analyzeClosure load callEffectsFor hash with
  | None -> Error $"cannot approve unknown package-function hash: {hash}"
  | Some candidate ->
    // Check completeness for the approved root, not each dependency. A
    // dependency may pass on a callback supplied by its caller; that is only
    // incomplete when the dependency itself is the root being approved.
    match candidate.rootRequirements.complete with
    | false when explicitPolicy.IsNone && not acknowledgeIncomplete ->
      Error
        "Effect analysis is incomplete. Supply explicit rules, or acknowledge an approval with no additional access."
    | _ ->
      let comparison =
        match previousApproval with
        | Some existing when existing <> hash ->
          compareContracts load callEffectsFor existing candidate
        | _ -> ContractComparison.Match
      match comparison with
      | ContractComparison.Changed differences when not acknowledgeContractChange ->
        Ok(Review.ContractChanged differences)
      | _ ->
        let rootPolicy =
          match explicitPolicy with
          | Some policy -> policy
          | None ->
            if candidate.rootRequirements.complete then
              P.Policy.allowEffects (permissionEffects candidate.rootRequirements)
            else
              P.Policy.denyAll
        let policies = [ hash, rootPolicy ]
        Ok(Review.Approvable policies)

/// What [approveVersionForName] did with a request that storage accepted.
[<RequireQualifiedAccess>]
type ApprovalOutcome =
  /// The requested version now has remembered access for this name.
  | Approved
  /// The approval was left where it was; see [Review.ContractChanged]. The caller shows these,
  /// obtains the review, and calls again with the acknowledgment.
  | ContractChanged of List<P.ApprovalReviewReason>

/// Check whether the saved version, rules, analysis, or rule origin would change.
/// Return that decision and the review reasons without saving anything.
let reviewVersionForName
  (paths : LibExecution.HostSecurity.ProtectedPaths)
  (load : Load)
  (callEffectsFor : CallEffectsFor)
  (accountID : Option<System.Guid>)
  (location : string)
  (expected : string)
  (hash : string)
  (explicitPolicy : Option<P.Policy>)
  (acknowledgeIncomplete : bool)
  (fingerprint : string)
  : Result<bool * List<P.ApprovalReviewReason>, string> =
  let snapshot = LibDB.PolicyStore.get paths
  if LibDB.PolicyStore.reviewToken snapshot <> expected then
    Error "Permissions changed during review. Review the approval again."
  else
    let current = Map.tryFind (accountID, location) snapshot.approvals
    let acknowledgeContractChange = false
    match
      reviewVersion
        load
        callEffectsFor
        (current |> Option.map _.hash)
        hash
        explicitPolicy
        acknowledgeIncomplete
        acknowledgeContractChange
    with
    | Error message -> Error message
    | Ok(Review.Approvable policies) ->
      let policy =
        policies
        |> List.tryPick (fun (h, policy) -> if h = hash then Some policy else None)
        |> Option.defaultValue P.Policy.denyAll
      let proposed : LibDB.PolicyStore.Approval =
        { hash = hash
          policy = policy
          fingerprint = fingerprint
          explicitRules = explicitPolicy.IsSome }
      let needsSave = current <> Some proposed
      Ok(needsSave, [])
    | Ok(Review.ContractChanged reasons) -> Ok(true, reasons)

/// Review a named immutable version and, if it passes, approve it for that name -- atomically.
/// Analysis and contract checks happen before storage installs the closure approval.
let approveVersionForName
  (paths : LibExecution.HostSecurity.ProtectedPaths)
  (load : Load)
  (callEffectsFor : CallEffectsFor)
  (accountID : Option<System.Guid>)
  (location : string)
  (expected : string)
  (hash : string)
  (explicitPolicy : Option<P.Policy>)
  (acknowledgeIncomplete : bool)
  (acknowledgeContractChange : bool)
  (fingerprint : string)
  : Result<ApprovalOutcome, string> =
  let snapshot = LibDB.PolicyStore.get paths
  if LibDB.PolicyStore.reviewToken snapshot <> expected then
    Error "Permissions changed during review. Review the approval again."
  else
    let current =
      Map.tryFind (accountID, location) snapshot.approvals |> Option.map _.hash
    match
      reviewVersion
        load
        callEffectsFor
        current
        hash
        explicitPolicy
        acknowledgeIncomplete
        acknowledgeContractChange
    with
    | Error message -> Error message
    | Ok(Review.ContractChanged differences) ->
      Ok(ApprovalOutcome.ContractChanged differences)
    | Ok(Review.Approvable policies) ->
      LibDB.PolicyStore.recordApproval
        paths
        accountID
        location
        expected
        { hash = hash
          policy =
            policies
            |> List.tryPick (fun (h, p) -> if h = hash then Some p else None)
            |> Option.defaultValue P.Policy.denyAll
          fingerprint = fingerprint
          explicitRules = explicitPolicy.IsSome }
      |> Result.map (fun () -> ApprovalOutcome.Approved)

/// Explain each effect by showing the calls that lead to it. `Raise` follows `Raises.path`.
/// This does not grant access; permission checks use the actual resource.
/// What the fns in `stopAt` reach is left out: each checks its calls at run time itself.
let explain
  (load : Load)
  (callEffectsFor : CallEffectsFor)
  (stopAt : Set<PT.Hash>)
  (hash : string)
  : Requirements.Result * List<LibExecution.Effects.Effect * List<string>> =
  let root = PT.Hash hash
  let closure = loadClosureFrom load stopAt [ root ]
  let labels = System.Collections.Generic.Dictionary<PT.Hash, string>()
  for KeyValue(_, (_, summary)) in closure do
    for site in summary.calls do
      match site.target, site.location with
      | Calls.CallTarget.Named(PT.FQFnName.Package hash), Some loc ->
        labels[hash] <- String.concat "." (loc.owner :: loc.modules @ [ loc.name ])
      | _ -> ()
  let name (PT.Hash h as hash) =
    match labels.TryGetValue hash with
    | true, name -> name
    | _ -> "function " + h.Substring(0, min 12 h.Length)
  let reasons =
    (match Map.tryFind root closure with
     | Some(_, calls) -> Requirements.effectPaths callEffectsFor closure calls
     | None -> Map.empty)
    |> Map.map (fun path ->
      path
      |> List.map (function
        | PT.FQFnName.Package hash -> name hash
        | PT.FQFnName.Builtin b -> "Builtin." + b.name
        | PT.FQFnName.TraitMethod _ -> "unresolved trait method"))
  let names = Raises.fnNames (Map.keys closure)
  let nameOf hash =
    Map.tryFind hash names |> Option.defaultWith (fun () -> name hash)
  let raisePath = Raises.path callEffectsFor nameOf closure root
  let reasons =
    match raisePath with
    | Some path -> Map.add LibExecution.Effects.Effect.Raise path reasons
    | None -> Map.remove LibExecution.Effects.Effect.Raise reasons
  Requirements.forFunction callEffectsFor closure root, Map.toList reasons
