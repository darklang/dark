/// Static function references in ProgramTypes source expressions.
module LibExecution.CallGraph

open Prelude

module PT = LibExecution.ProgramTypes
module Ast = LibExecution.ProgramTypesAst

/// Integer facts retained by call discovery, without retaining source syntax.
[<RequireQualifiedAccess>]
type Argument =
  | Unknown
  | Int64 of int64
  | Parameter of int
  | CallResult of int
  | Alternatives of List<Argument>

/// A statically resolved function or a recursive reference to this function.
[<RequireQualifiedAccess>]
type CallTarget =
  | Named of PT.FQFnName.FQFnName
  | Self

/// A call or callable reference. CallResult indices refer to earlier sites in
/// this function's summary. Deferred code is included conservatively.
type CallSite =
  { target : CallTarget
    location : Option<PT.ItemLocation>
    arguments : List<Argument> }

type Analysis =
  {
    calls : List<CallSite>
    returnValue : Argument
    /// True when every call and value can be resolved statically, apart from `callsValues`.
    complete : bool
    /// True when this calls a fn value it can't name: a record field, a call's result, a
    /// partial application. What runs there is code some walk made into a value, so a walk that
    /// sees every way in (`Requirements.forClosedExpression`) has already counted it; any other
    /// walk can't tell, and is incomplete.
    callsValues : bool
    /// True when this function passes one of its function parameters to code
    /// that may call it, so the caller must supply the missing permissions.
    escapesOwnCallback : bool
    /// True when a trait call or operator here runs whatever implementation this
    /// function's caller recorded for one of its type params (`FromTypeParam`).
    /// Like a callback, that is the caller's to supply.
    defersToTypeParam : bool
    /// Package fns referenced with no bound implementations recorded. Entering a
    /// fn that `defersToTypeParam` this way leaves the deferred call to be
    /// resolved from the store at run time.
    calledWithoutBounds : Set<PT.FQFnName.Package>
  }

  /// Dependency loading, completeness and effects share these call sites.
  member this.names =
    this.calls
    |> List.choose (fun call ->
      match call.target with
      | CallTarget.Named name -> Some name
      | CallTarget.Self -> None)

/// Bump whenever completeness or reachability semantics change. Approval
/// fingerprints include this so an analyzer fix cannot silently bless an old,
/// narrower review.
/// Version 3 traverses dictionary keys; skipping them hid calls from analysis.
/// Version 4 follows the implementation an operator or trait call resolved to;
/// operators were analyzed as their operands alone.
/// Version 5 follows a reference to a package value whose stored value holds
/// only data; every value reference was incomplete before.
/// Version 6 specializes open effects using call-site argument summaries.
/// Version 7 follows the fn's own callback called by name inside a lambda, and
/// a call of a lambda bound to a local name (a nested fn, recursive or not);
/// both were incomplete before.
/// Version 8 follows a reference to a package value through the value's body
/// rather than its stored result, which a value has only once it is read.
/// Version 9 treats a reference to a secret as complete: it is a handle, not code.
/// Version 10 treats a reference to a builtin value as complete: it is a constant the runtime
/// holds (`Bytes.empty`, `SCM.Branch.mainBranchId`), data with no code in it.
let analysisVersion = 10

module private Analysis =
  let empty : Analysis =
    { calls = []
      returnValue = Argument.Unknown
      complete = true
      callsValues = false
      escapesOwnCallback = false
      defersToTypeParam = false
      calledWithoutBounds = Set.empty }

  let unresolved : Analysis = { empty with complete = false }

  let valueCall : Analysis = { empty with callsValues = true }

  /// Knowable from the call site, but not from here.
  let callbackEscape : Analysis = { empty with escapesOwnCallback = true }

  /// Decided by the caller's type argument, as a callback is by its argument.
  let typeParamDeferral : Analysis = { empty with defersToTypeParam = true }

  let combine (left : Analysis) (right : Analysis) : Analysis =
    { calls = List.append left.calls right.calls
      returnValue = Argument.Unknown
      complete = left.complete && right.complete
      callsValues = left.callsValues || right.callsValues
      escapesOwnCallback = left.escapesOwnCallback || right.escapesOwnCallback
      defersToTypeParam = left.defersToTypeParam || right.defersToTypeParam
      calledWithoutBounds =
        Set.union left.calledWithoutBounds right.calledWithoutBounds }

  /// Combined from the right, so each item's calls are copied once.
  let collect (f : 'a -> Analysis) (items : List<'a>) : Analysis =
    List.foldBack combine (List.map f items) empty

/// A package fn entered with `bounds` recorded for its type params.
let private packageRef
  (fn : PT.FQFnName.Package)
  (bounds : List<PT.FQFnName.BoundImpl>)
  (location : Option<PT.ItemLocation>)
  : Analysis =
  { Analysis.empty with
      calls =
        [ { target = CallTarget.Named(PT.FQFnName.Package fn)
            location = location
            arguments = [] } ]
      calledWithoutBounds =
        if List.isEmpty bounds then Set.singleton fn else Set.empty }

/// The implementation a trait call or operator runs, in the three states the
/// save can record. The runtime treats them the same way (`recordedImpl`).
let private implChoice (choice : PT.FQFnName.ImplChoice) : Analysis =
  match choice with
  // Runs directly, so it is an ordinary call. Nothing records bounds for it.
  | PT.FQFnName.Chosen r -> packageRef r.name [] r.location
  // The caller decides, as it does for a callback parameter.
  | PT.FQFnName.FromTypeParam _ -> Analysis.typeParamDeferral
  // Resolved from the store at run time, by the operand's type.
  | PT.FQFnName.Unknown -> Analysis.unresolved

/// A resolved fn name with the bound implementations its call site recorded,
/// or an explicit incomplete marker.
let private nameRef
  (nr : PT.NameResolution<PT.FQFnName.FQFnName>)
  (bounds : List<PT.FQFnName.BoundImpl>)
  : Analysis =
  let own =
    match nr.resolved with
    | Ok { name = PT.FQFnName.Package fn; location = location } ->
      packageRef fn bounds location
    | Ok { name = PT.FQFnName.TraitMethod tm } -> implChoice tm.implFn
    | Ok { name = PT.FQFnName.Builtin _ as builtin } ->
      { Analysis.empty with
          calls =
            [ { target = CallTarget.Named builtin; location = None; arguments = [] } ] }
    | Error _ -> Analysis.unresolved
  Analysis.combine
    own
    (Analysis.collect (fun (b : PT.FQFnName.BoundImpl) -> implChoice b.choice) bounds)

/// What an operator calls, mirroring `ProgramTypesToRuntimeTypes.InfixFnName.toRT`:
/// the trait method's recorded implementation for a trait operator, the builtin
/// for the rest. `&&` and `||` are instructions, not calls.
let private infixRef
  (infix : PT.Infix)
  (implFn : PT.FQFnName.ImplChoice)
  : Analysis =
  match infix with
  | PT.BinOp _ -> Analysis.empty
  | PT.InfixFnCall name ->
    match NumericTraits.ofInfix name with
    | Some _ -> implChoice implFn
    | None ->
      { Analysis.empty with
          calls =
            [ { target =
                  CallTarget.Named(
                    PT.FQFnName.Builtin
                      { name = PT.InfixFnName.toBuiltinName name; version = 0 }
                  )
                location = None
                arguments = [] } ] }

/// Find function-typed parameters by their `EArg` positions. A callback can be
/// passed to another function without appearing as a direct call here.
let callbackParams (fn : PT.PackageFn.PackageFn) : Set<int> =
  fn.parameters
  |> NEList.toList
  |> List.indexed
  |> List.choose (fun (index, (p : PT.PackageFn.Parameter)) ->
    match p.typ with
    | PT.TFn _ -> Some index
    | _ -> None)
  |> Set.ofList

/// The names a match pattern binds.
let rec private matchSymbols (pattern : PT.MatchPattern) : Set<string> =
  match pattern with
  | PT.MPVariable(_, name) -> Set.singleton name
  | PT.MPAs(_, inner, name) -> Set.add name (matchSymbols inner)
  | PT.MPList(_, items) -> items |> List.map matchSymbols |> Set.unionMany
  | PT.MPListCons(_, head, tail) -> Set.union (matchSymbols head) (matchSymbols tail)
  | PT.MPTuple(_, first, second, rest) ->
    first :: second :: rest |> List.map matchSymbols |> Set.unionMany
  | PT.MPEnum(_, _, fields) -> fields |> List.map matchSymbols |> Set.unionMany
  | PT.MPOr(_, patterns) ->
    patterns |> NEList.toList |> List.map matchSymbols |> Set.unionMany
  | PT.MPRecord(_, fields) ->
    fields |> List.map (snd >> matchSymbols) |> Set.unionMany
  | _ -> Set.empty

/// Discover calls, completeness and symbolic integer arguments in one AST pass.
/// All branches and deferred bodies contribute calls. Other syntax defaults to
/// visiting every child and producing an unknown value.
let private analyzeWith
  (callbacks : Set<int>)
  (followedValues : Set<PT.FQValueName.Package>)
  (parameters : Map<string, Argument>)
  (expr : PT.Expr)
  : Analysis =
  let sites = ResizeArray<CallSite>()
  let mutable metadata = Analysis.empty
  let note analysis =
    metadata <- Analysis.combine metadata { analysis with calls = [] }
  let emit (analysis : Analysis) arguments =
    note analysis
    let index = sites.Count
    analysis.calls
    |> List.iteri (fun i site ->
      sites.Add { site with arguments = if i = 0 then arguments else [] })
    if sites.Count = index then Argument.Unknown else Argument.CallResult index
  let named (nr : PT.NameResolution<PT.FQFnName.FQFnName>) bounds arguments =
    let hasTarget =
      match nr.resolved with
      | Ok { name = PT.FQFnName.Package _ | PT.FQFnName.Builtin _ } -> true
      | Ok { name = PT.FQFnName.TraitMethod { implFn = PT.FQFnName.Chosen _ } } ->
        true
      | _ -> false
    let value = emit (nameRef nr bounds) (if hasTarget then arguments else [])
    if hasTarget then value else Argument.Unknown
  let self arguments =
    emit
      { Analysis.empty with
          calls = [ { target = CallTarget.Self; location = None; arguments = [] } ] }
      arguments
  let argument value =
    match value with
    | Argument.Parameter i when Set.contains i callbacks ->
      note Analysis.callbackEscape
    | _ -> ()
    value
  let isCallback value =
    match value with
    | Some(Argument.Parameter i) -> Set.contains i callbacks
    | _ -> false
  // `locals` are the names bound to a lambda literal: its body is walked where it is bound, so
  // calling it by name adds nothing unknown
  let rec walk env locals argsInScope expr =
    let visit = walk env locals argsInScope
    match expr with
    | PT.EInt64(_, n)
    | PT.EInt64Suffixed(_, n) -> Argument.Int64 n
    // A bare number the save gave a smaller type is the same number.
    | PT.EInt8(_, n) -> Argument.Int64(int64 n)
    | PT.EUInt8(_, n) -> Argument.Int64(int64 n)
    | PT.EInt16(_, n) -> Argument.Int64(int64 n)
    | PT.EUInt16(_, n) -> Argument.Int64(int64 n)
    | PT.EInt32(_, n) -> Argument.Int64(int64 n)
    | PT.EUInt32(_, n) -> Argument.Int64(int64 n)
    | PT.EArg(_, i) ->
      if argsInScope then argument (Argument.Parameter i) else Argument.Unknown
    | PT.EVariable(_, name) ->
      Map.tryFind name env |> Option.defaultValue Argument.Unknown |> argument
    | PT.ELet(_, pattern, _, value, next) ->
      let bound = PT.LetPattern.symbolsUsed pattern
      let named =
        match pattern, value with
        | PT.LPVariable(_, name), PT.ELambda _ -> Some name
        | _ -> None
      // like the compiler: the lambda calls itself by the name unless the name was bound before
      let recursive =
        named |> Option.filter (fun name -> not (Map.containsKey name env))
      let value =
        match recursive with
        | Some name -> walk env (Set.add name locals) argsInScope value
        | None -> visit value
      let env =
        bound |> Set.fold (fun env name -> Map.add name Argument.Unknown env) env
      let env =
        match pattern with
        | PT.LPVariable(_, name) -> Map.add name value env
        | _ -> env
      let locals =
        match named with
        | Some name -> Set.add name locals
        | None -> Set.difference locals bound
      walk env locals argsInScope next
    | PT.EStatement(_, first, next) ->
      visit first |> ignore<Argument>
      visit next
    | PT.EIf(_, condition, yes, no) ->
      visit condition |> ignore<Argument>
      let yes = visit yes
      let no = no |> Option.map visit |> Option.defaultValue Argument.Unknown
      Argument.Alternatives [ yes; no ]
    | PT.EMatch(_, target, cases) ->
      visit target |> ignore<Argument>
      cases
      |> List.map (fun c ->
        // A pattern must not inherit facts from a shadowed local binding.
        let bound = matchSymbols c.pat
        let env =
          bound |> Set.fold (fun env name -> Map.add name Argument.Unknown env) env
        let visitCase = walk env (Set.difference locals bound) argsInScope
        c.whenCondition |> Option.iter (fun e -> visitCase e |> ignore<Argument>)
        visitCase c.rhs)
      |> Argument.Alternatives
    | PT.EApply(_, PT.EFnName(_, nr, bounds, _), _, arguments) ->
      let values = arguments |> NEList.toList |> List.map visit
      named nr bounds values
    | PT.EApply(_, PT.ESelf _, _, arguments) ->
      arguments |> NEList.toList |> List.map visit |> self
    | PT.EApply(_, fnExpr, _, arguments) ->
      match fnExpr with
      | PT.ELambda _ -> ()
      | PT.EArg(_, i) when argsInScope && Set.contains i callbacks -> ()
      // a lambda names the callback instead of using `EArg`; it is still the caller's
      | PT.EVariable(_, name) when
        isCallback (Map.tryFind name env) || Set.contains name locals
        ->
        ()
      | _ -> note Analysis.valueCall
      visit fnExpr |> ignore<Argument>
      arguments |> NEList.toList |> List.iter (fun e -> visit e |> ignore<Argument>)
      Argument.Unknown
    | PT.EFnName(_, nr, bounds, _) ->
      named nr bounds [] |> ignore<Argument>
      Argument.Unknown
    | PT.ESelf _ ->
      self [] |> ignore<Argument>
      Argument.Unknown
    | PT.EInfix(_, infix, lhs, rhs, impl) ->
      let values = [ visit lhs; visit rhs ]
      emit (infixRef infix impl) values |> ignore<Argument>
      Argument.Unknown
    | PT.ELambda(_, patterns, body) -> lambda env locals patterns body
    | PT.EPipe(_, lhs, parts) ->
      parts
      |> List.fold
        (fun value part ->
          match part with
          | PT.EPipeFnCall(_, nr, _, rest, bounds) ->
            let values = value :: List.map visit rest
            named nr bounds values
          | PT.EPipeInfix(_, infix, rhs, impl) ->
            let values = [ value; visit rhs ]
            emit (infixRef infix impl) values |> ignore<Argument>
            Argument.Unknown
          | PT.EPipeLambda(_, patterns, body) -> lambda env locals patterns body
          | PT.EPipeVariable(_, name, arguments) ->
            if
              not (isCallback (Map.tryFind name env) || Set.contains name locals)
            then
              note Analysis.valueCall
            arguments |> List.iter (fun e -> visit e |> ignore<Argument>)
            Argument.Unknown
          | PT.EPipeEnum(_, _, _, fields) ->
            fields |> List.iter (fun e -> visit e |> ignore<Argument>)
            Argument.Unknown)
        (visit lhs)
    | PT.EValue(_, { resolved = Ok { name = PT.FQValueName.Package value } }) when
      Set.contains value followedValues
      ->
      Argument.Unknown
    | PT.EValue(_, { resolved = Ok { name = PT.FQValueName.Secret _ } })
    | PT.EValue(_, { resolved = Ok { name = PT.FQValueName.Builtin _ } }) ->
      Argument.Unknown
    | PT.EValue _ ->
      // A value the caller does not follow could hand back any code.
      note Analysis.unresolved
      Argument.Unknown
    | _ ->
      Ast.subExprs expr |> List.iter (fun e -> visit e |> ignore<Argument>)
      Argument.Unknown
  and lambda env locals patterns body =
    let bound =
      patterns
      |> NEList.toList
      |> List.map PT.LetPattern.symbolsUsed
      |> Set.unionMany
    let env =
      bound |> Set.fold (fun env name -> Map.add name Argument.Unknown env) env
    walk env (Set.difference locals bound) false body |> ignore<Argument>
    Argument.Unknown
  let returned = walk parameters Set.empty true expr
  { metadata with calls = List.ofSeq sites; returnValue = returned }

/// Calls in an expression, with unknown free variables. The caller supplies
/// the package values it follows; a reference to any other stays incomplete.
let analyze
  (callbacks : Set<int>)
  (followedValues : Set<PT.FQValueName.Package>)
  (expr : PT.Expr)
  : Analysis =
  analyzeWith callbacks followedValues Map.empty expr


/// <param own> with the calls of the package value bodies it reaches added, as
/// `PackagePermissions` follows a value reference: what the value hands back can call
/// anything its body names.
let withValues (own : Analysis) (values : List<Analysis>) : Analysis =
  { Analysis.combine own (Analysis.collect (fun a -> a) values) with
      returnValue = own.returnValue }


/// Every package value an expression references, so the caller can ask the
/// store which of them hold only data before analyzing.
let rec valueRefs (expr : PT.Expr) : Set<PT.FQValueName.Package> =
  let own =
    match expr with
    | PT.EValue(_, { resolved = Ok { name = PT.FQValueName.Package value } }) ->
      Set.singleton value
    | _ -> Set.empty
  Ast.subExprs expr |> List.map valueRefs |> Set.unionMany |> Set.union own


/// Analyze a package function with its function-typed parameters marked as
/// caller-supplied callbacks, following references to `followedValues`.
let analyzeFn
  (followedValues : Set<PT.FQValueName.Package>)
  (fn : PT.PackageFn.PackageFn)
  : Analysis =
  let parameters =
    fn.parameters
    |> NEList.toList
    |> List.mapi (fun i p -> p.name, Argument.Parameter i)
    |> Map.ofList
  analyzeWith (callbackParams fn) followedValues parameters fn.body


/// Conservative permission requirements of a package function: the union of
/// the call effects of every builtin statically reachable from it, specialized
/// where arguments are known. Lambda bodies are included, since returned code
/// may run later. Missing package
/// functions, dynamic calls, and unclassified builtins make the result
/// incomplete; an incomplete result must never be approved or treated as
/// effect-free.
///
/// The root letting one of its own function-typed parameters escape also makes
/// it incomplete: what runs there is the caller's to decide. A *dependency*
/// doing so does not, because the root either handed it something concrete,
/// already accounted for here, or forwarded its own parameter, which raises
/// the flag on the root itself.
///
/// A trait call deferred to a type param (`FromTypeParam`) is the same, with
/// one difference: a callback is always an argument, so the caller always
/// supplies one, but a bound implementation is only supplied when the call site
/// recorded it. A dependency that defers, entered from a call site that
/// recorded nothing, is resolved from the store at run time: incomplete.
module Requirements =
  module E = LibExecution.Effects

  type Result = { requiredEffects : Set<E.Effect>; complete : bool }

  /// How far a walk of the package functions has got.
  type private Walk = { visited : Set<PT.FQFnName.Package>; complete : bool }

  /// The loaded, immutable dependency closure of one root: every package fn
  /// statically reachable from it (the root included) that could be loaded,
  /// with its body's call analysis computed once at load. A member missing
  /// from it is one that could not be loaded.
  type Closure = Map<PT.FQFnName.Package, PT.PackageFn.PackageFn * Analysis>

  /// A small set of possible Int64s; None means any value. Joining an unknown
  /// branch or exceeding the bound always widens, never drops possibilities.
  type private Numbers = Option<Set<int64>>

  let private joinNumbers (a : Numbers) (b : Numbers) : Numbers =
    match a, b with
    | Some a, Some b ->
      let joined = Set.union a b
      if Set.count joined <= 16 then Some joined else None
    | _ -> None

  /// Effects and their paths from call-site summaries, without reading ASTs
  /// or executing user code. Recursive contexts and integer facts are bounded
  /// and widen to unknown arguments. Deferred code is already in the summary.
  let effectPaths
    (callEffectsFor : string * int -> Option<Set<E.Effect>>)
    (closure : Closure)
    (body : Analysis)
    : Map<E.Effect, List<PT.FQFnName.FQFnName>> =
    let mutable paths = Map.empty
    let memo =
      System.Collections.Generic.Dictionary<PT.Hash * List<Numbers>, Numbers>()
    let contexts = System.Collections.Generic.Dictionary<PT.Hash, int>()
    // paths are built innermost-first, and reversed only when one is kept
    let add reversedPath effects =
      for effect in effects do
        if not (Map.containsKey effect paths) then
          paths <- Map.add effect (List.rev reversedPath) paths
    let classify (builtin : PT.FQFnName.Builtin) values =
      let declared =
        callEffectsFor (builtin.name, builtin.version)
        |> Option.defaultValue Set.empty
      match builtin.name, builtin.version, List.tryItem 1 values with
      | "syscallOpen", 0, Some(Some flags) when
        flags
        |> Set.forall (fun f ->
          f >= int64 System.Int32.MinValue && f <= int64 System.Int32.MaxValue)
        ->
        let access = flags |> Set.toList |> List.map (int >> HostPosix.openAccess)
        declared
        |> (fun effects ->
          if List.exists fst access then
            effects
          else
            Set.remove E.Effect.FileRead effects)
        |> (fun effects ->
          if List.exists snd access then
            effects
          else
            Set.remove E.Effect.FileWrite effects)
      | _ -> declared
    let rec call path name values : Numbers =
      let path = name :: path
      match name with
      | PT.FQFnName.Builtin builtin ->
        add path (classify builtin values)
        None
      | PT.FQFnName.Package hash ->
        match Map.tryFind hash closure with
        | None -> None
        | Some(fn, summary) ->
          let count =
            match contexts.TryGetValue hash with
            | true, count -> count
            | false, _ -> 0
          let values =
            fn.parameters
            |> NEList.toList
            |> List.mapi (fun i _ ->
              if count >= 16 then
                None
              else
                List.tryItem i values |> Option.defaultValue None)
          let key = hash, values
          match memo.TryGetValue key with
          | true, result -> result
          | false, _ ->
            // Recursive return values start unknown. The ongoing summary walk
            // still collects their effects, including changed argument contexts.
            memo[key] <- None
            contexts[hash] <- count + 1
            let result = summarize path (Some hash) values summary
            memo[key] <- result
            result
      | PT.FQFnName.TraitMethod _ -> None
    and summarize path self args (summary : Analysis) : Numbers =
      let results = ResizeArray<Numbers>()
      // Aliases share symbolic values. Preserve that sharing instead of
      // expanding repeated choices exponentially; call results only refer back.
      let known =
        System.Collections.Generic.Dictionary<Argument, Numbers>(
          HashIdentity.Reference
        )
      let rec facts source =
        match known.TryGetValue source with
        | true, value -> value
        | false, _ ->
          let value =
            match source with
            | Argument.Unknown -> None
            | Argument.Int64 n -> Some(Set.singleton n)
            | Argument.Parameter i -> List.tryItem i args |> Option.defaultValue None
            | Argument.CallResult i ->
              if i >= 0 && i < results.Count then results[i] else None
            | Argument.Alternatives choices ->
              choices |> List.map facts |> List.fold joinNumbers (Some Set.empty)
          known[source] <- value
          value
      for site in summary.calls do
        let values = site.arguments |> List.map facts
        let result =
          match site.target with
          | CallTarget.Named name -> call path name values
          | CallTarget.Self ->
            self
            |> Option.bind (fun hash -> call path (PT.FQFnName.Package hash) values)
        results.Add result
      facts summary.returnValue
    summarize [] None [] body |> ignore<Numbers>
    paths

  /// The requirements of a body, walking the package functions it references.
  /// An incomplete walk must never be treated as effect-free.
  ///
  /// With `callbacksSupplied`, the body passing one of its own fn parameters on does not make it
  /// incomplete: the caller has already accounted for the callables it hands it. A list op
  /// deciding whether to spread does this, since it checks the arguments it applies the root to.
  /// A bound implementation the caller owes is still incomplete.
  ///
  /// With `closedWorld`, a call through a fn value (`callsValues`) does not make it incomplete
  /// either: see `forClosedExpression`.
  let private requirements
    (closedWorld : bool)
    (callbacksSupplied : bool)
    // Keyed by full builtin identity (name, version): two versions of a builtin
    // can carry different effects, and collapsing them by name alone would let a
    // requirement display or upgrade comparison use the wrong effect set.
    (callEffectsFor : string * int -> Option<Set<E.Effect>>)
    (closure : Closure)
    (body : Analysis)
    : Result =
    let incomplete (w : Walk) : Walk = { w with complete = false }

    let rec visit (w : Walk) (name : PT.FQFnName.Package) : Walk =
      if Set.contains name w.visited then
        w
      else
        let w = { w with visited = Set.add name w.visited }
        match Map.tryFind name closure with
        | None -> incomplete w
        | Some(_, calls) -> visitCalls w calls

    and visitCalls (w : Walk) (calls : Analysis) : Walk =
      // `calls.escapesOwnCallback` is deliberately not consulted here; see the
      // note on the field and on this module. Only the body's own is checked.
      let w =
        if calls.complete && (closedWorld || not calls.callsValues) then
          w
        else
          incomplete w
      calls.names
      |> List.fold
        (fun w called ->
          match called with
          | PT.FQFnName.Package package when
            Set.contains package calls.calledWithoutBounds
            && (match Map.tryFind package closure with
                | Some(_, callee) -> callee.defersToTypeParam
                | None -> false)
            ->
            visit (incomplete w) package
          | PT.FQFnName.Builtin builtin ->
            match callEffectsFor (builtin.name, builtin.version) with
            | Some _ -> w
            | None -> incomplete w
          | PT.FQFnName.Package package -> visit w package
          // `analyze` replaces a trait call with the implementation it
          // resolved to, so none reach here. Conservative if one does.
          | PT.FQFnName.TraitMethod _ -> incomplete w)
        w

    let walked = visitCalls { visited = Set.empty; complete = true } body

    // The body must account for callbacks and bound implementations supplied
    // by its caller.
    let owesCaller =
      (body.escapesOwnCallback && not callbacksSupplied) || body.defersToTypeParam

    { requiredEffects =
        effectPaths callEffectsFor closure body |> Map.keys |> Set.ofList
      complete = walked.complete && not owesCaller }

  /// See `requirements`.
  let forExpressionWith
    (callbacksSupplied : bool)
    (callEffectsFor : string * int -> Option<Set<E.Effect>>)
    (closure : Closure)
    (body : Analysis)
    : Result =
    requirements false callbacksSupplied callEffectsFor closure body

  /// The requirements of a body that takes nothing in, such as a test: every fn value it can
  /// call was made by code this walk visits (a lambda, a fn named as a value, a partial
  /// application of one), whose calls are already counted, so calling one through a field or a
  /// call's result adds nothing unknown. That holds only if <param callEffectsFor> answers
  /// `None` for any builtin that hands back or runs code it picks itself.
  let forClosedExpression
    (callEffectsFor : string * int -> Option<Set<E.Effect>>)
    (closure : Closure)
    (body : Analysis)
    : Result =
    requirements true false callEffectsFor closure body

  /// `forExpressionWith`, for a body whose callbacks nobody has accounted for.
  let forExpression
    (callEffectsFor : string * int -> Option<Set<E.Effect>>)
    (closure : Closure)
    (body : Analysis)
    : Result =
    forExpressionWith false callEffectsFor closure body

  /// `forFunction`, for a caller that has already accounted for the callables it hands the root;
  /// see `forExpressionWith`.
  let forFunctionWith
    (callbacksSupplied : bool)
    (callEffectsFor : string * int -> Option<Set<E.Effect>>)
    (closure : Closure)
    (root : PT.FQFnName.Package)
    : Result =
    let body =
      match Map.tryFind root closure with
      | Some(_, calls) -> calls
      | None -> Analysis.unresolved
    forExpressionWith callbacksSupplied callEffectsFor closure body

  /// The requirements of `root`, walking `closure`. Because everything reachable
  /// from a member of a closure is reachable from its root, one loaded closure
  /// serves every member's analysis. Argument contexts belong to each walk.
  let forFunction
    (callEffectsFor : string * int -> Option<Set<E.Effect>>)
    (closure : Closure)
    (root : PT.FQFnName.Package)
    : Result =
    forFunctionWith false callEffectsFor closure root
