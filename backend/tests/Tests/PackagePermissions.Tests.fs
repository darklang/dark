/// Static requirements analysis and the review that approves a version:
/// completeness, contracts, explicit rules.
module Tests.PackagePermissions

open Expecto
open Prelude
open TestUtils.PTShortcuts

module Effect = LibExecution.Effects
module Permission = LibExecution.Permissions
module Requirements = LibExecution.CallGraph.Requirements
module PT = LibExecution.ProgramTypes
module PackagePermissions = LibDB.PackagePermissions
module RT = LibExecution.RuntimeTypes

let private only (item : 'a) : Permission.Scope<'a> = Permission.Scope.Only item

/// A `Unit -> BigInt` package fn with the given body.
let unitFn (hash : string) (body : PT.Expr) : PT.PackageFn.PackageFn =
  { hash = PT.Hash hash
    body = body
    typeParams = []
    parameters = NEList.singleton { name = "unit"; typ = PT.TUnit; description = "" }
    returnType = PT.TBigInt
    description = ""
    bounds = [] }

/// A `List<BigInt> -> (BigInt -> BigInt) -> List<BigInt>` fn: the shape that hands its own
/// callback parameter to something else.
let private higherOrderFn (hash : string) (body : PT.Expr) : PT.PackageFn.PackageFn =
  { hash = PT.Hash hash
    body = body
    typeParams = []
    parameters =
      NEList.ofList
        { name = "xs"; typ = PT.TList PT.TBigInt; description = "" }
        [ { name = "f"
            typ = PT.TFn(NEList.singleton PT.TBigInt, PT.TBigInt)
            description = "" } ]
    returnType = PT.TList PT.TBigInt
    description = ""
    bounds = [] }

/// A closure of in-memory fns, each body analyzed once, as
/// `PackagePermissions.loadClosure` produces.
let private closureOf (fns : List<PT.PackageFn.PackageFn>) =
  fns
  |> List.map (fun fn ->
    fn.hash, (fn, LibExecution.CallGraph.analyzeFn Set.empty fn))
  |> Map.ofList

/// Builtin effects for the review tests: `syscallGettimeofday` is clock-only and
/// `fileRead` reads files; anything else is unknown (incomplete).
let private testEffects : PackagePermissions.CallEffectsFor =
  fun (name, _version) ->
    match name with
    | "syscallGettimeofday" -> Some(Set.singleton Effect.Effect.Clock)
    | "fileRead" -> Some(Set.singleton Effect.Effect.FileRead)
    // `listMap` is classified and has no host effects. `None` would mean that
    // the builtin is unclassified and make the test incomplete for the wrong
    // reason.
    | "listMap" -> Some Set.empty
    | _ -> None

let callBuiltin (name : string) : PT.Expr =
  eApply (eBuiltinFn name 0) [] [ eUnit () ]

/// The review tests share one package universe: `v1` is the approved version,
/// `v2` an identical-contract re-release, `wider` adds a file read, and
/// `dynamic` applies a callback the static walk cannot follow.
let private reviewUniverse =
  [ unitFn "v1" (callBuiltin "syscallGettimeofday")
    unitFn "v2" (eLet (lpUnit ()) (eUnit ()) (callBuiltin "syscallGettimeofday"))
    unitFn
      "wider"
      (eStatement (callBuiltin "fileRead") (callBuiltin "syscallGettimeofday"))
    unitFn "dynamic" (eApply (eVar "callback") [] [ eUnit () ])
    // A root with a dependency: reads a file itself and calls `v1` for the clock.
    unitFn
      "caller"
      (eStatement (callBuiltin "fileRead") (eApply (ePackageFn "v1") [] [ eUnit () ]))
    // `Stdlib.List.map`'s shape: hands its own callback to a builtin, so on its
    // own it can say nothing about what runs there.
    higherOrderFn "map-like" (eApply (eBuiltinFn "listMap" 0) [] [ eArg 0; eArg 1 ])
    // A root that uses it, supplying the callback itself.
    unitFn
      "uses-map-like"
      (eApply
        (ePackageFn "map-like")
        []
        [ eArg 0
          eLambda (gid ()) [ lpVar "x" ] (callBuiltin "syscallGettimeofday") ]) ]
  |> List.map (fun fn -> fn.hash, fn)
  |> Map.ofList

let private loadFromUniverse : PackagePermissions.Load =
  { fn = (fun hash -> Map.tryFind hash reviewUniverse); value = (fun _ -> None) }

let reviewUnder
  explicitPolicy
  previousApproval
  hash
  acknowledgeIncomplete
  acknowledgeChange
  =
  PackagePermissions.reviewVersion
    loadFromUniverse
    testEffects
    previousApproval
    hash
    explicitPolicy
    acknowledgeIncomplete
    acknowledgeChange

let review previousApproval hash acknowledgeIncomplete acknowledgeChange =
  reviewUnder None previousApproval hash acknowledgeIncomplete acknowledgeChange

/// `file read /data` plus the clock: the consumer's own resource rules.
let private consumerRules : Permission.Policy =
  Permission.Policy.create
    [ Permission.Rule.File(Permission.AccessKind.Read, Permission.Scope.Only "/data")
      Permission.Rule.Effect Effect.Effect.Clock ]
    []

let missingCodeIsIncomplete =
  test "missing package code makes permission analysis incomplete" {
    let result =
      Requirements.forFunction (fun _ -> None) Map.empty (PT.Hash "missing")

    Expect.isFalse result.complete "analysis reports incompleteness"
    Expect.isTrue
      (Set.isEmpty result.requiredEffects)
      "the effect set contains only behavior that was actually identified"
  }

let deferredCodeRequirementsAreIncluded =
  test "permission requirements include effects in a returned lambda" {
    let root = PT.Hash "returns-clock-callback"
    let fn =
      { unitFn
          "returns-clock-callback"
          (eLambda (gid ()) [ lpVar "unit" ] (callBuiltin "syscallGettimeofday")) with
          returnType = PT.TFn(NEList.singleton PT.TUnit, PT.TBigInt) }
    let result = Requirements.forFunction testEffects (closureOf [ fn ]) root
    Expect.isTrue result.complete "the closed call graph is complete"
    Expect.equal
      result.requiredEffects
      (Set.singleton Effect.Effect.Clock)
      "deferred callback effects are part of the approval requirements"
  }

let packageValuesMakeAnalysisIncomplete =
  test "package values are conservative until their stored bodies are analyzed" {
    let root = PT.Hash "returns-package-value"
    let fn = unitFn "returns-package-value" (ePackageValue "stored-callback")
    let result = Requirements.forFunction testEffects (closureOf [ fn ]) root
    Expect.isFalse
      result.complete
      "an opaque package value may carry executable code"
    Expect.isEmpty
      result.requiredEffects
      "unknown effects are not invented, but the result is not effect-free"
  }

/// A reference to a package value is followed through the value's body, never
/// its result: what the value hands back can call anything the body names. These
/// go through `loadClosure`, so they cover the store read as well as the rule.
module ValueReferences =
  let private str (text : string) : PT.Expr = eStr [ PT.StringText text ]

  let private values : Map<PT.Hash, PT.Expr> =
    Map.ofList
      [ PT.Hash "colors", eList [ str "\u001b[0m"; str "\u001b[31m" ]
        PT.Hash "computed",
        eApply
          (eBuiltinFn "listMap" 0)
          []
          [ eList []; eLambda (gid ()) [ lpVar "x" ] (eVar "x") ]
        PT.Hash "handler", eLambda (gid ()) [ lpVar "x" ] (callBuiltin "fileRead")
        PT.Hash "nested-handler", eList [ str "a"; ePackageValue "handler" ]
        PT.Hash "unknown-call", callBuiltin "notClassified" ]

  /// The requirements of a fn whose body reads one package value. A hash not
  /// in `values` reads as missing.
  let private readingValue (valueHash : string) : Requirements.Result =
    let root = unitFn "reads-value" (ePackageValue valueHash)
    let load : PackagePermissions.Load =
      { fn = fun h -> (if h = root.hash then Some root else None)
        value = fun h -> Map.tryFind h values }
    let closure = PackagePermissions.loadClosure load root.hash
    Requirements.forFunction testEffects closure root.hash

  let tests =
    [ test "a value whose body is data is followed" {
        let result = readingValue "colors"
        Expect.isTrue result.complete "a list of strings holds nothing to call"
        Expect.isEmpty result.requiredEffects "reading a value does nothing"
      }
      test "a computed value is followed without evaluating it" {
        let result = readingValue "computed"
        Expect.isTrue result.complete "its body's calls are all known"
        Expect.isEmpty result.requiredEffects "and none of them has an effect"
      }
      test "a value holding a function needs what that function does" {
        let result = readingValue "handler"
        Expect.isTrue result.complete "the lambda's body is known"
        Expect.equal
          result.requiredEffects
          (Set.singleton Effect.Effect.FileRead)
          "the reader can call what the value hands back"
      }
      test "a function in a value another value names still counts" {
        Expect.equal
          (readingValue "nested-handler").requiredEffects
          (Set.singleton Effect.Effect.FileRead)
          "followed through both bodies"
      }
      test "a value whose body calls something unknown stays incomplete" {
        Expect.isFalse
          (readingValue "unknown-call").complete
          "nothing knows what it does"
      }
      test "a missing value stays incomplete" {
        Expect.isFalse
          (readingValue "missing").complete
          "an unknown value is never data"
      } ]

let passedCallbacksMakeAnalysisIncomplete =
  test "handing a callback parameter to another fn is not effect-free" {
    // `listMap` calls the supplied function, even though this body has no
    // direct call expression for `f`.
    let root = PT.Hash "passes-callback-along"
    let fn =
      higherOrderFn
        "passes-callback-along"
        // `xs` and `f` are parameters, so they lower to `EArg` positions;
        // position 1 is the function-typed one.
        (eApply (eBuiltinFn "listMap" 0) [] [ eArg 0; eArg 1 ])
    let result = Requirements.forFunction testEffects (closureOf [ fn ]) root
    Expect.isFalse
      result.complete
      "a callback the caller supplies is not knowable here"
    Expect.isEmpty
      result.requiredEffects
      "unknown effects are not invented, but the result is not effect-free"
  }

let unusedNonCallbackParamsStayComplete =
  test "an ordinary parameter does not make analysis incomplete" {
    // The guard is the parameter's declared type, not merely being a variable,
    // so ordinary data arguments must not poison every caller's analysis.
    let root = PT.Hash "ordinary-args"
    let fn =
      unitFn
        "ordinary-args"
        (eApply (eBuiltinFn "syscallGettimeofday" 0) [] [ eArg 0 ])
    let result = Requirements.forFunction testEffects (closureOf [ fn ]) root
    Expect.isTrue result.complete "a non-function parameter is knowable"
    Expect.equal
      result.requiredEffects
      (Set.singleton Effect.Effect.Clock)
      "the builtin's own effects are still reported"
  }

let dependencyCallbacksDoNotMakeCallersIncomplete =
  test "a dependency's escaping callback does not spread to its caller" {
    // The helper's callback is supplied by its caller. The caller's lambda is
    // analyzed here, so the helper's uncertainty must not spread upward.
    let helper =
      higherOrderFn
        "escaping-helper"
        (eApply (eBuiltinFn "listMap" 0) [] [ eArg 0; eArg 1 ])
    let caller =
      unitFn
        "passes-a-literal-lambda"
        (eApply
          (ePackageFn "escaping-helper")
          []
          [ eArg 0
            eLambda (gid ()) [ lpVar "x" ] (callBuiltin "syscallGettimeofday") ])
    let result =
      Requirements.forFunction
        testEffects
        (closureOf [ helper; caller ])
        (PT.Hash "passes-a-literal-lambda")

    Expect.isTrue
      result.complete
      "the caller supplied the callback, so nothing here is unknown"
    Expect.equal
      result.requiredEffects
      (Set.singleton Effect.Effect.Clock)
      "the lambda it passed is read in full"
  }

let lambdaCallingTheCallbackStaysComplete =
  test "a lambda calling the callback by name leaves its caller complete" {
    // `Stdlib.List.all`'s shape: its own lambda calls the callback.
    let calls (bound : string) =
      eLambda (gid ()) [ lpVar bound ] (eApply (eVar "f") [] [ eVar bound ])
    let helper (hash : string) bound =
      higherOrderFn hash (eApply (eBuiltinFn "listMap" 0) [] [ eArg 0; calls bound ])
    let caller (hash : string) helperHash =
      unitFn
        hash
        (eApply
          (ePackageFn helperHash)
          []
          [ eArg 0; eLambda (gid ()) [ lpVar "x" ] (eVar "x") ])
    let fns =
      [ helper "calls-callback" "x"
        caller "passes-pure-lambda" "calls-callback"
        // here `f` is the lambda's own parameter, not the callback
        helper "calls-shadowed" "f"
        caller "passes-to-shadowed" "calls-shadowed" ]
    let result hash =
      Requirements.forFunction testEffects (closureOf fns) (PT.Hash hash)

    Expect.isTrue
      (result "passes-pure-lambda").complete
      "the callback is the lambda the caller passed"
    Expect.equal
      (result "passes-pure-lambda").requiredEffects
      Set.empty
      "and that lambda does nothing"
    Expect.isFalse
      (result "passes-to-shadowed").complete
      "a lambda parameter named like the callback is unknown"
  }

let nestedFnCallsStayComplete =
  test "calling a nested fn, recursive or not, leaves its caller complete" {
    // `Stdlib.List.findFirstIndex`'s shape: a nested fn calls the callback and itself.
    let nested =
      eLambda
        (gid ())
        [ lpVar "rest" ]
        (eStatement
          (eApply (eVar "f") [] [ eVar "rest" ])
          (eApply (eVar "from") [] [ eVar "rest" ]))
    let helper =
      higherOrderFn
        "nested-fn"
        (eLet (lpVar "from") nested (eApply (eVar "from") [] [ eArg 0 ]))
    // `from` is bound before, so the lambda calls that, not itself
    let rebinding =
      higherOrderFn
        "rebinds-unknown"
        (eLet
          (lpVar "from")
          (eVar "unknown")
          (eLet (lpVar "from") nested (eApply (eVar "from") [] [ eArg 0 ])))
    let caller (hash : string) helperHash =
      unitFn
        hash
        (eApply
          (ePackageFn helperHash)
          []
          [ eArg 0; eLambda (gid ()) [ lpVar "x" ] (eVar "x") ])
    let fns =
      [ helper
        rebinding
        caller "passes-to-nested" "nested-fn"
        caller "passes-to-rebinding" "rebinds-unknown" ]
    let result hash =
      Requirements.forFunction testEffects (closureOf fns) (PT.Hash hash)

    Expect.isTrue
      (result "passes-to-nested").complete
      "the nested fn's body was read where it was bound"
    Expect.isFalse
      (result "passes-to-rebinding").complete
      "an earlier binding of the name is what the lambda calls"
  }

let reviewApprovesACallerOfACallbackTakingDependency =
  testTask "a caller of a callback-taking dependency needs no acknowledgement" {
    // The dependency is incomplete as a root of its own; the caller is not,
    // because it passed the lambda. Judging completeness member by member
    // refused this and told the user to acknowledge a lower bound, while the
    // function's own badge said `complete` -- and it hit every caller of
    // `List.map`, which is most of the package tree.
    let reviewed = review None "uses-map-like" false false
    match reviewed with
    | Ok(PackagePermissions.Review.Approvable _) -> ()
    | other -> failtest $"expected an approvable review, got {other}"
  }

let reviewAcceptsAnUnchangedContract =
  testTask "an identical permission contract under a new hash is approvable" {
    let reviewed = review (Some "v1") "v2" false false
    match reviewed with
    | Ok(PackagePermissions.Review.Approvable policies) ->
      Expect.equal
        (policies |> List.map fst)
        [ "v2" ]
        "the whole (one-member) closure is approved"
      Expect.equal
        (policies |> List.map snd)
        [ Permission.Policy.allowEffects (Set.singleton Effect.Effect.Clock) ]
        "a complete member is approved for its exact effect set"
    | other -> failtest $"expected Approvable, got {other}"
  }

let reviewApprovesTheRootUnderExplicitRules =
  testTask "only the named root receives a policy" {
    let reviewed = reviewUnder (Some consumerRules) None "caller" false false
    match reviewed with
    | Ok(PackagePermissions.Review.Approvable policies) ->
      Expect.equal
        (Map.ofList policies)
        (Map [ "caller", consumerRules ])
        "the root is stored under the rules written for it; the dependency it calls is not narrowed by them"
    | other -> failtest $"expected Approvable, got {other}"
    // Explicit rules bound an incomplete closure without an acknowledgement:
    // the consumer chose the bound rather than accepting an inferred one.
    let dynamic = reviewUnder (Some consumerRules) None "dynamic" false false
    match dynamic with
    | Ok(PackagePermissions.Review.Approvable policies) ->
      Expect.equal policies [ "dynamic", consumerRules ] "bounded by the rules given"
    | other -> failtest $"expected Approvable, got {other}"
  }

let reviewAcceptsRestrictiveRules =
  testTask "narrow rules are accepted even when analysis predicts more effects" {
    let clockOnly =
      Permission.Policy.allowEffects (Set.singleton Effect.Effect.Clock)
    let reviewed = reviewUnder (Some clockOnly) None "caller" false false
    match reviewed with
    | Ok(PackagePermissions.Review.Approvable policies) ->
      Expect.equal policies [ "caller", clockOnly ] "runtime checks missing access"
    | other -> failtest $"expected a narrow approval, got {other}"
  }

let reviewRefusesAWidenedContractWithoutAcknowledgment =
  testTask "a version whose requirements widen needs an explicit contract review" {
    let reviewed = review (Some "v1") "wider" false false
    match reviewed with
    | Ok(PackagePermissions.Review.ContractChanged differences) ->
      Expect.equal
        differences
        [ Permission.ApprovalReviewReason.RequiredPermissionsChanged(
            [ Effect.Effect.Clock ],
            [ Effect.Effect.FileRead; Effect.Effect.Clock ]
          ) ]
        "the host reports structured old and new requirement sets"
    | other -> failtest $"expected ContractChanged, got {other}"
    // The acknowledgment is the review: with it, the same version is approvable.
    let acknowledged = review (Some "v1") "wider" false true
    match acknowledged with
    | Ok(PackagePermissions.Review.Approvable _) -> ()
    | other -> failtest $"expected Approvable after acknowledgment, got {other}"
  }

let reviewRejectsAnIncompleteClosure =
  testTask "an incomplete analysis is refused unless a human accepts the lower bound" {
    let reviewed = review None "dynamic" false false
    Expect.isError reviewed "a dynamic call the walk cannot follow blocks approval"
    let acknowledged = review None "dynamic" true false
    match acknowledged with
    | Ok(PackagePermissions.Review.Approvable policies) ->
      Expect.equal
        (policies |> List.map snd)
        [ Permission.Policy.denyAll ]
        "unknown effects never become automatic grants"
    | other -> failtest $"expected Approvable after acknowledgment, got {other}"
    let unknown = review None "missing" true true
    Expect.isError unknown "an unknown hash cannot be approved"
  }

/// A call in a dictionary KEY. `subExprs` visited only the values, so this
/// analyzed as complete and effect-free, and could be approved as such.
let dictionaryKeysAreAnalyzed =
  test "a call in a dictionary key is part of the analysis" {
    let fn =
      unitFn
        "dict-key-effect"
        (eDictOf
          [ (eApply (eBuiltinFn "syscallGettimeofday" 0) [] [ eUnit () ], eInt64 1L) ])
    let names = (LibExecution.CallGraph.analyzeFn Set.empty fn).names
    Expect.isTrue
      (names
       |> List.exists (fun name ->
         match name with
         | PT.FQFnName.Builtin b -> b.name = "syscallGettimeofday"
         | _ -> false))
      "the clock call in the key is reachable"
  }

/// An operator runs the implementation its save recorded (`Add.add` for the
/// operand type), not just its two operands. Analyzing only the operands
/// reported `a + b` as complete and effect-free when `add` read a file.
module private Operators =
  let plus = PT.InfixFnCall PT.ArithmeticPlus

  let chosen (hash : string) : PT.FQFnName.ImplChoice =
    PT.FQFnName.Chosen { name = PT.Hash hash; location = None }

  /// An `add` implementation with an effect of its own.
  let effectfulAdd = unitFn "effectful-add" (callBuiltin "fileRead")

  let requirementsOf (fns : List<PT.PackageFn.PackageFn>) (root : string) =
    Requirements.forFunction testEffects (closureOf fns) (PT.Hash root)

  /// `display<'a: Show> v = Show.show v`: the call's implementation is the
  /// caller's type argument's.
  let showTrait = PT.Hash "show-trait"
  let deferringDisplay =
    unitFn
      "deferring-display"
      (eApply
        (PT.EFnName(
          gid (),
          PT.NameResolution.ok (
            PT.FQFnName.TraitMethod
              { trait_ = showTrait
                method_ = "show"
                implFn = PT.FQFnName.FromTypeParam "a" }
          ),
          [],
          []
        ))
        []
        [ eArg 0 ])

  let callDisplay (bounds : List<PT.FQFnName.BoundImpl>) =
    eApply
      (PT.EFnName(
        gid (),
        PT.NameResolution.ok (PT.FQFnName.fqPackage "deferring-display"),
        bounds,
        []
      ))
      []
      [ eUnit () ]

  let tests =
    [ test "an operator's chosen implementation is part of the analysis" {
        let caller =
          unitFn
            "adds"
            (PT.EInfix(gid (), plus, eInt64 1L, eInt64 2L, chosen "effectful-add"))
        let result = requirementsOf [ effectfulAdd; caller ] "adds"
        Expect.isTrue result.complete "the implementation was recorded at save"
        Expect.equal
          result.requiredEffects
          (Set.singleton Effect.Effect.FileRead)
          "the implementation's file read is required"
      }

      test "a piped operator's chosen implementation is part of the analysis" {
        let caller =
          unitFn
            "pipes-add"
            (ePipe
              (eInt64 1L)
              [ PT.EPipeInfix(gid (), plus, eInt64 2L, chosen "effectful-add") ])
        let result = requirementsOf [ effectfulAdd; caller ] "pipes-add"
        Expect.isTrue result.complete "the implementation was recorded at save"
        Expect.equal
          result.requiredEffects
          (Set.singleton Effect.Effect.FileRead)
          "the implementation's file read is required"
      }

      test "an operator whose implementation is unknown is incomplete" {
        // Resolved by the operand type at run time, so nothing here says what runs.
        let caller = unitFn "adds-unknown" (eInfix plus (eInt64 1L) (eInt64 2L))
        let result = requirementsOf [ caller ] "adds-unknown"
        Expect.isFalse result.complete "the store decides at run time"
      }

      test "a named trait call follows its chosen implementation" {
        // The same rule as the operator: `Add.add a b` and `a + b` must agree.
        let caller =
          unitFn
            "names-add"
            (eApply
              (PT.EFnName(
                gid (),
                PT.NameResolution.ok (
                  PT.FQFnName.TraitMethod
                    { trait_ = PT.Hash "add-trait"
                      method_ = "add"
                      implFn = chosen "effectful-add" }
                ),
                [],
                []
              ))
              []
              [ eInt64 1L; eInt64 2L ])
        let result = requirementsOf [ effectfulAdd; caller ] "names-add"
        Expect.isTrue result.complete "the implementation was recorded at save"
        Expect.equal
          result.requiredEffects
          (Set.singleton Effect.Effect.FileRead)
          "the implementation's file read is required"
      }

      test "a trait call deferred to a type param is the root's caller's to supply" {
        let result = requirementsOf [ deferringDisplay ] "deferring-display"
        Expect.isFalse result.complete "the caller's type argument decides"
      }

      test "a caller that recorded the bound supplies the implementation" {
        let caller =
          unitFn
            "displays-chosen"
            (callDisplay
              [ { param = "a"
                  trait_ = showTrait
                  method_ = "show"
                  choice = chosen "effectful-add" } ])
        let result =
          requirementsOf [ effectfulAdd; deferringDisplay; caller ] "displays-chosen"
        Expect.isTrue result.complete "the bound is recorded at the call"
        Expect.equal
          result.requiredEffects
          (Set.singleton Effect.Effect.FileRead)
          "the recorded implementation's file read is required"
      }

      test "a caller that recorded no bound leaves the deferred call unresolved" {
        // Nothing in the frame, so the callee asks the store at run time.
        let caller = unitFn "displays-unchosen" (callDisplay [])
        let result = requirementsOf [ deferringDisplay; caller ] "displays-unchosen"
        Expect.isFalse result.complete "the store decides at run time"
      } ]
let testBodiesUseTransitiveCacheSafetyAnalysis =
  testTask "cache safety checks a test body's transitive calls" {
    let analyze (body : PT.Expr) : System.Threading.Tasks.Task<Requirements.Result> =
      PackagePermissions.cacheSafetyForExpression loadFromUniverse testEffects body
      |> System.Threading.Tasks.Task.FromResult

    let! (safe : Requirements.Result) = analyze (callBuiltin "listMap")
    Expect.isTrue safe.complete "the pure builtin is classified"
    Expect.isEmpty safe.requiredEffects "it requires no effects"

    let! (effectful : Requirements.Result) =
      analyze (eApply (ePackageFn "caller") [] [ eUnit () ])
    Expect.isTrue effectful.complete "the package dependency is resolved"
    Expect.equal
      effectful.requiredEffects
      (set [ Effect.Effect.Clock; Effect.Effect.FileRead ])
      "transitive effects are included"

    let! (dynamic : Requirements.Result) =
      analyze (eApply (eVar "callback") [] [ eUnit () ])
    Expect.isFalse dynamic.complete "dynamic calls cannot be certified cache-safe"

    let! (missing : Requirements.Result) =
      analyze (eApply (ePackageFn "missing") [] [ eUnit () ])
    Expect.isFalse
      missing.complete
      "missing dependencies cannot be certified cache-safe"
  }

let batchedCacheSafetyMatchesOneBodyAtATime =
  testTask "bodies analyzed together get the answers each gets alone" {
    let random = System.Random 6494
    let fnCount = 40
    let builtins = [| "syscallGettimeofday"; "fileRead"; "listMap"; "toRepr" |]
    // A few statements, each a builtin, a package fn (five hashes that do not exist) or a
    // callback. The fns call each other, cycles included.
    let randomBody () =
      let call () =
        match random.Next 10 with
        | 0 -> eApply (eVar "callback") [] [ eUnit () ]
        | n when n < 4 -> callBuiltin builtins[random.Next builtins.Length]
        | _ -> eApply (ePackageFn $"fn{random.Next(fnCount + 5)}") [] [ eUnit () ]
      List.init (1 + random.Next 3) (fun _ -> call ()) |> List.reduce eStatement
    let universe =
      List.init fnCount (fun i -> unitFn $"fn{i}" (randomBody ()))
      |> List.map (fun fn -> fn.hash, fn)
      |> Map.ofList
    let loadFn hash = (Map.tryFind hash universe)
    let load : PackagePermissions.Load = { fn = loadFn; value = fun _ -> None }

    let verdicts = System.Collections.Generic.HashSet<bool>()
    for _ in 1..20 do
      let bodies = List.init (1 + random.Next 30) (fun _ -> randomBody ())
      let analyses, closure = PackagePermissions.analyzeExpressions load bodies
      let together =
        analyses |> List.map (Requirements.forExpression testEffects closure)
      let (alone : List<Requirements.Result>) =
        bodies
        |> List.map (PackagePermissions.cacheSafetyForExpression load testEffects)
      Expect.equal together alone "sharing the closure changes no answer"
      for r in together do
        verdicts.Add(r.complete && Set.isEmpty r.requiredEffects) |> ignore<bool>
    Expect.equal verdicts.Count 2 "both answers occur"
  }

let cacheSafetyRejectsBranchDependentRendering =
  testTask "a permission-free branch-dependent builtin is not cache-safe" {
    let callEffectsFor (name, version) =
      if name = "toRepr" then None else testEffects (name, version)
    let (result : Requirements.Result) =
      PackagePermissions.cacheSafetyForExpression
        loadFromUniverse
        callEffectsFor
        (callBuiltin "toRepr")
    Expect.isFalse result.complete "rendering depends on the current branch"
    Expect.isEmpty result.requiredEffects "this is not a permission effect"
  }

let preflightCollectsOnlyCertainRequests =
  testTask "preflight batches literal requests but stops at uncertain control flow" {
    let env name =
      eApply (eBuiltinFn "runtimeEnvironmentGet" 0) [] [ eStr [ strText name ] ]
    let read name =
      eApply (eBuiltinFn "runtimeAuthorizeReadPath" 0) [] [ eStr [ strText name ] ]
    let collect expressions =
      LibDB.PermissionReview.preflight
        loadFromUniverse.fn
        (fun _ -> None)
        (fun _ _ -> None)
        expressions
    let known = collect [ env "A"; env "B"; env "A"; read "/tmp/report" ]
    Expect.equal (List.length known) 3 "one batch with duplicates removed"
    let wrapper =
      { unitFn
          "environment-wrapper"
          (eApply (eBuiltinFn "runtimeEnvironmentGet" 0) [] [ eVar "name" ]) with
          parameters =
            NEList.singleton { name = "name"; typ = PT.TString; description = "" } }
    let load hash = (if hash = wrapper.hash then Some wrapper else None)
    let wrapped =
      LibDB.PermissionReview.preflight
        load
        (fun _ -> None)
        (fun _ _ -> None)
        [ eApply
            (ePackageFn "environment-wrapper")
            []
            [ eStr [ strText "THROUGH_WRAPPER" ] ] ]
    Expect.equal (List.length wrapped) 1 "named parameters retain literal arguments"

    let deferred = collect [ eLambda (gid ()) [ lpVar "x" ] (env "SECRET") ]
    Expect.isEmpty deferred "returning a callback does not execute it"
    let dynamic = collect [ eApply (eVar "callback") [] [ eUnit () ]; env "LATER" ]
    Expect.isEmpty dynamic "unknown calls defer subsequent requests to runtime"

    let conditional =
      collect [ eIf (eVar "condition") (env "SECRET") (Some(eUnit ())); env "LATER" ]
    Expect.isEmpty conditional "unknown branches are checked at runtime"
    let chosen = collect [ eIf (eBool true) (env "A") (Some(env "SECRET")) ]
    Expect.equal (List.length chosen) 1 "only the literal branch is included"
    let stopped = collect [ PT.EUnwrap(gid (), env "FIRST"); env "LATER" ]
    Expect.equal (List.length stopped) 1 "a possible early return stops preflight"

    let openPath flags =
      eApply
        (eBuiltinFn "syscallOpen" 0)
        []
        [ eStr [ strText "/tmp/report" ]; eInt64 flags; eInt64 0L ]
    for flag in
      [ LibExecution.HostPosix.O_CREAT
        LibExecution.HostPosix.O_TRUNC
        LibExecution.HostPosix.O_APPEND ] do
      let requests = collect [ openPath (int64 flag) ]
      Expect.equal
        (requests
         |> List.map (fun (r : LibDB.PermissionReview.KnownRequest) -> r.request)
         |> Set.ofList)
        (set
          [ Permission.Request.file Permission.AccessKind.Read "/tmp/report"
            |> Result.toOption
            |> Option.get
            Permission.Request.file Permission.AccessKind.Write "/tmp/report"
            |> Result.toOption
            |> Option.get ])
        "mutating flags require write access even with O_RDONLY"
  }

let preflightListsTheSecretsARunUses =
  testTask "preflight follows a secret to the sink it reaches" {
    let mailKey : RT.SecretRef =
      { hash = RT.Hash "mailKey"
        key = System.Guid.NewGuid()
        name = "Me.mailKey"
        kind = LibExecution.HostSecrets.Text }
    let secret (RT.Hash h) = if h = "mailKey" then Some mailKey else None
    let named () =
      PT.EValue(
        gid (),
        PT.NameResolution.ok (PT.FQValueName.Secret(PT.Hash "mailKey"))
      )
    let pieces () =
      eList [ eTuple (eStr [ strText "TOKEN" ]) (eList [ named () ]) [] ]
    let call name args = eApply (eBuiltinFn name 0) [] args
    let collect expressions =
      LibDB.PermissionReview.preflight
        loadFromUniverse.fn
        secret
        (fun _ _ -> None)
        expressions
      |> List.map (fun (r : LibDB.PermissionReview.KnownRequest) -> r.request)
    let secretTo target = Permission.Request.secret "Me.mailKey" target
    Expect.equal
      (collect
        [ call
            "secretHmac"
            [ eList [ named () ]; eStr [ strText "sha256" ]; eUnit () ] ])
      [ secretTo None ]
      "signing"
    Expect.equal
      (collect
        [ call
            "runtimeChildStartWithSecrets"
            [ eStr [ strText "curl" ]; eList []; eBool false; pieces () ] ])
      [ secretTo (Some(Permission.SecretTarget.Program "curl")) ]
      "a child's env"
    Expect.isEmpty
      (collect [ eList [ named () ] ])
      "naming a secret alone sends it nowhere"
    Expect.isEmpty
      (collect
        [ eIf
            (eVar "condition")
            (call
              "secretHmac"
              [ eList [ named () ]; eStr [ strText "sha256" ]; eUnit () ])
            None ])
      "a use behind an unknown branch is checked at runtime"
  }

/// `/` and `%` by a literal that rules out their raising cannot raise.
module private LiteralDivisors =
  let names =
    Map.ofList
      [ PT.Hash "divide", "Darklang.Stdlib.Int64.Divide.divide"
        PT.Hash "modulo", "Darklang.Stdlib.Int64.Modulo.modulo" ]

  let impls =
    [ unitFn "divide" (callBuiltin "divide")
      unitFn "modulo" (callBuiltin "modulo") ]

  let raises (body : PT.Expr) : bool =
    let effects (name, _) =
      if name = "divide" || name = "modulo" then
        Some(Set.singleton Effect.Effect.Raise)
      else
        None
    LibDB.Raises.path
      effects
      (fun (PT.Hash h as hash) -> Map.tryFind hash names |> Option.defaultValue h)
      (closureOf (unitFn "root" body :: impls))
      (PT.Hash "root")
    |> Option.isSome

  let op (infix : PT.InfixFnName) (impl : string) (divisor : PT.Expr) : PT.Expr =
    PT.EInfix(gid (), PT.InfixFnCall infix, eVar "x", divisor, Operators.chosen impl)

  let divide = op PT.ArithmeticDivide "divide"
  let modulo = op PT.ArithmeticModulo "modulo"

  let tests =
    [ test "a divisor that is a literal other than 0 cannot raise" {
        Expect.isFalse (raises (divide (eInt64 7L))) "x / 7"
        Expect.isFalse (raises (divide (eInt64 -1L))) "x / -1 wraps"
        Expect.isTrue (raises (divide (eInt64 0L))) "x / 0"
        Expect.isTrue (raises (divide (eVar "y"))) "x / y"
      }

      test "a modulus that is a literal other than 0 cannot raise" {
        Expect.isFalse (raises (modulo (eInt64 60L))) "x % 60"
        Expect.isFalse (raises (modulo (eInt64 -60L))) "x % -60"
        Expect.isTrue (raises (modulo (eInt64 0L))) "x % 0"
      }

      test "a literal divisor rules out only its own call" {
        Expect.isTrue
          (raises (eStatement (divide (eInt64 7L)) (divide (eVar "y"))))
          "x / 7; x / y"
        Expect.isFalse
          (raises (eStatement (divide (eInt64 7L)) (modulo (eInt64 7L))))
          "x / 7; x % 7"
      } ]

module OpenEffects =
  let private effects =
    set [ Effect.Effect.FileRead; Effect.Effect.FileWrite; Effect.Effect.Raise ]

  let private classify (name, _version) =
    if name = "syscallOpen" then Some effects else testEffects (name, _version)

  let private openWith flags =
    eApply
      (eBuiltinFn "syscallOpen" 0)
      []
      [ eStr [ strText "/tmp/report" ]; flags; eInt64 0L ]

  let private wrapper =
    { unitFn "open-wrapper" (openWith (eArg 0)) with
        parameters =
          NEList.singleton { name = "flags"; typ = PT.TInt64; description = "" } }

  let private throughWrapper flags = eApply (ePackageFn "open-wrapper") [] [ flags ]

  let private check dependencies body expected =
    let root = unitFn "open-root" body
    let closure = closureOf (root :: wrapper :: dependencies)
    let result = Requirements.forFunction classify closure root.hash
    Expect.isTrue result.complete "all calls resolve"
    Expect.equal result.requiredEffects expected "contextual requirements"
    let paths =
      Requirements.effectPaths
        classify
        closure
        (LibExecution.CallGraph.analyzeFn Set.empty root)
    Expect.equal (Map.keys paths |> Set.ofList) expected "explanations agree"

  let tests =
    [ testCase "known access flags propagate through wrappers" (fun () ->
        let read = set [ Effect.Effect.FileRead; Effect.Effect.Raise ]
        let write = set [ Effect.Effect.FileWrite; Effect.Effect.Raise ]
        check [] (throughWrapper (eInt64 0L)) read
        check [] (throughWrapper (eInt64 1L)) write
        check [] (throughWrapper (eInt64 2L)) effects
        for flag in
          [ LibExecution.HostPosix.O_CREAT
            LibExecution.HostPosix.O_TRUNC
            LibExecution.HostPosix.O_APPEND ] do
          check [] (throughWrapper (eInt64 (int64 flag))) effects)
      testCase "directory flags retain all platform possibilities" (fun () ->
        let flags =
          unitFn
            "directory-flags"
            (eIf
              (eBool true)
              (eInt64 1048576L)
              (Some(eIf (eBool true) (eInt64 65536L) (Some(eInt64 16384L)))))
        let call = eApply (ePackageFn "directory-flags") [] [ eUnit () ]
        let body = eLet (lpVar "flags") call (throughWrapper (eVar "flags"))
        check [ flags ] body (set [ Effect.Effect.FileRead; Effect.Effect.Raise ]))
      testCase "different calls to one wrapper keep write effects" (fun () ->
        check
          []
          (eStatement (throughWrapper (eInt64 0L)) (throughWrapper (eInt64 1L)))
          effects)
      testCase "helper return values stay scoped to their call" (fun () ->
        let flags = { wrapper with hash = PT.Hash "identity-flags"; body = eArg 0 }
        let flagsFor n = eApply (ePackageFn "identity-flags") [] [ eInt64 n ]
        let body =
          eLet (lpVar "flags") (flagsFor 0L) (throughWrapper (eVar "flags"))
        check [ flags ] body (set [ Effect.Effect.FileRead; Effect.Effect.Raise ])
        check [ flags ] (eStatement body (throughWrapper (flagsFor 1L))) effects)
      testCase "repeated conditional aliases keep analysis bounded" (fun () ->
        let body =
          List.foldBack
            (fun i body ->
              let previous = eVar $"flags{i - 1}"
              eLet
                (lpVar $"flags{i}")
                (eIf (eBool true) previous (Some previous))
                body)
            [ 1..32 ]
            (throughWrapper (eVar "flags32"))
        check
          []
          (eLet (lpVar "flags0") (eInt64 0L) body)
          (set [ Effect.Effect.FileRead; Effect.Effect.Raise ]))
      testCase
        "deferred bodies retain captured parameters without confusing their own"
        (fun () ->
          let captured =
            { wrapper with
                hash = PT.Hash "captured-open"
                body =
                  eLambda (gid ()) [ lpVar "ignored" ] (openWith (eVar "flags")) }
          check
            [ captured ]
            (eApply (ePackageFn "captured-open") [] [ eInt64 0L ])
            (set [ Effect.Effect.FileRead; Effect.Effect.Raise ])
          let shadowed =
            { captured with
                body = eLambda (gid ()) [ lpVar "flags" ] (openWith (eVar "flags")) }
          check
            [ shadowed ]
            (eApply (ePackageFn "captured-open") [] [ eInt64 0L ])
            effects)
      testCase "piped arguments and named parameters retain constants" (fun () ->
        let read = set [ Effect.Effect.FileRead; Effect.Effect.Raise ]
        let named =
          { wrapper with
              hash = PT.Hash "named-open"
              body = openWith (eVar "flags") }
        check [ named ] (eApply (ePackageFn "named-open") [] [ eInt64 0L ]) read
        check
          []
          (ePipe
            (eInt64 0L)
            [ pFnCall (gid ()) (PT.FQFnName.Package wrapper.hash) [] [] ])
          read)
      testCase "unknown branches and large value sets widen safely" (fun () ->
        check
          []
          (throughWrapper (eIf (eBool true) (eInt64 0L) (Some(eArg 0))))
          effects
        let flags =
          [ 1L .. 17L ]
          |> List.fold
            (fun rest n -> eIf (eBool true) (eInt64 (n * 65536L)) (Some rest))
            (eInt64 0L)
        check [] (throughWrapper flags) effects)
      testCase
        "unknown arguments and returned functions remain conservative"
        (fun () ->
          check [] (throughWrapper (eArg 0)) effects
          check [] (ePackageFn "open-wrapper") effects
          check [] (throughWrapper (eInt64 System.Int64.MaxValue)) effects)
      testCase
        "lambda and match bindings cannot inherit shadowed constants"
        (fun () ->
          let lambda =
            eLambda (gid ()) [ lpVar "flags" ] (throughWrapper (eVar "flags"))
          check [] (eLet (lpVar "flags") (eInt64 0L) lambda) effects
          let matching =
            eMatch
              (eArg 0)
              [ { pat = PT.MPVariable(gid (), "flags")
                  whenCondition = None
                  rhs = throughWrapper (eVar "flags") } ]
          check [] (eLet (lpVar "flags") (eInt64 0L) matching) effects)
      testCase "recursive calls retain changes to arguments" (fun () ->
        let recursive =
          { wrapper with
              hash = PT.Hash "recursive-open"
              body =
                eIf
                  (eBool true)
                  (openWith (eArg 0))
                  (Some(eApply (PT.ESelf(gid ())) [] [ eInt64 1L ])) }
        check
          [ recursive ]
          (eApply (ePackageFn "recursive-open") [] [ eInt64 0L ])
          effects)
      testCase "context limits widen rather than lose effects" (fun () ->
        let body =
          [ 0L .. 20L ]
          |> List.map (fun i -> throughWrapper (eInt64 (i * 65536L)))
          |> List.reduce eStatement
        check [] body effects)
      testCase "self calls in deferred bodies retain changed arguments" (fun () ->
        let recursive =
          { wrapper with
              hash = PT.Hash "deferred-self-open"
              body =
                eStatement
                  (openWith (eArg 0))
                  (eLambda
                    (gid ())
                    [ lpUnit () ]
                    (eApply (PT.ESelf(gid ())) [] [ eInt64 1L ])) }
        check
          [ recursive ]
          (eApply (ePackageFn "deferred-self-open") [] [ eInt64 0L ])
          effects)
      testCase "unknown builtin versions retain their declared effects" (fun () ->
        check
          []
          (eApply
            (eBuiltinFn "syscallOpen" 1)
            []
            [ eStr [ strText "/tmp/report" ]; eInt64 0L; eInt64 0L ])
          effects) ]

let effectReasonsFollowDependencies =
  testTask "effect explanations retain call paths and incompleteness" {
    let (result : Requirements.Result), reasons =
      PackagePermissions.explain loadFromUniverse testEffects Set.empty "caller"
    Expect.isTrue result.complete "known calls remain complete"
    Expect.equal
      (reasons |> List.map fst |> Set.ofList)
      result.requiredEffects
      "every reported effect has a reason"
    let clockPath =
      reasons |> List.find (fun (effect, _) -> effect = Effect.Effect.Clock)
    match clockPath with
    | Some(_, path) ->
      Expect.equal (List.length path) 2 "dependency plus builtin"
      Expect.equal
        (List.last path)
        (Some "Builtin.syscallGettimeofday")
        "ends at effect"
    | None -> failtest "missing clock explanation"
    let (dynamic : Requirements.Result), _ =
      PackagePermissions.explain loadFromUniverse testEffects Set.empty "dynamic"
    Expect.isFalse dynamic.complete "unknown callbacks stay visible"
    let _, stopped =
      PackagePermissions.explain
        loadFromUniverse
        testEffects
        (Set.singleton (PT.Hash "v1"))
        "caller"
    Expect.equal
      (stopped |> List.map fst)
      [ Effect.Effect.FileRead ]
      "the file read stays; the clock behind the stopped fn is not followed"
  }

/// The CLI's raise sites (`LibDB.RaiseSites`) are the ones `backend/tests/cli-raise-sites.txt`
/// lists. A new call that can raise fails here, and so does one taken away until the file is
/// rewritten, so the count only goes down. Rewrite it with
/// `scripts/run-local-exec raise-sites --write backend/tests/cli-raise-sites.txt`.
let cliRaiseSitesMatchTheBaseline =
  testTask
    "the CLI's raise sites are the ones backend/tests/cli-raise-sites.txt lists" {
    let path =
      System.IO.Path.Combine(
        LibConfig.Dirs.sourceRootDir,
        "backend/tests/cli-raise-sites.txt"
      )
    let effects =
      (TestUtils.TestUtils.builtins TestUtils.TestUtils.pmPT).fns
      |> Seq.map (fun (KeyValue(k, b)) -> (k.name, k.version), b.callEffects)
      |> Map.ofSeq
    let names = LibDB.Raises.allFnNames ()
    let closure =
      LibDB.RaiseSites.closure
        LibConfig.Dirs.sourceRootDir
        names
        PackagePermissions.Load.fromStore
    let found =
      (LibDB.RaiseSites.find
        LibDB.RaiseSites.isLibrary
        (fun key -> Map.tryFind key effects)
        names
        closure)
        .sites
      |> LibDB.RaiseSites.baselineLines
    let listed =
      System.IO.File.ReadAllLines path
      |> List.ofArray
      |> List.filter (fun line -> line <> "")
    let total (lines : List<string>) =
      lines |> List.sumBy (fun line -> int (line.Split(' ')[0]))
    let notIn (other : List<string>) (lines : List<string>) =
      lines |> List.filter (fun line -> not (List.contains line other))
    let rewrite =
      "scripts/run-local-exec raise-sites --write backend/tests/cli-raise-sites.txt"
    let fail (what : string) (fix : string) (lines : List<string>) =
      if not (List.isEmpty lines) then
        let shown = lines |> List.map (fun line -> $"  {line}") |> String.concat "\n"
        failtest
          $"{what} raising calls ({total found} now, {total listed} listed); {fix}:\n{shown}"
    fail
      "new or more"
      $"use a checked variant, or if the raise is deliberate rewrite with `{rewrite}`"
      (notIn listed found)
    fail "fewer" $"rewrite with `{rewrite}`" (notIn found listed)
  }

/// Every ref the runtime resolves by name has an item in the store, and every builtin the
/// store's code calls is registered. Either gap is a CLI path that raises when it gets there.
let kernelAndStoreAgree =
  testTask "the store binds every kernel ref and the kernel has every called builtin" {
    // the test set leaves out CliHost: `dark eval`, scripts, the CLI's own entry points
    let registered =
      [ TestUtils.TestUtils.builtins TestUtils.TestUtils.pmPT
        Builtins.CliHost.Builtin.builtins () ]
      |> Seq.collect (fun b -> b.fns.Keys)
      |> Seq.map (fun (k : RT.FQFnName.Builtin) -> $"{k.name}_v{k.version}")
      |> Set.ofSeq
    let found = LibDB.KernelStore.check registered
    if
      not (List.isEmpty found.unboundRefs && List.isEmpty found.missingBuiltins)
    then
      failtest (LibDB.KernelStore.report found |> String.concat "\n")
  }

let tests =
  testList
    "packagePermissions"
    [ preflightCollectsOnlyCertainRequests
      preflightListsTheSecretsARunUses
      testList "open effects" OpenEffects.tests
      effectReasonsFollowDependencies
      dictionaryKeysAreAnalyzed
      cacheSafetyRejectsBranchDependentRendering
      testBodiesUseTransitiveCacheSafetyAnalysis
      batchedCacheSafetyMatchesOneBodyAtATime
      missingCodeIsIncomplete
      deferredCodeRequirementsAreIncluded
      packageValuesMakeAnalysisIncomplete
      passedCallbacksMakeAnalysisIncomplete
      unusedNonCallbackParamsStayComplete
      dependencyCallbacksDoNotMakeCallersIncomplete
      lambdaCallingTheCallbackStaysComplete
      nestedFnCallsStayComplete
      reviewApprovesACallerOfACallbackTakingDependency
      reviewAcceptsAnUnchangedContract
      reviewApprovesTheRootUnderExplicitRules
      reviewAcceptsRestrictiveRules
      reviewRefusesAWidenedContractWithoutAcknowledgment
      reviewRejectsAnIncompleteClosure
      cliRaiseSitesMatchTheBaseline
      kernelAndStoreAgree
      testList "operators and trait calls" Operators.tests
      testList "package value references" ValueReferences.tests
      testList "literal divisors" LiteralDivisors.tests ]
