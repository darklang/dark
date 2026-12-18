/// Package values are evaluated when saved or first read, and are pure.
///
/// A `val` is evaluated once, when it is saved or the first time something reads it, and every
/// later reader gets that result, kept in this store only. So its evaluation may perform no effect, whoever reads it and
/// whatever the instance policy allows: `val x = <clock read>` would freeze one moment's clock, and
/// `val x = <command>` must not run a command the same expression is denied at `eval`.
module Tests.PermissionEscape

open System.Threading.Tasks

open Expecto
open Prelude

open TestUtils.TestUtils
open TestUtils.PTShortcuts

open Fumble
open LibDB.Sqlite

module PT = LibExecution.ProgramTypes
module RT = LibExecution.RuntimeTypes
module Inserts = LibDB.Inserts
module Seed = LibDB.Seed
module BS = LibSerialization.Binary.Serialization


// ── Helpers ──────────────────────────────────────────────────────────────

let private loc (name : string) : PT.ItemLocation =
  { owner = "Test"; modules = [ "PermissionEscape" ]; name = name }

let private makeValue (body : PT.Expr) : PT.PackageValue.PackageValue =
  let uniqueHash =
    System.Guid.NewGuid().ToString("N") + System.Guid.NewGuid().ToString("N")
    |> PT.Hash
  { hash = uniqueHash; body = body; description = ""; typ = None }

/// `Builtin.syscallClockGettime 0`: the cheapest host effect that still needs a
/// permission, so the test asserts the check and not the cost of the effect.
let private clockCall : PT.Expr =
  eApply (eBuiltinFn "syscallClockGettime" 0) [] [ eInt64 0L ]

/// Store a value as WIP so its row exists with `rt_dval` NULL -- the state an
/// imported or folded-in op leaves behind for evaluation to find.
let private storeUnevaluated (name : string) (body : PT.Expr) : Task<PT.Hash> =
  task {
    let value = makeValue body
    let (_ : int64) =
      Inserts.insertAndApplyOps
        store
        [ PT.PackageOp.AddValue value
          PT.PackageOp.SetName(loc name, PT.PackageValue value.hash, None) ]
    return value.hash
  }

let private isUnevaluated (PT.Hash hash) : Task<bool> =
  Sql.query
    store
    "SELECT rt_dval IS NULL AS n FROM package_values WHERE hash = @hash"
  |> Sql.parameters [ "hash", Sql.string hash ]
  |> Sql.executeRow (fun read -> read.int64 "n")
  |> fun n -> Task.FromResult((n = 1L))

/// Read the value at <param hash> the way a running program does: its kept result, or evaluated
/// now and kept.
let private read (PT.Hash hash) : Option<RT.PackageValue.PackageValue> =
  LibExecution.Execution.packageValues
    store
    (localBuiltIns pmPT)
    pmRT
    testHost
    (RT.Hash hash)

/// What reading the value at <param hash> raised, as a person sees it.
let private failureOf (hash : PT.Hash) : Option<string> =
  try
    read hash |> ignore<Option<RT.PackageValue.PackageValue>>
    None
  with LibExecution.RuntimeTypes.RuntimeErrorException rte ->
    let state =
      LibExecution.Execution.createState
        store
        (localBuiltIns pmPT)
        pmRT
        LibExecution.Execution.noTracing
        (fun _ _ _ _ -> ())
        (fun _ _ _ _ -> ())
        testHost
      // the printer is trusted code, and reads names from the store, as the CLI's does
      |> LibExecution.Execution.setInstancePolicy
        LibExecution.Permissions.Policy.allowAll
    Some(
      LibExecution.Execution.now state (fun state ->
        LibExecution.Execution.runtimeErrorMessage state rte)
    )

/// The result kept for <param hash>, read from the store without the package manager's cache.
let private kept (PT.Hash hash) : Option<RT.Dval> =
  LibDB.RuntimeTypes.Value.get store (RT.Hash hash) |> Option.map _.body

let private refusedAsImpure (what : string) (message : Option<string>) : unit =
  match message with
  | None -> failtest $"{what}: expected the value to be refused"
  | Some message ->
    Expect.stringContains message "permission denied by value" what
    Expect.stringContains message "evaluated once, when it is saved" what


// ── Tests ────────────────────────────────────────────────────────────────

let testEffectIsRefused =
  testTask "value evaluation: a body with an effect is refused, naming the value" {
    let! hash = storeUnevaluated "clock" clockCall
    let failure = failureOf hash
    refusedAsImpure "a clock read" failure
    Expect.stringContains
      (failure |> Option.defaultValue "")
      "Test.PermissionEscape.clock"
      "the message names the value"

    let! stillNull = isUnevaluated hash
    Expect.isTrue
      stillNull
      "a refused value stays unevaluated; it must not be stored as though it ran"
  }

let testPureBodyIsEvaluated =
  testTask "value evaluation: a pure body is evaluated by the interpreter" {
    // The control for the test above. An interpolation evaluates to its text, not to empty
    // text.
    let! hash =
      storeUnevaluated
        "interpolated"
        (eStr [ strText "a"; strInterp (eStr [ strText "b" ]) ])
    match read hash with
    | Some value -> Expect.equal value.body (RT.DString "ab") "evaluated, not folded"
    | None -> failtest "a stored value reads"
  }

let testEffectInCalledFnIsRefused =
  testTask "value evaluation: an effect inside a function the body calls is refused" {
    let clockHash =
      System.Guid.NewGuid().ToString("N") + System.Guid.NewGuid().ToString("N")
    let clockFn : PT.PackageFn.PackageFn =
      { hash = PT.Hash clockHash
        typeParams = []
        parameters =
          NEList.singleton { name = "unit"; typ = PT.TUnit; description = "" }
        returnType = PT.TBigInt
        body = clockCall
        description = ""
        bounds = [] }
    let (_ : int64) =
      Inserts.insertAndApplyOps
        store
        [ PT.PackageOp.AddFn clockFn
          PT.PackageOp.SetName(loc "readsClock", PT.PackageFn clockFn.hash, None) ]
    let! hash =
      storeUnevaluated "callsClock" (eApply (ePackageFn clockHash) [] [ eUnit () ])
    refusedAsImpure "a clock read one call down" (failureOf hash)
    let! stillNull = isUnevaluated hash
    Expect.isTrue stillNull "the value stays unevaluated"
  }

let testFirstReadKeepsTheResult =
  testTask
    "a value is evaluated at its first read, not when it is stored or the store grows" {
    let! hash = storeUnevaluated "firstRead" (eTuple (eInt64 40L) (eInt64 2L) [])
    let _ = Seed.growIfNeeded store ignore<string>
    Expect.isNone (kept hash) "storing it and growing the store leave it unevaluated"

    match read hash with
    | Some value ->
      Expect.equal
        value.body
        (RT.DTuple(RT.DInt64 40L, RT.DInt64 2L, []))
        "the first read"
    | None -> failtest "the value reads"
    Expect.equal
      (kept hash)
      (Some(RT.DTuple(RT.DInt64 40L, RT.DInt64 2L, [])))
      "and its result is kept"
  }

let testLaterReadsUseTheKeptResult =
  testTask "a later read gets the kept result and does not evaluate again" {
    let! hash = storeUnevaluated "keptRead" (eInt64 1L)
    let _ = read hash
    // Replace what is kept: a read that evaluated again would answer 1.
    let (PT.Hash h) = hash
    Sql.query store "UPDATE package_values SET rt_dval = NULL WHERE hash = @hash"
    |> Sql.parameters [ "hash", Sql.string h ]
    |> Sql.executeStatement
    let _ =
      LibDB.RuntimeTypes.Value.keep
        store
        (fun _ _ -> ())
        (RT.Hash h)
        (RT.DInt64 2L)
        1L
    let uncached = { pmRT with getValue = LibDB.RuntimeTypes.Value.get store }
    match
      LibExecution.Execution.packageValues
        store
        (localBuiltIns pmPT)
        uncached
        testHost
        (RT.Hash h)
    with
    | Some value -> Expect.equal value.body (RT.DInt64 2L) "the kept result"
    | None -> failtest "the value reads"
  }

let testStepsAreKeptWithTheResult =
  testTask
    "a value's result is kept with the interpreter steps it took, the same each time" {
    let! hash = storeUnevaluated "counted" (eTuple (eInt64 41L) (eInt64 1L) [])
    let (PT.Hash h) = hash
    let _ = read hash
    let first = LibDB.RuntimeTypes.Value.cost store (RT.Hash h)
    Expect.isTrue
      (first |> Option.exists (fun (steps, size) -> steps > 0L && size = 16L))
      $"steps and size are kept: {first}"

    Sql.query store "UPDATE package_values SET rt_dval = NULL WHERE hash = @hash"
    |> Sql.parameters [ "hash", Sql.string h ]
    |> Sql.executeStatement
    let uncached = { pmRT with getValue = LibDB.RuntimeTypes.Value.get store }
    LibExecution.Execution.packageValues
      store
      (localBuiltIns pmPT)
      uncached
      testHost
      (RT.Hash h)
    |> ignore<Option<RT.PackageValue.PackageValue>>
    Expect.equal
      (LibDB.RuntimeTypes.Value.cost store (RT.Hash h))
      first
      "and the same again"
  }

let testANewBodyIsEvaluatedAgain =
  testTask
    "a value whose body changes is evaluated again, and the old result stays with the old body" {
    let! first = storeUnevaluated "edited" (eInt64 1L)
    let _ = read first
    let! second = storeUnevaluated "edited" (eInt64 2L)
    Expect.isNone (kept second) "the new body has no result yet"
    match read second with
    | Some value -> Expect.equal value.body (RT.DInt64 2L) "the new body's result"
    | None -> failtest "the new body reads"
    Expect.equal (kept first) (Some(RT.DInt64 1L)) "the old body keeps its own"
  }

let testTheOpCarriesOnlyTheBody =
  testTask "the op that adds a value carries its body, never its result" {
    let value = makeValue (eInt64 7L)
    let op = PT.PackageOp.AddValue value
    let (_ : int64) =
      Inserts.insertAndApplyOps
        store
        [ op; PT.PackageOp.SetName(loc "carried", PT.PackageValue value.hash, None) ]
    let opBlob () =
      Sql.query store "SELECT op_blob FROM package_ops WHERE id = @id"
      |> Sql.parameters [ "id", Sql.string (string (Inserts.computeOpHash op)) ]
      |> Sql.executeRow (fun read -> read.bytes "op_blob")
    let before = opBlob ()
    let _ = read value.hash
    Expect.isSome (kept value.hash) "the value was evaluated"
    Expect.equal (opBlob ()) before "reading it leaves its op as it was"
    Expect.equal
      (BS.PT.PackageOp.deserialize (Inserts.computeOpHash op) before)
      op
      "which holds the body alone"
  }

// testSequenced because these share one store.
let tests =
  testSequenced
  <| testList
    "PermissionEscape"
    [ testEffectIsRefused
      testPureBodyIsEvaluated
      testEffectInCalledFnIsRefused
      testFirstReadKeepsTheResult
      testLaterReadsUseTheKeptResult
      testANewBodyIsEvaluatedAgain
      testStepsAreKeptWithTheResult
      testTheOpCarriesOnlyTheBody ]
