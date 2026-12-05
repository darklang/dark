/// Tests for LibDB.Seed.rebuildProjections: the projection tables are *regenerable from the op log* — drop
/// them, re-fold package_ops, and they come back identical. The op log (package_ops) is canonical, untouched.
module Tests.OpsProjections

open Expecto

open System.Threading.Tasks

open Prelude

open Microsoft.FSharp.Reflection

open Fumble
open LibDB.Sqlite
open TestUtils.TestUtils

module Seed = LibDB.Seed
module PT = LibExecution.ProgramTypes
module RT = LibExecution.RuntimeTypes
module PT2RT = LibExecution.ProgramTypesToRuntimeTypes
module PackageRefs = LibExecution.PackageRefs

let sourceRefsBeforeLowering =
  test "a source reload initializes refs before lowering and refreshes builtin types" {
    let optionHash = String.replicate 64 "a"
    let resultHash = String.replicate 64 "b"
    let checkFailureHash = String.replicate 64 "c"
    let addHash = String.replicate 64 "d"
    let named modules name target =
      PT.PackageOp.SetName(
        { owner = "Darklang"; modules = modules; name = name },
        target,
        None
      )
    try
      PackageRefs.setHashes Map.empty
      // Parsing constructs builtins before the first load has any refs.
      Builtins.Matter.Libs.PM.AtRestCheckGuard.builtins () |> ignore<RT.Builtins>
      LibDB.PackageRefsGenerator.initializeFromOps
        [ named [ "Stdlib"; "Option" ] "Option" (PT.PackageType(PT.Hash optionHash))
          named [ "Stdlib"; "Result" ] "Result" (PT.PackageType(PT.Hash resultHash))
          named
            [ "LanguageTools"; "AtRestTypeChecker" ]
            "CheckFailure"
            (PT.PackageType(PT.Hash checkFailureHash))
          named [ "Stdlib" ] "Add" (PT.PackageTrait(PT.Hash addHash)) ]

      Expect.equal
        (PT2RT.InfixFnName.toRT PT.FQFnName.Unknown PT.ArithmeticPlus)
        (RT.FQFnName.TraitMethod
          { trait_ = RT.Hash addHash; method_ = "add"; implFn = RT.FQFnName.Unknown })
        "operators must use trait dispatch on the first load"

      let optionName = PT.FQTypeName.Package(PT.Hash optionHash)
      let expected =
        PT2RT.UnwrapReturnCheck.fromReturnType (
          PT.TCustomType(PT.NameResolution.ok optionName, [ PT.TInt64 ])
        )
      let instructions : RT.Instructions =
        { registerCount = 2; instructions = [ RT.Unwrap(1, 0, None) ]; resultIn = 1 }
      Expect.equal
        (PT2RT.UnwrapReturnCheck.applyToInstructions expected instructions)
          .instructions
        [ RT.Unwrap(1, 0, Some(RT.FQTypeName.fqPackage optionHash)) ]
        "unwrap must retain its expected container type on the first load"

      let guard = Builtins.Matter.Libs.PM.AtRestCheckGuard.builtins ()
      Expect.equal
        guard.fns[RT.FQFnName.builtin "atRestCheckGuarded" 0].returnType
        (RT.TypeReference.result
          (RT.TVariable "b")
          (RT.TCustomType(
            RT.NameResolution.ok (RT.FQTypeName.fqPackage checkFailureHash),
            []
          )))
        "checker metadata must use the newly loaded type identities"
    finally
      PackageRefs.reloadHashes ()
  }

let private countRows (table : string) : Task<int64> =
  Sql.query $"SELECT COUNT(*) as n FROM {table}"
  |> Sql.executeRow (fun read -> read.int64 "n")
  |> Task.FromResult


let removedPackageRefs =
  testTask "package refs drop removed content and retain location-less aliases" {
    let alias = "type/Tests.AliasWithoutLocation"
    let removed = "type/Tests.RemovedDeclaration"
    let optionHash = PackageRefs.Type.Stdlib.option ()
    let retained =
      LibDB.PackageRefsGenerator.retainStoredReferences (
        Map.ofList [ alias, optionHash; removed, String.replicate 64 "0" ]
      )
    Expect.equal
      retained
      (Map.ofList [ alias, optionHash ])
      "an alias can share stored content, but an absent declaration cannot remain pinned"
  }


let hardenedPinsRepinUnderANewHashScheme =
  test
    "hardened pins re-pin under a new hash scheme, and refuse to move under the same one" {
    let option = "type/Stdlib.Option.Option"
    let current = $"# hash scheme {LibSerialization.Hashing.Hashing.scheme}"
    let merged = [ option, "new" ]
    Expect.equal
      (LibDB.PackageRefsGenerator.movedHardenedPins [| $"{option}|old" |] merged)
      []
      "pins from before the scheme marker re-pin"
    Expect.equal
      (LibDB.PackageRefsGenerator.movedHardenedPins
        [| "# hash scheme 0"; $"{option}|old" |]
        merged)
      []
      "pins from an older scheme re-pin"
    Expect.equal
      (LibDB.PackageRefsGenerator.movedHardenedPins
        [| current; $"{option}|old" |]
        merged)
      [ option, "old", "new" ]
      "a move under the same scheme is refused"
  }


/// A content fingerprint of the projections: the sorted set of every projected item's hash. Two folds that
/// produce the same fingerprint produced the same projections (down to identity), regardless of row order or
/// nondeterministic columns like `location_id`.
let private itemHashes () : Task<string> =
  task {
    let q (table : string) =
      Sql.query $"SELECT hash FROM {table} ORDER BY hash"
      |> Sql.executeRows (fun read -> read.string "hash")
    let fns = q "package_functions"
    let typs = q "package_types"
    let vals = q "package_values"
    return String.concat "\n" (fns @ typs @ vals)
  }


/// The fingerprint that decides what your code MEANS: which NAME binds which hash, whether that binding
/// is still live, what calls what, and which propagation decisions stand.
///
/// `itemHashes` above compares the ITEMS a fold produced. Two folds can agree on every item and disagree
/// about what the names point at, and it is the names that decide which code runs.
///
/// `locations.source` is deliberately NOT in here. It records what PUT a binding there -- an op you
/// typed, propagation following your edit, a human resolving a conflict -- and is passed in by whoever
/// calls the fold rather than derived from the ops, so a re-fold marks everything `op`. Measured on a
/// store carrying edits, propagation, a pin, a branch, a merge and a deprecation, that column is the
/// ONLY thing a re-fold changes, one row out of 35,954. Putting it in this fingerprint would assert a
/// property the design does not have.
let private bindingFingerprint () : Task<string> =
  task {
    let locs =
      Sql.query
        """
        SELECT owner, modules, name, item_hash, (live = 0) AS gone,
               COALESCE(previous, '') AS prev
        FROM locations
        ORDER BY owner, modules, name, item_hash
        """
      |> Sql.executeRows (fun read ->
        let o = read.string "owner"
        let m = read.string "modules"
        let n = read.string "name"
        let h = read.string "item_hash"
        let gone = read.int64 "gone"
        // `previous` is what conflict detection compares to decide that two sides moved the same
        // parent, so a fold that stopped writing it would break detection while every hash still
        // matched. In the fingerprint for that reason.
        let prev = read.string "prev"
        $"LOC {o}.{m}.{n} {h} gone={gone} prev={prev}")

    let deps =
      Sql.query
        """
        SELECT item_hash,
               COALESCE(depends_on_owner, '') AS o,
               COALESCE(depends_on_modules, '') AS m,
               depends_on_name AS n
        FROM package_dependencies
        ORDER BY item_hash, o, m, n
        """
      |> Sql.executeRows (fun read ->
        let h = read.string "item_hash"
        let o = read.string "o"
        let m = read.string "m"
        let n = read.string "n"
        $"DEP {h} -> {o}.{m}.{n}")

    return String.concat "\n" (locs @ deps)
  }


/// A re-fold reproduces the BINDINGS, not merely the same number of them.
///
/// The neighbouring determinism test compares row COUNTS across two rebuilds. That catches a fold that
/// drops rows and misses a fold that binds a name to the wrong hash, which is the failure that changes
/// what runs. This compares the ORIGINAL projections against a re-fold of the same log, by content.
let refoldReproducesBindings =
  testTask "a re-fold reproduces every name binding, not just the item set" {
    let! (before : string) = bindingFingerprint ()
    Expect.isFalse (before = "") "there are bindings to compare (not a vacuous test)"

    let reapplied = Seed.rebuildProjections ()
    Expect.isTrue (reapplied > 0L) "the log was actually re-folded"

    let! (after : string) = bindingFingerprint ()
    Expect.equal
      after
      before
      "every name binds the same hash after a re-fold, with the same liveness, edges and policy"
  }


/// Two rebuilds of the same log give the same projections: the same row counts and the exact set of
/// projected item hashes. This is what makes "drop the projections and re-fold" safe.
let rebuildIsDeterministic =
  testTask
    "rebuildProjections deterministically regenerates projections from the op log" {
    // package_blobs is canonical content — a rebuild must never touch it
    let! blobsBefore = countRows "package_blobs"

    // drop the regenerable projections + re-fold the entire op log
    let reapplied = Seed.rebuildProjections ()
    Expect.isTrue (reapplied > 0L) "ops were re-folded"
    let! fns1 = countRows "package_functions"
    let! locs1 = countRows "locations"
    let! fp1 = itemHashes ()
    Expect.isTrue (fns1 > 0L) "projections regenerated (non-empty) from the op log"
    Expect.isTrue (String.length fp1 > 0) "non-vacuous: the projections have content"

    // a SECOND rebuild reproduces the EXACT same projections — the rebuild is a deterministic function of the
    // op log. (Robust to other tests mutating the shared DB: we compare two rebuilds of the *current* log.)
    let _ = Seed.rebuildProjections ()
    let! fns2 = countRows "package_functions"
    let! locs2 = countRows "locations"
    let! fp2 = itemHashes ()
    Expect.equal
      fns2
      fns1
      "package_functions: a re-rebuild reproduces the same projection"
    Expect.equal locs2 locs1 "locations: a re-rebuild reproduces the same projection"
    Expect.equal
      fp2
      fp1
      "the exact set of projected item hashes is identical across a re-fold"

    // canonical content (package_blobs) is NOT a projection — untouched across rebuilds
    let! blobsAfter = countRows "package_blobs"
    Expect.equal
      blobsAfter
      blobsBefore
      "package_blobs (canonical content) preserved, not dropped"
  }

/// A fixed op hashes to a fixed value.
///
/// The companion to `opIdIsItsContentHash`, covering the one thing that test cannot: if the hash function
/// itself changed, the store would be rebuilt under the new definition and both would agree on a different
/// answer.
///
/// This pins the function to a literal, and is meant to fail when someone changes how ops are hashed. That
/// failure is the point: the id is an op's identity, so changing it means every existing store's ids stop
/// matching their content, peers disagree about which ops they hold, and `INSERT OR IGNORE` stops deduping.
/// If you meant it, update the literal and plan a migration.
///
/// A `SetName` rather than an `AddFn`, deliberately: it carries no expression tree, so this pins op hashing
/// and not the whole AST serializer.
let opHashingIsStable =
  test "a fixed op hashes to a fixed value" {
    let op =
      PT.PackageOp.SetName(
        { owner = "GoldenTest"; modules = [ "Hashing" ]; name = "pinned" },
        PT.Reference.PackageFn(
          PT.Hash "1111111111111111111111111111111111111111111111111111111111111111"
        ),
        None
      )

    let (PT.Hash actual) = LibSerialization.Hashing.Hashing.computeOpHash op

    Expect.equal
      actual
      // Pinned against the current encoding: a `Hash` is written as 32 raw bytes, not 64 hex
      // characters, and content hashes are computed over that same encoding, so an encoding change
      // re-hashes the whole tree. Moving this literal deliberately, alongside such a change, is
      // fine. Moving without one is the bug this test exists to catch.
      "bfeacb4169905ee16297bf3eb231af8402fa1391ff6bb60197a9452362d236e6"
      "op hashing changed. See this test's comment before updating the literal."
  }

/// The claim everything else rests on: an op's id IS its content.
///
/// Every argument in this design leans on it. `INSERT OR IGNORE` dedups a re-add because the id collides.
/// Two machines authoring identical bytes produce one row rather than two. A projection can be dropped and
/// re-folded because the log is addressed by content rather than by insertion order.
///
/// Checks every row rather than a sample, because the interesting failure is one op, not a trend.
///
/// Derives the expected id from `Hashing.computeOpHash` and the documented truncation, NOT by calling
/// `Inserts.computeOpHash`. That distinction is the whole test: the store is re-folded before every run, so
/// every id in it was minted by `Inserts.computeOpHash` moments earlier, and a test that recomputes with
/// that same function compares it against itself: break the truncation and the self-comparing form
/// still passes.
///
/// It cannot catch a change to `Hashing.computeOpHash` itself, since the store would be rebuilt under the
/// new definition. `opHashingIsStable` pins that against a literal.
let opIdIsItsContentHash =
  testTask "every op's stored id is the first 16 bytes of its content hash" {
    let rows =
      Sql.query "SELECT id, op_blob FROM package_ops"
      |> Sql.executeRows (fun read -> (read.uuid "id", read.bytes "op_blob"))

    Expect.isGreaterThan (List.length rows) 0 "there are ops to check"

    // Skips what this build cannot decode, which is the rule every reader of the log follows: a store
    // holds ops it did not write (a peer's newer format, a bundle's undecodable record kept on purpose),
    // and a test that hard-deserializes every row fails on THEM rather than on what it is asserting.
    let mismatched =
      rows
      |> List.choose (fun (id, blob) ->
        match
          LibSerialization.Binary.Serialization.PT.PackageOp.tryDeserialize id blob
        with
        | None -> None
        | Some op ->
          let (LibExecution.ProgramTypes.Hash h) =
            LibSerialization.Hashing.Hashing.computeOpHash op
          let bytes : byte[] = System.Convert.FromHexString(h : string)
          let recomputed = System.Guid(bytes[0..15])
          if recomputed = id then None else Some(id, recomputed))

    match mismatched with
    | [] -> ()
    | (stored, recomputed) :: _ ->
      Expect.equal
        (List.length mismatched)
        0
        $"{List.length mismatched} op(s) are stored under an id that isn't their content hash; first is {stored}, whose blob hashes to {recomputed}"
  }

let originTsStrictlyIncreasing =
  // The authoring stamp behind the timestamp-LWW: locally-inserted ops must get a STRICTLY-increasing
  // origin_ts, even within one wall-clock millisecond — otherwise two sequential SetNames to the same name
  // would tie and be reordered by content hash (a later edit could lose its own location).
  test
    "origin_ts stamps are strictly increasing (sequential local edits never tie the LWW)" {
    let stamps = List.init 100 (fun _ -> LibDB.Inserts.nextOriginTs ())
    Expect.equal stamps (List.sort stamps) "stamps are monotonic (non-decreasing)"
    Expect.equal
      (List.length (List.distinct stamps))
      100
      "stamps are strictly distinct — no ties even across a burst within one millisecond"
  }

let durableReleaseCarriesForward =
  // THE POINT, end to end: change the schema under a store WITHOUT losing authored work. The op log is
  // canonical, so you migrate the LOG and never the derived tables -- drop the projections, re-fold them from
  // that same log, and every item comes back with the same hash.
  testTask
    "a schema change keeps your work: the op log is carried forward and the projections re-fold identically" {
    let! opsBefore = countRows "package_ops"
    let! blobsBefore = countRows "package_blobs"
    let! branchesBefore = countRows "branches"
    let! commitsBefore = countRows "commits"
    Expect.isTrue
      (opsBefore > 0L)
      "there is authored work to migrate (not a vacuous test)"
    let! fpBefore = itemHashes ()

    execSql
      "CREATE INDEX IF NOT EXISTS idx_release_migration_demo ON package_ops(origin_ts)"

    let _ = Seed.rebuildProjections ()

    let! opsAfter = countRows "package_ops"
    let! blobsAfter = countRows "package_blobs"
    let! branchesAfter = countRows "branches"
    let! commitsAfter = countRows "commits"
    let! fpAfter = itemHashes ()
    Expect.equal
      opsAfter
      opsBefore
      "the authored op log is PRESERVED across the migration — nothing lost"
    Expect.equal blobsAfter blobsBefore "canonical content (package_blobs) preserved"
    Expect.equal branchesAfter branchesBefore "branches preserved across a re-fold"
    Expect.equal commitsAfter commitsBefore "commits preserved across a re-fold"
    Expect.equal
      fpAfter
      fpBefore
      "projections re-fold IDENTICALLY in the new Release — same items"

    let idxExists =
      Sql.query
        "SELECT COUNT(*) as n FROM sqlite_master WHERE type='index' AND name='idx_release_migration_demo'"
      |> Sql.executeRow (fun read -> read.int64 "n")
    Expect.equal idxExists 1L "the Release's schema change actually landed"

    // leave the shared store as we found it
    execSql "DROP INDEX IF EXISTS idx_release_migration_demo"
  }

let invalidReferenceSnapshotsAreRejectedBeforeStorage =
  testTask "invalid and protected reference snapshots are rejected before storage" {
    let location : PT.PackageLocation =
      { owner = "Darklang"; modules = [ "Stdlib"; "List" ]; name = "head" }
    let hash = LibDB.ProgramTypes.Fn.find PT.BranchId.Main location
    let hash =
      hash |> Option.defaultWith (fun () -> failtest "missing List.head fixture")
    let target = PT.PackageFn hash
    let names = LibDB.ReferenceNamesContent.storedNames target
    let names =
      names |> Option.defaultWith (fun () -> failtest "missing head content")
    Expect.isNonEmpty names "the fixture has references to validate"
    let own : PT.PackageLocation =
      { owner = "Tests"
        modules = [ "SnapshotValidation" ]
        name = System.Guid.NewGuid().ToString("N") }
    let ownNew = { own with name = own.name + "Moved" }
    let invalid = PT.PackageOp.SetReferenceNames(own, target, [], None)
    let protectedOp = PT.PackageOp.SetReferenceNames(location, target, names, None)
    let nested =
      PT.PackageOp.Rename(
        own,
        ownNew,
        target,
        [ { location = location; target = target; names = names; restating = None } ],
        "invalid-owner"
      )
    let nestedInvalid =
      PT.PackageOp.Rename(
        own,
        ownNew,
        target,
        [ { location = own; target = target; names = []; restating = None } ],
        "invalid-content"
      )
    let restore location names =
      PT.PackageOp.Decision(
        System.Guid.NewGuid().ToString(),
        location,
        "undo",
        PT.DecisionKind.Restore(System.Guid.NewGuid(), target, names)
      )
    let valid =
      LibDB.ReferenceNamesContent.validate
        [ PT.PackageOp.Rename(
            own,
            ownNew,
            target,
            [ { location = ownNew; target = target; names = names; restating = None } ],
            "valid-content"
          )
          restore own names ]
    Expect.isNone valid "valid rename and restore snapshots pass validation"
    let validProtected = LibDB.ReferenceNamesContent.validate [ protectedOp ]
    Expect.isNone
      validProtected
      "content validation leaves reserved-owner policy to the write paths"
    let branch = PT.BranchId.Id(System.Guid.NewGuid())
    LibDB.Branches.registerIfNew
      branch
      ("snapshot-validation-" + branch.Guid.ToString("N"))
      PT.BranchId.Main
    let! before = countRows "package_ops"
    let protectedRename =
      PT.PackageOp.Rename(location, ownNew, target, [], "protected-source")
    let protectedDestination =
      PT.PackageOp.Rename(own, location, target, [], "protected-destination")
    let protectedOverride =
      PT.PackageOp.Decision(
        System.Guid.NewGuid().ToString(),
        location,
        "test",
        PT.DecisionKind.Override target
      )
    let expectRejected label (write : unit -> int64) =
      task {
        let mutable rejected = false
        try
          write () |> ignore<int64>
        with _ ->
          rejected <- true
        Expect.isTrue rejected label
      }
    for op in
      [ invalid
        protectedOp
        nested
        nestedInvalid
        restore own []
        restore location names
        protectedRename
        protectedDestination
        protectedOverride
        PT.PackageOp.Unbind(location, None)
        PT.PackageOp.SetName(location, target, None) ] do
      let result = LibDB.Inserts.insertUntrustedOps PT.BranchId.Main [ op ]
      match result with
      | Error _ -> ()
      | Ok _ -> failtest "invalid reference metadata was accepted"
      let onBranch = LibDB.Inserts.insertUntrustedOps branch [ op ]
      match onBranch with
      | Error _ -> ()
      | Ok _ -> failtest "a branch write accepted invalid reference metadata"
    let invalidPropagation =
      PT.PackageOp.SetReferenceNames(location, target, [], None)
    do!
      expectRejected "propagation still validates declaration content" (fun () ->
        LibDB.Inserts.authorOn branch "propagation" [ invalidPropagation ])
    let! after = countRows "package_ops"
    Expect.equal after before "rejected snapshots never enter the log"
    let trusted =
      PT.PackageOp.SetReferenceNames(
        location,
        target,
        names,
        Some(branch.Guid.ToString("N"))
      )
    let inserted = LibDB.Inserts.authorOn branch "propagation" [ trusted ]
    Expect.equal
      inserted
      1L
      "propagation can update bundled callers' reference names"
    let trustedId = LibDB.Inserts.computeOpHash trusted
    let parameters = [ [ "id", Sql.uuid trustedId ] ]
    Sql.executeTransactionSync
      [ "DELETE FROM package_ops WHERE id = @id", parameters ]
    |> ignore<List<int>>
    Sql.query "DELETE FROM branches WHERE id = @id"
    |> Sql.parameters [ "id", Sql.string (string branch) ]
    |> Sql.executeStatement
  }

let committedBindingsSurviveMainDraftSuppression =
  testTask "a newer main draft leaves the committed binding a branch reads in place" {
    let location : PT.PackageLocation =
      { owner = "Tests"
        modules = [ "CommittedLog" ]
        name = System.Guid.NewGuid().ToString("N") }
    let target digit = PT.PackageFn(PT.Hash(String.replicate 64 digit))
    let baseline = PT.PackageOp.SetName(location, target "a", None)
    let draft = PT.PackageOp.SetName(location, target "c", None)
    let incoming = PT.PackageOp.SetName(location, target "b", None)
    let write stamp committed op =
      LibDB.Inserts.inTransaction (fun ctx ->
        LibDB.Inserts.storeAndFoldOn
          ctx
          PT.BranchId.Main
          "op"
          (fun _ -> stamp)
          (fun _ -> committed)
          [ op ])
    let _ = write "2026-11-03T00:00:00.010Z" (Some "baseline") baseline
    let _ = write "2026-11-03T00:00:00.030Z" None draft
    let _ = write "2026-11-03T00:00:00.020Z" (Some "merged") incoming
    let name : LibDB.ScmBindings.Name =
      { owner = "Tests"; modules = "CommittedLog"; name = location.name }
    let committedHash () =
      task {
        let rows =
          LibDB.ScmBindings.query (
            LibDB.ScmBindings.CommittedAt(PT.BranchId.Main, [ name ])
          )
        return rows |> List.tryHead |> Option.map _.hash
      }
    let! committed = committedHash ()
    Expect.equal
      committed
      (Some(String.replicate 64 "b"))
      "main's committed layer holds the merged binding under its newer draft"
    let branch = System.Guid.NewGuid()
    let code =
      $"Darklang.SCM.PackageOps.liveBindingFor(Stdlib.Result.withDefault(Stdlib.Uuid.parse(\"{branch}\"), Darklang.SCM.Branch.mainBranchId), Darklang.LanguageTools.ProgramTypes.PackageLocation {{ owner = \"Tests\", modules = [\"CommittedLog\"], name = \"{location.name}\" }}) |> Stdlib.Option.map(fun binding -> binding.hash)"
    let! result = evalDarkExpr code
    match result with
    | Ok(RT.DEnum(_, _, _, "Some", [ RT.DString hash ])) ->
      Expect.equal hash (String.replicate 64 "b") "the Dark branch reader agrees"
    | other -> failtestf "unexpected committed binding: %A" other
    for op in [ baseline; draft; incoming ] do
      Sql.query
        "DELETE FROM locations WHERE op_id = @id; DELETE FROM package_ops WHERE id = @id"
      |> Sql.parameters
        [ "id", Sql.string (string (LibDB.Inserts.computeOpHash op)) ]
      |> Sql.executeStatement
    LibDB.Caching.invalidateAll ()
  }

let schemaColumnAdditionsAreRepeatable =
  testTask "dated schema column additions preserve rows and can run twice" {
    Sql.query
      "CREATE TABLE schema_column_test (id INTEGER PRIMARY KEY); INSERT INTO schema_column_test VALUES (1)"
    |> Sql.executeStatement
    try
      let schema =
        "ALTER TABLE schema_column_test ADD COLUMN kind TEXT NOT NULL DEFAULT 'unknown';
         CREATE INDEX IF NOT EXISTS idx_schema_column_test_kind ON schema_column_test(kind);"
      LibDB.Releases.applySchemaTables schema
      LibDB.Releases.applySchemaIndexes schema
      LibDB.Releases.applySchemaTables schema
      LibDB.Releases.applySchemaIndexes schema
      let kind =
        Sql.query "SELECT kind FROM schema_column_test WHERE id = 1"
        |> Sql.executeRow (fun r -> r.string "kind")
      Expect.equal kind "unknown" "the existing row survives with its column default"
    finally
      Sql.query "DROP TABLE schema_column_test" |> Sql.executeStatement
  }


let operationKindsBackfillFromTheLog =
  testTask
    "operation kind backfill preserves canonical bytes and indexes reference metadata" {
    let id = System.Guid.NewGuid()
    let location : PT.PackageLocation =
      { owner = "Tests"; modules = [ "OpKind" ]; name = "caller" }
    let op =
      PT.PackageOp.SetReferenceNames(
        location,
        PT.PackageFn(PT.Hash(String.replicate 64 "a")),
        [],
        None
      )
    let blob = LibSerialization.Binary.Serialization.PT.PackageOp.serialize id op
    Sql.query
      "INSERT INTO package_ops (id, branch_id, authored_on, op_blob, origin_ts)
       VALUES (@id, @main, @main, @blob, '2026-11-03T00:00:00.000Z')"
    |> Sql.parameters
      [ "id", Sql.uuid id
        "blob", Sql.bytes blob
        "main", Sql.string (string PT.BranchId.Main) ]
    |> Sql.executeStatement
    try
      LibDB.Releases.runPending ()
      // Simulate an operation that becomes readable after the migration was
      // recorded. Startup must classify it without rerunning that migration.
      Sql.query "UPDATE package_ops SET op_kind = 'unknown' WHERE id = @id"
      |> Sql.parameters [ "id", Sql.uuid id ]
      |> Sql.executeStatement
      LibDB.Releases.runPending ()
      let (kind, stored) =
        Sql.query "SELECT op_kind, op_blob FROM package_ops WHERE id = @id"
        |> Sql.parameters [ "id", Sql.uuid id ]
        |> Sql.executeRow (fun r -> r.string "op_kind", r.bytes "op_blob")
      Expect.equal kind "reference-names" "old rows become discoverable by kind"
      Expect.equal
        stored
        blob
        "classification never rewrites the canonical operation"
    finally
      Sql.query "DELETE FROM package_ops WHERE id = @id"
      |> Sql.parameters [ "id", Sql.uuid id ]
      |> Sql.executeStatement
  }


let unreadableReferenceMetadataIsRetained =
  testTask "reference-name reads skip unreadable operations without deleting them" {
    let before = LibDB.ReferenceNames.load PT.BranchId.Main
    let id = System.Guid.NewGuid()
    Sql.query
      "INSERT INTO package_ops (id, branch_id, authored_on, op_blob, op_kind, origin_ts)
       VALUES (@id, @main, @main, @blob, 'rename', '2026-11-03T00:00:00.000Z')"
    |> Sql.parameters
      [ "id", Sql.uuid id
        "blob", Sql.bytes [| 0uy |]
        "main", Sql.string (string PT.BranchId.Main) ]
    |> Sql.executeStatement
    try
      let after = LibDB.ReferenceNames.load PT.BranchId.Main
      Expect.equal
        after
        before
        "an unreadable operation leaves known reference names intact"
      let retained =
        Sql.query "SELECT 1 FROM package_ops WHERE id = @id"
        |> Sql.parameters [ "id", Sql.uuid id ]
        |> Sql.executeExists
      Expect.isTrue retained "the original operation stays in the log"
    finally
      Sql.query "DELETE FROM package_ops WHERE id = @id"
      |> Sql.parameters [ "id", Sql.uuid id ]
      |> Sql.executeStatement
      LibDB.Caching.invalidateAll ()
  }

/// The fold's mark counts an op applied only once something folded it: an op still waiting when an
/// author moves the mark past it keeps waiting, and so does an op stored after the newest one went.
let appliedMarkCoversOnlyWhatFolded =
  testTask "an op nothing folded never counts as applied" {
    let insert () : Task<System.Guid> =
      task {
        let id = System.Guid.NewGuid()
        Sql.query
          "INSERT INTO package_ops (id, branch_id, authored_on, op_blob, origin_ts)
           VALUES (@id, @main, @main, @blob, '2026-11-09T00:00:00.000Z')"
        |> Sql.parameters
          [ "id", Sql.uuid id
            "blob", Sql.bytes [| 0uy |]
            "main", Sql.string (string PT.BranchId.Main) ]
        |> Sql.executeStatement
        return id
      }
    let applied (id : System.Guid) : bool =
      Sql.query
        $"SELECT 1 FROM package_ops WHERE id = @id AND {LibDB.AppliedOps.isApplied}"
      |> Sql.parameters [ "id", Sql.uuid id ]
      |> Sql.executeExists
    let run (sql : string) = Sql.query sql |> Sql.executeStatement
    let remove (id : System.Guid) =
      Sql.query "DELETE FROM package_ops WHERE id = @id"
      |> Sql.parameters [ "id", Sql.uuid id ]
      |> Sql.executeStatement

    let! waiting = insert ()
    // An author's save, as `Inserts.storeAndFoldOn` brackets it.
    run LibDB.AppliedOps.holdPending
    let! saved = insert ()
    run LibDB.AppliedOps.coverAll
    let savedIsApplied = applied saved
    remove saved
    let! later = insert ()
    try
      Expect.isTrue savedIsApplied "the saved op counts as applied"
      Expect.isFalse (applied waiting) "the op that was waiting still waits"
      Expect.isFalse
        (applied later)
        "an op stored after the newest went is not covered"
    finally
      remove waiting
      remove later
  }

let registryCoversProjections =
  // The COUNT is in the name on purpose: adding a projection to the registry without adding it here
  // is exactly the drift this catches.
  test "the projection registry covers exactly the 10 regenerable projections" {
    Expect.equal
      (List.sort Seed.projectionTables)
      (List.sort
        [ "package_functions"
          "package_types"
          "package_values"
          "package_traits"
          "package_trait_impls"
          "package_tests"
          "locations"
          "package_dependencies"
          "deprecations"
          "location_docs" ])
      "the registry's tables are exactly Seed.export's stripped projections (incl. deprecations)"
  }

/// `scripts/testing/check-store-bindings` re-folds a store with its own copy of the registry.
let bindingsCheckClearsEveryProjection =
  test "the bindings check re-folds every projection" {
    let script =
      System.IO.File.ReadAllText(
        System.IO.Path.Combine(
          LibConfig.Dirs.sourceRootDir,
          "scripts/testing/check-store-bindings"
        )
      )
    let from = script.IndexOf("PROJECTIONS=\"") + "PROJECTIONS=\"".Length
    let listed =
      script
        .Substring(from, script.IndexOf('"', from) - from)
        .Split([| ' '; '\n' |], System.StringSplitOptions.RemoveEmptyEntries)
      |> List.ofArray
    Expect.equal
      (List.sort listed)
      (List.sort Seed.projectionTables)
      "the same tables"
  }

let noCanonicalInDropSet =
  // A schema change keeps your work: the bootstrap drops ONLY `projectionTables` and re-folds the op log, so
  // the authored, canonical data must NEVER appear in that drop-set. If it did, a schema bump would delete it.
  testTask
    "a schema change never drops the op log: no canonical table is in the projection drop-set" {
    let canonical =
      [ "package_ops" // the authored op log — the truth
        "package_blobs" // canonical content (op-playback never writes it)
        "branches"
        "branch_name_bases"
        "commits"
        "conflicts"
        "config_v0" // this install's own settings: its identity, the branch it is on
        "accounts_v0" ]

    // A name that does not exist asserts nothing, and reads exactly like one that does, so the
    // list is checked against the schema before it is used.
    let live =
      Sql.query
        "SELECT name FROM sqlite_master WHERE type = 'table' AND name NOT LIKE 'sqlite_%'"
      |> Sql.executeRows (fun read -> read.string "name")
    let missing = canonical |> List.filter (fun t -> not (List.contains t live))
    Expect.isEmpty
      missing
      $"these are named as canonical but no such table exists: {missing}"

    canonical
    |> List.iter (fun t ->
      Expect.isFalse
        (List.contains t Seed.projectionTables)
        $"{t} is canonical and must NOT be in the projection drop-set (it would be lost on a schema change)")
  }

/// Every `PackageOp` case has an arm in the Dark pretty-printer.
///
/// Reflection over the F# DU on one side, text on the other, because the Dark side has no exhaustiveness
/// check to hook. Adding a case fails this until the printer learns it.
let everyPackageOpCaseIsPrintable =
  testTask "every PackageOp case has a pretty-printer arm" {
    let printer =
      System.IO.Path.Combine(
        "..",
        "packages",
        "darklang",
        "prettyPrinter",
        "programTypes.dark"
      )

    let lines = System.IO.File.ReadAllLines printer

    // Just the body of `let packageOp`, so a mention of a case name elsewhere in the file does not
    // count as handling it.
    let start =
      lines |> Array.findIndex (fun l -> l.Trim().StartsWith "let packageOp")

    let indent = lines[start].Length - lines[start].TrimStart().Length

    let finish =
      lines
      |> Array.skip (start + 1)
      |> Array.tryFindIndex (fun l ->
        let t = l.TrimStart()
        t.StartsWith "let " && (l.Length - t.Length) <= indent)
      |> Option.map (fun i -> start + 1 + i)
      |> Option.defaultValue lines.Length

    let body = lines[start .. finish - 1] |> String.concat "\n"

    let missing =
      FSharpType.GetUnionCases typeof<PT.PackageOp>
      |> Array.map _.Name
      |> Array.filter (fun name -> not (body.Contains $"| {name}"))
      |> List.ofArray

    Expect.isEmpty
      missing
      $"PackageOp cases with no arm in `packageOp` ({printer}): {missing}. A Dark match that misses a \
       case throws \"No matching case found\" when that case first appears, which for an op means when \
       someone runs `dark show` on a commit that contains one."
  }


let tests =
  // The rebuild cases DELETE and re-fold the SHARED projection tables and mark every op unapplied,
  // so they must not race another DB test's reads mid-rebuild. The pure cases ride along.
  testSequenced
  <| testList
    "OpsProjections"
    [ sourceRefsBeforeLowering
      removedPackageRefs
      hardenedPinsRepinUnderANewHashScheme
      opHashingIsStable
      opIdIsItsContentHash
      rebuildIsDeterministic
      refoldReproducesBindings
      originTsStrictlyIncreasing
      durableReleaseCarriesForward
      invalidReferenceSnapshotsAreRejectedBeforeStorage
      schemaColumnAdditionsAreRepeatable
      committedBindingsSurviveMainDraftSuppression
      operationKindsBackfillFromTheLog
      unreadableReferenceMetadataIsRetained
      appliedMarkCoversOnlyWhatFolded
      registryCoversProjections
      bindingsCheckClearsEveryProjection
      noCanonicalInDropSet
      everyPackageOpCaseIsPrintable ]
