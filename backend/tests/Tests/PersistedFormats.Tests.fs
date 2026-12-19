/// Every format dark persists, each with its version and a fingerprint of what this build writes in
/// it, checked against `backend/testfiles/persisted-formats.txt`. A change in what is written that
/// keeps its version fails here, and so does a new version with no way up from the one before it.
/// This is the check that a release can open what every earlier stable release wrote
/// (docs/upgrades.md).
module Tests.PersistedFormats

open Expecto

open Fumble
open LibDB.Sqlite

open Prelude

module PT = LibExecution.ProgramTypes
module P = LibExecution.Permissions
module PolicyStore = LibDB.PolicyStore
module Vault = LibExecution.HostSecrets
module BaseFormat = LibSerialization.Binary.BaseFormat
module BS = LibSerialization.Binary.Serialization
module Hashing = LibSerialization.Hashing.Hashing

module Values = SerializationTestValues

let private backend = LibConfig.Dirs.backendDir
let private lockFile = backend + "testfiles/persisted-formats.txt"
let private corpusDir = backend + "testfiles/serialization-corpus/files/"

let private fingerprint (parts : List<byte[]>) : string =
  use sha = System.Security.Cryptography.SHA256.Create()
  for part in parts do
    sha.TransformBlock(System.BitConverter.GetBytes part.Length, 0, 4, null, 0)
    |> ignore<int>
    sha.TransformBlock(part, 0, part.Length, null, 0) |> ignore<int>
  sha.TransformFinalBlock([||], 0, 0) |> ignore<byte[]>
  (System.Convert.ToHexString sha.Hash).ToLowerInvariant().Substring(0, 16)

let policyStores : List<PolicyStore.Policies> =
  [ PolicyStore.empty
    { instance = P.Policy.allowAll
      approvals =
        Map.ofList
          [ (None, "Me.deploy"),
            { hash = "5bd1c0ffee"
              policy = P.Policy.denyAll
              fingerprint = "analyzer-1"
              explicitRules = true }
            (Some Values.uuid, "Me.fetch"),
            { hash = "77aa"
              policy = P.Policy.allowAll
              fingerprint = "analyzer-1"
              explicitRules = false } ]
      expiries =
        [ { accountID = None
            name = Some "Me.deploy"
            rule = P.Rule.All
            until = 1800000000L } ] } ]

let vaults : List<Vault.Vault> =
  [ Vault.empty
    Map.ofList
      [ Values.uuid,
        { name = "Me.Mail.key"
          kind = Vault.Text
          versions =
            [ { number = 2L; setAt = 1765000000000L; value = UTF8.toBytes "second" }
              { number = 1L; setAt = 1764000000000L; value = UTF8.toBytes "first" } ] } ] ]

// a sealed file is only the same bytes again under the same key and nonce
let private vaultKey = Array.init 32 byte
let private vaultNonce = Array.init 12 byte
let private sealVault (vault : Vault.Vault) =
  Vault.sealWith vaultKey vaultNonce vault

/// Every table's columns and every index of a store made from the schema, one line each.
let private freshShape () : byte[] =
  let sql =
    System.IO.Directory.GetFiles(backend + "migrations/schema", "*.sql")
    |> Array.sort
    |> Array.map System.IO.File.ReadAllText
    |> String.concat "\n"
  use conn = new Microsoft.Data.Sqlite.SqliteConnection("Data Source=:memory:")
  conn.Open()
  let rows (query : string) : List<string> =
    use cmd = conn.CreateCommand()
    cmd.CommandText <- query
    use r = cmd.ExecuteReader()
    [ while r.Read() do
        yield
          [ 0 .. r.FieldCount - 1 ]
          |> List.map (fun i -> if r.IsDBNull i then "" else string (r.GetValue i))
          |> String.concat "|" ]
  do
    use cmd = conn.CreateCommand()
    cmd.CommandText <- sql
    cmd.ExecuteNonQuery() |> ignore<int>
  let tables =
    rows
      "SELECT name FROM sqlite_master WHERE type = 'table' AND name NOT LIKE 'sqlite_%' ORDER BY name"
  [ for t in tables do
      yield $"table {t}"
      for c in
        rows
          $"SELECT name, type, \"notnull\", dflt_value, pk FROM pragma_table_info('{t}')" do
        yield $"  {c}"
    for i in
      rows
        "SELECT name, tbl_name FROM sqlite_master WHERE type = 'index' AND sql IS NOT NULL ORDER BY name" do
      yield $"index {i}" ]
  |> String.concat "\n"
  |> UTF8.toBytes

/// One persisted format: what this build writes in it, and whether it can bring a file or store
/// written at an older version up to its own.
type Format =
  { name : string
    version : int
    written : unit -> List<byte[]>
    upgradesFrom : int -> bool }

let private stepsCover
  (steps : Map<int, byte[] -> byte[]>)
  (current : int)
  (v : int)
  =
  [ v .. current - 1 ] |> List.forall (fun n -> Map.containsKey n steps)

let formats : List<Format> =
  [ { name = "store-schema"
      version = LibDB.Releases.schemaVersion
      // the tables, columns and indexes a new store is born with, not the file's text
      written = fun () -> [ freshShape () ]
      // every step after the stored one runs on open
      upgradesFrom = fun v -> v <= LibDB.Releases.schemaVersion }
    { name = "blob"
      version = int BaseFormat.CurrentVersion
      written =
        fun () ->
          Tests.BinarySerialization.Corpus.kinds
          |> List.collect (fun k -> k.blobs ())
      // an op in an older format is read by its reader and written again on open; the corpus
      // test holds that every version with a corpus still reads
      upgradesFrom =
        fun v ->
          System.IO.Directory.Exists(
            backend + $"testfiles/serialization-corpus/v{v}"
          ) }
    { name = "policy"
      version = PolicyStore.formatVersion
      written = fun () -> policyStores |> List.map PolicyStore.toBytes
      // startup brings an older file it reads up to this format, keeping the old one
      upgradesFrom = fun v -> v >= PolicyStore.oldestReadableFormat }
    { name = "secrets"
      version = Vault.formatVersion
      written = fun () -> vaults |> List.map Vault.toBytes
      upgradesFrom = stepsCover Vault.upgrades Vault.formatVersion } ]

let private line (f : Format) = $"{f.name} {f.version} {fingerprint (f.written ())}"

let private recorded () : Map<string, int * string> =
  System.IO.File.ReadAllLines lockFile
  |> Array.toList
  |> List.filter (fun l -> l.Trim() <> "" && not (l.StartsWith "#"))
  |> List.map (fun l ->
    match l.Split(' ', System.StringSplitOptions.RemoveEmptyEntries) with
    | [| name; version; print |] -> name, (int version, print)
    | _ -> failtest $"persisted-formats.txt: can't read the line '{l}'")
  |> Map.ofList

let lockMatches =
  test "every persisted format is at its recorded version, or can upgrade from it" {
    let recorded = recorded ()
    let problems =
      formats
      |> List.choose (fun f ->
        let print = fingerprint (f.written ())
        match Map.tryFind f.name recorded with
        | None -> Some $"{f.name} has no line; add: {line f}"
        | Some(v, p) when v = f.version && p = print -> None
        | Some(v, _) when v = f.version ->
          Some
            $"what {f.name} writes changed, and it is still version {v}. Give it version {v + 1}, \
              with a migration from {v} (docs/upgrades.md)"
        | Some(v, _) when f.version < v ->
          Some $"{f.name} went back from version {v} to {f.version}"
        | Some(v, _) when not (f.upgradesFrom v) ->
          Some
            $"{f.name} is version {f.version}, and nothing brings version {v} up to it. Add the \
              migration (docs/upgrades.md)"
        | Some(v, _) ->
          Some
            $"{f.name} moved from version {v}, with its migration; record it: {line f}")
    if not (List.isEmpty problems) then
      let header =
        System.IO.File.ReadAllLines lockFile
        |> Array.filter (fun l -> l.StartsWith "#")
        |> Array.toList
      System.IO.File.WriteAllLines(
        System.IO.Path.ChangeExtension(lockFile, ".actual"),
        header @ (formats |> List.map line)
      )
      failtest (String.concat "\n" problems)
  }

/// Files earlier builds wrote, one per format version, in `serialization-corpus/files`; each must
/// still read, and a file at the current version must come back byte for byte. A file for the
/// current version is written by the test the first time, which fails until it is committed.
let private fileCorpus
  (name : string)
  (version : int)
  (sample : unit -> byte[])
  (reread : byte[] -> byte[])
  =
  test $"{name} files earlier builds wrote still read" {
    let current = $"{corpusDir}{name}.v{version}.bin"
    if not (System.IO.File.Exists current) then
      System.IO.Directory.CreateDirectory corpusDir
      |> ignore<System.IO.DirectoryInfo>
      System.IO.File.WriteAllBytes(current, sample ())
      failtest $"no stored {name} file for v{version}: wrote {current}, commit it"
    for file in System.IO.Directory.GetFiles(corpusDir, $"{name}.v*.bin") do
      let bytes = System.IO.File.ReadAllBytes file
      let again = reread bytes
      if file = current then Expect.equal again bytes $"{file} writes back as it was"
  }

let filesRead =
  [ fileCorpus
      "policies"
      PolicyStore.formatVersion
      (fun () -> PolicyStore.toBytes (policyStores[1]))
      (PolicyStore.fromBytes >> PolicyStore.toBytes)
    fileCorpus
      "secrets"
      Vault.formatVersion
      (fun () -> sealVault (vaults[1]))
      (Vault.unseal vaultKey >> sealVault) ]

let fileStepsRun =
  test "a file in an older format reads through its steps" {
    let current = PolicyStore.toBytes (policyStores[1])
    let older = Array.copy current
    // the format number follows the magic string
    let magic = UTF8.toBytes "DARK-POLICIES"
    let rec find (i : int) : int =
      if current[i .. i + magic.Length - 1] = magic then
        i + magic.Length
      else
        find (i + 1)
    let at = find 0
    System.BitConverter.GetBytes(PolicyStore.formatVersion - 1).CopyTo(older, at)
    let bump (bytes : byte[]) =
      let b = Array.copy bytes
      System.BitConverter.GetBytes(PolicyStore.formatVersion).CopyTo(b, at)
      b
    Expect.equal
      (PolicyStore.storedVersion older)
      (Some(PolicyStore.formatVersion - 1))
      ""
    let upgraded =
      FormatSteps.upgrade
        PolicyStore.storedVersion
        PolicyStore.formatVersion
        (Map.ofList [ PolicyStore.formatVersion - 1, bump ])
        older
    Expect.equal upgraded current "one step brings it up"
    Expect.equal
      (FormatSteps.upgrade
        PolicyStore.storedVersion
        PolicyStore.formatVersion
        Map.empty
        older)
      older
      "with no step it comes back as it was, for the reader to refuse"
  }

let stepsNumbered =
  test "release steps are numbered 2, 3, 4..." {
    Expect.equal
      (LibDB.Releases.steps |> List.map _.number)
      [ 2 .. LibDB.Releases.schemaVersion ]
      "schema 1 is the cut; append the next step with the next number"
  }

let private store = TestUtils.TestUtils.store

/// A step, its record and its history row commit together: a step that fails part way leaves
/// nothing of itself and the store at the step before, and the next run does it whole.
let stepsAreAtomic =
  testSequenced
  <| test "a release step that fails part way leaves nothing, and runs again" {
    let key = "schema-step-test"
    let q (sql : string) = Sql.query store sql |> Sql.executeStatement
    let rows () =
      Sql.query store "SELECT COUNT(*) AS n FROM release_step_test"
      |> Sql.executeRow (fun r -> r.int "n")
    let recorded () =
      Sql.query store "SELECT value FROM store_meta WHERE key = @k"
      |> Sql.parameters [ "k", Sql.string key ]
      |> Sql.executeRowOption (fun r -> r.string "value")
    let history () =
      Sql.query
        store
        "SELECT step, name, build FROM store_upgrades WHERE meta_key = @k ORDER BY step"
      |> Sql.parameters [ "k", Sql.string key ]
      |> Sql.executeRows (fun r -> r.int "step", r.string "name", r.string "build")
    let insert : LibDB.Releases.Statements =
      [ "INSERT INTO release_step_test (n) VALUES (1)", [ [] ] ]
    let step n run : LibDB.Releases.Step =
      { number = n; name = $"test-{n}"; run = run }
    q "CREATE TABLE release_step_test (n INTEGER)"
    try
      let crashing =
        [ step 2 (fun _ -> insert)
          step 3 (fun _ ->
            insert @ [ "INSERT INTO no_such_table (n) VALUES (1)", [ [] ] ]) ]
      Expect.throws
        (fun () -> LibDB.Releases.runSteps store key 1 crashing)
        "the failing step stops the run"
      Expect.equal (recorded ()) (Some "2") "the store stays at the step before"
      Expect.equal (rows ()) 1 "and nothing of the failed step was applied"
      let build = LibConfig.Config.buildHash
      Expect.equal
        (history ())
        [ 2, "test-2", build ]
        "only the step that ran is in the history"

      LibDB.Releases.runSteps
        store
        key
        1
        [ step 2 (fun _ -> insert); step 3 (fun _ -> insert) ]
      Expect.equal (recorded ()) (Some "3") "the next run records it"
      Expect.equal (rows ()) 2 "and applies it whole, without running step 2 again"
      Expect.equal
        (history ())
        [ 2, "test-2", build; 3, "test-3", build ]
        "with the build that ran each step"
    finally
      q "DROP TABLE release_step_test"
      for table, column in [ "store_meta", "key"; "store_upgrades", "meta_key" ] do
        Sql.query store $"DELETE FROM {table} WHERE {column} = @k"
        |> Sql.parameters [ "k", Sql.string key ]
        |> Sql.executeStatement
  }

let private schemaSql () : string =
  System.IO.Directory.GetFiles(backend + "migrations/schema", "*.sql")
  |> Array.sort
  |> Array.map System.IO.File.ReadAllText
  |> String.concat "\n"

/// A store of its own, in a HOME of its own, removed after <param f>.
let private withScratchStore (f : Store -> unit) : unit =
  let home =
    System.IO.Path.Combine(
      System.IO.Path.GetTempPath(),
      $"dark-refusal-{System.Guid.NewGuid()}"
    )
  System.IO.Directory.CreateDirectory(System.IO.Path.Combine(home, ".darklang"))
  |> ignore<System.IO.DirectoryInfo>
  try
    f (Store.at home)
  finally
    Microsoft.Data.Sqlite.SqliteConnection.ClearAllPools()
    System.IO.Directory.Delete(home, true)

/// What an older dark does with a store a newer one wrote, or one made before the cut.
let refusals =
  test "a store a newer or a pre-stable dark made is refused" {
    withScratchStore (fun scratch ->
      let refusal () = LibDB.Releases.refusal scratch
      let setMeta (key : string) (value : string) =
        Sql.query
          scratch
          "INSERT OR REPLACE INTO store_meta (key, value) VALUES (@k, @v)"
        |> Sql.parameters [ "k", Sql.string key; "v", Sql.string value ]
        |> Sql.executeStatement
      let newer () =
        match refusal () with
        | Some(LibDB.Releases.Newer why) -> why
        | other -> failtest $"expected a newer-store refusal, got {other}"

      LibDB.StoreSchema.apply scratch (schemaSql ())
      Expect.equal (refusal ()) None "an empty store is a fresh one"
      LibDB.Releases.recordFresh scratch
      Expect.equal (refusal ()) None "a store this build stamped opens"

      let ourTag = int LibSerialization.Binary.Serializers.PT.PackageOp.highestTag
      setMeta "op_tag" (string (ourTag + 1))
      Expect.equal
        (newer ())
        $"it holds kinds of op up to tag {ourTag + 1}, and this dark knows up to tag {ourTag}"
        "a kind of op this build doesn't know"
      setMeta "op_tag" (string ourTag)

      setMeta "format" (string (BaseFormat.CurrentVersion + 1u))
      Expect.stringContains (newer ()) "format" "a newer blob format"
      setMeta "format" (string BaseFormat.CurrentVersion)

      setMeta "schema" (string (LibDB.Releases.schemaVersion + 1))
      Expect.stringContains (newer ()) "store schema" "a newer schema"

      Sql.query scratch "DELETE FROM store_meta" |> Sql.executeStatement
      Sql.query
        scratch
        "INSERT INTO package_ops (id, branch_id, authored_on, op_blob, origin_ts)
         VALUES ('op', @main, @main, x'00', '2026-12-19T00:00:00.000Z')"
      |> Sql.parameters [ "main", Sql.string (string PT.BranchId.Main) ]
      |> Sql.executeStatement
      Expect.equal
        (refusal ())
        (Some LibDB.Releases.PreStable)
        "ops and no schema number: a pre-stable dark made it")
  }

/// `highestTag` is the highest tag any op kind is written with, so a new kind has to move it.
let highestTagIsHighest =
  test "every op kind's tag is at or below highestTag, and one is at it" {
    let tags =
      Values.ProgramTypes.packageOps
      |> List.map (fun op ->
        use ms = new System.IO.MemoryStream()
        use w = new System.IO.BinaryWriter(ms)
        LibSerialization.Binary.Serializers.PT.PackageOp.write w op
        w.Flush()
        ms.ToArray()[0])
    Expect.equal
      (List.max tags)
      LibSerialization.Binary.Serializers.PT.PackageOp.highestTag
      "a new op kind takes the next tag and moves highestTag to it"
  }

/// An op the rewrite can't read is reported by id, and nothing is rewritten.
let unreadableOpsRefuse =
  test "an op in a format with no reader stops the rewrite, naming it" {
    let op = Values.ProgramTypes.packageOps[0]
    let id = Hashing.computeOpRowId op
    let current = BS.PT.PackageOp.serialize id op
    let unreadable = Array.copy current
    System.BitConverter.GetBytes(0u).CopyTo(unreadable, 0)
    Expect.equal
      (LibDB.Seed.rewriteOps [ id, current ])
      (Ok [ id, current ])
      "a readable op comes back in this format"
    let other = System.Guid.NewGuid()
    Expect.equal
      (LibDB.Seed.rewriteOps [ id, current; other, unreadable ])
      (Error [ other ])
      "an unreadable one is named, and none is rewritten"
    Expect.stringContains
      (LibDB.Seed.OpsUnreadable(1u, [ other ])).Message
      (string other)
      "the refusal names it"
  }

/// A Stdlib rename or removal never breaks stored code: a call holds its callee's hash, so
/// renaming and deprecating the callee leaves the caller calling the same code.
let renamedAndDeprecatedStillResolve =
  Tests.CliTestHarness.cliTest
    "a caller saved before its callee is renamed and deprecated still calls it"
    (fun state ->
      task {
        do! Tests.CliDsl.start state
        do! Tests.CliDsl.fn state "Tests.Upgrade.old" "(): Int64 = 61201"
        do!
          Tests.CliDsl.fn
            state
            "Tests.Upgrade.caller"
            "(): Int64 = Tests.Upgrade.old() + 1"
        do! Tests.CliDsl.commit state "upgrade baseline"
        do!
          Tests.CliDsl.run
            state
            [ "rename"; "Tests.Upgrade.old"; "Tests.Upgrade.renamed" ]
        do! Tests.CliDsl.deprecate state "Tests.Upgrade.renamed"
        do!
          Tests.CliDsl.evals
            state
            "Tests.Upgrade.caller()"
            "61202"
            "the caller reaches its callee by hash"
        do! Tests.CliDsl.discardAll state
      })

let tests =
  testList
    "Persisted formats"
    ([ lockMatches
       fileStepsRun
       stepsNumbered
       stepsAreAtomic
       refusals
       highestTagIsHighest
       unreadableOpsRefuse
       renamedAndDeprecatedStillResolve ]
     @ filesRead)
