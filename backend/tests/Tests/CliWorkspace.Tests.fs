/// The instance-local half of the CLI: the store's own settings, backups, scripts,
/// apps, permissions, and the commands that report on the op log.
///
/// These are the commands that talk about THIS install rather than about packages or
/// branches. Most of them had no test at all, and one of them was broken outright:
/// `dark backups now` died on an uncaught permission denial, because taking a copy
/// of the store went through the file builtins and the store path is guarded against
/// exactly that.
module Tests.CliWorkspace

open System.Threading.Tasks

open Expecto

module RT = LibExecution.RuntimeTypes

open Tests.CliTestHarness
open Tests.CliDsl


// ─── this instance ────────────────────────────────────────────────────────

/// Give the instance's store something to grow, so its next dark takes the upgrade lock: an op
/// not yet applied, as after an upgrade.
let private needGrowing (i : CliInstance.T) : unit =
  let db = System.IO.Path.Combine(i.dir, "data.db")
  use store = new CliInstance.Store(db)
  let conn = store.Connection
  use cmd = conn.CreateCommand()
  cmd.CommandText <- "UPDATE package_ops_applied_through SET seq = seq - 1"
  cmd.ExecuteNonQuery() |> ignore<int>

/// Each retry of the upgrade lock used to recurse from inside its catch, so a dark kept waiting
/// past about 530 retries (54 seconds at the real interval, while another folded a big upgrade on a
/// busy box) died of a stack overflow. With no pause between retries, a second is thousands of them.
let waitingLongForTheUpgradeLock =
  testTask
    "a dark kept waiting thousands of retries for the upgrade lock still gets it" {
    let dir = System.IO.Directory.CreateTempSubdirectory("upgrade-lock-").FullName
    try
      let db = System.IO.Path.Combine(dir, "data.db")
      let held =
        new System.IO.FileStream(
          db + ".upgrade-lock",
          System.IO.FileMode.OpenOrCreate,
          System.IO.FileAccess.ReadWrite,
          System.IO.FileShare.None
        )
      let giveUp _ _ : System.IDisposable = failwith "gave up"
      // a small stack, so a retry that keeps a frame overflows well inside the second
      let got : Ref<System.IDisposable option> = ref None
      let waiter =
        System.Threading.Thread(
          (fun () -> got.Value <- Some(LibDB.UpgradeLock.acquire 0 giveUp db)),
          256 * 1024
        )
      waiter.Start()
      do! Task.Delay(System.TimeSpan.FromSeconds 1.0)
      Expect.isTrue waiter.IsAlive "it waits while the lock is held"
      held.Dispose()
      Expect.isTrue
        (waiter.Join(System.TimeSpan.FromSeconds 10.0))
        "it gets in once the lock is free"
      Expect.isSome got.Value "it holds the lock"
      got.Value |> Option.iter (fun l -> l.Dispose())
    finally
      System.IO.Directory.Delete(dir, true)
  }

/// A waiter names the dark it waits on, from the pid the holder wrote beside the lock.
let aWaiterNamesTheHolder =
  CliInstance.instanceTest
    "a dark waiting for the upgrade lock names the pid that holds it"
    (fun i ->
      task {
        needGrowing i
        let lockPath = System.IO.Path.Combine(i.dir, "data.db.upgrade-lock")
        use held =
          new System.IO.FileStream(
            lockPath,
            System.IO.FileMode.OpenOrCreate,
            System.IO.FileAccess.ReadWrite,
            System.IO.FileShare.None
          )
        System.IO.File.WriteAllText(lockPath + ".pid", "4242")
        let p = CliInstance.startUndrained i [ "branches" ]
        try
          let stdout = p.StandardOutput.ReadToEndAsync()
          let! waiting = p.StandardError.ReadLineAsync()
          Expect.equal
            waiting
            "Waiting for another dark (pid 4242) to finish upgrading the store..."
            "it names the holder"
          held.Dispose()
          let! _ = p.StandardError.ReadToEndAsync()
          let! _ = stdout
          do! p.WaitForExitAsync()
          Expect.equal p.ExitCode 0 "it runs once the lock is free"
        finally
          CliInstance.stop p
      })

/// A dark with nothing to grow takes no lock, so it does not queue behind one that holds it.
let nothingToGrowDoesNotWait =
  CliInstance.instanceTest
    "a dark with nothing to grow does not wait for the upgrade lock"
    (fun i ->
      task {
        use _held =
          new System.IO.FileStream(
            System.IO.Path.Combine(i.dir, "data.db.upgrade-lock"),
            System.IO.FileMode.OpenOrCreate,
            System.IO.FileAccess.ReadWrite,
            System.IO.FileShare.None
          )
        let p = CliInstance.startUndrained i [ "branches" ]
        try
          let stdout = p.StandardOutput.ReadToEndAsync()
          let! err = p.StandardError.ReadToEndAsync()
          let! _ = stdout
          do! p.WaitForExitAsync()
          Expect.equal p.ExitCode 0 $"it runs: {err}"
          Expect.isFalse (err.Contains "Waiting for another dark") "without waiting"
        finally
          CliInstance.stop p
      })

/// Four darks started at once on an empty home. The test holds the setup lock until each one has
/// said it is waiting for it, so all four have already seen that there is no store; then exactly
/// one sets it up, and the others find it there once they get the lock.
let firstRunAtOnceSetsUpOneStore =
  CliInstance.instanceTest
    "four darks started at once on an empty home set up one store"
    (fun i ->
      task {
#if DEBUG
        // Only a published build carries the seed it sets a store up from.
        skiptest "this CLI carries no seed (a Debug build); run with --published"
#endif
        for file in System.IO.Directory.GetFiles i.dir do
          System.IO.File.Delete file
        for dir in System.IO.Directory.GetDirectories i.dir do
          System.IO.Directory.Delete(dir, true)
        let dbPath = System.IO.Path.Combine(i.dir, "data.db")
        let setupLock =
          new System.IO.FileStream(
            dbPath + ".upgrade-lock",
            System.IO.FileMode.OpenOrCreate,
            System.IO.FileAccess.ReadWrite,
            System.IO.FileShare.None
          )
        let procs = [ for _ in 1..4 -> CliInstance.startUndrained i [ "branches" ] ]
        try
          let stdouts =
            procs |> List.map (fun p -> p.StandardOutput.ReadToEndAsync())
          // Up to and including the line saying it waits, or everything if it never does.
          let readUntilWaiting
            (p : System.Diagnostics.Process)
            : Task<List<string>> =
            task {
              let lines = ResizeArray<string>()
              let mutable reading = true
              while reading do
                let! line = p.StandardError.ReadLineAsync()
                if isNull line then
                  reading <- false
                else
                  lines.Add line
                  if line.StartsWith "Waiting for another dark" then
                    reading <- false
              return List.ofSeq lines
            }
          let! before = procs |> List.map readUntilWaiting |> Task.WhenAll
          let waited =
            before
            |> Array.filter (
              List.exists (fun l -> l.StartsWith "Waiting for another dark")
            )
          Expect.equal waited.Length 4 $"all four wait for the lock: {before}"
          Expect.isFalse
            (System.IO.File.Exists dbPath)
            "and none of them made a store before taking it"
          setupLock.Dispose()
          let! after =
            procs
            |> List.map (fun p -> p.StandardError.ReadToEndAsync())
            |> Task.WhenAll
          let! outs = Task.WhenAll stdouts
          for p in procs do
            do! p.WaitForExitAsync()
          let said =
            Array.map2 (fun b a -> String.concat "\n" b + "\n" + a) before after
          for (p, err, out) in Array.zip3 (Array.ofList procs) said outs do
            Expect.equal p.ExitCode 0 $"each one exits 0: {out}\n{err}"
          Expect.equal
            (said |> Array.filter (fun e -> e.Contains "(first run)")).Length
            1
            "one of them sets up the store"
          Expect.isTrue (System.IO.File.Exists dbPath) "the store is there"
          Expect.isEmpty
            (System.IO.Directory.GetFiles(i.dir, "data.db.partial*"))
            "no half-written store is left behind"
        finally
          setupLock.Dispose()
          for p in procs do
            CliInstance.stop p
      })


let versionAndStatusAnswer =
  instanceTest "version and install-status describe this install" (fun state ->
    task {
      do! sane state [ "version" ] "version says something about itself"
      do!
        shows
          state
          [ "install-status" ]
          "Version:"
          "install-status names the version it is"
    })

/// `dark profile <command>` runs the command as it would run anyway, then says where its time
/// went on stderr and in a file, with fns by name.
let profileEval =
  instanceTest
    "profile eval prints the value, then a profile and the file it is in"
    (fun state ->
      task {
        let! (out, err, code) =
          runCliStreams
            state
            [ "profile"; "eval"; "Stdlib.List.map([1, 2, 3], fun x -> x + 1)" ]
        Expect.equal
          (out, code)
          ("[2, 3, 4]", 0)
          "the command's own output, untouched"
        let first = err.Split('\n')[0]
        Expect.stringStarts first "profile  " "the summary opens with the file"
        Expect.stringContains
          err
          "Darklang.Cli.Eval.execute"
          "and names the fns that ran"
        let path = first.Substring("profile  ".Length).Trim()
        let lines = System.IO.File.ReadAllLines path
        let kinds =
          lines
          |> Array.map (fun l -> System.Text.Json.JsonDocument.Parse(l).RootElement)
          |> Array.map (fun e -> e.GetProperty("kind").GetString())
          |> List.ofArray
        Expect.equal kinds [ "run"; "slice" ] "no input read, so one slice"
        let slice = System.Text.Json.JsonDocument.Parse(lines[1]).RootElement
        Expect.isGreaterThan
          (slice.GetProperty("instructions").GetInt64())
          0L
          "with its work"
        let calls (name : string) =
          slice.GetProperty("fns").EnumerateArray()
          |> Seq.tryFind (fun f -> f.GetProperty("fn").GetString() = name)
          |> Option.map (fun f -> f.GetProperty("calls").GetInt64())
        Expect.equal
          (calls "Darklang.Cli.Eval.execute")
          (Some 1L)
          "package fns by name"
        Expect.isSome (calls "Builtin.listMap") "and builtins"
      })


/// A recursive fn's time is taken once, at its outermost call, so it is never more than its
/// caller's: `__bitsFrom` calls itself once per byte read.
let profileRecursion =
  instanceTest "profile counts a recursive fn's time once" (fun state ->
    task {
      let! (_, err, code) =
        runCliStreams
          state
          [ "profile"
            "eval"
            "Stdlib.Bytes.readUInt32(Stdlib.Bytes.fromList([1u8, 2u8, 3u8, 4u8]), 0, Stdlib.Bytes.Endianness.BigEndian)" ]
      Expect.equal code 0 "profiled"
      let first = err.Split('\n')[0]
      let path = first.Substring("profile  ".Length).Trim()
      let slice =
        System.Text.Json.JsonDocument
          .Parse((System.IO.File.ReadAllLines path)[1])
          .RootElement
      let row (name : string) =
        slice.GetProperty("fns").EnumerateArray()
        |> Seq.find (fun f -> f.GetProperty("fn").GetString() = name)
      let recursive = row "Darklang.Stdlib.Bytes.__bitsFrom"
      let caller = row "Darklang.Stdlib.Bytes.__readBits"
      Expect.equal
        (recursive.GetProperty("calls").GetInt64())
        5L
        "every call is counted"
      Expect.isLessThanOrEqual
        (recursive.GetProperty("ns").GetInt64())
        (caller.GetProperty("ns").GetInt64())
        "but its time only once"
    })


/// Two profiles compare fn by fn, and `view` shows a fn's cost from the newest one.
let profileCompareAndView =
  instanceTest
    "profile compare lines two profiles up, and view shows a fn's last cost"
    (fun state ->
      task {
        for n in [ 3; 300 ] do
          let! (_, _, code) =
            runCliStreams
              state
              [ "profile"
                "eval"
                $"Stdlib.List.map(Stdlib.List.range(1, {n}), fun x -> x + 1)" ]
          Expect.equal code 0 "profiled"
        let! (out, _, code) = runCliStreams state [ "profile"; "compare" ]
        Expect.equal code 0 $"compare ran: {out}"
        let row =
          out.Split('\n')
          |> Array.tryFind (fun l -> l.EndsWith "  Darklang.Cli.Eval.execute")
        Expect.isSome row $"a row per fn: {out}"
        Expect.stringContains out "a calls" "with a header"
        let! (_, err, code) =
          runCliStreams state [ "view"; "Darklang.Cli.Eval.execute" ]
        Expect.equal code 0 "viewed"
        Expect.stringContains
          err
          "last profile: 1 call, "
          "the fn's last measured cost"
        let! (_, err, code) =
          runCliStreams state [ "profile"; "compare"; "nope.jsonl"; "nope.jsonl" ]
        Expect.equal code 1 "a missing profile is an error"
        Expect.stringContains err "no profile at" "that says so"
      })


/// `instance.id` and `instance.name` used to live in `cli-config.json` beside the store, written by
/// Dark. The runtime moves them into the store the first time anything asks, and makes the id
/// itself when there is no file.
let instanceMovesIntoTheStore =
  instanceTest
    "instance.id and instance.name move in from cli-config.json"
    (fun state ->
      task {
        let dir =
          match state with
          | Instance i -> i.dir
          | _ -> failtest "requires a disposable CLI instance"
        let storeDir =
          [ System.IO.Path.Combine(dir, ".darklang"); dir ]
          |> List.find (fun d ->
            System.IO.File.Exists(System.IO.Path.Combine(d, "data.db")))
          |> Option.defaultValue dir
        do!
          task {
            let db = System.IO.Path.Combine(storeDir, "data.db")
            use store = new CliInstance.Store(db)
            let conn = store.Connection
            use cmd = conn.CreateCommand()
            cmd.CommandText <- "DELETE FROM config_v0 WHERE key LIKE 'instance.%'"
            cmd.ExecuteNonQuery() |> ignore<int>
          }
        System.IO.File.WriteAllText(
          System.IO.Path.Combine(storeDir, "cli-config.json"),
          """{"instance.id":"id-from-the-old-file","instance.name":"old-name"}"""
        )
        do!
          shows
            state
            [ "config"; "get"; "instance.id" ]
            "id-from-the-old-file"
            "the old file's id moves in"
        do!
          shows state [ "config"; "get"; "instance.name" ] "old-name" "and its name"
        do! run state [ "config"; "set"; "instance.name"; "new-name" ]
        do!
          shows
            state
            [ "config"; "get"; "instance.name" ]
            "new-name"
            "once, so a later set is not undone by the file"
      })

/// Regression: this crashed. `backups now` asked whether the store existed, that
/// question went through the guarded file API, and the denial is an uncaught runtime
/// error rather than a `false`. It goes through SQLite's online backup now, which is
/// also the only way to copy an open store.
let backupsCanBeTaken =
  instanceTest
    "backups now copies the store instead of dying on the guard"
    (fun state ->
      task {
        do! shows state [ "backups"; "now" ] "copied the store" "the copy is taken"
        do! shows state [ "backups"; "list" ] "manual-" "and the listing names it"
        do! shows state [ "backups"; "verify" ] "whole" "and it opens whole"
        // Clean up: the store is not small, and every run of this would leave another
        // copy.
        do! run state [ "backups"; "prune"; "0"; "-y" ]
        do!
          shows
            state
            [ "backups"; "list" ]
            "no backups"
            "and pruning to zero leaves none"
      })

let backupsRefusesToRestoreWhatIsNotThere =
  instanceTest "backups restore refuses a name it doesn't have" (fun state ->
    task {
      do!
        refuses
          state
          [ "backups"; "restore"; "nosuchbackup"; "-y" ]
          "no backup named"
          "restored"
          "restore names what it looked for"
    })

/// The copies themselves, against a scratch store rather than through the CLI: what still sits
/// in the WAL comes too, the folder lists newest first whatever the prefix, and an action names
/// only a backup that is there.
let storeBackupsKeepTheWal =
  testTask
    "a snapshot holds what is still in the WAL, and backups are named by the runtime" {
    let root =
      System.IO.Path.Combine(
        System.IO.Path.GetTempPath(),
        $"store-backups-{System.Guid.NewGuid()}"
      )
    System.IO.Directory.CreateDirectory root |> ignore<System.IO.DirectoryInfo>
    try
      let db = System.IO.Path.Combine(root, "data.db")
      // Held open across the copy, so its writes are still in `data.db-wal`: closing the last
      // connection would checkpoint them into the file and prove nothing.
      use live =
        new Microsoft.Data.Sqlite.SqliteConnection($"Data Source={db};Pooling=False")
      live.Open()
      let exec (sql : string) =
        use cmd = live.CreateCommand()
        cmd.CommandText <- sql
        cmd.ExecuteNonQuery() |> ignore<int>
      exec "PRAGMA journal_mode=WAL"
      exec "PRAGMA wal_autocheckpoint=0"
      exec "CREATE TABLE t (x INTEGER)"
      exec "INSERT INTO t VALUES (1), (2), (3)"
      Expect.isTrue
        (System.IO.FileInfo(db + "-wal").Length > 0L)
        "the writes are in the WAL"

      let count (path : string) : int64 =
        use c =
          new Microsoft.Data.Sqlite.SqliteConnection(
            $"Data Source={path};Mode=ReadOnly;Pooling=False"
          )
        c.Open()
        use cmd = c.CreateCommand()
        cmd.CommandText <- "SELECT count(*) FROM t"
        cmd.ExecuteScalar() :?> int64

      let elsewhere = System.IO.Path.Combine(root, "elsewhere", "data.db")
      let snap =
        LibDB.StoreBackups.snapshotTo db elsewhere |> Result.defaultWith failwith
      Expect.equal (count snap.path) 3L "the snapshot has the rows still in the WAL"
      Expect.isError
        (LibDB.StoreBackups.snapshotTo db db)
        "a snapshot never goes over the store itself"

      let backupsDir = LibDB.StoreBackups.dirFor db
      System.IO.Directory.CreateDirectory backupsDir
      |> ignore<System.IO.DirectoryInfo>
      // An older upgrade backup, and a copy still being written, beside a new one.
      System.IO.File.Copy(
        snap.path,
        System.IO.Path.Combine(
          backupsDir,
          "data.db.before-upgrade-20200101T000000Z-to-abc"
        )
      )
      System.IO.File.WriteAllText(
        System.IO.Path.Combine(backupsDir, "data.db.manual-20990101T000000Z.partial"),
        ""
      )
      let taken = LibDB.StoreBackups.create db |> Result.defaultWith failwith
      Expect.equal (count taken.path) 3L "a backup has them too"
      Expect.equal
        (LibDB.StoreBackups.list db |> List.map (fun b -> b.name))
        [ taken.name; "data.db.before-upgrade-20200101T000000Z-to-abc" ]
        "newest first by time, not by prefix, and no half-written copy"

      Expect.isError
        (LibDB.StoreBackups.delete db "../data.db")
        "only a listed backup can be deleted"
      Expect.isTrue (System.IO.File.Exists db) "and the store is still there"
      Expect.isOk (LibDB.StoreBackups.delete db taken.name) "a listed one can"
      Expect.equal
        (LibDB.StoreBackups.list db |> List.map (fun b -> b.name))
        [ "data.db.before-upgrade-20200101T000000Z-to-abc" ]
        "and it is gone"
    finally
      Microsoft.Data.Sqlite.SqliteConnection.ClearAllPools()
      System.IO.Directory.Delete(root, true)
  }

/// `verify` opens a backup and checks every page: a whole one passes without leaving anything beside
/// it, and a damaged one or one whose op log is empty is named with what is wrong.
let backupsVerifyNamesDamage =
  testTask "verify passes a whole backup and names a damaged or empty one" {
    let root =
      System.IO.Path.Combine(
        System.IO.Path.GetTempPath(),
        $"verify-backups-{System.Guid.NewGuid()}"
      )
    System.IO.Directory.CreateDirectory root |> ignore<System.IO.DirectoryInfo>
    try
      let db = System.IO.Path.Combine(root, "data.db")
      use live =
        new Microsoft.Data.Sqlite.SqliteConnection($"Data Source={db};Pooling=False")
      live.Open()
      let exec (sql : string) =
        use cmd = live.CreateCommand()
        cmd.CommandText <- sql
        cmd.ExecuteNonQuery() |> ignore<int>
      exec "PRAGMA journal_mode=WAL"
      exec "CREATE TABLE package_ops (op BLOB)"
      exec
        "WITH RECURSIVE n(i) AS (SELECT 1 UNION ALL SELECT i + 1 FROM n WHERE i < 50)
         INSERT INTO package_ops SELECT randomblob(2000) FROM n"

      let whole = LibDB.StoreBackups.create db |> Result.defaultWith failwith
      Expect.isOk (LibDB.StoreBackups.verify db whole.name) "a fresh copy is whole"
      Expect.equal
        (System.IO.Directory.GetFiles(LibDB.StoreBackups.dirFor db)
         |> Array.map System.IO.Path.GetFileName)
        [| whole.name |]
        "and checking it wrote nothing beside it"

      let damaged = "data.db.manual-20200101T000000Z"
      let damagedPath = System.IO.Path.Combine(LibDB.StoreBackups.dirFor db, damaged)
      System.IO.File.Copy(whole.path, damagedPath)
      do
        use f = new System.IO.FileStream(damagedPath, System.IO.FileMode.Open)
        f.Seek(4096L, System.IO.SeekOrigin.Begin) |> ignore<int64>
        f.Write(Array.create 16384 0xFFuy, 0, 16384)
      match LibDB.StoreBackups.verify db damaged with
      | Ok _ -> failtest "a copy with junk over its pages passed"
      | Error e -> Expect.stringContains e damaged "the damaged one is named"

      exec "DELETE FROM package_ops"
      let empty = LibDB.StoreBackups.create db |> Result.defaultWith failwith
      match LibDB.StoreBackups.verify db empty.name with
      | Ok _ -> failtest "a copy with no ops passed"
      | Error e ->
        Expect.stringContains e "holds no ops" "an empty op log is not a backup"

      Expect.isError
        (LibDB.StoreBackups.verify db "../data.db")
        "only a listed backup is opened"
    finally
      Microsoft.Data.Sqlite.SqliteConnection.ClearAllPools()
      System.IO.Directory.Delete(root, true)
  }

/// An upgrade backup's name puts its time before the build, so a build named by digits does not
/// read as a newer time than a backup taken after it.
let upgradeBackupSortsByItsTime =
  testTask "an upgrade backup sorts by its time, not by its build" {
    let root =
      System.IO.Path.Combine(
        System.IO.Path.GetTempPath(),
        $"upgrade-backup-{System.Guid.NewGuid()}"
      )
    System.IO.Directory.CreateDirectory root |> ignore<System.IO.DirectoryInfo>
    try
      let db = System.IO.Path.Combine(root, "data.db")
      do
        use c =
          new Microsoft.Data.Sqlite.SqliteConnection(
            $"Data Source={db};Pooling=False"
          )
        c.Open()
      let (upgrade, taken) =
        LibDB.StoreBackups.beforeUpgrade db "999999999999abc"
        |> Result.defaultWith failwith
      Expect.isTrue taken "the first upgrade to a build takes a copy"
      let second = System.DateTime.UtcNow.Second
      while System.DateTime.UtcNow.Second = second do
        do! System.Threading.Tasks.Task.Delay 50
      let manual = LibDB.StoreBackups.create db |> Result.defaultWith failwith
      Expect.equal
        (LibDB.StoreBackups.list db |> List.map (fun b -> b.path))
        [ manual.path; upgrade ]
        "the later manual backup is newer"
      Expect.equal
        (LibDB.StoreBackups.beforeUpgrade db "999999999999abc")
        (Ok(upgrade, false))
        "a second start towards the same build keeps the first copy"
    finally
      Microsoft.Data.Sqlite.SqliteConnection.ClearAllPools()
      System.IO.Directory.Delete(root, true)
  }

/// The daily copy is due with none, or with the newest a day old; taking one keeps the newest 3
/// daily copies and never touches another kind.
let dailyBackupKeepsThree =
  testTask "a daily backup is due once a day and keeps the newest 3" {
    let root =
      System.IO.Path.Combine(
        System.IO.Path.GetTempPath(),
        $"daily-backup-{System.Guid.NewGuid()}"
      )
    System.IO.Directory.CreateDirectory root |> ignore<System.IO.DirectoryInfo>
    try
      let db = System.IO.Path.Combine(root, "data.db")
      do
        use c =
          new Microsoft.Data.Sqlite.SqliteConnection(
            $"Data Source={db};Pooling=False"
          )
        c.Open()
      let now = System.DateTime.UtcNow
      Expect.isTrue (LibDB.StoreBackups.dailyDue db now) "due with no backups yet"

      let dir = LibDB.StoreBackups.dirFor db
      System.IO.Directory.CreateDirectory dir |> ignore<System.IO.DirectoryInfo>
      let others =
        [ "data.db.manual-20200101T000000Z"
          "data.db.before-upgrade-20200101T000000Z-to-abc"
          "data.db.pre-restore-20200101T000000Z" ]
      let oldDailies =
        [ "data.db.daily-20200101T000000Z"
          "data.db.daily-20200102T000000Z"
          "data.db.daily-20200103T000000Z" ]
      for name in others @ oldDailies do
        System.IO.File.WriteAllText(System.IO.Path.Combine(dir, name), "")
      Expect.isTrue (LibDB.StoreBackups.dailyDue db now) "due when the newest is old"
      Expect.isFalse
        (LibDB.StoreBackups.dailyDue db (System.DateTime(2020, 1, 3, 12, 0, 0)))
        "not due within a day of the newest"

      let taken = LibDB.StoreBackups.daily db |> Result.defaultWith failwith
      Expect.stringStarts taken.name "data.db.daily-" "named as a daily copy"
      Expect.isFalse (LibDB.StoreBackups.dailyDue db now) "not due right after one"
      let names =
        System.IO.Directory.GetFiles dir
        |> Array.map System.IO.Path.GetFileName
        |> Set.ofArray
      Expect.equal
        names
        (Set.ofList (others @ List.tail oldDailies @ [ taken.name ]))
        "the oldest daily went; the other kinds stayed"
    finally
      Microsoft.Data.Sqlite.SqliteConnection.ClearAllPools()
      System.IO.Directory.Delete(root, true)
  }

let permissionsLists =
  instanceTest "permissions list names the effects the policy covers" (fun state ->
    task {
      do!
        shows
          state
          [ "permissions"; "list" ]
          "stdout"
          "the policy lists what it covers"
    })

/// A dependency approved as part of a root's closure has no approved name, and it used to be
/// listed as a bare hash. That listing is where the stale-approvals warning sends people, so a
/// row nobody can identify was most of the problem.
let approvalsNameTheirDependencies =
  instanceTest "permissions approvals lists named entries only" (fun state ->
    task {
      do!
        fn
          state
          "Tests.DepName.measure"
          "(): Int64 = Stdlib.String.length(\"probe\")"
      do!
        run
          state
          [ "permissions"; "approve"; "Tests.DepName.measure"; "deny all"; "--yes" ]
      do!
        shows
          state
          [ "permissions"; "approvals" ]
          "Tests.DepName.measure"
          "the approved entry is shown by name"
      do! run state [ "permissions"; "unapprove"; "Tests.DepName.measure" ]
      do! discardAll state
    })

let namedApprovalWorkflow =
  instanceTest
    "named approvals are independent and do not need instance grants"
    (fun state ->
      task {
        let body = "(key: String): Option<String> = Stdlib.Env.get(key)"
        do! fn state "Tests.Grants.first" body
        do! fn state "Tests.Grants.second" body
        do! run state [ "permissions"; "clear" ]
        do!
          run
            state
            [ "permissions"
              "approve"
              "Tests.Grants.first"
              "env read DARK_PERMISSION_ONE"
              "--yes" ]
        do!
          shows
            state
            [ "eval"; "Tests.Grants.first(\"DARK_PERMISSION_ONE\")" ]
            "None"
            "the named grant supplies access"
        do!
          refuses
            state
            [ "eval"; "Tests.Grants.first(\"DARK_PERMISSION_TWO\")" ]
            "permission denied"
            "None"
            "the first name stays narrow"
        do!
          run
            state
            [ "permissions"; "approve"; "Tests.Grants.second"; "all"; "--yes" ]
        do!
          shows
            state
            [ "eval"; "Tests.Grants.second(\"DARK_PERMISSION_TWO\")" ]
            "None"
            "the second alias has its own grant"
        do!
          refuses
            state
            [ "eval"; "Tests.Grants.first(\"DARK_PERMISSION_TWO\")" ]
            "permission denied"
            "None"
            "approving an alias does not widen the first"
        do!
          run
            state
            [ "permissions"
              "update"
              "Tests.Grants.second"
              "env read DARK_PERMISSION_ONE"
              "--yes" ]
        do!
          shows
            state
            [ "eval"; "Tests.Grants.second(\"DARK_PERMISSION_TWO\")" ]
            "None"
            "updating the same code preserves its previous grants"
        do!
          run
            state
            [ "permissions"; "remove"; "--for"; "Tests.Grants.second"; "all" ]
        do!
          refuses
            state
            [ "eval"; "Tests.Grants.second(\"DARK_PERMISSION_TWO\")" ]
            "permission denied"
            "None"
            "removing the all rule retains only the added narrow grant"
        do!
          run state [ "permissions"; "deny"; "env"; "read"; "DARK_PERMISSION_ONE" ]
        do!
          refuses
            state
            [ "eval"; "Tests.Grants.second(\"DARK_PERMISSION_ONE\")" ]
            "explicitly denied"
            "To allow:"
            "an explicit deny beats the broad approval"
        do!
          fn
            state
            "Tests.Grants.read"
            "(path: String): Result<String, Stdlib.Cli.Posix.Error> = Stdlib.Cli.File.readText(path)"
        let! approved =
          runCliPlain
            state
            [ "permissions"
              "approve"
              "Tests.Grants.read"
              "file read /tmp"
              "--yes" ]
        Expect.stringContains
          approved
          "Saved permissions"
          $"read-only approval: {approved}"
        do!
          shows
            state
            [ "permissions"; "approvals" ]
            "Tests.Grants.first"
            "the first alias is listed"
        do!
          shows
            state
            [ "permissions"; "approvals" ]
            "Tests.Grants.second"
            "the second alias is listed too"
        do! discardAll state
      })

/// Saved file rules use absolute paths. Removal must resolve the input the same way.
let permissionRemovalCanonicalizesPaths =
  instanceTest "permission removal matches equivalent file paths" (fun state ->
    task {
      do! run state [ "permissions"; "clear" ]
      do! fn state "Tests.PathGrants.read" "(): Int64 = 1"
      let paths =
        [ "/tmp/dark-permission-path", "/tmp/./dark-permission-path"
          "./dark-permission-path", "dark-permission-path"
          "~/dark-permission-path", "~/./dark-permission-path" ]
      for index, (saved, removed) in List.indexed paths do
        for access in [ "read"; "write" ] do
          for edit in [ "allow"; "deny" ] do
            do! run state [ "permissions"; edit; "file"; access; saved ]
          do! run state [ "permissions"; "remove"; "file"; access; removed ]
          let! listed = runCliPlain state [ "permissions"; "list" ]
          Expect.isFalse
            (listed.Contains "dark-permission-path")
            $"instance removal matched {removed}: {listed}"
          do!
            run
              state
              [ "permissions"
                "approve"
                "--for"
                "Tests.PathGrants.read"
                $"env read PATH_PREVIEW_KEEP; file {access} {saved}; deny file {access} {saved}"
                "--yes" ]
          for command in [ "update"; "approve" ] do
            let! preview =
              runCliPlain
                state
                [ "permissions"
                  command
                  "Tests.PathGrants.read"
                  $"file {access} {removed}; deny file {access} {removed}"
                  "--yes" ]
            Expect.stringContains
              preview
              "Already approved; no changes."
              "equivalent paths add no rules"
            Expect.isFalse
              (preview.Contains "\nChanges\n")
              "no false additions or removals"
          let extra = $"PATH_PREVIEW_ADDED_{index}_{access}"
          let! changed =
            runCliPlain
              state
              [ "permissions"
                "update"
                "Tests.PathGrants.read"
                $"env read {extra}; file {access} {removed}; deny file {access} {removed}"
                "--yes" ]
          Expect.stringContains
            changed
            "+ allow env read"
            "real additions are shown"
          Expect.isFalse (changed.Contains "+ allow file") "no duplicate file grant"
          Expect.isFalse (changed.Contains "+ deny file") "no duplicate file deny"
          do!
            run
              state
              [ "permissions"
                "remove"
                "--for"
                "Tests.PathGrants.read"
                "file"
                access
                removed ]
          let! shown =
            runCliPlain state [ "permissions"; "show"; "Tests.PathGrants.read" ]
          Expect.isFalse
            (shown.Contains "dark-permission-path")
            $"named removal matched {removed}: {shown}"
          Expect.stringContains
            shown
            "PATH_PREVIEW_KEEP"
            "removal preserves unrelated rules"
      do! discardAll state
    })

let nestedEvaluationKeepsRestrictions =
  Tests.CliInstance.instanceTest
    "bundled evaluation cannot escape caller restrictions"
    (fun i ->
      task {
        let path = System.IO.Path.Combine(i.dir, "nested-eval.dark")
        System.IO.File.WriteAllText(
          path,
          "let result = Darklang.Cli.Eval.evaluateValue(None, "
          + "Darklang.SCM.Branch.mainBranchId, "
          + "\"Stdlib.Env.get(\\\"NESTED_PRIVATE_TOKEN\\\")\", Darklang.Cli.Eval.Harmful.Halt)\n"
          + "match result with\n"
          + "| Error(Denied(denial)) -> Stdlib.printLine(denial.resource)\n"
          + "| _ -> Stdlib.printLine(\"unexpected result\")"
        )
        let! _ = Tests.CliInstance.run i [ "permissions"; "clear" ]
        let! output, code = Tests.CliInstance.runWithExit i [ "run"; path ]
        Expect.equal code 1L "the bundled wrapper has no Native exemption"
        Expect.stringContains output "permission denied" "denied"
        let! _ =
          Tests.CliInstance.run i [ "permissions"; "allow"; "native; stdout" ]
        let! output, code = Tests.CliInstance.runWithExit i [ "run"; path ]
        Expect.equal code 0L $"nested evaluation returns its error: {output}"
        Expect.stringContains
          output
          "NESTED_PRIVATE_TOKEN"
          "the inner resource was denied"
      })

let nestedEvaluationCannotResetCallerAccess =
  cliTest
    "nested evaluation preserves a guest caller restriction even with Native allowed"
    (fun target ->
      task {
        let host = executionState target
        let guest = { host with canManagePolicies = false }
        let code =
          "Darklang.Cli.Eval.evaluateValue(None, Darklang.SCM.Branch.mainBranchId, "
          + "\"Stdlib.DateTime.now()\", Darklang.Cli.Eval.Harmful.Halt)"
        let! allowed = evalUnder guest code
        match allowed with
        | RT.DEnum(_, _, _, "Ok", _) -> ()
        | other -> failtestf "baseline evaluation should read the clock: %A" other
        let nativeOnly =
          LibExecution.Permissions.Policy.allowEffects (
            Set.singleton LibExecution.Effects.Effect.Native
          )
        let restricted = guest |> LibExecution.Execution.restrictRun nativeOnly
        let! denied = evalUnder restricted code
        match denied with
        | RT.DEnum(_, _, _, "Error", [ RT.DEnum(_, _, _, "Runtime", _) ]) -> ()
        | other ->
          failtestf "the inner clock must retain the caller restriction: %A" other
      })

let expiringApproval =
  Tests.CliInstance.instanceTest
    "a grant for a time stops applying after it"
    (fun i ->
      task {
        let path = System.IO.Path.Combine(i.dir, "grant.dark")
        System.IO.File.WriteAllText(
          path,
          "let _ = Stdlib.Env.get(\"DARK_PERMISSION_RUN\")\n()"
        )
        let! _ = Tests.CliInstance.run i [ "permissions"; "clear" ]
        let! _ =
          Tests.CliInstance.run
            i
            [ "permissions"; "allow"; "env read DARK_PERMISSION_RUN"; "for"; "8s" ]
        let! (allowed, code) = Tests.CliInstance.runWithExit i [ "run"; path ]
        Expect.equal code 0L $"allowed while it lasts: {allowed}"
        do! System.Threading.Tasks.Task.Delay 9000
        let! (denied, code) = Tests.CliInstance.runWithExit i [ "run"; path ]
        Expect.equal code 1L $"denied once it expired: {denied}"
        let! listing = Tests.CliInstance.run i [ "permissions" ]
        Expect.stringContains
          listing
          "Expired:\n  env read 'DARK_PERMISSION_RUN'"
          "the listing says it expired"
      })

/// A builtin's callback runs under the access the builtin was called with on every step, not
/// whatever its last inner builtin (here `List.prepend`'s entry access) left on the VM.
let foldCallbackKeepsItsAccess =
  instanceTest
    "a fold's callback keeps the caller's access on every step"
    (fun state ->
      task {
        do!
          fn
            state
            "Tests.FoldAccess.stamp"
            "(n: Int64): Int64 = (let _ = Stdlib.DateTime.now() in n)"
        do!
          fn
            state
            "Tests.FoldAccess.run"
            "(): String = \"fold-access-\" + Stdlib.display(Stdlib.List.length(Stdlib.List.fold([ 1, 2, 3 ], [], fun(acc, n) -> Stdlib.List.prepend(acc, Tests.FoldAccess.stamp(n)))))"
        for name in [ "stamp"; "run" ] do
          do!
            run
              state
              [ "permissions"
                "approve"
                "Tests.FoldAccess." + name
                "clock"
                "--yes" ]
        do!
          shows
            state
            [ "eval"; "Tests.FoldAccess.run()" ]
            "fold-access-3"
            "every step of the fold read the clock"
        do!
          exits
            state
            [ "eval"; "Tests.FoldAccess.run()" ]
            0L
            "and the run succeeded"
        for name in [ "stamp"; "run" ] do
          do! run state [ "permissions"; "unapprove"; "Tests.FoldAccess." + name ]
        do! discardAll state
      })

/// A store read used to declare no effect, so `requirements` answered "effect-free" for every
/// Dark function that reached the store through it. The wrapper is the one Dark caller of its
/// builtin, so asking about the wrapper is asking about the declaration.
let storeReadsRequirePackageRead =
  instanceTest
    "permissions requirements names package-read for the store reads"
    (fun state ->
      task {
        let name = "Darklang.LanguageTools.PackageManager.resolveTraitCalls"
        do!
          shows
            state
            [ "permissions"; "requirements"; name ]
            "package-read"
            $"{name} reads the package store"
      })

/// A remembered approval must not hide edits to the current function.
let approvalsDoNotOverrideCurrentCode =
  instanceTest
    "a run uses current code before and after removing approval"
    (fun state ->
      task {
        do! start state
        do! fn state "Tests.Appr.rate" "() : Int64 = 6101"
        do! commit state "rate v1"
        do!
          run
            state
            [ "permissions"; "approve"; "Tests.Appr.rate"; "deny all"; "--yes" ]
        do!
          shows
            state
            [ "permissions"; "approved" ]
            "Tests.Appr.rate"
            "the approval is recorded against the name"

        // A newer version is live even while the old approval remains recorded.
        do! fn state "Tests.Appr.rate" "() : Int64 = 6102"
        do! commit state "rate v2"

        do!
          evals
            state
            "Tests.Appr.rate()"
            "6102"
            "a run resolves the current version despite the old approval"

        do! run state [ "permissions"; "unapprove"; "Tests.Appr.rate" ]
        do!
          evals
            state
            "Tests.Appr.rate()"
            "6102"
            "removing approval does not change the code that runs"
        do! discardAll state
      })

/// Removing an unknown approval reports that nothing was removed.
let unapprovingAnUnapprovedNameSaysSo =
  instanceTest "removing an approval nobody made says so" (fun state ->
    task {
      do!
        shows
          state
          [ "permissions"; "unapprove"; "Tests.Appr.neverApproved" ]
          "has no remembered approval"
          "an unmatched name removes nothing and says so"
    })


// ─── the log ──────────────────────────────────────────────────────────────

let opsAndCommitsDescribeTheLog =
  instanceTest "ops, commits and log describe the same log" (fun state ->
    task {
      do! start state
      do!
        showsAll
          state
          [ "ops" ]
          [ "ops on main"; "op" ]
          "ops lists the most recent ops"
      do! shows state [ "commits" ] "commit" "commits lists commits"
      do! shows state [ "log" ] "commit" "log is the same listing"
      do! shows state [ "history" ] "commit" "and so is history"
    })

let showTellsYouWhatACommitHolds =
  instanceTest
    "show explains a commit, and says so when there's nothing to show"
    (fun state ->
      task {
        do! start state
        do! fn state "Tests.Show.f" "() : Int64 = 1"
        do! commit state "a commit to show"
        do! shows state [ "log" ] "a commit to show" "the commit is in the log"
        do!
          shows
            state
            [ "show"; "deadbeef" ]
            "nothing matching"
            "and an id that matches nothing says so"
        do! discardAll state
      })

let constraintsAndConflictsReportQuiet =
  instanceTest "constraints and conflicts say nothing is pending" (fun state ->
    task {
      do! start state
      // Not "no constraints", and not "no conflicts": both are standing properties of the STORE,
      // and every CLI test shares one store, so whether any stand here depends on what ran before
      // -- the doc tests put a divergence in deliberately. What is worth pinning is that each
      // command answers, and that an id nobody has says so.
      do! sane state [ "constraints" ] "constraints answers"
      do! sane state [ "conflicts" ] "conflicts answers"
      do!
        shows
          state
          [ "ack"; "no-such-finding" ]
          "no constraint matching"
          "acking a finding that isn't there says so"
      do!
        shows
          state
          [ "resolve"; "bogus" ]
          "needs 3 arguments"
          "and resolve needs its three arguments"
    })

// ─── live: running things follow your edits ──────────────────────────────

// In this file rather than `HttpServer.Tests.fs` only because the CLI harness these need
// compiles after it; the listener helpers are borrowed from there.

module PT = LibExecution.ProgramTypes
module PT2RT = LibExecution.ProgramTypesToRuntimeTypes
module Execution = LibExecution.Execution
open TestUtils.TestUtils
open System.Threading
open Prelude
open Fumble
open LibDB.Sqlite

let private getText (port : int) : Task<int * string> =
  task {
    use client = new System.Net.Http.HttpClient()
    let! response = client.GetAsync($"http://127.0.0.1:{port}/")
    let! body = response.Content.ReadAsStringAsync()
    return (int response.StatusCode, body)
  }

/// The Dark source for a package location under `Tests`.
let private locSource (modules : List<string>) (name : string) : string =
  let mods = modules |> List.map (fun m -> $"\"{m}\"") |> String.concat "; "
  $"Darklang.LanguageTools.ProgramTypes.ItemLocation {{ owner = \"Tests\", modules = [{mods}], name = \"{name}\" }}"

/// A live server (`serve` without the command) for the router at <param routerLoc>, resolved
/// on <param branchSource> (Dark source for the branch id), with the browser half (what
/// `--live` turns on at the command line) when <param dev>:
/// the port is handed to <param body>, and the listener is stopped after it.
let private withLiveServer
  (state : RT.ExecutionState)
  (branchSource : string)
  (routerLoc : string)
  (dev : bool)
  (expectedOutput : List<string>)
  (body : int -> Task<unit>)
  : Task<unit> =
  task {
    let! init =
      evalUnder
        state
        $"Darklang.LanguageTools.Live.Router.start({branchSource}, {routerLoc})"
    let! step = evalUnder state "Darklang.LanguageTools.Live.Router.step"
    let step =
      match step with
      | RT.DApplicable a -> a
      | other -> failtest $"expected the step to be a fn, got {other}"
    let cts = new CancellationTokenSource()
    let! port, listener = Tests.HttpServer.bindFreshListener ()
    let mutable bodyPassed = false
    let listenerTask =
      task {
        use output = new OutputCapture()
        do!
          Builtins.Http.Server.Libs.HttpServer.runListenerLive
            { state with output = output.Output }
            listener
            (int64 port)
            init
            step
            dev
            Builtins.Http.Server.Libs.HttpServer.defaultMaxBodyBytes
            Builtins.Http.Server.Libs.HttpServer.defaultRequestTimeoutMs
            (RT.DList(RT.ValueType.Unknown, RT.DvalList.empty))
            cts.Token
        if bodyPassed then
          output.Check(fun stdout stderr ->
            let expected = expectedOutput |> List.map (fun s -> s + "\n")
            // A log line's duration is whatever it took.
            let stderr =
              System.Text.RegularExpressions.Regex.Replace(
                stderr,
                " [0-9]+ms\n",
                " Nms\n"
              )
            Expect.equal stderr (String.concat "" expected) "server diagnostics"
            Expect.equal stdout "" "the server's diagnostics stay off stdout")
      }
    try
      do! body port
      bodyPassed <- true
    finally
      cts.Cancel()
      Expect.isTrue (listenerTask.Wait 2000) "the live listener stopped"
  }

/// The Dark source for the test router's location.
let private routerLocation = locSource [ "LiveHttp" ] "router"

/// The claim `dark serve` makes: a saved edit is on the next request, a broken save is not.
///
/// In-process on purpose (`cliTest`): the listener and the author have to share one store, and the
/// diagnostic the routing step prints has to be capturable. Authoring goes through the real `fn`
/// command so propagation runs, which is what repoints the router at the edited callee.
/// The case this was built for: a request comes in, and afterwards you can stare at the handler
/// and see what that request did to every line of it.
///
/// A served request's input is a record, not source, so there is nothing to re-run the way an
/// `eval` is re-run. The row carries the handler that served it, and the preview applies that
/// to the recorded request with the same substitution.
let private previewOfAServedRequest =
  cliTest
    "a served request can be viewed against the handler that served it"
    (fun target ->
      task {
        let state = executionState target
        let author = author target
        // `cliTest` leaves the suite default, which is `off`; `cliTestWithFreshTraces` is the
        // harness that sets a rung. This test is about what a recorded trace can show, so it
        // needs one.
        LibDB.Config.set store "trace.record" "on"
        try
          do! author "Tests.PrevHttp.page" "(): String = \"hello\""
          do!
            author
              "Tests.PrevHttp.router"
              "(req: Stdlib.Http.Request): Stdlib.Http.Response =\n  let body = Tests.PrevHttp.page()\n  Stdlib.Http.responseWithText(200, body)"

          do!
            withLiveServer
              state
              "Darklang.SCM.Branch.mainBranchId"
              (locSource [ "PrevHttp" ] "router")
              false
              []
              (fun port ->
                task {
                  let! (status, body) = getText port
                  Expect.equal
                    (status, body)
                    (200, "hello")
                    "the request was served"

                  // The request is a run, and it knows what served it.
                  let! listed =
                    runCli target [ "traces"; "calls"; "Tests.PrevHttp.router" ]
                  Expect.stringContains
                    listed
                    "GET /"
                    "the request is listed under the handler"

                  let! viewed =
                    runCli target [ "traces"; "show"; "Tests.PrevHttp.router" ]
                  Expect.stringContains
                    viewed
                    "page() // = \"hello\""
                    "the handler's own call, with the value that request produced"
                })
        finally
          LibDB.Config.set store "trace.record" "off"
      })


let private serveFollowsEdits =
  cliTest "serve follows edits and keeps the last good version" (fun target ->
    task {
      let state = executionState target
      let author = author target

      do! author "Tests.LiveHttp.page" "(): String = \"one\""
      do!
        author
          "Tests.LiveHttp.router"
          "(req: Stdlib.Http.Request): Stdlib.Http.Response = Stdlib.Http.responseWithText(200, Tests.LiveHttp.page())"

      do!
        withLiveServer
          state
          "Darklang.SCM.Branch.mainBranchId"
          routerLocation
          false
          [ "[live] now on the new version of Tests.LiveHttp.router"
            "[live] Tests.LiveHttp.router: still on the last good version; "
            + "the newest has a type error: expected String, got Int64 (return value)"
            "[live] now on the new version of Tests.LiveHttp.router"
            "[live] now on the new version of Tests.LiveHttp.router" ]
          (fun port ->
            task {
              let! (status, body) = getText port
              Expect.equal (status, body) (200, "one") "the version at start"

              do! author "Tests.LiveHttp.page" "(): String = \"two\""
              let! (_, body) = getText port
              Expect.equal body "two" "an edit to a callee is on the next request"

              // A body that does not match the declared return type: the save lands (WIP is yours to
              // break), the router is repointed at it, and the check on what landed refuses it.
              let! watch =
                evalUnder
                  state
                  "Darklang.LanguageTools.Live.watch(Darklang.SCM.Branch.mainBranchId)"
              do! author "Tests.LiveHttp.page" "(): String = 3"
              let! (status, body) = getText port
              Expect.equal
                (status, body)
                (200, "two")
                "a broken save keeps the last good version"

              // The fixture checks the actual server diagnostic after shutdown.
              // The direct diagnosis API should explain the same rejected save.
              let! _ =
                pollChange state watch "expected the broken save to be reported"
              let! routerLoc = evalUnder state routerLocation
              let! why =
                callByName
                  state
                  "Darklang.LanguageTools.Live.diagnose"
                  [ RT.DUuid PT.BranchId.Main.Guid; routerLoc ]
              let why =
                match why with
                | RT.DEnum(_, _, _, "Some", [ RT.DString s ]) -> s
                | other -> failtest $"expected a diagnostic, got {other}"
              Expect.stringContains
                why
                "still on the last good version"
                "the diagnostic names what it kept"
              Expect.stringContains why "expected String, got Int64" "and says why"

              do! author "Tests.LiveHttp.page" "(): String = \"three\""
              let! (_, body) = getText port
              Expect.equal body "three" "the fix is on the next request"

              do!
                author
                  "Tests.LiveHttp.router"
                  "(req: Stdlib.Http.Request): Stdlib.Http.Response = Stdlib.Http.responseWithText(201, Tests.LiveHttp.page())"
              let! (status, _) = getText port
              Expect.equal
                status
                201
                "an edit to the router itself is on the next request"
            })
    })

/// A handler that calls its callee from inside a lambda. The request VMs are pooled, and a pooled
/// VM kept the old router's lambda body under the id the new version's lambda still has.
let private serveFollowsAnEditInsideALambda =
  cliTest "serve follows an edit to a fn called inside a lambda" (fun target ->
    task {
      let state = executionState target
      let author = author target

      do! author "Tests.LiveLambdaHttp.part" "(n: Int64): String = \"one\""
      do!
        author
          "Tests.LiveLambdaHttp.router"
          "(req: Stdlib.Http.Request): Stdlib.Http.Response = Stdlib.Http.responseWithText(200, Stdlib.String.join(Stdlib.List.map([ 1, 2 ], fun n -> Tests.LiveLambdaHttp.part(n)), \",\"))"

      do!
        withLiveServer
          state
          "Darklang.SCM.Branch.mainBranchId"
          (locSource [ "LiveLambdaHttp" ] "router")
          false
          [ "[live] now on the new version of Tests.LiveLambdaHttp.router" ]
          (fun port ->
            task {
              // Several requests, so the pooled VMs have run the first version's lambda.
              for _ in 1..4 do
                let! (status, body) = getText port
                Expect.equal (status, body) (200, "one,one") "the version at start"

              do! author "Tests.LiveLambdaHttp.part" "(n: Int64): String = \"two\""
              for _ in 1..4 do
                let! (status, body) = getText port
                Expect.equal
                  (status, body)
                  (200, "two,two")
                  "an edit to a fn called inside a lambda is on the next request"
            })
    })

/// The router shape `docs http-server` shows: handlers are `val`s, and the router dispatches over
/// them. An edit to a handler fn makes new versions of both vals, and those have to be evaluated
/// before the router that follows them is served, or the request answers 500 for a missing value.
let private serveFollowsAnEditBehindAVal =
  cliTest "serve follows an edit to a handler held in a val" (fun target ->
    task {
      let state = executionState target
      let author = author target

      do!
        author
          "Tests.LiveValHttp.helloFn"
          "(req: Stdlib.Http.Request): Stdlib.Http.Response = Stdlib.Http.responseWithText(200, \"one\")"
      let! _ =
        runCli
          target
          [ "val"
            "Tests.LiveValHttp.hello"
            "Stdlib.HttpServer.Handler { route = \"/\", method = \"GET\", handler = Tests.LiveValHttp.helloFn }" ]
      let! _ =
        runCli
          target
          [ "val"; "Tests.LiveValHttp.handlers"; "[ Tests.LiveValHttp.hello ]" ]
      do!
        author
          "Tests.LiveValHttp.router"
          "(req: Stdlib.Http.Request): Stdlib.Http.Response = Stdlib.HttpServer.routeRequest(Tests.LiveValHttp.handlers, req)"

      do!
        withLiveServer
          state
          "Darklang.SCM.Branch.mainBranchId"
          (locSource [ "LiveValHttp" ] "router")
          false
          [ "[live] now on the new version of Tests.LiveValHttp.router" ]
          (fun port ->
            task {
              let! (status, body) = getText port
              Expect.equal (status, body) (200, "one") "the version at start"

              do!
                author
                  "Tests.LiveValHttp.helloFn"
                  "(req: Stdlib.Http.Request): Stdlib.Http.Response = Stdlib.Http.responseWithText(200, \"two\")"
              let! (status, body) = getText port
              Expect.equal
                (status, body)
                (200, "two")
                "an edit behind a val is on the next request"
            })
    })

/// `poll` names what landed and `affects` walks to what depends on it, on one store.
let private pollAndAffects =
  cliTest "poll reports an edit and affects reaches its dependents" (fun target ->
    task {
      let state = executionState target
      let author = author target

      do! author "Tests.LivePoll.leaf" "(): Int64 = 1"
      do! author "Tests.LivePoll.branch" "(): Int64 = (Tests.LivePoll.leaf()) + 1"
      do! author "Tests.LivePoll.bystander" "(): Int64 = 7"

      let loc (name : string) : Task<RT.Dval> =
        evalUnder state (locSource [ "LivePoll" ] name)

      let! watch =
        evalUnder
          state
          "Darklang.LanguageTools.Live.watch(Darklang.SCM.Branch.mainBranchId)"

      // A fresh watch has nothing to report.
      let! watch = pollQuiet state watch

      do! author "Tests.LivePoll.leaf" "(): Int64 = 2"

      let! (_, change) = pollChange state watch "expected the edit to be reported"

      let! touched =
        callByName state "Darklang.LanguageTools.Live.touchedNames" [ change ]
      let names =
        match touched with
        | RT.DList(_, RT.Items(items)) ->
          items
          |> List.map (fun d ->
            match d with
            | RT.DString s -> s
            | other -> string other)
        | other -> failtest $"touchedNames returned {other}"
      Expect.contains names "Tests.LivePoll.leaf" "the edited name is reported"
      Expect.isFalse
        (List.contains "Tests.LivePoll.bystander" names)
        "a name nothing touched is not"

      let! branch = loc "branch"
      let! bystander = loc "bystander"
      let! affectsBranch =
        callByName
          state
          "Darklang.LanguageTools.Live.affects"
          [ RT.DUuid PT.BranchId.Main.Guid; change; branch ]
      let! affectsBystander =
        callByName
          state
          "Darklang.LanguageTools.Live.affects"
          [ RT.DUuid PT.BranchId.Main.Guid; change; bystander ]
      Expect.equal affectsBranch (RT.DBool true) "the dependent is affected"
      Expect.equal affectsBystander (RT.DBool false) "the bystander is not"

      // And the walk itself, from a change that names only the leaf: propagation had already
      // repointed `branch`, so the poll above reports both; this is the transitive half on its own.
      let! leaf = loc "leaf"
      let! synthetic =
        callByName state "Darklang.LanguageTools.Live.touchingOnly" [ leaf ]
      let! reached =
        callByName
          state
          "Darklang.LanguageTools.Live.affects"
          [ RT.DUuid PT.BranchId.Main.Guid; synthetic; branch ]
      Expect.equal
        reached
        (RT.DBool true)
        "a dependent is reached through the edges"
    })


// ─── live: the tree and the host loop ────────────────────────────────────

let private plainRows (dv : RT.Dval) : List<string> =
  match dv with
  | RT.DList(_, RT.Items(rows)) ->
    rows
    |> List.map (fun r ->
      match r with
      | RT.DString s -> s
      | other -> string other)
  | other -> failtest $"expected rows, got {other}"

/// The terminal and page renderers over one fixture tree, and a table at 0, 1 and many rows.
let private treeRendersTheSameEverywhere =
  cliTest "a Node tree paints to rows and writes as markup" (fun target ->
    task {
      let state = executionState target
      let tree =
        "Darklang.Stdlib.Cli.UI.Node.column([ Darklang.Stdlib.Cli.UI.Node.bold(\"Stats\"), Darklang.Stdlib.Cli.UI.Node.table([ \"module\", \"fns\" ], [ [ \"Stdlib\", \"247\" ], [ \"Cli\", \"89\" ] ]), Darklang.Stdlib.Cli.UI.Node.band(Darklang.Stdlib.Cli.UI.Node.Severity.Error, \"boom\"), Darklang.Stdlib.Cli.UI.Node.row([ Darklang.Stdlib.Cli.UI.Node.text(\"a\"), Darklang.Stdlib.Cli.UI.Node.Node.Button(\"go\", 1) ]) ])"
      let region =
        "Darklang.Stdlib.Cli.UI.Layout.Region { top = 1, left = 1, rows = 10, cols = 40 }"

      let! rows =
        evalUnder
          state
          $"Darklang.Stdlib.Cli.UI.Canvas.compose(40, 8, Darklang.Stdlib.Cli.UI.Node.toSpans({tree}, {region}, \"go\")) |> Darklang.Stdlib.List.map(fun r -> Darklang.Stdlib.String.trimEnd(Darklang.Stdlib.Cli.Tui.Text.stripSgr(r)))"
      Expect.equal
        (plainRows rows)
        [ "Stats"
          "module  fns"
          "------  ---"
          "Stdlib  247"
          "Cli      89"
          " boom"
          "a [ go ]"
          "" ]
        "the terminal frame"

      let! html =
        evalUnder state $"Darklang.Stdlib.Cli.UI.Html.renderStatic({tree})"
      let html =
        match html with
        | RT.DString s -> s
        | other -> failtest $"expected markup, got {other}"
      Expect.stringContains
        html
        "<th>module</th><th class=\"dark-num\">fns</th>"
        "the table's header, numeric column marked"
      Expect.stringContains
        html
        "<td>Stdlib</td><td class=\"dark-num\">247</td>"
        "a table row"
      Expect.stringContains html "dark-band-error\">boom</div>" "the band"
      Expect.stringContains html "<button type=\"submit\">go</button>" "the button"

      let tableRows (rowsSource : string) =
        evalUnder
          state
          $"Darklang.Stdlib.Cli.UI.Canvas.compose(20, 5, Darklang.Stdlib.Cli.UI.Node.toSpans(Darklang.Stdlib.Cli.UI.Node.table([ \"k\", \"v\" ], {rowsSource}), {region}, \"\")) |> Darklang.Stdlib.List.map(fun r -> Darklang.Stdlib.String.trimEnd(Darklang.Stdlib.Cli.Tui.Text.stripSgr(r)))"
      let! none = tableRows "[]"
      Expect.equal
        (List.take 3 (plainRows none))
        [ "k  v"; "-  -"; "" ]
        "a table with no rows is a header and a rule"
      let! one = tableRows "[ [ \"a\", \"1\" ] ]"
      Expect.equal
        (List.take 3 (plainRows one))
        [ "k  v"; "-  -"; "a  1" ]
        "one row"
      let! many = tableRows "[ [ \"a\", \"1\" ], [ \"bb\", \"22\" ] ]"
      Expect.equal
        (List.take 4 (plainRows many))
        [ "k    v"; "--  --"; "a    1"; "bb  22" ]
        "widths follow the widest cell; numbers right-align"
    })

/// Demo 1, driven a turn at a time: a key reaches the view; an edit from elsewhere is on the next
/// frame; a broken save keeps the frame and shows the diagnostic; the fix clears it. The model
/// (what was typed) survives every swap.
/// A view opened from the CLI runs in the CLI's process. Each loop keeps its own watch, so an
/// edit the inner loop is woken for is still reported to the outer one when it waits again.
let private nestedLoopsEachSeeAnEdit =
  cliTest
    "a loop inside another sees an edit, and so does the outer loop after it"
    (fun target ->
      task {
        let state = executionState target
        let author = author target

        do! author "Tests.HostNest.leaf" "(): Int64 = 1"
        // The timer only bounds a wait that would otherwise hang the test.
        do!
          author
            "Tests.HostNest.twoLoops"
            "(outer: Darklang.Stdlib.Host.Watch, inner: Darklang.Stdlib.Host.Watch): String = (let specs = [ Darklang.Stdlib.Host.EventSpec.StoreChanged, Darklang.Stdlib.Host.EventSpec.Timer(2000) ] in (let i = (Darklang.Stdlib.Host.await(inner, specs)).event in (let o = (Darklang.Stdlib.Host.await(outer, specs)).event in (match (i, o) with | (StoreChanged(_), StoreChanged(_)) -> \"both\" | (StoreChanged(_), _) -> \"inner only\" | _ -> \"neither\"))))"

        let! outer = evalUnder state "Darklang.Stdlib.Host.begin()"
        let! inner = evalUnder state "Darklang.Stdlib.Host.begin()"
        do! author "Tests.HostNest.leaf" "(): Int64 = 2"

        let driver = loopDriver state
        let! seen = stepOn driver "Tests.HostNest.twoLoops" [ outer; inner ]
        Expect.equal seen (RT.DString "both") "each loop was told about the edit"
      })


let private viewFollowsEdits =
  cliTest
    "a live view repaints on an edit and keeps the last good frame across a broken one"
    (fun target ->
      task {
        let state = executionState target
        let author = author target
        let run (name : string) (args : List<RT.Dval>) = callByName state name args

        do! author "Tests.LiveView.init" "(): Int64 = 0"
        do!
          author
            "Tests.LiveView.update"
            "(m: Int64, e: Darklang.Cli.LiveView.Host.Event<Int64>): Int64 = match e with | Key(_) -> m + 1 | Msg(n) -> m + n"
        do!
          author
            "Tests.LiveView.render"
            "(m: Int64): Stdlib.Cli.UI.Node.Node<Int64> = Stdlib.Cli.UI.Node.column([ Stdlib.Cli.UI.Node.text(\"version one\"), Stdlib.Cli.UI.Node.text(\"keys: \" + Stdlib.display(m)), Stdlib.Cli.UI.Node.Node.Button(\"ten\", 10) ])"

        let view =
          "Darklang.Cli.LiveView.Model.View { name = \"live\", title = \"Live\", init = \"Tests.LiveView.init\", update = \"Tests.LiveView.update\", render = \"Tests.LiveView.render\", every = Stdlib.Option.Option.None, keys = Stdlib.Option.Option.None }"
        let! prepared =
          evalUnder
            state
            $"Darklang.Cli.LiveView.Host.prepare(Darklang.SCM.Branch.mainBranchId, {view})"
        let session =
          match prepared with
          | RT.DEnum(_, _, _, "Ok", [ s ]) -> s
          | other -> failtest $"the view did not start: {other}"

        let size = "Darklang.Stdlib.Cli.Tui.Size { width = 40, height = 8 }"
        let! sizeDv = evalUnder state size
        let rowsOf (s : RT.Dval) =
          task {
            let! rows = run "Darklang.Cli.LiveView.Host.plainRows" [ s; sizeDv ]
            return plainRows rows |> List.filter (fun r -> r <> "")
          }
        // The loop runs as a process; keys and store changes reach it through the scheduler's
        // queue, as they do in the CLI.
        let driver = loopDriver state
        let pushKey = pushKey driver
        let pushTick () = pushTick driver
        let step (s : RT.Dval) =
          stepOn driver "Darklang.Cli.LiveView.Host.step" [ s ]

        let! first = rowsOf session
        Expect.contains first "version one" "the first frame is the view's init"
        Expect.contains first "keys: 0" "with the model at init"

        // A key goes to the view's update.
        do! pushKey "A" "a"
        let! session = step session
        let! afterKey = rowsOf session
        Expect.contains afterKey "keys: 1" "a key reached update"

        // Tab focuses the button, Enter presses it: the message reaches update.
        do! pushKey "Tab" ""
        let! session = step session
        do! pushKey "Enter" ""
        let! session = step session
        let! afterPress = rowsOf session
        Expect.contains afterPress "keys: 11" "the button's message reached update"

        // An edit from elsewhere: the next turn with nothing typed sees it.
        do!
          author
            "Tests.LiveView.render"
            "(m: Int64): Stdlib.Cli.UI.Node.Node<Int64> = Stdlib.Cli.UI.Node.column([ Stdlib.Cli.UI.Node.text(\"version two\"), Stdlib.Cli.UI.Node.text(\"keys: \" + Stdlib.display(m)) ])"
        pushTick ()
        let! session = step session
        let! afterEdit = rowsOf session
        Expect.contains afterEdit "version two" "the edit is on the next frame"
        Expect.contains afterEdit "keys: 11" "and the model survived the swap"
        Expect.contains
          afterEdit
          "changed: Tests.LiveView.render"
          "the toast names what moved"

        // A broken save: the frame stays, the diagnostic is under it.
        do!
          author
            "Tests.LiveView.render"
            "(m: Int64): Stdlib.Cli.UI.Node.Node<Int64> = Stdlib.Cli.UI.Node.column([ Stdlib.Cli.UI.Node.text(3) ])"
        pushTick ()
        let! session = step session
        let! afterBreak = rowsOf session
        Expect.contains afterBreak "version two" "the last good frame is still up"
        // The band wraps at the width and the rows are padded, so look at the words together.
        let words (rows : List<string>) =
          rows
          |> String.concat " "
          |> String.split " "
          |> List.filter ((<>) "")
          |> String.concat " "
        Expect.stringContains
          (words afterBreak)
          "still on the last good version"
          "with the diagnostic in a band"

        // The fix clears the band.
        do!
          author
            "Tests.LiveView.render"
            "(m: Int64): Stdlib.Cli.UI.Node.Node<Int64> = Stdlib.Cli.UI.Node.column([ Stdlib.Cli.UI.Node.text(\"version three\"), Stdlib.Cli.UI.Node.text(\"keys: \" + Stdlib.display(m)) ])"
        pushTick ()
        let! session = step session
        let! afterFix = rowsOf session
        Expect.contains afterFix "version three" "the fix is on the next frame"
        Expect.isFalse
          ((words afterFix).Contains "last good version")
          "and the band is gone"

        // Escape leaves.
        do! pushKey "Escape" ""
        let! session = step session
        match session with
        | RT.DRecord(_, _, _, fields) ->
          Expect.equal
            (RT.RecordFields.tryFind "exiting" fields)
            (Some(RT.DBool true))
            "Escape ends the loop"
        | other -> failtest $"expected a session, got {other}"
      })


/// `serve --branch`: the same as above, with the router and its callee authored on a branch.
let private serveFollowsEditsOnABranch =
  cliTest "serve --branch follows edits made on the branch" (fun target ->
    task {
      let state = executionState target
      let author = author target
      let! _ = runCli target [ "branch"; "create"; "live-serve" ]
      try
        do! author "Tests.LiveBranchHttp.page" "(): String = \"one\""
        do!
          author
            "Tests.LiveBranchHttp.router"
            "(req: Stdlib.Http.Request): Stdlib.Http.Response = Stdlib.Http.responseWithText(200, Tests.LiveBranchHttp.page())"
        do!
          withLiveServer
            state
            "(Darklang.SCM.PackageOps.currentBranch())"
            (locSource [ "LiveBranchHttp" ] "router")
            false
            [ "[live] now on the new version of Tests.LiveBranchHttp.router" ]
            (fun port ->
              task {
                let! (status, body) = getText port
                Expect.equal (status, body) (200, "one") "the version at start"
                do! author "Tests.LiveBranchHttp.page" "(): String = \"two\""
                let! (_, body) = getText port
                Expect.equal
                  body
                  "two"
                  "an edit on the branch is on the next request"
              })
      finally
        (archiveBranches target [ "live-serve" ]).Wait()
    })


/// H5's second half: a model saved as a `val` comes back through `--resume`, and keeps the model
/// the view had rather than its init.
let private modelSavesAndResumes =
  cliTest "a view's model saves as a val and resumes from it" (fun target ->
    task {
      let state = executionState target
      let author = author target

      do! author "Tests.LiveSave.init" "(): Int64 = 0"
      do!
        author
          "Tests.LiveSave.update"
          "(m: Int64, e: Darklang.Cli.LiveView.Host.Event<Int64>): Int64 = match e with | Key(_) -> m + 1 | Msg(n) -> m + n"
      do!
        author
          "Tests.LiveSave.render"
          "(m: Int64): Stdlib.Cli.UI.Node.Node<Int64> = Stdlib.Cli.UI.Node.text(\"keys: \" + Stdlib.display(m))"

      let view =
        "Darklang.Cli.LiveView.Model.View { name = \"s\", title = \"S\", init = \"Tests.LiveSave.init\", update = \"Tests.LiveSave.update\", render = \"Tests.LiveSave.render\", every = Stdlib.Option.Option.None, keys = Stdlib.Option.Option.None }"

      let! saved =
        evalUnder
          state
          $"Darklang.Cli.LiveView.Host.snapshot(Darklang.SCM.Branch.mainBranchId, {view}, 5)"
      let name =
        match saved with
        | RT.DEnum(_, _, _, "Ok", [ RT.DString name ]) -> name
        | other -> failtest $"the snapshot did not save: {other}"
      Expect.stringStarts
        name
        "Tests.LiveSave.Sessions.s"
        "it lands under the view's Sessions module"

      let! resumed =
        evalUnder
          state
          $"Darklang.Cli.LiveView.Host.prepareWith(Darklang.SCM.Branch.mainBranchId, {view}, Darklang.Stdlib.Option.Option.Some(\"{name}\"), Darklang.Cli.LiveView.Host.Updates.Pinned)"
      let session =
        match resumed with
        | RT.DEnum(_, _, _, "Ok", [ s ]) -> s
        | other -> failtest $"the view did not resume: {other}"
      let! sizeDv =
        evalUnder state "Darklang.Stdlib.Cli.Tui.Size { width = 40, height = 6 }"
      let! rows =
        callByName state "Darklang.Cli.LiveView.Host.plainRows" [ session; sizeDv ]
      Expect.contains
        (plainRows rows)
        "keys: 5"
        "the resumed session shows the saved model, not init"

      let! missing =
        evalUnder
          state
          $"Darklang.Cli.LiveView.Host.prepareWith(Darklang.SCM.Branch.mainBranchId, {view}, Darklang.Stdlib.Option.Option.Some(\"Tests.LiveSave.Sessions.nope\"), Darklang.Cli.LiveView.Host.Updates.Pinned)"
      match missing with
      | RT.DEnum(_, _, _, "Error", [ RT.DString why ]) ->
        Expect.stringContains
          why
          "no value named"
          "a missing snapshot is named, not a crash"
      | other -> failtest $"expected an error for a missing snapshot, got {other}"
    })


/// The window a live host must never observe: an op is in the log but not yet folded into
/// `locations`. An op is reported only once it is applied. Here the insert and the fold are two
/// steps; a poll that took the op between them would resolve the name to the previous hash and never
/// look again. The op is stamped at the instant the watch last saw, which the clock has long left
/// by the time it is applied, and is still reported.
let private pollIgnoresAnOpUntilItIsApplied =
  cliTest
    "a poll between an op's insert and its fold reports nothing; the poll after reports it"
    (fun target ->
      task {
        let state = executionState target
        let author = author target
        do! author "Tests.LiveFold.leaf" "(): Int64 = 1"

        let! watch =
          evalUnder
            state
            "Darklang.LanguageTools.Live.watch(Darklang.SCM.Branch.mainBranchId)"
        let! watch = pollQuiet state watch
        let since =
          match watch with
          | RT.DRecord(_, _, _, fields) ->
            match RT.RecordFields.tryFind "since" fields with
            | Some(RT.DString since) -> since
            | other -> failtest $"expected the watch's since, got {other}"
          | other -> failtest $"expected a watch, got {other}"

        // Phase 1 of a save, by hand: the op rows land, unapplied. This is what a poll mid-fold sees.
        // A fresh body per run: the log is content-addressed and the store outlives the run.
        let body = System.Random.Shared.Next(1_000, 1_000_000_000)
        let! ops =
          parsePackageOps $"module Tests.LiveFold\n\nlet leaf(): Int64 = {body}"
        let statements =
          ops
          |> List.map (fun op ->
            let opId = LibDB.Inserts.computeOpHash op
            let blob =
              LibSerialization.Binary.Serialization.PT.PackageOp.serialize opId op
            ("INSERT INTO package_ops (id, branch_id, authored_on, op_blob, origin_ts, created_at)
              VALUES (@id, '00000000-0000-0000-0000-000000000001', '00000000-0000-0000-0000-000000000001', @op_blob, @ts, @since)",
             [ [ "id", Sql.uuid opId
                 "op_blob", Sql.bytes blob
                 "ts", Sql.string (LibDB.Inserts.nextOriginTs ())
                 "since", Sql.string since ] ]))
        statements |> Sql.executeTransactionSync store |> ignore<List<int>>

        let! watch = pollQuiet state watch

        let _ = LibDB.Seed.applyUnappliedOps store

        let! (_, change) = pollChange state watch "the folded op was not reported"
        let! names =
          callByName state "Darklang.LanguageTools.Live.touchedNames" [ change ]
        match names with
        | RT.DList(_, RT.Items(items)) ->
          Expect.contains
            (items |> List.map string)
            (string (RT.DString "Tests.LiveFold.leaf"))
            "the op is reported once it is folded, and the name resolves to it"
        | other -> failtest $"touchedNames returned {other}"
      })


/// A watch on a branch sees the branch's own saves, under the same applied-only rule as main's.
let private pollOnABranchSeesTheBranchsOwnSaves =
  cliTest "a poll on a branch reports the branch's own saves" (fun target ->
    task {
      let state = executionState target
      let author = author target
      let! _ = runCli target [ "branch"; "create"; "live-poll" ]
      try
        let! watch =
          evalUnder
            state
            "Darklang.LanguageTools.Live.watch(Darklang.SCM.PackageOps.currentBranch())"
        do! author "Tests.LiveBranchPoll.leaf" "(): Int64 = 1"
        let! (_, change) = pollChange state watch "the branch save was not reported"
        let! names =
          callByName state "Darklang.LanguageTools.Live.touchedNames" [ change ]
        match names with
        | RT.DList(_, RT.Items(items)) ->
          Expect.contains
            (items |> List.map string)
            (string (RT.DString "Tests.LiveBranchPoll.leaf"))
            "the branch's save is reported by name"
        | other -> failtest $"touchedNames returned {other}"
      finally
        (archiveBranches target [ "live-poll" ]).Wait()
    })


/// The callee-fix race: a callee is broken (its dependent has been repointed at it), then fixed,
/// and the poll lands after the fix but before propagation repoints the dependent again. The
/// dependent's newest version is still built against the broken callee; its own check passes;
/// it must not be adopted.
let private aFixedCalleeIsNotAdoptedThroughItsBrokenDependent =
  cliTest
    "a dependent still built against a broken callee is not adopted when the callee is fixed"
    (fun target ->
      task {
        let state = executionState target
        let author = author target
        let m = "LiveCallee"

        do! author $"Tests.{m}.page" "(): String = \"one\""
        do!
          author
            $"Tests.{m}.router"
            $"(req: Stdlib.Http.Request): Stdlib.Http.Response = Stdlib.Http.responseWithText(200, Tests.{m}.page())"

        let routerLoc = "(" + locSource [ m ] "router" + ")"
        let! lg =
          evalUnder
            state
            $"Darklang.LanguageTools.Live.refresh(Darklang.SCM.Branch.mainBranchId, Darklang.LanguageTools.Live.start({routerLoc}))"
        let hashOf (lg : RT.Dval) =
          match lg with
          | RT.DRecord(_, _, _, fields) ->
            RT.RecordFields.tryFind "hash" fields
            |> Option.defaultWith (fun () -> failtest "a LastGood has a hash")
          | other -> failtest $"expected a LastGood, got {other}"
        let good = hashOf lg

        // The break, through the CLI, so propagation repoints the router at the broken page.
        let! watch =
          evalUnder
            state
            "Darklang.LanguageTools.Live.watch(Darklang.SCM.Branch.mainBranchId)"
        do! author $"Tests.{m}.page" "(): String = 3"
        let! (watch, _) = pollChange state watch "the break was not reported"
        let! lg =
          callByName
            state
            "Darklang.LanguageTools.Live.refresh"
            [ RT.DUuid PT.BranchId.Main.Guid; lg ]
        Expect.equal
          (hashOf lg)
          good
          "the break keeps the router on its last good version"

        // The fix, WITHOUT propagation: the router's newest version still calls the broken page.
        let body = System.Random.Shared.Next(1_000, 1_000_000_000)
        let! _ =
          authorIntoMain
            $"module Tests.{m}\n\nlet page(): String = \"fixed {body}\""
        let! _ = pollChange state watch "the fix was not reported"
        let! lg =
          callByName
            state
            "Darklang.LanguageTools.Live.refresh"
            [ RT.DUuid PT.BranchId.Main.Guid; lg ]
        Expect.equal
          (hashOf lg)
          good
          "the router's version built against the broken page is not adopted; the last good one stays"
        let! why = callByName state "Darklang.LanguageTools.Live.diagnostic" [ lg ]
        match why with
        | RT.DEnum(_, _, _, "Some", [ RT.DString s ]) ->
          Expect.stringContains
            s
            "expected String, got Int64"
            "and the reason names the broken callee's error"
        | other -> failtest $"expected a diagnostic, got {other}"
      })

/// The `--live` stream: a page's listener says which version served it, and an edit that lands
/// after the page was served (even before the stream opened) is reported to it.
let private devStreamReportsAnEditAfterTheServe =
  cliTest
    "a serve --live page is told to reload for an edit made after it was served"
    (fun target ->
      task {
        let state = executionState target
        let author = author target
        do! author "Tests.LiveStream.page" "(): String = \"one\""
        do!
          author
            "Tests.LiveStream.router"
            "(req: Stdlib.Http.Request): Stdlib.Http.Response = Stdlib.Http.responseWithHtml(200, Tests.LiveStream.page())"
        do!
          withLiveServer
            state
            "Darklang.SCM.Branch.mainBranchId"
            (locSource [ "LiveStream" ] "router")
            true
            [ "[live] now on the new version of Tests.LiveStream.router"
              "[live] page told to reload" ]
            (fun port ->
              task {
                use client = new System.Net.Http.HttpClient()
                let! page = client.GetStringAsync($"http://127.0.0.1:{port}/")
                // The page carries its own version, so the edit below is reported even though it
                // lands before the stream opens.
                Expect.stringContains
                  page
                  "/__live?from="
                  "the listener says which version"
                let from =
                  let marker = "/__live?from="
                  let start = page.IndexOf marker + marker.Length
                  page.Substring(start, page.IndexOf("'", start) - start)
                do! author "Tests.LiveStream.page" "(): String = \"two\""
                use cts = new CancellationTokenSource(20_000)
                let! stream =
                  client.GetStreamAsync(
                    $"http://127.0.0.1:{port}/__live?from={from}",
                    cts.Token
                  )
                use reader = new System.IO.StreamReader(stream)
                let mutable said = ""
                while said = "" && not cts.IsCancellationRequested do
                  let! line = reader.ReadLineAsync()
                  if line <> null && line.StartsWith "data:" then said <- line
                Expect.equal
                  said
                  "data: reload"
                  "the stream told the page to reload"
                // EOF means the server finished the event, including its diagnostic.
                let! _ = reader.ReadToEndAsync(cts.Token)
                return ()
              })
      })


/// Under `--live`, a handler that fails at run time answers a page that carries the reload
/// listener, so the tab recovers when the edit that fixes it lands.
let private devErrorPageCarriesTheListener =
  cliTest
    "a serve --live error page still carries the /__live listener"
    (fun target ->
      task {
        let state = executionState target
        let author = author target
        do!
          author
            "Tests.LiveDev.router"
            "(req: Stdlib.Http.Request): Stdlib.Http.Response = Stdlib.Http.responseWithText(200, Stdlib.display(1 / 0))"
        do!
          withLiveServer
            state
            "Darklang.SCM.Branch.mainBranchId"
            (locSource [ "LiveDev" ] "router")
            true
            [ "[HttpServer] the handler failed: Cannot divide by 0"
              "[HttpServer] GET / 500 Nms" ]
            (fun port ->
              task {
                use client = new System.Net.Http.HttpClient()
                let! response = client.GetAsync($"http://127.0.0.1:{port}/")
                let! body = response.Content.ReadAsStringAsync()
                Expect.equal (int response.StatusCode) 500 "the handler failed"
                Expect.stringContains
                  (string response.Content.Headers.ContentType)
                  "text/html"
                  "the failure is a page"
                Expect.stringContains
                  body
                  "/__live"
                  "and the page carries the listener"
                Expect.stringContains
                  body
                  "The handler failed"
                  "with the error on it"
              })
      })

/// The Dark source for an annotated print of a function: its live values, one per call at a
/// line position, as `// = value` after the code.
let private annotatedPrint (owner : string) (modul : string) (name : string) =
  $"""let loc = Darklang.LanguageTools.ProgramTypes.ItemLocation {{ owner = "{owner}", modules = ["{modul}"], name = "{name}" }}
let bid = Darklang.SCM.Branch.mainBranchId
let values =
  match Darklang.LanguageTools.Live.Values.replay((Darklang.Cli.initState()).accountID, bid, loc) with
  | Some(v) -> v.byExpr |> Darklang.Stdlib.Dict.map(fun(_, d) -> Darklang.PrettyPrinter.RuntimeTypes.dval(bid, d))
  | None -> Darklang.Stdlib.Dict.empty
let base = Darklang.PrettyPrinter.ProgramTypes.Context.forModule(bid, ["{owner}", "{modul}"])
let ctx = {{ base with liveValues = values }}
match Darklang.LanguageTools.PackageManager.Function.find(bid, loc) with
| Some(hash) ->
  match Darklang.LanguageTools.PackageManager.Function.get(hash) with
  | Some(fn) -> Darklang.PrettyPrinter.ProgramTypes.packageFn(ctx, fn)
  | None -> "no fn"
| None -> "no hash"
"""

/// The Dark source for two prints of one function under the EDITOR's context: the plain one and
/// the annotated one, joined by a marker. The LSP finds its hints by zipping these line for line,
/// so they must have the same number of lines whatever the code is.
let private plainAndAnnotated (owner : string) (modul : string) (name : string) =
  $"""let loc = Darklang.LanguageTools.ProgramTypes.ItemLocation {{ owner = "{owner}", modules = ["{modul}"], name = "{name}" }}
let bid = Darklang.SCM.Branch.mainBranchId
let values =
  match Darklang.LanguageTools.Live.Values.replay((Darklang.Cli.initState()).accountID, bid, loc) with
  | Some(v) -> v.byExpr |> Darklang.Stdlib.Dict.map(fun(_, d) -> Darklang.PrettyPrinter.RuntimeTypes.dval(bid, d))
  | None -> Darklang.Stdlib.Dict.empty
let ctx = Darklang.PrettyPrinter.ProgramTypes.Context.forBranch(bid)
match Darklang.LanguageTools.PackageManager.Function.find(bid, loc) with
| Some(hash) ->
  match Darklang.LanguageTools.PackageManager.Function.get(hash) with
  | Some(fn) ->
    (Darklang.PrettyPrinter.ProgramTypes.packageFn(ctx, fn))
    + "@@@"
    + (Darklang.PrettyPrinter.ProgramTypes.packageFn({{ ctx with liveValues = values }}, fn))
  | None -> "no fn"
| None -> "no hash"
"""


/// A stage's `// = value` is a comment, so nothing the enclosing expression prints after it on the
/// same line may follow it: a `)` or `,` there would be commented out, and the source shown could
/// not be pasted back.
let private pipeStageValuesStayOutsideTheirDelimiters =
  cliTestWithFreshTraces
    "a pipe's stage values sit after the delimiter that closes it, not around it"
    (fun target ->
      task {
        let author = author target
        do!
          author
            "Tests.PipeVals.asArg"
            "(xs: List<Int64>): String =\n  Stdlib.display(xs |> Stdlib.List.map(fun x -> x + 1) |> Stdlib.List.length)"
        do!
          author
            "Tests.PipeVals.inTuple"
            "(xs: List<Int64>): (Int64 * Int64) =\n  (xs |> Stdlib.List.map(fun x -> x + 1) |> Stdlib.List.length, 7)"
        do!
          author
            "Tests.PipeVals.inList"
            "(xs: List<Int64>): List<Int64> =\n  [ xs |> Stdlib.List.map(fun x -> x + 1) |> Stdlib.List.length ]"

        for fn in [ "asArg"; "inTuple"; "inList" ] do
          let! _ = runCli target [ "eval"; $"Tests.PipeVals.{fn}([1, 2])" ]
          ()

        let! asArg = runCli target [ "traces"; "show"; "Tests.PipeVals.asArg" ]
        Expect.stringContains
          asArg
          "|> List.length // = 2\n  ) // = \"2\""
          "the paren closes on its own line, after the stage's value"
        Expect.isFalse (asArg.Contains "// = 2)") "and is not inside the comment"

        let! inTuple = runCli target [ "traces"; "show"; "Tests.PipeVals.inTuple" ]
        Expect.stringContains
          inTuple
          "|> List.length, // = 2"
          "the comma comes before the value"
        Expect.isFalse (inTuple.Contains "// = 2,") "and is not inside the comment"

        // Already right before the change, since the bracket goes on a line of its own: kept so
        // it stays right.
        let! inList = runCli target [ "traces"; "show"; "Tests.PipeVals.inList" ]
        Expect.stringContains
          inList
          "|> List.length // = 2"
          "the last stage keeps its value"
      })


/// Live values: a function's last recorded call, run again through the code as it is NOW, with
/// the value of every call inside it put beside the code. The trace names the call by the
/// function's dotted name; the current version's hash is what runs. So an edit to a callee shows
/// up on the next replay without a new call being recorded.
/// Pointing the preview at a run other than the newest: classic's trace dots, where clicking a
/// different dot shows you that request's values.
let private previewPicksWhichRunToShow =
  cliTestWithFreshTraces
    "traces calls lists the traces, and traces show renders the one you pick"
    (fun target ->
      task {
        let author = author target
        do!
          author
            "Tests.Inbox.describe"
            "(name: String): String =\n  let upper = Stdlib.String.toUppercase(name)\n  Stdlib.String.append(upper, \"!\")"

        let! _ = runCli target [ "eval"; "Tests.Inbox.describe(\"bob\")" ]
        let! _ = runCli target [ "eval"; "Tests.Inbox.describe(\"alice\")" ]

        let! listed = runCli target [ "traces"; "calls"; "Tests.Inbox.describe" ]
        let rows =
          listed.Split('\n')
          |> Array.filter (fun l -> l.Contains "eval")
          |> Array.toList
        Expect.equal (List.length rows) 2 "one row per run that went through it"

        // The newest run by default.
        let! newest = runCli target [ "traces"; "show"; "Tests.Inbox.describe" ]
        Expect.stringContains newest "\"ALICE\"" "the newest run's value"

        // ... and an older one by its id, which is the whole point of the list.
        let older = (List.item 1 rows).Trim().Split(' ') |> Array.head
        let! chosen =
          runCli target [ "traces"; "show"; "Tests.Inbox.describe"; older ]
        Expect.stringContains chosen "\"BOB\"" "the run that was asked for"
        Expect.isFalse (chosen.Contains "\"ALICE\"") "and not the newest one"
      })


/// A pipe's stages each carry a value, and the value of step two is the thing you wanted. Showing
/// them means one stage per line, because a comment cannot sit in the middle of one -- so the
/// layout depends on the values, which is exactly what the editor's hints cannot survive. The two
/// halves of that are what this pins.
let private pipeStagesCarryTheirValues =
  cliTestWithFreshTraces
    "a pipe shows a value per stage, and the editor's print keeps its lines"
    (fun target ->
      task {
        let author = author target
        do!
          author
            "Tests.Pipes.sizes"
            "(n: Int64): Int64 =\n  [1, 2, n] |> Stdlib.List.map(fun x -> x * 2) |> Stdlib.List.length"

        let! ran = runCli target [ "eval"; "Tests.Pipes.sizes(5)" ]
        Expect.stringContains ran "3" "the call ran"

        let! shown = runCli target [ "traces"; "show"; "Tests.Pipes.sizes" ]
        Expect.stringContains
          shown
          "|> List.map(fun x -> x * 2) // = [2, 4, 10]"
          "what came out of the middle stage, on its own line"
        Expect.stringContains
          shown
          "|> List.length // = 3"
          "and out of the last one"

        // The editor's contract: the annotated print gains characters, never lines. A `// = value`
        // is zero columns wide for layout, and the pipe is left on one line here, so the two
        // prints zip.
        let state = executionState target
        let! both = evalUnder state (plainAndAnnotated "Tests" "Pipes" "sizes")
        match both with
        | RT.DString printed ->
          match printed.Split "@@@" with
          | [| plain; annotated |] ->
            Expect.equal
              (annotated.Split('\n').Length)
              (plain.Split('\n').Length)
              "same number of lines with the values as without"
            Expect.isFalse
              (annotated.Contains "// =")
              "and no annotation at all on a pipe the editor has to keep on one line"
          | other -> failtest $"expected two prints, got {other.Length}"
        | other -> failtest $"expected the prints, got {other}"
      })


/// A replay re-runs the whole recorded run, so a run past the limits is refused rather than
/// replayed on a keystroke. The time that counts is the time spent in package code: a one-line
/// eval spends most of its wall clock starting up.
let private liveValuesStayBounded =
  cliTestWithFreshTraces "live values refuse a run past the limits" (fun target ->
    task {
      let state = executionState target
      do! author target "Tests.LiveBound.inc" "(n: Int64): Int64 = (n + 1)"
      do! author target "Tests.LiveBound.dec" "(n: Int64): Int64 = (n - 1)"
      let! out = runCli target [ "eval"; "Tests.LiveBound.inc(41)" ]
      Expect.stringContains out "42" "the call ran"
      // pin the recorded times: the limits are the point, not how fast this box ran it
      let pin (wallMs : int) (codeUs : int) =
        Sql.query store $"UPDATE traces SET duration_ms = {wallMs}"
        |> Sql.executeStatement
        Sql.query store $"UPDATE trace_fns SET total_us = {codeUs}"
        |> Sql.executeStatement
      pin 10 10_000

      let within (ms : string) (fns : string) =
        $"""match Darklang.LanguageTools.Live.Values.newestRun(Darklang.SCM.Branch.mainBranchId, Darklang.LanguageTools.ProgramTypes.ItemLocation {{ owner = "Tests", modules = ["LiveBound"], name = "inc" }}) with
| Some(run) ->
  let v = Darklang.LanguageTools.Live.Values.replayWithin({ms}, {fns}, (Darklang.Cli.initState()).accountID, Darklang.SCM.Branch.mainBranchId, run)
  (Darklang.Stdlib.Dict.size(v.byExpr), Darklang.Stdlib.Option.withDefault(v.skipped, ""))
| None -> (-1, "no trace")"""
      let expectSkipped (label : string) (ms : string) (fns : string) =
        task {
          match! evalUnder state (within ms fns) with
          | RT.DTuple(RT.DInt64 n, RT.DString why, []) ->
            Expect.equal n 0L $"{label}: nothing replayed"
            Expect.stringContains
              why
              "too large to show live values"
              $"{label}: and says why"
          | other -> failtest $"{label}: expected (0, why), got {other}"
        }
      match! evalUnder state (within "1000" "500") with
      | RT.DTuple(RT.DInt64 n, RT.DString "", []) ->
        Expect.isGreaterThan n 0L "a small run is replayed"
      | other -> failtest $"expected (n, \"\"), got {other}"
      do! expectSkipped "over the time limit" "9" "500"
      do! expectSkipped "over the fn limit" "1000" "0"
      // a slow start alone does not stop a replay, but a run that looped in builtins does
      pin 200 1_000
      match! evalUnder state (within "75" "500") with
      | RT.DTuple(RT.DInt64 n, RT.DString "", []) ->
        Expect.isGreaterThan n 0L "a quick run with a slow start is replayed"
      | other -> failtest $"expected (n, \"\"), got {other}"
      pin 2000 1_000
      do! expectSkipped "over the wall clock cap" "75" "500"
    })


/// The agent's side of the live loop, without the agent: `Live.observe` renders a view headless
/// through `Ui.Text` (the third renderer), taking each fn at its newest version that passes its
/// checks and, when that one raises, the picture from the version before it; `Live.show` names
/// the view a host loop should be on, through the store so the host wakes for it.
let private observeAndShow =
  cliTest
    "observe renders a view headless and show points a host at it"
    (fun target ->
      task {
        let state = executionState target
        let author = author target
        let viewLoc = ("(" + locSource [] "LiveObs" + ")")
        let observe () =
          evalUnder
            state
            $"""let o = Darklang.LanguageTools.Live.observe(Darklang.SCM.Branch.mainBranchId, {viewLoc})
(Darklang.Stdlib.Option.isSome(o.report), o.rte, o.render)"""
        let unpack (dv : RT.Dval) =
          match dv with
          | RT.DTuple(RT.DBool hasReport, rte, [ RT.DString render ]) ->
            let rte =
              match rte with
              | RT.DEnum(_, _, _, "Some", [ RT.DString e ]) -> Some e
              | _ -> None
            (hasReport, rte, render)
          | other -> failtest $"expected an observation, got {other}"

        do! author "Tests.LiveObs.init" "(): Int64 = 3"
        do!
          author
            "Tests.LiveObs.update"
            "(m: Int64, e: Darklang.Cli.LiveView.Host.Event<Int64>): Int64 = m"
        do!
          author
            "Tests.LiveObs.render"
            "(m: Int64): Stdlib.Cli.UI.Node.Node<Int64> = Stdlib.Cli.UI.Node.column([ Stdlib.Cli.UI.Node.bold(\"Obs\"), Stdlib.Cli.UI.Node.table([ \"k\", \"v\" ], [ [ \"count\", Stdlib.display(m) ] ]), Stdlib.Cli.UI.Node.row([ Stdlib.Cli.UI.Node.text(\"a\"), Stdlib.Cli.UI.Node.Node.Button(\"go\", 1) ]), Stdlib.Cli.UI.Node.band(Stdlib.Cli.UI.Node.Severity.Error, \"boom\") ])"

        let! first = observe ()
        let (hasReport, rte, render) = unpack first
        Expect.isFalse hasReport "the newest version passes its checks"
        Expect.equal rte None "and runs"
        Expect.equal
          render
          "Obs\nk      v\n-----  -\ncount  3\na [ go ]\n! boom"
          "the tree as plain text: table rows, a row side by side, a boxed button, a marked band"

        // A save that fails its checks: the previous picture, with the report.
        do!
          author
            "Tests.LiveObs.render"
            "(m: Int64): Stdlib.Cli.UI.Node.Node<Int64> = Stdlib.Cli.UI.Node.text(3)"
        let! broken = observe ()
        let (hasReport, rte, render) = unpack broken
        Expect.isTrue hasReport "the newest version's report is there"
        Expect.equal rte None "nothing raised"
        Expect.stringContains
          render
          "count  3"
          "and the version before it is the picture"

        // A save that raises: the previous picture, with the error.
        do!
          author
            "Tests.LiveObs.render"
            "(m: Int64): Stdlib.Cli.UI.Node.Node<Int64> = Stdlib.Cli.UI.Node.text(Stdlib.display(m / 0))"
        let! raised = observe ()
        let (hasReport, rte, render) = unpack raised
        Expect.isFalse hasReport "this version passes its checks"
        match rte with
        | Some e ->
          Expect.stringContains e "divide by 0" "the runtime error is reported"
        | None -> failtest "expected the runtime error"
        Expect.stringContains
          render
          "count  3"
          "and the version before it is the picture"

        // `show` names a view through the store; the host loop switches on its next turn.
        do! author "Tests.LiveOther.init" "(): Int64 = 0"
        do!
          author
            "Tests.LiveOther.update"
            "(m: Int64, e: Darklang.Cli.LiveView.Host.Event<Int64>): Int64 = m"
        do!
          author
            "Tests.LiveOther.render"
            "(m: Int64): Stdlib.Cli.UI.Node.Node<Int64> = Stdlib.Cli.UI.Node.text(\"the other view\")"
        let view =
          "Darklang.Cli.LiveView.Model.View { name = \"Tests.LiveOther\", title = \"O\", init = \"Tests.LiveOther.init\", update = \"Tests.LiveOther.update\", render = \"Tests.LiveOther.render\", every = Stdlib.Option.Option.None, keys = Stdlib.Option.Option.None }"
        let! prepared =
          evalUnder
            state
            $"Darklang.Cli.LiveView.Host.prepare(Darklang.SCM.Branch.mainBranchId, {view})"
        let session =
          match prepared with
          | RT.DEnum(_, _, _, "Ok", [ s ]) -> s
          | other -> failtest $"the view did not prepare: {other}"
        let driver = loopDriver state
        let! sizeDv =
          evalUnder state "Darklang.Stdlib.Cli.Tui.Size { width = 40, height = 8 }"
        let rowsOf (s : RT.Dval) =
          task {
            let! rows =
              callByName state "Darklang.Cli.LiveView.Host.plainRows" [ s; sizeDv ]
            return plainRows rows
          }
        let! before = rowsOf session
        Expect.contains before "the other view" "the host is on the other view"

        // Put the broken render back to a good one first, so the shown view has a frame.
        do!
          author
            "Tests.LiveObs.render"
            "(m: Int64): Stdlib.Cli.UI.Node.Node<Int64> = Stdlib.Cli.UI.Node.text(\"count \" + Stdlib.display(m))"
        let! _ = evalUnder state $"Darklang.LanguageTools.Live.show({viewLoc})"
        let! shown = evalUnder state "Darklang.LanguageTools.Live.shown()"
        match shown with
        | RT.DEnum(_, _, _, "Some", [ RT.DRecord(_, _, _, fields) ]) ->
          Expect.equal
            (RT.RecordFields.tryFind "name" fields)
            (Some(RT.DString "LiveObs"))
            "shown reads back"
        | other -> failtest $"expected the shown view, got {other}"

        pushTick driver
        let! session = stepOn driver "Darklang.Cli.LiveView.Host.step" [ session ]
        let! after = rowsOf session
        Expect.contains after "count 3" "the host switched to the shown view"
        // The same wake carried the render's save, so the reload's toast wins over "showing".
        Expect.stringContains
          (String.concat " " after)
          "changed:"
          "and the toast says what changed, not that it switched"
      })


/// `dark profile` cuts a run at every wait for input: each key gets a slice of its own, named
/// after it, holding the work done for it and not the wait before it.
let private profileSlicesAtEachKey =
  cliTest
    "a profile has one slice per key, with that key's work and without the wait"
    (fun target ->
      task {
        let state = executionState target
        let author = author target
        do!
          author
            "Tests.Profile.work"
            "(n: Int64): Int64 = if n <= 0 then 0 else 1 + Tests.Profile.work(n - 1)"
        do!
          author
            "Tests.Profile.turn"
            "(n: Int64): Int64 = (let _ = Darklang.Stdlib.Host.await(Darklang.Stdlib.Host.begin(), [ Darklang.Stdlib.Host.EventSpec.Key ]) in Tests.Profile.work(n))"
        let! (LibExecution.ProgramTypes.Hash work) =
          findPackageFn "Tests.Profile.work"

        let driver = loopDriver state
        // The key is pressed a second after the turn starts waiting for it.
        let turn (n : int64) (key : string) =
          task {
            let running = stepOn driver "Tests.Profile.turn" [ RT.DInt64 n ]
            do! Task.Delay 1000
            do! pushKey driver key ""
            let! _ = running
            return ()
          }

        LibExecution.Profiler.start ()
        let! slices =
          task {
            try
              do! turn 5L "A"
              do! turn 500L "B"
              return LibExecution.Profiler.finish ()
            finally
              LibExecution.Profiler.finish ()
              |> ignore<list<LibExecution.Profiler.Slice>>
          }

        Expect.equal
          (slices |> List.map (fun s -> s.input))
          [ ""; "a"; "b" ]
          "a slice before the first key, then one per key, named by what it typed"
        let a = slices[1]
        let b = slices[2]
        let calls (s : LibExecution.Profiler.Slice) =
          match s.packageFns.TryGetValue work with
          | true, row -> row.calls
          | false, _ -> 0L
        Expect.equal
          (calls a, calls b)
          (6L, 501L)
          "each key's slice has its own key's calls"
        Expect.isGreaterThan
          (b.instructions - a.instructions)
          1000L
          "and its instructions"
        // Only a key's slice follows a wait. The first one is the start up to the first wait, which
        // a loaded machine can stretch past a second with no wait in it at all.
        let second = System.Diagnostics.Stopwatch.Frequency
        for s in [ a; b ] do
          Expect.isLessThan
            s.ticks
            second
            $"slice '{s.input}' leaves out the second spent waiting for its key"
      })


let tests : List<Test> =
  [ waitingLongForTheUpgradeLock
    aWaiterNamesTheHolder
    nothingToGrowDoesNotWait
    versionAndStatusAnswer
    profileEval
    profileRecursion
    profileCompareAndView
    firstRunAtOnceSetsUpOneStore
    instanceMovesIntoTheStore
    backupsCanBeTaken
    backupsRefusesToRestoreWhatIsNotThere
    storeBackupsKeepTheWal
    backupsVerifyNamesDamage
    upgradeBackupSortsByItsTime
    dailyBackupKeepsThree
    permissionsLists
    storeReadsRequirePackageRead
    approvalsNameTheirDependencies
    namedApprovalWorkflow
    permissionRemovalCanonicalizesPaths
    nestedEvaluationCannotResetCallerAccess
    nestedEvaluationKeepsRestrictions
    expiringApproval
    foldCallbackKeepsItsAccess
    approvalsDoNotOverrideCurrentCode
    unapprovingAnUnapprovedNameSaysSo
    opsAndCommitsDescribeTheLog
    showTellsYouWhatACommitHolds
    constraintsAndConflictsReportQuiet
    testSequenced (
      testList
        "live"
        [ serveFollowsEdits
          serveFollowsAnEditInsideALambda
          serveFollowsAnEditBehindAVal
          pollAndAffects
          treeRendersTheSameEverywhere
          viewFollowsEdits
          nestedLoopsEachSeeAnEdit
          profileSlicesAtEachKey
          modelSavesAndResumes
          pollIgnoresAnOpUntilItIsApplied
          pollOnABranchSeesTheBranchsOwnSaves
          serveFollowsEditsOnABranch
          previewOfAServedRequest
          aFixedCalleeIsNotAdoptedThroughItsBrokenDependent
          devErrorPageCarriesTheListener
          devStreamReportsAnEditAfterTheServe
          liveValuesStayBounded
          pipeStagesCarryTheirValues
          previewPicksWhichRunToShow
          pipeStageValuesStayOutsideTheirDelimiters
          observeAndShow ]
    ) ]
