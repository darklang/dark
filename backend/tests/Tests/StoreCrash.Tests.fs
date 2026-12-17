/// A dark killed in the middle of saving loses nothing it said it saved, and leaves a store that opens.
///
/// SQLite keeps each transaction whole through a kill. What only a kill can check is that every save
/// is one, or that a half-done one is harmless: the next dark has to open the store and go on.
module Tests.StoreCrash

open Expecto

open System.Threading.Tasks

open Prelude

module CliInstance = Tests.CliInstance

/// saves functions one after another, committing every fifth, and prints a line once each is done
let private saver (first : int) : string =
  """let save(i: Int64): Unit =
  let name = $"Tests.Crash.f{i}"
  let saved = Darklang.Cli.executeCliCommand([ "fn", name, $"() : Int64 = {i}" ])
  let committed =
    if i % 5 == 0 then Darklang.Cli.executeCliCommand([ "commit", name, "-y" ]) else 0u8
  if saved == 0u8 && committed == 0u8 then
    Stdlib.printLine($"saved {i}")
  else
    Stdlib.printLine($"failed {name}")

Stdlib.List.iter(Stdlib.List.range(FIRST, LAST), fun i -> save(i))
0
"""
    .Replace("FIRST", string first)
    .Replace("LAST", string (first + 199))

let private integrityCheck (store : string) : string =
  use conn =
    new Microsoft.Data.Sqlite.SqliteConnection($"Data Source={store};Pooling=False")
  conn.Open()
  use cmd = conn.CreateCommand()
  cmd.CommandText <- "PRAGMA integrity_check"
  cmd.ExecuteScalar() |> string

/// Run the saver, and SIGKILL it at a random moment once it has started saving. What it printed.
let private killMidSave
  (i : CliInstance.T)
  (rng : System.Random)
  (first : int)
  : Task<List<string>> =
  task {
    let script = System.IO.Path.Combine(i.dir, $"saver{first}.dark")
    System.IO.File.WriteAllText(script, saver first)
    let p = CliInstance.startUndrained i [ "run"; script ]
    let lines = ResizeArray<string>()
    let started = TaskCompletionSource()
    let reading =
      task {
        let mutable more = true
        while more do
          let! (line : string) = p.StandardOutput.ReadLineAsync()
          if isNull line then
            more <- false
          else
            lines.Add line
            if line.StartsWith "saved " then started.TrySetResult() |> ignore<bool>
      }
    let stderr = p.StandardError.ReadToEndAsync()
    let! _ = Task.WhenAny(started.Task, p.WaitForExitAsync())
    do! Task.Delay(rng.Next(0, 400))
    p.Kill true
    do! p.WaitForExitAsync()
    do! reading
    let! err = stderr
    if not started.Task.IsCompleted then
      failtestf "the saver saved nothing: %s\n%s" (String.concat "\n" lines) err
    p.Dispose()
    return List.ofSeq lines
  }

let private killedMidSave =
  testTask "a killed dark loses no saved work" {
    let i = CliInstance.createWithOwnFile ()
    try
      let store = System.IO.Path.Combine(i.dir, "data.db")
      let rng = System.Random()
      // the saver saves through native builtins; the grant is this throwaway store's
      let! _ = CliInstance.run i [ "permissions"; "allow"; "native" ]
      let saved = ResizeArray<string>()
      for round in 1..3 do
        let! lines = killMidSave i rng (round * 1000)
        for (line : string) in lines do
          if line.StartsWith "failed " then
            failtestf "round %d: a save failed: %s" round line
          if line.StartsWith "saved " then saved.Add(line.Substring 6)
        Expect.equal
          (integrityCheck store)
          "ok"
          $"round {round}: the store is intact"

      // everything it said it saved is there, and the next save works
      let sum = saved |> Seq.sumBy int64
      let expr =
        saved |> Seq.map (fun n -> $"Tests.Crash.f{n}()") |> String.concat " + "
      let! (out : string) = CliInstance.run i [ "eval"; expr ]
      Expect.equal (out.Trim()) (string sum) $"all {saved.Count} saves survived"
      let! (code, out, err) =
        CliInstance.runRaw i [ "fn"; "Tests.Crash.after"; "() : Int64 = 7" ]
      Expect.equal code 0 $"a save after the kills works: {out}{err}"
      let! (code, out, err) = CliInstance.runRaw i [ "commit"; "after"; "-y" ]
      Expect.equal code 0 $"and so does a commit: {out}{err}"
      CliInstance.checkBindings i
    finally
      CliInstance.dispose i
  }

let tests = testList "StoreCrash" [ killedMidSave ]
