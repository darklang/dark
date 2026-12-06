/// One dark at a time through an upgrade, and through the grow that folds what it brought. SQLite has
/// no `ADD COLUMN IF NOT EXISTS`, so each step looks before it acts, and two processes that both look
/// before either acts both try to add the column; and processes folding one upgrade's ops at once
/// fail with "database is locked".
///
/// An exclusive open of a file beside the store, which .NET holds as an OS lock (`flock` on Unix). The
/// kernel drops it when the process exits however it exits, so a crash leaves no stale lock, and a
/// leftover FILE is not a held lock. A waiter re-reads what it was about to do once it gets in, and
/// gives up after five minutes. The holder writes its pid beside the lock, so a waiter can say
/// which dark it waits on.
module LibDB.UpgradeLock

open System.IO

/// Take the lock beside <dbPath>, trying again every <retryMs>. After five minutes,
/// <giveUp> gets what happened and the last error.
let acquire
  (retryMs : int)
  (giveUp : string -> string -> System.IDisposable)
  (dbPath : string)
  : System.IDisposable =
  let path = dbPath + ".upgrade-lock"
  let holderPath = path + ".pid"
  let holder () =
    try
      match System.Int32.TryParse(File.ReadAllText holderPath) with
      | true, pid -> $"another dark (pid {pid})"
      | _ -> "another dark"
    with _ ->
      "another dark"
  let deadline = System.DateTime.UtcNow.AddMinutes 5.0
  let tryOpen () : Result<System.IDisposable, IOException> =
    try
      Ok(
        new FileStream(
          path,
          FileMode.OpenOrCreate,
          FileAccess.ReadWrite,
          FileShare.None
        )
        :> System.IDisposable
      )
    with :? IOException as e ->
      Error e
  // The retry is outside the `with`: a call from inside a handler is never a tail call, so each
  // retry kept a frame and a minute of waiting overflowed the stack.
  let rec acquire (said : bool) : System.IDisposable =
    match tryOpen () with
    | Ok held ->
      try
        File.WriteAllText(holderPath, string System.Environment.ProcessId)
      with _ ->
        ()
      held
    | Error e ->
      if System.DateTime.UtcNow > deadline then
        giveUp
          $"{holder ()} has been upgrading this store for five minutes"
          e.Message
      else
        if not said then
          eprintfn $"Waiting for {holder ()} to finish upgrading the store..."
        System.Threading.Thread.Sleep retryMs
        acquire true
  acquire false
