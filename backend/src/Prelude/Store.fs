module Store

/// One value per store, made by <param make> the first time that store asks for it.
type Slot<'a>(make : Prelude.Store -> 'a) =
  member this.Get(store : Prelude.Store) : 'a =
    match store.slots.TryGetValue this with
    | true, made -> made.Value :?> 'a
    | false, _ ->
      store.slots.GetOrAdd(this, (fun _ -> lazy (box (make store)))).Value :?> 'a

/// The store of the account at <param home>: `<home>/.darklang/data.db`.
let at (home : string) : Prelude.Store =
  let runDir = System.IO.Path.Combine(home, ".darklang") + "/"
  { home = home
    runDir = runDir
    path = $"{runDir}data.db"
    layerOver = None
    slots = System.Collections.Concurrent.ConcurrentDictionary() }

/// The store of the account at <param home>, a layer over the store file <param file> that only
/// this process opens (`LibDB.Sqlite.Private`).
let privateLayer (home : string) (file : string) : Prelude.Store =
  { at home with layerOver = Some file }

/// The store of the account running this process. The CLR's `UserProfile` ignores the
/// environment on Windows, so `USERPROFILE` is read first there.
let forThisUser () : Prelude.Store =
  let fromEnv name =
    match System.Environment.GetEnvironmentVariable name with
    | null
    | "" -> None
    | value -> Some value
  (if System.OperatingSystem.IsWindows() then fromEnv "USERPROFILE" else None)
  |> Option.defaultWith (fun () ->
    System.Environment.GetFolderPath(System.Environment.SpecialFolder.UserProfile))
  |> at
