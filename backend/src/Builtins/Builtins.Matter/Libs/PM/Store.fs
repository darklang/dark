/// Store-metadata builtins: this instance's own package-store path + the Release coordinate it speaks.
/// These are facts about the local package STORE, used across the CLI (`dark version`, `dark ops`, config)
/// and by sync — not sync's own machinery, so they live with the package manager, not under Sync/. (The
/// wrappers live under `Darklang.SCM.Wire` on the Dark side; the F# home is here.)
module Builtins.Matter.Libs.PM.Store


open Prelude
open LibExecution.RuntimeTypes
open LibExecution.Effects
open LibExecution.Builtin.Shortcuts

module Dval = LibExecution.Dval
module NR = LibExecution.RuntimeTypes.NameResolution


/// Only trusted CLI code may administer the whole store.
/// Calling a wrapper does not give guest code that authority.
let private requireHost (state : ExecutionState) : unit =
  if not state.canManagePolicies then
    RuntimeError.TrustedCommandOnly RuntimeError.TrustedCommands.StoreBackups
    |> raiseRTE


/// Refuse a change to a `LibDB.Config.isPersonOnly` key unless the CLI itself is making it.
/// Guest code (`run`, `eval`, a served handler, a package test) has `canManagePolicies` off.
let private requireThePerson (state : ExecutionState) (key : string) : unit =
  if LibDB.Config.isPersonOnly key && not state.canManagePolicies then
    RuntimeError.TrustedCommandOnly(
      RuntimeError.TrustedCommands.PersonOnlySetting key
    )
    |> raiseRTE


let private backupTypeName () =
  FQTypeName.fqPackage (
    LibExecution.PackageRefs.Type.LanguageTools.LocalStore.backup ()
  )

let private backupActionTypeName () =
  FQTypeName.fqPackage (
    LibExecution.PackageRefs.Type.LanguageTools.LocalStore.backupAction ()
  )

let private backupToDT (b : LibDB.StoreBackups.Backup) : Dval =
  let tn = backupTypeName ()
  DRecord(
    tn,
    tn,
    [],
    RecordFields.ofList
      [ "name", DString b.name
        "path", DString b.path
        "bytes", Dval.dint64 (int64 b.bytes) ]
  )


let fns () : List<BuiltInFn> =
  [
    // This instance's OWN package store path (data.db). The op-log builtins write ops here; the sync config
    // tables (sync_peers/sync_cursors) live here too — the daemon/CLI don't have to know the path.
    { name = fn "localDbPath" 0
      typeParams = []
      parameters = [ Param.make "unit" TUnit "" ]
      returnType = TString
      description = "The file path of this instance's own package store (data.db)."
      fn =
        (function
        | exeState, _, _, [| DUnit |] -> (DString exeState.store.path)
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = Set.empty
      deprecated = NotDeprecated }

    // Every whole copy of this instance's store: the backups kept beside it, and a snapshot
    // written elsewhere. F# owns the folder, the names and the copying (`LibDB.StoreBackups`);
    // Dark says which action and prints what comes back.
    //
    // The store path is guarded, so the file builtins refuse it and `dark backups` could not
    // do this for itself. First-party only, checked the way the sync transport checks it:
    // replacing the store wholesale from a file is not something a guest holding
    // package-write should be able to reach through a wrapper.
    { name = fn "storeBackup" 0
      typeParams = []
      parameters =
        [ Param.make
            "action"
            (TCustomType(NR.ok (backupActionTypeName ()), []))
            "what to do" ]
      returnType =
        TypeReference.result
          (TList(TCustomType(NR.ok (backupTypeName ()), [])))
          TString
      description =
        "Lists, takes, restores, deletes or verifies this instance's store backups, or snapshots the store "
        + "to a path. Returns the backups the action is about, or the failure as an Error."
      fn =
        (function
        | state, _, _, [| DEnum(_, _, _, caseName, fields) |] ->
          requireHost state
          let db = state.store.path
          let result =
            match caseName, fields with
            | "List", [] -> Ok(LibDB.StoreBackups.list db)
            | "Create", [] ->
              LibDB.StoreBackups.create db |> Result.map List.singleton
            | "Restore", [ DString name ] ->
              LibDB.StoreBackups.restore db name |> Result.map List.singleton
            | "Delete", [ DString name ] ->
              LibDB.StoreBackups.delete db name |> Result.map List.singleton
            | "Verify", [ DString name ] ->
              LibDB.StoreBackups.verify db name |> Result.map List.singleton
            | "SnapshotTo", [ DString path ] ->
              LibDB.StoreBackups.snapshotTo db path |> Result.map List.singleton
            | _ -> incorrectArgs ()
          let backupKT = KTCustomType(backupTypeName (), [])
          let listKT = KTList(ValueType.Known backupKT)
          match result with
          | Ok backups ->
            backups
            |> List.map backupToDT
            |> Dval.list backupKT
            |> Dval.resultOk listKT KTString
          | Error e -> Dval.resultError listKT KTString (DString e)
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.PackageRead; Effect.PackageWrite ]
      deprecated = NotDeprecated }


    { name = fn "compiledBuildAbout" 0
      typeParams = []
      parameters =
        [ Param.make "name" TString "The build's file name in the build cache" ]
      returnType = TypeReference.option TString
      description = "What made a build `dark compile` kept, as recorded, or None."
      fn =
        (function
        | exeState, _, _, [| DString name |] ->
          LibDB.CompiledBuilds.get exeState.store name
          |> Option.map DString
          |> Dval.option KTString
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.PackageRead ]
      deprecated = NotDeprecated }

    { name = fn "compiledBuildRecord" 0
      typeParams = []
      parameters =
        [ Param.make "name" TString "The build's file name in the build cache"
          Param.make "about" TString "What made it, replacing what was recorded" ]
      returnType = TUnit
      description = "Records what made a build `dark compile` kept."
      fn =
        (function
        | exeState, _, _, [| DString name; DString about |] ->
          LibDB.CompiledBuilds.put exeState.store name about
          DUnit
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.PackageRead; Effect.PackageWrite ]
      deprecated = NotDeprecated }

    { name = fn "configGet" 0
      typeParams = []
      parameters = [ Param.make "key" TString "" ]
      returnType = TypeReference.option TString
      description = "Get a local config value (config_v0), or None if it is not set."
      fn =
        (function
        | exeState, _, _, [| DString key |] ->
          // `instance.*` is made (or moved in from `cli-config.json`) on first ask.
          if key.StartsWith "instance." then
            LibDB.Config.ensureInstance exeState.store
          let v = LibDB.Config.get exeState.store key
          Dval.option KTString (Option.map DString v)
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.PackageRead ]
      deprecated = NotDeprecated }

    { name = fn "configSet" 0
      typeParams = []
      parameters =
        [ Param.make "key" TString ""
          Param.make "value" (TypeReference.option TString) "None unsets the key" ]
      returnType = TypeReference.result TUnit TString
      description =
        "Set a local config value (config_v0), or unset it with None so its reader falls back "
        + "to the default. Local + unsynced. Refuses a key nothing reads, a value the reader "
        + "would not take, and the keys only the runtime writes (`current_branch`, "
        + "`instance.id`), saying why in the Error. Code cannot change the settings that open "
        + "the network guard or decide what traces record; only `dark config set` can."
      fn =
        (function
        | state, _, _, [| DString key; DEnum(_, _, _, "Some", [ DString value ]) |] ->
          requireThePerson state key
          let resolves name =
            LibDB.PackageManager.resolveFnRef state.store name |> Option.isSome
          match LibDB.Config.check resolves key value with
          | Error e -> Dval.resultError KTUnit KTString (DString e)
          | Ok() ->
            // A name set before anything asked for the id must not stop the old file's id
            // from moving in.
            if key.StartsWith "instance." then
              LibDB.Config.ensureInstance state.store
            LibDB.Config.set state.store key value
            Dval.resultOk KTUnit KTString DUnit
        | state, _, _, [| DString key; DEnum(_, _, _, "None", []) |] ->
          requireThePerson state key
          match LibDB.Config.checkUnset key with
          | Error e -> Dval.resultError KTUnit KTString (DString e)
          | Ok() ->
            LibDB.Config.unset state.store key
            Dval.resultOk KTUnit KTString DUnit
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.PackageWrite ]
      deprecated = NotDeprecated }

    { name = fn "configKeysUnder" 0
      typeParams = []
      parameters =
        [ Param.make
            "prefix"
            TString
            "a namespace Dark code keeps records under, `session.`" ]
      returnType = TList TString
      description =
        "The keys stored under <param prefix>, one of the namespaces Dark code keeps records "
        + "under (`session.`, `request.`, `approval.`); none for any other prefix."
      fn =
        (function
        | exeState, _, _, [| DString prefix |] ->
          LibDB.Config.keysUnder exeState.store prefix
          |> List.map DString
          |> Dval.list KTString
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.PackageRead ]
      deprecated = NotDeprecated }

    { name = fn "configKeys" 0
      typeParams = []
      parameters = [ Param.make "unit" TUnit "" ]
      returnType = TList TString
      description =
        "The config keys a person reads with `config get`: every setting `configSet` takes, "
        + "and `instance.id`, which it does not."
      fn =
        (function
        | _, _, _, [| DUnit |] ->
          LibDB.Config.readable |> List.map DString |> Dval.list KTString
        | _ -> incorrectArgs ())
      previewable = Pure
      callEffects = Set.empty
      deprecated = NotDeprecated }

    // The store-change signal for a process that stays up (a TUI, `serve`, a daemon). See
    // `LibDB.Sqlite.DataVersion`: a counter that moves when a commit lands through any other
    // connection, so a host loop can ask "anything new?" for the cost of one pragma instead of
    // re-reading the log. Comparable only with an earlier answer from the same process. When it
    // moved, the package caches are dropped before it answers (`LibDB.Caching.storeVersion`).
    { name = fn "storeVersion" 0
      typeParams = []
      parameters = [ Param.make "unit" TUnit "" ]
      returnType = TInt64
      description =
        "The store's change counter as this process sees it: moves whenever a commit lands "
        + "through another connection. Only \"same as before\" or \"moved\" means anything."
      fn =
        (function
        | exeState, _, _, [| DUnit |] ->
          Dval.dint64 (LibDB.Caching.storeVersion exeState.store)
        | _ -> incorrectArgs ())
      previewable = Impure
      // `PackageRead`, like every other question about the package store.
      callEffects = set [ Effect.PackageRead ]
      deprecated = NotDeprecated } ]


let builtins () = LibExecution.Builtin.make [] (fns ())
