/// Run scripts locally using some builtin F#/dotnet libraries
module LocalExec.LocalExec

open System.Threading.Tasks

open Prelude
open LibExecution.ProgramTypes

open Fumble
open LibDB.Sqlite

module RT = LibExecution.RuntimeTypes
module PT2RT = LibExecution.ProgramTypesToRuntimeTypes
module Execution = LibExecution.Execution
module BS = LibSerialization.Binary.Serialization

module PM = LibDB.PackageManager

open Utils


module HandleCommand =

  let reloadPackages
    (store : Store)
    (hardened : LibDB.PackageRefsGenerator.Hardened)
    : Result<unit, string> =
    // Clear cached refs so an old file missing new refs won't block parsing.
    // Keep the disk file to detect changes to protected type hashes.
    LibExecution.PackageRefs.setHashes Map.empty
    // Load packages from disk, ensuring all parse well
    let files = LoadPackagesFromDisk.files ()
    let ops = LoadPackagesFromDisk.load (Builtins.all ()) files

    // What the store holds BEFORE the purge, so the reload can say what it destroyed. A reload
    // replaces the log with what `packages/` produces, so anything else in it -- ops authored
    // here -- does not survive. That is the intended behaviour of a dev
    // reload and it used to happen in silence, which is how a morning's work disappears and gets
    // blamed on whatever was edited last.
    let countOps () =
      Sql.query store "SELECT COUNT(*) as count FROM package_ops"
      |> Sql.executeRow (fun read -> read.int64 "count")
    let opsBefore = countOps ()


    // Main has no CreateBranch op and no `branches` row, so a store with an empty `branches`
    // table is a store on main. Re-folding `package_ops` is the whole rebuild.

    print "Filling ..."
    // Load all packages from disk as live ops (commit-free authoring: no init commit).
    // The first fill makes the checker and trait implementations available. The second
    // stores bodies with resolved trait calls. Initialize refs before BOTH fills: storing
    // a function also lowers it, which needs the identities in that fill's source ops.
    let fill (commitBaseline : bool) (ops : List<PackageOp>) : unit =
      LibDB.PackageRefsGenerator.initializeFromOps ops
      LibDB.Purge.purge store
      let _ = LibDB.Inserts.insertAndApplyOps store ops
      if commitBaseline then
        // The .dark files are the shipped baseline, not your draft. Commit them, or
        // every `dark status` would open on the whole package tree as uncommitted
        // work. Only the last fill needs it.
        let _ = LibDB.Inserts.commitAllAsBaseline store "package reload (baseline)"
        ()
      // Generate hashes BEFORE evaluating values, so that PackageRefs
      // lookups resolve correctly during value evaluation. The first fill's are
      // pre-resolution hashes, so only the last fill writes the shared file;
      // see `PackageRefsGenerator.generate`.
      LibDB.PackageRefsGenerator.generate store commitBaseline hardened
      ()

    fill false ops

    // The checker is written in Dark. Build its execution state after the first fill,
    // when its package items, refs and trait implementations are available.
    let exeState =
      let notify _ _ _ _ = ()
      let reportException _ _ _ _ = ()
      // `allowAll`, because this is the one trusted producer. The code being checked is the
      // checked-in `packages/` tree that was just parsed off disk, not a guest's, and the
      // checker has to read the package store to answer which implementations exist. Without this the
      // reload's own policy refuses `package-read` and 795 items come back Incomplete, with
      // the chosen implementations silently absent rather than any error.
      { Execution.createState
          store
          (Builtins.all ())
          (PM.rt store)
          Execution.noTracing
          reportException
          notify
          Utils.host with
          access =
            LibExecution.Permissions.Access.start
              LibExecution.Permissions.Policy.allowAll }

    let checkTimer = System.Diagnostics.Stopwatch.StartNew()
    // The build without the assemblies the checker reaches only in part, and the files of
    // theirs it does reach.
    let outside = Builtins.Matter.Libs.PM.TraitCalls.outsideTheChecker
    let checkerFiles =
      Builtins.Matter.Libs.PM.CheckerSources.checkerFiles
        outside
        exeState
        (PM.pt store)
    let build =
      let runtime = LibExecution.HostProcess.runtimeHashWithout outside
      let sources =
        LibExecution.HostProcess.sourcesHash
          LibConfig.Dirs.sourceRootDir
          checkerFiles
      $"{runtime} {sources}"
    print
      $"The checker runs {Set.count checkerFiles} source file(s) outside the build hash:"
    for file in checkerFiles do
      print $"  {file}"
    let chosen, unchecked, environment =
      LibExecution.HostEvents.runHere (fun () ->
        Builtins.Matter.Libs.PM.TraitCalls.resolveForReload
          exeState
          (PM.pt store)
          build
          ops)
    // The choices are written at the hashes in hand, then moved by the rehash, exactly as the
    // authoring path does it.
    let resolved = LibDB.HashStabilization.computeRealHashes chosen

    // The checker ran on the tree as written. A body it could not check, because code the
    // checker runs only means what it means once checked (a bare number does), is checked
    // again on the tree stored resolved, until none is left or none moves.
    let bodyHash (op : PackageOp) : Option<Hash> =
      match op with
      | PackageOp.AddFn f -> Some f.hash
      | PackageOp.AddValue v -> Some v.hash
      | PackageOp.AddTest t -> Some t.hash
      | _ -> None
    let uncheckedIn (checkedOps : List<int * PackageOp>) (unchecked : Set<Hash>) =
      checkedOps
      |> List.choose (fun (i, op) ->
        match bodyHash op with
        | Some h when Set.contains h unchecked -> Some i
        | _ -> None)
    let asParsed = Array.ofList ops
    let rec settle (current : List<PackageOp>) (pending : List<int>) =
      if List.isEmpty pending then
        current
      else
        fill false current
        let all = Array.ofList current
        let retry = pending |> List.map (fun i -> (i, all[i]))
        let retyped, unchecked =
          LibExecution.HostEvents.runHere (fun () ->
            Builtins.Matter.Libs.PM.TraitCalls.recheckForReload
              exeState
              (PM.pt store)
              environment
              (pending |> List.map (fun i -> asParsed[i]))
              (List.map snd retry))
        let replaced = List.zip pending retyped |> Map.ofList
        let next =
          current
          |> List.mapi (fun i op -> Map.tryFind i replaced |> Option.defaultValue op)
          |> LibDB.HashStabilization.computeRealHashes
        let left = uncheckedIn retry unchecked
        if List.length left = List.length pending then
          let names =
            let at = left |> List.choose (fun i -> bodyHash all[i]) |> Set.ofList
            current
            |> List.choose (function
              | PackageOp.SetName(loc, Reference.PackageFn h, _)
              | PackageOp.SetName(loc, Reference.PackageValue h, _)
              | PackageOp.SetName(loc, Reference.PackageTest h, _) when
                Set.contains h at
                ->
                Some(String.concat "." (loc.owner :: loc.modules @ [ loc.name ]))
              | _ -> None)
            |> List.truncate 5
            |> String.concat ", "
          print
            $"The checker could not check {List.length left} bodies, even on the resolved tree: {names}"
          next
        else
          settle next left
    let firstUnchecked = uncheckedIn (List.indexed ops) unchecked
    // Each one costs a refill and a second look, so a slow reload says why.
    if not (List.isEmpty firstUnchecked) then
      print
        $"The checker could not check {List.length firstUnchecked} bodies on the tree as written; checking them again once it is stored resolved"
    let resolved = settle resolved firstUnchecked
    // Ops, not items: recording the implementation changes the item's content hash, and every
    // caller's hash moves with it, so the count is larger than the number of calls resolved.
    let changed (after : List<PackageOp>) =
      List.zip ops after |> List.filter (fun (a, b) -> a <> b) |> List.length
    let bodies =
      ops
      |> List.filter (fun op ->
        match op with
        | PackageOp.AddFn _
        | PackageOp.AddValue _
        | PackageOp.AddTest _ -> true
        | _ -> false)
      |> List.length
    print
      $"Resolved trait calls: {changed resolved} op(s) moved; {changed chosen} of {bodies} bodies resolved in {checkTimer.Elapsed.TotalSeconds:F1}s"
    if resolved <> ops then
      fill true resolved
    else
      // Nothing to resolve, so the first fill is the final one; it still needs the baseline commit,
      // and the hash file it did not write.
      let _ = LibDB.Inserts.commitAllAsBaseline store "package reload (baseline)"
      LibDB.PackageRefsGenerator.generate store true hardened

    // Counted here rather than through the package layer, because this runs before there is one.
    // DISTINCT hash: total unique content, not a branch's view.
    let countDistinct table =
      Sql.query store $"SELECT COUNT(DISTINCT hash) as count FROM {table}"
      |> Sql.executeRow (fun read -> read.int64 "count")
    let types = countDistinct "package_types"
    let values = countDistinct "package_values"
    let fns = countDistinct "package_functions"
    let tests = countDistinct "package_tests"
    print "Loaded packages from disk "
    print $"{types} types, {values} values, {fns} fns, and {tests} tests"

    // Exact, not an estimate: the log now holds what `packages/` produces, so whatever the
    // count fell by is what a disk reload cannot reproduce.
    let opsAfter = countOps ()
    if opsBefore > opsAfter then
      print
        $"WARNING: {opsBefore - opsAfter} op(s) did not survive this reload. A reload replaces \
          the log with what `packages/` produces; ops authored here are not in it, and nothing in the base tree sends them anywhere else first."

    // What the store was loaded from, so the dev build can apply the next edit as a difference.
    PackageEdits.writeRecord store files
    Ok()

  let runMigrations (store : Store) : Result<unit, string> =
    try
      print "Running migrations"
      Migrations.run store
      print "Migrations completed successfully."
      Ok()
    with ex ->
      Error $"Migration failed: {ex.Message}"

  let exportSeed
    (store : Store)
    (outputPath : string)
    (cutAt : string)
    : Result<unit, string> =
    try
      LibDB.Seed.export store outputPath cutAt
      let size = System.IO.FileInfo(outputPath).Length / 1024L / 1024L
      print $"Seed exported to {outputPath} ({size} MB)"
      if PackageEdits.writeSeedRecord store outputPath then
        print
          $"with the files it was loaded from, in {outputPath}.package-sources.json"
      Ok()
    with ex ->
      Error $"Export failed: {ex.Message}"

  /// The PRODUCT's builtins. `Builtins.all ()` also carries `TestUtils.LibTest`, which no
  /// shipped code may name.
  let private productBuiltins () =
    LibExecution.Builtin.combine
      [ Builtins.Pure.Builtin.builtins ()
        Builtins.Http.Client.Builtin.builtins ()
        Builtins.Language.Builtin.builtins ()
        Builtins.Cli.Builtin.builtins ()
        Builtins.Matter.Builtin.builtins Builtins.Matter.Builtin.fromStore
        Builtins.CliHost.Builtin.builtins ()
        Builtins.Http.Server.Builtin.builtins () ]
      []

  /// What `raise-sites` and `bool-flag-sites` do with the baseline file a test checks against:
  /// write it whole, or drop what is gone from it and add nothing.
  type SitesFile =
    | Show
    | Write of string
    | Prune of string

  let private keepSites (file : SitesFile) (found : List<string>) : unit =
    match file with
    | Show -> ()
    | Write path ->
      System.IO.File.WriteAllLines(path, found)
      print $"wrote {path}"
    | Prune path ->
      let listed = System.IO.File.ReadAllLines path |> List.ofArray
      System.IO.File.WriteAllLines(path, LibDB.RaiseSites.prune found listed)
      print $"pruned {path}"

  /// Where the CLI can stop with a runtime error (`LibDB.RaiseSites`), grouped by what raises.
  let raiseSites (store : Store) (file : SitesFile) : Result<unit, string> =
    let names = LibDB.Raises.allFnNames store
    let closure =
      LibDB.RaiseSites.closure
        LibConfig.Dirs.sourceRootDir
        names
        (LibDB.PackagePermissions.Load.fromStore store)
    let effects =
      (productBuiltins ()).fns
      |> Seq.map (fun (KeyValue(k, b)) -> (k.name, k.version), b.callEffects)
      |> Map.ofSeq
    let declaring =
      effects
      |> Map.filter (fun e -> Set.contains LibExecution.Effects.Effect.Raise e)
      |> Map.count
    let found =
      LibDB.RaiseSites.find
        LibDB.RaiseSites.isLibrary
        (fun key -> Map.tryFind key effects)
        names
        closure
    let byCallee =
      found.sites
      |> List.groupBy (fun s -> s.callee)
      |> Map.toList
      |> List.sortBy (fun (callee, sites) -> (-(List.length sites), callee))
    print $"{declaring} builtins declare Raise"
    print
      $"{List.length found.sites} raising call(s) from the CLI's code into {List.length byCallee} function(s)"
    byCallee
    |> List.iter (fun (callee, sites) ->
      let via =
        match Map.tryFind callee found.reasons with
        | Some reasons -> "  via " + (reasons |> Set.toList |> String.concat ", ")
        | None -> ""
      print $"{List.length sites} {callee}{via}"
      sites
      |> List.countBy (fun s -> s.caller)
      |> List.sort
      |> List.iter (fun (caller, count) -> print $"    {count} {caller}"))
    keepSites file (LibDB.RaiseSites.baselineLines found.sites)
    Ok()

  /// Calls passing a bare `true`/`false` to a `Bool` parameter (`LibDB.BoolFlagSites`).
  let boolFlagSites (store : Store) (file : SitesFile) : Result<unit, string> =
    let names = LibDB.Raises.allFnNames store
    let sites = LibDB.BoolFlagSites.find store names
    let lines = LibDB.RaiseSites.baselineLines sites
    lines |> List.iter print
    keepSites file lines
    Ok()

  /// Scan `package_values.rt_dval` for referenced blob hashes and
  /// delete any `package_blobs` rows that aren't referenced.
  /// What is reachable, from the entry points a person actually drives.
  ///
  /// Two questions nothing else here answers. Which package items can no code path reach, and
  /// which builtins does no reachable item name. Both are asked of the STORE and of each item's
  /// own body, so a grep's two standing failures do not apply: a comment or a doc example cannot
  /// manufacture a reference, and a call spelled a different way in the source cannot hide one.
  ///
  /// The roots are the CLI's own entry points plus every ref the F# runtime resolves by name
  /// (`PackageRefs`), because those are calls the graph cannot see. Anything reached only through
  /// `eval` -- a demo tape, a testfile, a line a document tells you to type -- is invisible here
  /// by construction, so an unreachable LISTING is a place to look rather than a verdict. The
  /// stdlib is the obvious case: it exists to be called by code that is not in this tree, so most
  /// of it is unreachable and correctly so. The report separates it for that reason.
  let reachability (store : Store) : Result<unit, string> =
    // The repo root: this runs from the source tree, which is the only place the test and doc
    // text exists. `LibConfig.Dirs` knows where the tree is.
    let root = LibConfig.Dirs.sourceRootDir

    let rows = LibDB.KernelStore.rows store
    let label = LibDB.KernelStore.label

    let nameOf =
      rows |> List.map (fun (h, o, m, n, _) -> h, label o m n) |> Map.ofList

    let byName =
      rows |> List.map (fun (h, o, m, n, _) -> label o m n, h) |> Map.ofList

    // Every ref the runtime looks up by name is a root: F# calls it directly, so no package
    // item names it and the graph would call it dead.
    let refRoots =
      LibExecution.PackageRefs.allHashes ()
      |> Set.filter (fun h -> Map.containsKey h nameOf)

    let entryPoints =
      [ "Darklang.Cli.executeCliCommand"
        "Darklang.Cli.Registry.allCommands"
        "Darklang.Cli.initState"
        "Darklang.Cli.Workspace.launch" ]
      |> List.choose (fun n -> Map.tryFind n byName)
      |> Set.ofList

    // A third kind of root: a fully-qualified name written as a STRING in Dark source and
    // resolved at run time. The live-view host takes its callbacks that way
    // (`init = "Darklang.Cli.TraceWatch.init"`), so no body references those functions and the
    // walk calls the whole panel dead -- nine items of `ps --watch` and `traces --watch`, which
    // both demonstrably work. Any `"Darklang.X.y"` in a .dark file counts.
    let stringNamedRoots =
      let re =
        System.Text.RegularExpressions.Regex "\"(Darklang(?:\.[A-Za-z0-9_]+)+)\""

      let dark =
        if System.IO.Directory.Exists(System.IO.Path.Combine(root, "packages")) then
          System.IO.Directory.EnumerateFiles(
            System.IO.Path.Combine(root, "packages"),
            "*.dark",
            System.IO.SearchOption.AllDirectories
          )
          |> List.ofSeq
        else
          []

      dark
      |> List.collect (fun f ->
        try
          re.Matches(System.IO.File.ReadAllText f)
          |> Seq.map (fun m -> m.Groups[1].Value)
          |> List.ofSeq
        with _ ->
          [])
      |> List.distinct
      |> List.choose (fun n -> Map.tryFind n byName)
      |> Set.ofList

    print $"  {Set.count stringNamedRoots} root(s) named as strings in Dark source"
    let roots = Set.unionMany [ refRoots; entryPoints; stringNamedRoots ]
    print
      $"roots: {Set.count roots} ({Set.count entryPoints} CLI entry point(s), {Set.count refRoots} PackageRefs)"

    // A body's VALUE references, which `Analysis.names` does not carry: it collects fn names
    // only. Without these, `DemoData.HttpServerTest.router` reaches its three handlers through a
    // `val` of them and the handlers read as unreachable.
    let bodies = LibDB.KernelStore.bodies store rows

    let loaded =
      bodies |> List.choose (fun (h, b) -> b |> Option.map (fun b -> (h, b)))
    let analyzed = List.length loaded
    let missing = List.length bodies - analyzed
    let incomplete =
      loaded |> List.filter (fun (_, (a, _)) -> not a.complete) |> List.length

    // A body's own references, by kind. `CallGraph.analyze` walks the PT expression, lambda
    // bodies and dictionary keys included, which is the same walk the permission analyzer
    // trusts.
    let refsOf
      (pick : FQFnName.FQFnName -> Option<string>)
      : Map<string, Set<string>> =
      loaded
      |> List.map (fun (h, (a, _)) -> (h, a.names |> List.choose pick |> Set.ofList))
      |> Map.ofList

    let builtinsOf = LibDB.KernelStore.builtinsOf loaded

    let pkgRefsOf =
      refsOf (function
        | FQFnName.Package(Hash p) -> Some p
        | _ -> None)

    let valueRefsOf =
      loaded |> List.map (fun (h, (_, values)) -> (h, values)) |> Map.ofList

    print
      $"analyzed {analyzed} fn and value bodies ({missing} could not be loaded, {incomplete} statically incomplete)"
    if analyzed = 0 then
      Error "analyzed no bodies at all, so this report would be about nothing"
    else

      // The type and value edges the fold already recorded. A type is reached through them, never
      // through a body's call list.
      let depRows =
        Sql.query store "SELECT item_hash, depends_on_hash FROM package_dependencies"
        |> Sql.executeRows (fun read ->
          read.string "item_hash", read.string "depends_on_hash")

      let edgesOf (refs : Map<string, Set<string>>) =
        refs
        |> Map.toList
        |> List.collect (fun (a, bs) ->
          bs |> Set.toList |> List.map (fun b -> (a, b)))

      let deps : Map<string, Set<string>> =
        depRows @ edgesOf pkgRefsOf @ edgesOf valueRefsOf
        |> List.fold
          (fun deps (a, b) ->
            let existing = Map.tryFind a deps |> Option.defaultValue Set.empty
            Map.add a (Set.add b existing) deps)
          Map.empty

      let rec visit (seen : Set<string>) (stack : List<string>) : Set<string> =
        match stack with
        | [] -> seen
        | h :: rest when Set.contains h seen -> visit seen rest
        | h :: rest ->
          let next =
            Map.tryFind h deps |> Option.map Set.toList |> Option.defaultValue []
          visit (Set.add h seen) (next @ rest)

      let seen = visit Set.empty (Set.toList roots)

      let reached =
        seen |> Seq.filter (fun h -> Map.containsKey h nameOf) |> Set.ofSeq
      print $"reachable package items: {Set.count reached} of {List.length rows}"

      let isLibrary (n : string) =
        n.StartsWith "Darklang.Stdlib."
        || n.StartsWith "Darklang.PrettyPrinter."
        || n.StartsWith "Darklang.LanguageTools."
        || n.StartsWith "Darklang.Internal."

      let unreached =
        rows
        |> List.map (fun (h, o, m, n, t) -> h, label o m n, t)
        |> List.filter (fun (h, _, _) -> not (Set.contains h reached))

      let app, lib = unreached |> List.partition (fun (_, n, _) -> not (isLibrary n))

      // A fn nothing in `packages/` calls can still have a driver: a testfile, an F# test holding
      // Dark source as a string, a demo tape, or a line a document tells you to type. All of those
      // go through `eval`, so no package body names them and this walk cannot see them. Classify
      // the unreachable list by whether its name appears in that text at all, because "only the
      // tests use it" and "nothing uses it" are different findings and only the second is dead.
      // Count per directory and print it. A total is not a floor: a directory that silently read
      // as empty would have gone unnoticed behind the other four, which is how the first run of
      // this reported eighteen testfile fixtures as named nowhere.
      let readDir (dir : string) : string list =
        let full = System.IO.Path.Combine(root, dir)
        if System.IO.Directory.Exists full then
          System.IO.Directory.EnumerateFiles(
            full,
            "*",
            System.IO.SearchOption.AllDirectories
          )
          |> List.ofSeq
        else
          []

      let driverParts =
        [ "backend/testfiles"; "backend/tests"; "docs"; "scripts" ]
        |> List.map (fun dir ->
          let files = readDir dir
          let text =
            files
            |> List.map (fun f ->
              try
                System.IO.File.ReadAllText f
              with _ ->
                "")
            |> String.concat "\n"
          dir, List.length files, text)

      // Package PROSE, which is a driver of its own: a doc comment that says "run
      // `dark eval 'Darklang.Cli.Ps.printAll ()'`" was the only caller that function had, and it was
      // a real one. Comment lines only, or every definition would name itself.
      let packageProse =
        readDir "packages"
        |> List.filter (fun f -> f.EndsWith ".dark")
        |> List.map (fun f ->
          try
            System.IO.File.ReadAllLines f
            |> Array.filter (fun l -> l.TrimStart().StartsWith "//")
            |> String.concat "\n"
          with _ ->
            "")
        |> String.concat "\n"

      for (dir, n, text) in driverParts do
        print $"  read {n} file(s), {text.Length} chars, from {dir}"
        if n = 0 then
          print
            $"  WARNING: {dir} read as empty, so the split below is not trustworthy"

      print $"  read {packageProse.Length} chars of comment text from packages/"

      let driverText =
        (driverParts |> List.map (fun (_, _, t) -> t) |> String.concat "\n")
        + "\n"
        + packageProse

      // Does any of that text name this item? The last segment as a WHOLE WORD, not `.leaf`:
      // `backend/testfiles` is parsed with owner `Tests`, so a testfile names a function BARE
      // (`stringFn`, not `Test.stringFn`), and requiring the dot put five such fixtures on the
      // list of things nothing anywhere references. A bare word over-reports instead -- `stamp`
      // and `confirm` turn up in prose that has nothing to do with the function -- and that is
      // the safe direction here: over-reporting keeps an item OFF the delete list, where
      // under-reporting puts a live one on it.
      let leafRe =
        System.Collections.Generic.Dictionary<string, System.Text.RegularExpressions.Regex>()

      let namedInDrivers (fullName : string) =
        let leaf = fullName.Split '.' |> Array.last

        if driverText.Contains fullName then
          true
        else
          let re =
            match leafRe.TryGetValue leaf with
            | true, r -> r
            | _ ->
              let r =
                System.Text.RegularExpressions.Regex(
                  @"\b" + System.Text.RegularExpressions.Regex.Escape leaf + @"\b",
                  System.Text.RegularExpressions.RegexOptions.Compiled
                )

              leafRe[leaf] <- r
              r

          re.IsMatch driverText

      let drivenByTests, reachedByNothing =
        app |> List.partition (fun (_, n, _) -> namedInDrivers n)

      print ""
      print $"UNREACHABLE application code: {List.length app} items"
      print
        $"  of those, named somewhere in tests/docs/demos: {List.length drivenByTests}"
      print
        $"  of those, named NOWHERE in the tree:           {List.length reachedByNothing}"
      print ""
      print "NAMED NOWHERE -- no package body, no test, no doc, no demo:"
      reachedByNothing
      |> List.sortBy (fun (_, n, _) -> n)
      |> List.iter (fun (_, n, t) -> print $"  {t, -6} {n}")
      print ""
      print $"UNREACHABLE, application code, by module ({List.length app}):"
      app
      |> List.countBy (fun (_, n, _) ->
        let parts = n.Split '.'
        String.concat "." (Array.truncate (max 1 (parts.Length - 1)) parts))
      |> List.sortByDescending snd
      |> List.iter (fun (m, c) -> print $"  {c, 5}  {m}")
      print ""
      print
        $"UNREACHABLE, library code ({List.length lib}): expected -- it exists for code outside this tree"
      lib
      |> List.countBy (fun (_, n, _) ->
        let parts = n.Split '.'
        String.concat "." (Array.truncate (min 3 (max 1 (parts.Length - 1))) parts))
      |> List.sortByDescending snd
      |> List.truncate 12
      |> List.iter (fun (m, c) -> print $"  {c, 5}  {m}")

      // Builtins: named by a reachable item, named only by an unreachable one, or named nowhere.
      let namedByReachable =
        builtinsOf
        |> Map.filterWithIndex (fun h _ -> Set.contains h reached)
        |> Map.values
        |> Set.unionMany

      let namedAnywhere = builtinsOf |> Map.values |> Set.unionMany
      print ""
      print $"builtins named by a REACHABLE item: {Set.count namedByReachable}"
      print
        $"builtins named only by an UNREACHABLE item: {Set.count (Set.difference namedAnywhere namedByReachable)}"

      // The PRODUCT's builtins, not `Builtins.all ()`, so `LibTest` is not seven permanent orphans.
      let all =
        productBuiltins ()
        |> fun b ->
          b.fns.Keys
          |> Seq.map (fun (k : RT.FQFnName.Builtin) -> $"{k.name}_v{k.version}")
          |> Set.ofSeq

      if Set.isEmpty all then
        print
          "(could not enumerate the registered builtins, so 'named nowhere' is not reported)"
      else
        // An operator does not reach its builtin by name: the interpreter answers two operands of
        // one numeric type directly (`FastOps.evalNumeric`), so `divide`, `bitwiseAnd`, `shiftLeft`
        // and their fifteen siblings are called by F# and named by no body. `tests/builtin` knows
        // the same class as `infixDispatched` and `languageIdioms`.
        let nowhere = Set.difference all namedAnywhere
        print
          $"product builtins: {Set.count all}; named by no package body at all: {Set.count nowhere}"
        print
          "  (an operator builtin belongs here: the interpreter calls it, not a body)"
        nowhere |> Set.toList |> List.sort |> List.iter (fun b -> print $"  {b}")

      let registered =
        (Builtins.all ()).fns.Keys
        |> Seq.map (fun (k : RT.FQFnName.Builtin) -> $"{k.name}_v{k.version}")
        |> Set.ofSeq
      let found = LibDB.KernelStore.disagreements registered nameOf builtinsOf

      print ""
      LibDB.KernelStore.report found |> List.iter print

      if List.isEmpty found.unboundRefs && List.isEmpty found.missingBuiltins then
        Ok()
      else
        Error "the kernel and the store disagree (see the two lists above)"

  /// Read a COPY of a real store (`scripts/testing/check-real-stores`): every op decodes and is
  /// at the id its content hashes to, and every stored item reads and is at its own hash. Changes
  /// nothing.
  let checkStore (home : string) : Result<unit, string> =
    let store = Store.at home
    let ops =
      Sql.query store "SELECT id, op_blob FROM package_ops"
      |> Sql.executeRows (fun r -> r.uuid "id", r.bytes "op_blob")
    let unreadable, moved =
      ops
      |> List.fold
        (fun (unreadable, moved) (id, blob) ->
          match BS.PT.PackageOp.tryDeserialize id blob with
          | None -> (id :: unreadable, moved)
          | Some op when LibDB.Inserts.computeOpHash op <> id ->
            (unreadable, id :: moved)
          | Some _ -> (unreadable, moved))
        ([], [])
    let itemsAtTheirHash (table : string) (hashOf : string -> byte[] -> string) =
      Sql.query store $"SELECT hash, pt_def FROM {table}"
      |> Sql.executeRows (fun r -> r.string "hash", r.bytes "pt_def")
      |> List.filter (fun (hash, bytes) ->
        try
          hashOf hash bytes <> hash
        with _ ->
          true)
      |> List.map fst
    let h (Hash hash) = hash
    let items =
      [ "package_types", (fun k b -> h (BS.PT.PackageType.deserialize k b).hash)
        "package_values", (fun k b -> h (BS.PT.PackageValue.deserialize k b).hash)
        "package_functions", (fun k b -> h (BS.PT.PackageFn.deserialize k b).hash)
        "package_traits", (fun k b -> h (BS.PT.Trait.deserialize k b).hash)
        "package_trait_impls", (fun k b -> h (BS.PT.TraitImpl.deserialize k b).hash)
        "package_tests", (fun k b -> h (BS.PT.PackageTest.deserialize k b).hash)
        "package_secrets", (fun k b -> h (BS.PT.PackageSecret.deserialize k b).hash) ]
      |> List.collect (fun (table, hashOf) ->
        itemsAtTheirHash table hashOf |> List.map (fun hash -> $"{table} {hash}"))
    let show (ids : List<string>) =
      ids |> List.truncate 10 |> List.map (fun id -> $"  {id}") |> String.concat "\n"
    print
      $"{List.length ops} ops: {List.length unreadable} don't decode, {List.length moved} aren't at their hash"
    print $"{List.length items} stored items don't read or aren't at their hash"
    match unreadable, moved, items with
    | [], [], [] -> Ok()
    | _ ->
      [ show (unreadable |> List.map string)
        show (moved |> List.map string)
        show items ]
      |> List.filter ((<>) "")
      |> String.concat "\n"
      |> Error

  let sweepBytes (store : Store) : Result<unit, string> =
    try
      print "Sweeping orphan package_blobs..."
      let deleted = LibDB.RuntimeTypes.Bytes.sweepOrphans store
      print $"Deleted {deleted} orphan blob row(s)"
      Ok()
    with ex ->
      Error $"Sweep failed: {ex.Message}"

[<EntryPoint>]
let main (args : string[]) : int =
  let store = Store.forThisUser ()
  try
    let handleCommand (description : string) (command : Result<unit, string>) : int =
      print $"Starting: {description}"
      match command with
      | Ok() ->
        print $"Finished {description}"
        NonBlockingConsole.wait ()
        0
      | Error e ->
        print $"Error {description}:\n{e}"
        NonBlockingConsole.wait ()
        1

    match Array.toList args with
    | [ "reload-packages" ] ->
      handleCommand
        "Reload packages from `packages` directory"
        (HandleCommand.reloadPackages store LibDB.PackageRefsGenerator.Hold)

    | [ "reload-packages"; "--repin-hardened" ] ->
      handleCommand
        "Reload packages from `packages` directory, letting hardened refs move"
        (HandleCommand.reloadPackages store LibDB.PackageRefsGenerator.Repin)

    | [ "apply-package-edits" ] ->
      handleCommand
        "applying the edits to `packages` since the last reload"
        (PackageEdits.apply store PackageEdits.Baseline)

    | [ "apply-package-edits"; "--branch"; name; message ] ->
      handleCommand
        $"applying the edits to `packages` on branch {name}"
        (PackageEdits.apply store (PackageEdits.Branch(name, message)))

    | [ "migrations"; "run" ] ->
      // Not "deleting the database": an unchanged schema hash makes this a no-op, and even a
      // changed one only drops the regenerable projections. Nothing you authored is at risk, and
      // this runs on every build, so the wording has to stop being alarming.
      handleCommand
        "bringing the schema up to date"
        (HandleCommand.runMigrations store)

    | [ "check-store"; home ] ->
      handleCommand
        $"Checking the store under {home}"
        (HandleCommand.checkStore home)

    | [ "export-seed"; outputPath ] ->
      handleCommand
        $"Exporting seed to {outputPath}"
        (HandleCommand.exportSeed store outputPath "")

    | [ "export-seed"; outputPath; commit ] ->
      handleCommand
        $"Exporting seed to {outputPath}"
        (HandleCommand.exportSeed store outputPath commit)

    | [ "reachability" ] ->
      handleCommand
        "reporting what is reachable from the CLI's entry points"
        (HandleCommand.reachability store)

    | [ "raise-sites" ] ->
      handleCommand
        "listing where the CLI's code can raise a runtime error"
        (HandleCommand.raiseSites store HandleCommand.Show)

    | [ "raise-sites"; "--write"; path ] ->
      handleCommand
        $"writing the CLI's raise sites to {path}"
        (HandleCommand.raiseSites store (HandleCommand.Write path))

    | [ "raise-sites"; "--prune"; path ] ->
      handleCommand
        $"dropping raise sites gone from {path}"
        (HandleCommand.raiseSites store (HandleCommand.Prune path))

    | [ "bool-flag-sites" ] ->
      handleCommand
        "listing bare true/false calls to Bool parameters"
        (HandleCommand.boolFlagSites store HandleCommand.Show)

    | [ "bool-flag-sites"; "--write"; path ] ->
      handleCommand
        $"writing bare true/false calls to {path}"
        (HandleCommand.boolFlagSites store (HandleCommand.Write path))

    | [ "bool-flag-sites"; "--prune"; path ] ->
      handleCommand
        $"dropping bare true/false calls gone from {path}"
        (HandleCommand.boolFlagSites store (HandleCommand.Prune path))

    | [ "pm-sweep-blobs" ] ->
      handleCommand
        "sweeping orphan package_blobs rows"
        (HandleCommand.sweepBytes store)

    | _ ->
      print "Invalid arguments"
      print "Available commands:"
      print "  reload-packages"
      print "  apply-package-edits [--branch <name> <commit-message>]"
      print "  migrations run"
      print "  export-seed <output-path> [<commit>]"
      print "  pm-sweep-blobs"
      print "  reachability"
      print "  raise-sites [--write|--prune <baseline>]"
      print "  bool-flag-sites [--write|--prune <baseline>]"
      NonBlockingConsole.wait ()
      1
  with e ->
    // Don't reraise or report as LocalExec is only run interactively
    printException "Exception" [] e
    NonBlockingConsole.wait ()
    1
