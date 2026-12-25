module LibDB.ProgramTypes

open System.Threading.Tasks

open Prelude
open LibExecution.ProgramTypes

open Fumble
open LibDB.Sqlite

module PT = LibExecution.ProgramTypes
module BS = LibSerialization.Binary.Serialization
module ItemLocation = LibDB.ItemLocation


// Name resolution, as a branch sees it: every read is over `Layers.visible`, the first layer of the
// branch's view holding a live row for a name. Content is shared and read by hash.

/// <param select> over the visible bindings of a view (`visible`, with `seq` and `rank`).
let private overVisible (select : string) : string =
  Layers.view "@" Layers.locations + " " + select

let private readLocation (read : RowReader) : PT.ItemLocation =
  let modulesStr = read.string "modules"
  { owner = read.string "owner"
    modules = ItemLocation.modulesOfColumn modulesStr
    name = read.string "name" }

/// What <param location> holds as <param branch> sees it: (hash, item type). A name holds one
/// binding, whatever its kind.
let private bindingAt
  (store : Store)
  (branch : PT.BranchId)
  (location : PT.ItemLocation)
  : Option<string * string> =
  // The few live rows at the name, ranked by the view.
  let rows =
    Sql.query
      store
      "SELECT branch_id, draft, item_hash, item_type FROM locations
       WHERE owner = @owner AND modules = @modules AND name = @name AND live = 1"
    |> Sql.parameters
      [ "owner", Sql.string location.owner
        "modules", Sql.string (String.concat "." location.modules)
        "name", Sql.string location.name ]
    |> Sql.executeRows (fun read ->
      (read.string "branch_id",
       read.int64 "draft" <> 0L,
       (read.string "item_hash", read.string "item_type")))
  match Layers.pick (Layers.chainOf store branch) rows with
  | Some(h, t) when h <> "" -> Some(h, t)
  | _ -> None

let private findItem
  (store : Store)
  (branch : PT.BranchId)
  (itemType : string)
  (location : PT.ItemLocation)
  : Option<Hash> =
  // A branch that rebound a fn's name to a value has no fn there, whatever main says.
  match bindingAt store branch location with
  | Some(h, t) when t = itemType -> Some(Hash h)
  | _ -> None

/// Whether <param m> holds anything <param branch> sees, bound: an item in it or in a module
/// below it.
let moduleExists (store : Store) (branch : PT.BranchId) (m : PT.ModulePath) : bool =
  let modules = String.concat "." m.modules
  let (inModule, modulesParams) =
    if modules = "" then
      ("", [])
    else
      // `X.` up to `X/` is every path starting `X.`, since `/` follows `.`.
      (" AND (t.modules = @modules OR (t.modules >= @lo AND t.modules < @hi))",
       [ "modules", Sql.string modules
         "lo", Sql.string (modules + ".")
         "hi", Sql.string (modules + "/") ])
  let found =
    Layers.existsVisible
      Layers.locations
      ("t.owner = @owner AND t.item_hash <> ''" + inModule)
  Sql.query store (overVisible $"SELECT 1 WHERE {found}")
  |> Sql.parameters (
    [ "owner", Sql.string m.owner ]
    @ modulesParams
    @ Layers.sqlParams store branch true
  )
  |> Sql.executeExists

let private readResolve
  (store : Store)
  (branch : PT.BranchId, path : PT.NamePath)
  : List<PT.PackageLocation> =
  let modules =
    match PT.ModulePath.ofNamePath path with
    | Some m when moduleExists store branch m -> [ PT.PackageLocation.Module m ]
    | _ -> []
  let items =
    match PT.ItemLocation.ofNamePath path with
    | Some location ->
      match bindingAt store branch location with
      | Some(_, t) ->
        [ PT.PackageLocation.ofItem (PT.ItemKind.fromString t) location ]
      | None -> []
    | None -> []
  modules @ items

let private resolveCached =
  Caching.perStore (fun store key -> readResolve store key |> Some)

/// Everything <param path> names on <param branch>: the module it is, and the item bound there.
/// A path can be both, like `Stdlib.Int64.Add`, a module and an impl.
let resolve
  (store : Store)
  (branch : PT.BranchId)
  (path : PT.NamePath)
  : List<PT.PackageLocation> =
  resolveCached store (branch, path) |> Option.defaultValue []

/// Every binding <param branch> sees whose name is one of <param names>, with the kind it holds:
/// `findItem` for many names in one query, for a caller that would otherwise ask name by name.
let bindingsNamed
  (store : Store)
  (branch : PT.BranchId)
  (names : List<string>)
  : List<PT.ItemLocation * PT.ItemKind> =
  let chain = Layers.chainOf store branch
  let chunks =
    names
    |> List.distinct
    |> List.chunkBySize 500
    |> List.map (fun chunk ->
      let parameters = chunk |> List.mapi (fun i n -> $"n{i}", Sql.string n)
      let placeholders =
        parameters |> List.map (fun (p, _) -> "@" + p) |> String.concat ", "
      Sql.query
        store
        ("SELECT owner, modules, name, branch_id, draft, item_hash, item_type FROM locations
       WHERE live = 1 AND name IN ("
         + placeholders
         + ")")
      |> Sql.parameters parameters
      |> Sql.executeRows (fun read ->
        ((read.string "owner", read.string "modules", read.string "name"),
         (read.string "branch_id",
          read.int64 "draft" <> 0L,
          (read.string "item_hash", read.string "item_type")))))
  chunks
  |> List.concat
  |> List.groupBy fst
  |> Map.toList
  |> List.choose (fun ((owner, modules, name), rows) ->
    match Layers.pick chain (List.map snd rows) with
    | Some(h, t) when h <> "" ->
      let location : PT.ItemLocation =
        { owner = owner
          modules = ItemLocation.modulesOfColumn modules
          name = name }
      Some(location, PT.ItemKind.fromString t)
    | _ -> None)

let private getItem<'a>
  (store : Store)
  (table : string)
  (lookupColumn : string)
  (deserialize : Hash -> byte[] -> 'a)
  : Hash -> Option<'a> =
  // Built once per item kind, not per item: a triple-quoted interpolation goes through F#'s format
  // parser, and this runs for every item loaded.
  let sql = "SELECT pt_def FROM " + table + " WHERE " + lookupColumn + " = @hash"
  fun (hash : Hash) ->
    let (Hash hashStr) = hash
    Sql.query store sql
    |> Sql.parameters [ "hash", Sql.string hashStr ]
    |> Sql.executeRowOption (fun read -> read.bytes "pt_def")
    |> (Option.map (deserialize hash))

/// The names <param hash> holds on <param branch>: the nearest layer's first (a branch's own names
/// before what it inherits), newest binding first. A caller that labels content for display and wants
/// main's name to win asks main first (`pmLocations`, `ScmBindings.LocationOf`).
let private getItemLocations
  (store : Store)
  (branch : PT.BranchId)
  (itemType : string)
  (hash : Hash)
  : List<PT.ItemLocation> =
  let (Hash hashStr) = hash
  // Every live row at every name some live row binds to this hash, so the view can be judged per
  // name: a branch that rebound or removed the name hides main's row there.
  let rows =
    Sql.query
      store
      "SELECT rowid AS seq, branch_id, draft, owner, modules, name, item_hash, item_type
       FROM locations
       WHERE live = 1 AND (owner, modules, name) IN
         (SELECT owner, modules, name FROM locations
          WHERE item_hash = @item_hash AND item_type = @item_type AND live = 1)"
    |> Sql.parameters
      [ "item_hash", Sql.string hashStr; "item_type", Sql.string itemType ]
    |> Sql.executeRows (fun read ->
      (readLocation read,
       (read.string "branch_id",
        read.int64 "draft" <> 0L,
        (read.int64 "seq", read.string "item_hash", read.string "item_type"))))
  let chain = Layers.chainOf store branch
  rows
  |> List.groupBy fst
  |> Map.toList
  |> List.choose (fun (loc, entries) ->
    let candidates = entries |> List.map snd
    match Layers.pick chain candidates with
    | Some(seq, h, t) when h = hashStr && t = itemType ->
      let rank =
        candidates
        |> List.choose (fun (b, d, (s, _, _)) ->
          if s = seq then Layers.rankIn chain b d else None)
        |> List.tryHead
        |> Option.defaultValue 0
      Some(rank, -seq, loc)
    | _ -> None)
  |> List.sortBy (fun (rank, negSeq, _) -> (rank, negSeq))
  |> List.map (fun (_, _, loc) -> loc)

/// Every name this hash has EVER had on <param branch>'s view, live ones first.
///
/// Separate from `getItemLocations` because only live-only is safe for logic: a cascade repointing
/// a superseded name would undo a rename. This one is for DISPLAY -- viewing an old version whose
/// name moved on, where a former name beats a bare hash.
let private getItemLocationsEverNamed
  (store : Store)
  (branch : PT.BranchId)
  (itemType : string)
  (hash : Hash)
  : List<PT.ItemLocation> =
  let (Hash hashStr) = hash
  let rows =
    Sql.query
      store
      (Layers.cte "@"
       + " SELECT l.owner, l.modules, l.name FROM locations l
          JOIN layer y ON y.branch_id = l.branch_id AND y.draft = l.draft
          WHERE l.item_hash = @item_hash AND l.item_type = @item_type
          ORDER BY l.live DESC, y.rank, l.rowid DESC")
    |> Sql.parameters (
      [ "item_hash", Sql.string hashStr; "item_type", Sql.string itemType ]
      @ Layers.sqlParams store branch true
    )
    |> Sql.executeRows readLocation
  List.distinct rows


module Type =
  let find (store : Store) branch = findItem store branch "type"
  let get (store : Store) =
    getItem store "package_types" "hash" BS.PT.PackageType.deserialize
  let getLocations (store : Store) branch = getItemLocations store branch "type"
  let getLocationsEverNamed (store : Store) branch =
    getItemLocationsEverNamed store branch "type"


module Trait =
  let find (store : Store) branch = findItem store branch "trait"
  let get (store : Store) =
    getItem store "package_traits" "hash" BS.PT.Trait.deserialize
  let getLocations (store : Store) branch = getItemLocations store branch "trait"
  let getLocationsEverNamed (store : Store) branch =
    getItemLocationsEverNamed store branch "trait"

  /// Every live trait name's last segment on <param branch>, once.
  let names (store : Store) (branch : PT.BranchId) : HashSet<string> =
    let rows =
      Sql.query
        store
        (overVisible
          "SELECT DISTINCT name FROM visible WHERE item_type = 'trait' AND item_hash <> ''")
      |> Sql.parameters (Layers.sqlParams store branch true)
      |> Sql.executeRows (fun read -> read.string "name")
    HashSet<string>(rows)

module TraitImpl =
  let find (store : Store) branch = findItem store branch "impl"

  /// Which of <param hashes> <param branch> binds at some name: what makes an impl dispatchable
  /// there. Looked up by hash, not by listing every impl the branch binds, which reads the whole
  /// locations table.
  let liveAmong
    (store : Store)
    (branch : PT.BranchId)
    (hashes : List<string>)
    : HashSet<string> =
    let rows =
      Sql.query
        store
        (overVisible
          "SELECT DISTINCT item_hash FROM visible
           WHERE item_type = 'impl' AND item_hash IN (SELECT value FROM json_each(@hashes))")
      |> Sql.parameters (
        ("hashes", Sql.string (jsonStrings hashes))
        :: Layers.sqlParams store branch true
      )
      |> Sql.executeRows (fun read -> read.string "item_hash")
    HashSet<string>(rows)
  let get (store : Store) =
    getItem store "package_trait_impls" "hash" BS.PT.TraitImpl.deserialize
  let getLocations (store : Store) branch = getItemLocations store branch "impl"
  let getLocationsEverNamed (store : Store) branch =
    getItemLocationsEverNamed store branch "impl"


module Value =
  let find (store : Store) branch = findItem store branch "value"
  let get (store : Store) =
    getItem store "package_values" "hash" BS.PT.PackageValue.deserialize
  let getLocations (store : Store) branch = getItemLocations store branch "value"
  let getLocationsEverNamed (store : Store) branch =
    getItemLocationsEverNamed store branch "value"

module Fn =
  let find (store : Store) branch = findItem store branch "fn"
  let get (store : Store) =
    getItem store "package_functions" "hash" BS.PT.PackageFn.deserialize
  let getLocations (store : Store) branch = getItemLocations store branch "fn"
  let getLocationsEverNamed (store : Store) branch =
    getItemLocationsEverNamed store branch "fn"

  /// Whether a function hash is active and bound under `owner` on any branch, asked one hash at a
  /// time. The CLI uses this to skip consumer approval for bundled Darklang functions; the instance
  /// defaults and invocation restrictions still apply.
  ///
  /// One indexed lookup per hash (`idx_locations_item_hash`), rather than every bundled hash read
  /// up front: a command asks about the few dozen functions it calls, and loading all of them (a
  /// string and a set entry for each of thousands of rows) was the largest allocation of a short
  /// run.
  let ownedBy (store : Store) (owner : string) : string -> bool =
    let ask =
      System.Func<string, bool>(fun hash ->
        Sql.query
          store
          """
          SELECT 1 FROM locations
          WHERE item_hash = @hash AND owner = @owner AND item_type = 'fn' AND live = 1
            AND item_hash <> ''
          LIMIT 1
          """
        |> Sql.parameters [ "hash", Sql.string hash; "owner", Sql.string owner ]
        |> Sql.executeExists)
    // Cache whether each function is bundled with Dark for this snapshot,
    // so approval checks do not repeat the lookup. Parallel workers ask too, and
    // `GetOrAdd` runs its factory once per racing caller, so the lookup is a Lazy.
    let known =
      System.Collections.Concurrent.ConcurrentDictionary<string, Lazy<bool>>()
    // one factory for every call: a lambda here would be a new delegate per call
    let factory = System.Func<string, Lazy<bool>>(fun h -> lazy (ask.Invoke h))
    fun hash -> known.GetOrAdd(hash, factory).Value

module Test =
  let find (store : Store) branch = findItem store branch "test"
  let get (store : Store) =
    getItem store "package_tests" "hash" BS.PT.PackageTest.deserialize
  let getLocations (store : Store) branch = getItemLocations store branch "test"
  let getLocationsEverNamed (store : Store) branch =
    getItemLocationsEverNamed store branch "test"

module Secret =
  /// The secrets `dark delete` took away, by name and content: deprecated as Harmful there. That
  /// name no longer resolves to them; a secret declared there again does.
  let private deletedAt
    (store : Store)
    (branch : PT.BranchId)
    : Set<string * string * string * string> =
    Deprecations.deprecatedNamesIn store branch
    |> List.filter (fun r ->
      r.kind = "secret" && Option.exists Deprecations.isHarmful r.blob)
    |> List.map (fun r -> (r.owner, r.modules, r.name, r.hash))
    |> Set.ofList

  let private isDeleted
    (deleted : Set<string * string * string * string>)
    (l : PT.ItemLocation)
    (Hash h)
    =
    Set.contains (l.owner, String.concat "." l.modules, l.name, h) deleted

  let find
    (store : Store)
    (branch : PT.BranchId)
    (location : PT.ItemLocation)
    : Option<Hash> =
    findItem store branch "secret" location
    |> Option.filter (fun h -> not (isDeleted (deletedAt store branch) location h))
  let get (store : Store) =
    getItem store "package_secrets" "hash" BS.PT.PackageSecret.deserialize
  let getLocations (store : Store) branch = getItemLocations store branch "secret"
  let getLocationsEverNamed (store : Store) branch =
    getItemLocationsEverNamed store branch "secret"

  let private readAll
    (store : Store)
    (branch : PT.BranchId)
    : List<PT.ItemLocation * Hash> =
    let rows =
      Sql.query
        store
        "SELECT rowid AS seq, branch_id, draft, owner, modules, name, item_hash, item_type
         FROM locations
         WHERE live = 1 AND (owner, modules, name) IN
           (SELECT owner, modules, name FROM locations
            WHERE item_type = 'secret' AND live = 1)"
      |> Sql.executeRows (fun read ->
        (readLocation read,
         (read.string "branch_id",
          read.int64 "draft" <> 0L,
          (read.int64 "seq", read.string "item_hash", read.string "item_type"))))
    let chain = Layers.chainOf store branch
    let deleted = deletedAt store branch
    rows
    |> List.groupBy fst
    |> Map.toList
    |> List.choose (fun (loc, entries) ->
      match Layers.pick chain (entries |> List.map snd) with
      | Some(_, h, "secret") when h <> "" && not (isDeleted deleted loc (Hash h)) ->
        Some(loc, Hash h)
      | _ -> None)

  let private allCached =
    Caching.perStore (fun store branch -> readAll store branch |> Some)

  /// Every secret <param branch> sees, by name.
  let all (store : Store) (branch : PT.BranchId) : List<PT.ItemLocation * Hash> =
    allCached store branch |> Option.defaultValue []



/// Split a search query into lowercase tokens for name/doc matching.
let private tokenizeQuery (s : string) : List<string> =
  let spaced =
    System.Text.RegularExpressions.Regex.Replace(s, "([a-z0-9])([A-Z])", "$1 $2")
  spaced.Split([| ' '; '\t'; '.'; '-'; '_'; '/'; ','; ':' |])
  |> Array.toList
  |> List.map (fun t -> t.Trim().ToLower())
  |> List.filter (fun t -> t <> "")


/// Only when asked for: listing every module is a scan of every visible name, and a caller after
/// one kind of item (the traits, the tests) never reads it.
let private wantsModules (query : PT.Search.SearchQuery) : bool =
  query.entityTypes.IsEmpty
  || List.contains PT.Search.EntityType.Module query.entityTypes

/// The conditions on a row's `owner` and `modules` (aliased `l`) that pick the module paths a search
/// names, any one of them a match, and their parameters.
let private submoduleFilter
  (query : PT.Search.SearchQuery)
  : List<string> * List<string * Microsoft.Data.Sqlite.SqliteParameter> =
  let currentModule = String.concat "." query.currentModule

  if query.exactMatch then
    if System.String.IsNullOrEmpty query.text then
      match query.currentModule with
      | [ owner ] -> ([ "owner = @owner" ], [ "owner", Sql.string owner ])
      | owner :: moduleParts ->
        let modulesPath = String.concat "." moduleParts
        ([ "owner = @owner AND modules = @modulesPath" ],
         [ "owner", Sql.string owner; "modulesPath", Sql.string modulesPath ])
      | [] -> ([ "1 = 1" ], [])
    else
      // The path in full in `modules`, or as its owner and the rest (owners have no dots): two
      // index lookups, where comparing each row's joined path read every row.
      let full = currentModule + "." + query.text
      let dot = full.IndexOf '.'
      ([ "l.modules = @full"; "l.owner = @fullOwner AND l.modules = @fullRest" ],
       [ "full", Sql.string full
         "fullOwner", Sql.string (full.Substring(0, dot))
         "fullRest", Sql.string (full.Substring(dot + 1)) ])
  else if System.String.IsNullOrEmpty currentModule then
    match query.searchDepth with
    | PT.Search.SearchDepth.OnlyDirectDescendants ->
      ([ "owner LIKE '%' || @searchText || '%'" ],
       [ "searchText", Sql.string query.text ])
    | PT.Search.SearchDepth.AllDescendants ->
      ([ $"((owner LIKE '%%' || @searchText || '%%')
            OR (modules LIKE '%%' || @searchText || '%%')
            OR ({ItemLocation.modulePathSql} LIKE '%%' || @searchText || '%%'))" ],
       [ "searchText", Sql.string query.text ])
  else
    let directChildPattern = currentModule + ".%"
    match query.searchDepth with
    | PT.Search.SearchDepth.OnlyDirectDescendants ->
      ([ $"((modules LIKE @directChildPattern AND modules LIKE '%%' || @searchText || '%%')
            OR ({ItemLocation.modulePathSql} LIKE @directChildPattern AND {ItemLocation.modulePathSql} LIKE '%%' || @searchText || '%%'))" ],
       [ "currentModule", Sql.string currentModule
         "directChildPattern", Sql.string directChildPattern
         "searchText", Sql.string query.text ])
    | PT.Search.SearchDepth.AllDescendants ->
      ([ $"((modules LIKE @directChildPattern AND modules LIKE '%%' || @searchText || '%%')
            OR ({ItemLocation.modulePathSql} LIKE @directChildPattern AND {ItemLocation.modulePathSql} LIKE '%%' || @searchText || '%%'))" ],
       [ "currentModule", Sql.string currentModule
         "directChildPattern", Sql.string directChildPattern
         "searchText", Sql.string query.text ])

/// A module path as a search names it: the owner, then the modules, unless they already start with it.
let private modulePathOf (owner : string) (modules : string) : List<string> =
  let moduleParts = ItemLocation.modulesOfColumn modules
  if List.tryHead moduleParts = Some owner then
    moduleParts
  else
    owner :: moduleParts

/// `visible`'s test for a module path `p`: some name there is visible and bound.
let private visibleAtPath =
  Layers.existsVisible
    Layers.locations
    "t.owner = p.owner AND t.modules = p.modules AND t.item_hash <> ''"

/// Under a module, with no text: the module paths below it, as ranges `idx_locations_modules` and
/// `idx_locations_name` read directly, one query each. `X.` up to `X/` is every path starting `X.`,
/// since `/` follows `.`. A path names its module in full (`modules`), or as its owner and the rest.
let private pathsBelow
  (query : PT.Search.SearchQuery)
  : Option<List<string> * List<string * Microsoft.Data.Sqlite.SqliteParameter>> =
  let below (path : string) = [ Sql.string (path + "."); Sql.string (path + "/") ]
  if query.text <> "" || query.exactMatch then
    None
  else
    match query.currentModule with
    | [] -> None
    | owner :: moduleParts ->
      let full = String.concat "." query.currentModule
      let ownersRest =
        if List.isEmpty moduleParts then
          ("l.owner = @owner AND l.modules <> ''", [])
        else
          ("l.owner = @owner AND l.modules >= @restLo AND l.modules < @restHi",
           List.zip [ "restLo"; "restHi" ] (below (String.concat "." moduleParts)))
      Some(
        [ "l.modules >= @lo AND l.modules < @hi"; fst ownersRest ],
        List.zip [ "lo"; "hi" ] (below full)
        @ snd ownersRest
        @ [ "owner", Sql.string owner ]
      )

/// The module paths a search names, from the index alone: visible or not, in order.
let private candidatePaths
  (store : Store)
  (query : PT.Search.SearchQuery)
  : List<string * string> =
  let (conditions, sqlParams) =
    match pathsBelow query with
    | Some ranges -> ranges
    | None -> submoduleFilter query
  // a UNION rather than an OR, so each condition reads its own index
  conditions
  |> List.map (fun condition ->
    $"SELECT DISTINCT l.owner AS owner, l.modules AS modules FROM locations l
      WHERE l.live = 1 AND {condition}")
  |> String.concat "\nUNION\n"
  |> fun union -> union + "\nORDER BY owner, modules"
  |> Sql.query store
  |> Sql.parameters sqlParams
  |> Sql.executeRows (fun read -> (read.string "owner", read.string "modules"))

/// Which of <param paths> hold something <param branch> sees, bound.
let private visiblePaths
  (store : Store)
  (branch : PT.BranchId)
  (paths : List<string * string>)
  : Set<string * string> =
  if List.isEmpty paths then
    Set.empty
  else
    overVisible
      $"""
      SELECT p.owner AS owner, p.modules AS modules
      FROM (SELECT json_extract(value, '$[0]') AS owner, json_extract(value, '$[1]') AS modules
            FROM json_each(@paths)) p
      WHERE {visibleAtPath}
      """
    |> Sql.query store
    |> Sql.parameters (
      [ "paths", Sql.string (jsonRows (paths |> List.map (fun (o, m) -> [ o; m ]))) ]
      @ Layers.sqlParams store branch true
    )
    |> Sql.executeRows (fun read -> (read.string "owner", read.string "modules"))
    |> Set.ofList

/// The module paths a search names that hold something visible, in order.
///
/// The paths come from the index first, and only those are checked against the view: most
/// modules have no submodules, and then the view is never read.
let private searchSubmodules
  (store : Store)
  (branch : PT.BranchId)
  (query : PT.Search.SearchQuery)
  : List<List<string>> =
  if not (wantsModules query) then
    []
  else
    let candidates = candidatePaths store query
    let visible = visiblePaths store branch candidates
    candidates
    |> List.filter (fun path -> Set.contains path visible)
    |> List.map (fun (owner, modules) -> modulePathOf owner modules)
    // `Owner` + `A` and `Owner` + `Owner.A` both name `Owner.A`
    |> List.distinct

/// `searchSubmodules` reduced to what a listing shows: the segment after the query's module in each
/// path, distinct and sorted. Reduced here rather than in Dark (it mirrors
/// `Query.getDirectSubmodules`) because at the root of a large store this is hundreds of module paths
/// collapsing to a handful of names.
///
/// A path's segment is known before its visibility is, and a listing needs only one visible path
/// per segment. So the paths come from the index first, and then one path per segment is checked
/// against the view; the others are checked only for a segment whose first path is not visible.
/// Checking every path made the store root's listing a check of every module in the store.
let private searchChildModules
  (store : Store)
  (branch : PT.BranchId)
  (query : PT.Search.SearchQuery)
  : List<string> =
  if not (wantsModules query) then
    []
  else
    let candidates = candidatePaths store query

    // `List.skip` throws past the end; Dark's `List.drop` yields []. Match Dark.
    let rec dropN n (xs : List<string>) =
      if n <= 0 then
        xs
      else
        match xs with
        | [] -> []
        | _ :: rest -> dropN (n - 1) rest

    let depth = List.length query.currentModule
    let bySegment =
      candidates
      |> List.choose (fun (owner, modules) ->
        match dropN depth (modulePathOf owner modules) with
        | next :: _ when next <> "" -> Some(next, (owner, modules))
        | _ -> None)
      |> List.groupBy fst
      |> Map.toList
      // Each segment's paths split into the one checked first and the rest.
      |> List.choose (fun (segment, entries) ->
        match List.map snd entries with
        | first :: rest -> Some(segment, first, rest)
        | [] -> None)

    let firstVisible =
      visiblePaths store branch (bySegment |> List.map (fun (_, first, _) -> first))
    let unsettled =
      bySegment
      |> List.filter (fun (_, first, _) -> not (Set.contains first firstVisible))
    let laterVisible =
      visiblePaths
        store
        branch
        (unsettled |> List.collect (fun (_, _, rest) -> rest))

    bySegment
    |> List.filter (fun (_, first, rest) ->
      Set.contains first firstVisible
      || List.exists (fun p -> Set.contains p laterVisible) rest)
    |> List.map (fun (segment, _, _) -> segment)
    |> List.distinct
    |> List.sort


/// The kinds of item a search returns, each with the table holding its content.
let private searchKinds : List<string * string * PT.Search.EntityType> =
  [ "type", "package_types", PT.Search.EntityType.Type
    "value", "package_values", PT.Search.EntityType.Value
    "trait", "package_traits", PT.Search.EntityType.Trait
    "impl", "package_trait_impls", PT.Search.EntityType.TraitImpl
    "fn", "package_functions", PT.Search.EntityType.Fn
    "test", "package_tests", PT.Search.EntityType.Test
    "secret", "package_secrets", PT.Search.EntityType.Secret ]

/// Prefer the name's own doc, even when it is empty. Two tests with identical
/// bodies can have different descriptions, such as the trace each came from.
///
/// Asked of the hashes whose description matches, rather than of the joined content row: the
/// description sits after the definition in that row, so reading it read every item's whole
/// definition, while `idx_{table}_description` holds just the hash and the description.
let private describedAs (contentTable : string) (pattern : string) : string =
  $"CASE WHEN l.doc IS NOT NULL THEN l.doc LIKE '%%' || {pattern} || '%%'
         ELSE l.item_hash IN (SELECT d.hash FROM {contentTable} d
                              WHERE d.description LIKE '%%' || {pattern} || '%%') END"

/// The live rows any of <param conditions> picks (each a condition on `locations l`, picking rows
/// no other one does), ranked per name for <param branch>: by kind, then by name.
///
/// A plain indexed read of every live row there, in every layer, ranked here with `Layers.pick` as
/// point lookups are. The view's CTEs cost more to compile than a listing costs to run, and listings
/// come a few hundred at a time (`dark compile` checking a kept build).
let private rankedRows
  (store : Store)
  (branch : PT.BranchId)
  (query : PT.Search.SearchQuery)
  (conditions : List<string>)
  (whereParams : List<string * Microsoft.Data.Sqlite.SqliteParameter>)
  (withDefinition : bool)
  : List<int64 * Hash * PT.ItemLocation * Option<byte[]>> =
  let chain = Layers.chainOf store branch
  let requested =
    searchKinds
    |> List.indexed
    |> List.filter (fun (_, (_, _, entityType)) ->
      query.entityTypes.IsEmpty || List.contains entityType query.entityTypes)
  // The item's definition, or 1, when its content is stored; NULL when it is not, as the view's
  // join with the content table drops it.
  let content =
    requested
    |> List.map (fun (_, (itemType, contentTable, _)) ->
      let read = if withDefinition then "c.pt_def" else "1"
      $"WHEN '{itemType}' THEN (SELECT {read} FROM {contentTable} c WHERE c.hash = l.item_hash)")
    |> String.concat "\n"
  if List.isEmpty requested then
    []
  else
    // a UNION rather than an OR, so each condition reads its own index
    let rows =
      conditions
      |> List.map (fun condition ->
        $"SELECT l.branch_id, l.draft, l.item_type, l.item_hash, l.owner, l.modules, l.name,
                 CASE l.item_type {content} END AS content
          FROM locations l
          WHERE l.live = 1 AND ({condition})")
      |> String.concat "\nUNION ALL\n"
      |> fun union -> union + "\nORDER BY owner, modules, name"
      |> Sql.query store
      |> Sql.parameters whereParams
      |> Sql.executeRows (fun read ->
        let location = readLocation read
        let content =
          if withDefinition then
            read.bytesOrNone "content" |> Option.map Some
          else
            read.int64OrNone "content" |> Option.map (fun _ -> None)
        (location,
         (read.string "branch_id",
          read.int64 "draft" <> 0L,
          (read.string "item_type", read.string "item_hash", content))))

    // A name's rows are adjacent, in the order the query gave them.
    rows
    |> List.fold
      (fun runs (location, row) ->
        match runs with
        | (at, atKey) :: rest when at = location -> (at, row :: atKey) :: rest
        | _ -> (location, [ row ]) :: runs)
      []
    |> List.rev
    |> List.choose (fun (location, atKey) ->
      match Layers.pick chain atKey with
      | Some(itemType, itemHash, Some definition) when itemHash <> "" ->
        requested
        |> List.tryFind (fun (_, (t, _, _)) -> t = itemType)
        |> Option.map (fun (i, _) -> (int64 i, Hash itemHash, location, definition))
      | _ -> None)
    |> List.sortBy (fun (kind, _, _, _) -> kind)

/// `searchRows` for a module's listing: its direct items, by kind, then by name.
let private listingRows
  (store : Store)
  (branch : PT.BranchId)
  (query : PT.Search.SearchQuery)
  (withDefinition : bool)
  : List<int64 * Hash * PT.ItemLocation * Option<byte[]>> =
  rankedRows
    store
    branch
    query
    [ "l.modules IN (@rest, @modules) AND (l.owner = @owner OR l.modules = @modules)" ]
    [ "owner",
      Sql.string (List.tryHead query.currentModule |> Option.defaultValue "")
      "rest",
      Sql.string (
        match query.currentModule with
        | _ :: rest -> String.concat "." rest
        | [] -> ""
      )
      "modules", Sql.string (String.concat "." query.currentModule) ]
    withDefinition

/// `searchRows` for one name directly in a module: `listingRows` narrowed to that name.
let private exactRows
  (store : Store)
  (branch : PT.BranchId)
  (query : PT.Search.SearchQuery)
  (withDefinition : bool)
  : List<int64 * Hash * PT.ItemLocation * Option<byte[]>> =
  let (owner, rest) =
    match query.currentModule with
    | owner :: rest -> (owner, rest)
    | [] -> ("", [])
  rankedRows
    store
    branch
    query
    [ "l.owner = @owner AND l.modules = @rest AND l.name = @name"
      "l.modules = @modules AND l.name = @name" ]
    [ "owner", Sql.string owner
      "rest", Sql.string (String.concat "." rest)
      "modules", Sql.string (String.concat "." query.currentModule)
      "name", Sql.string query.text ]
    withDefinition

/// `searchRows` for a dotted name looked up exactly from the root (`search --exact List.map`): the
/// rows named its last segment, so no path is put together for any other row.
let private qualifiedRows
  (store : Store)
  (branch : PT.BranchId)
  (query : PT.Search.SearchQuery)
  (withDefinition : bool)
  : List<int64 * Hash * PT.ItemLocation * Option<byte[]>> =
  let name = query.text.Substring(query.text.LastIndexOf '.' + 1)
  rankedRows
    store
    branch
    query
    [ $"l.name LIKE @name
        AND ({ItemLocation.qualifiedNameSql} = @searchText
             OR {ItemLocation.qualifiedNameSql} LIKE '%%.' || @searchText)" ]
    [ "name", Sql.string name; "searchText", Sql.string query.text ]
    withDefinition

/// The (name, hash) of every item directly in each direct submodule of the query's module, by
/// submodule name. One read for all of them; the rows are one level below `listingRows`'.
let private submoduleItems
  (store : Store)
  (branch : PT.BranchId)
  (query : PT.Search.SearchQuery)
  : Map<string, List<string * Hash>> =
  let oneLevelBelow (name : string) (path : string) =
    ($"(l.modules >= @{name}Lo AND l.modules < @{name}Hi
        AND instr(substr(l.modules, @{name}Cut), '.') = 0)",
     [ $"{name}Lo", Sql.string (path + ".")
       $"{name}Hi", Sql.string (path + "/")
       $"{name}Cut", Sql.int64 (int64 (String.length path + 2)) ])
  let (conditions, whereParams) =
    match query.currentModule with
    | [] -> ([ "l.modules = ''" ], [])
    | owner :: rest ->
      let (full, fullParams) =
        oneLevelBelow "full" (String.concat "." query.currentModule)
      let (ownersRest, restParams) =
        if List.isEmpty rest then
          ("(l.modules <> '' AND instr(l.modules, '.') = 0)", [])
        else
          oneLevelBelow "rest" (String.concat "." rest)
      ([ full; $"l.owner = @owner AND {ownersRest}" ],
       ("owner", Sql.string owner) :: fullParams @ restParams)

  let depth = List.length query.currentModule
  rankedRows store branch query conditions whereParams false
  |> List.choose (fun (_, hash, location, _) ->
    let path = modulePathOf location.owner (String.concat "." location.modules)
    match List.rev path with
    | submodule :: _ when
      List.length path = depth + 1 && List.take depth path = query.currentModule
      ->
      Some(submodule, (location.name, hash))
    | _ -> None)
  |> List.groupBy fst
  |> Map.map (List.map snd)

/// Every requested kind's search rows through the view, for any query, from one query: for each, the kind's position in
/// `searchKinds`, its hash and location, and its definition when <param withDefinition> is set.
/// A listing wants names and hashes only, and never reads a definition.
///
/// One query rather than one per kind: the view is narrowed to the matching names once, and the
/// statement is prepared once. Rows come back by kind, then by name.
let private viewRows
  (store : Store)
  (branch : PT.BranchId)
  (query : PT.Search.SearchQuery)
  (withDefinition : bool)
  : List<int64 * Hash * PT.ItemLocation * Option<byte[]>> =
  let currentModule = String.concat "." query.currentModule

  // A dotted query (e.g. "List.map") spans module path + name, so the
  // full qualified path must be matched, not just the name column.
  let isQualified = query.text.Contains "."

  // Multi-token searches require every significant token to match either the
  // qualified location or doc comment. Dotted queries use the same rule, so
  // their tokens may match non-contiguous segments of a qualified location.
  // A single-word fuzzy search also matches the module path: `csv` finds
  // Csv.parse even though its doc comment does not mention CSV. With three or
  // more characters, the query also matches doc comments.
  let tokens = tokenizeQuery query.text
  let useTokenSearch = (not query.exactMatch) && (List.length tokens > 1)
  let searchDocs = not query.exactMatch && (useTokenSearch || query.text.Length > 2)

  // Ignore short filler tokens in multi-token searches, unless every token is short.
  let matchTokens =
    let kept = tokens |> List.filter (fun t -> String.length t > 2)
    if List.isEmpty kept then tokens else kept

  let nameCondition (contentTable : string) =
    if useTokenSearch then
      matchTokens
      |> List.mapi (fun i _ ->
        // Match each token against the qualified location and docs. Restricting
        // this to the item name would prevent module-path tokens from matching.
        let qualifiedName = ItemLocation.qualifiedNameSql
        let described = describedAs contentTable ("@tok" + string i)

        $"({qualifiedName} LIKE '%%' || @tok{i} || '%%' " + $"OR {described})")
      |> String.concat " AND "
    elif query.exactMatch then
      if isQualified then
        $"({ItemLocation.qualifiedNameSql} = @searchText
          OR {ItemLocation.qualifiedNameSql} LIKE '%%.' || @searchText)"
      else
        "l.name = @searchText"
    else if isQualified then
      $"{ItemLocation.qualifiedNameSql} LIKE '%%' || @searchText || '%%'"
    else if searchDocs then
      let described = describedAs contentTable "@searchText"
      $"({ItemLocation.qualifiedNameSql} LIKE '%%' || @searchText || '%%'
        OR {described})"
    else
      $"{ItemLocation.qualifiedNameSql} LIKE '%%' || @searchText || '%%'"

  // A plural matches its singular too: `split lines` finds `splitOnNewline`. The token is
  // matched as a substring, so the stem still matches the plural.
  let stem (tok : string) : string =
    if tok.Length > 3 && tok.EndsWith "s" && not (tok.EndsWith "ss") then
      tok.Substring(0, tok.Length - 1)
    else
      tok

  let tokenParams =
    if useTokenSearch then
      matchTokens |> List.mapi (fun i tok -> $"tok{i}", Sql.string (stem tok))
    else
      []

  let locationCondition =
    if
      System.String.IsNullOrEmpty currentModule
      && query.searchDepth = PT.Search.SearchDepth.AllDescendants
    then
      "1 = 1"
    // Nothing lives directly at the root: its children are owners, which are submodules.
    else if System.String.IsNullOrEmpty currentModule then
      "0 = 1"
    // A module path is `Owner.Rest`, or the whole path without its owner (`view Stdlib.List.head`).
    // Spelled as `modules IN` so the lookup goes through `idx_locations_modules` rather than past
    // every name the view holds.
    else
      match query.searchDepth with
      | PT.Search.SearchDepth.OnlyDirectDescendants ->
        "l.modules IN (@rest, @modules) AND (l.owner = @owner OR l.modules = @modules)"
      | PT.Search.SearchDepth.AllDescendants ->
        "(l.owner = @owner
          AND (@rest = '' OR l.modules = @rest OR l.modules LIKE @rest || '.%'))
         OR l.modules = @modules OR l.modules LIKE @modules || '.%'"

  let requested =
    searchKinds
    |> List.indexed
    |> List.filter (fun (_, (_, _, entityType)) ->
      query.entityTypes.IsEmpty || List.contains entityType query.entityTypes)

  if List.isEmpty requested then
    []
  else
    let itemTypes =
      requested
      |> List.map (fun (_, (itemType, _, _)) -> $"'{itemType}'")
      |> String.concat ", "
    let definitionColumn = if withDefinition then ", c.pt_def" else ""
    let perKind =
      requested
      |> List.map (fun (i, (itemType, contentTable, _)) ->
        $"SELECT {i} AS kind, c.hash AS lookup_id{definitionColumn},\n"
        + "       l.owner AS owner, l.modules AS modules, l.name AS name\n"
        + "FROM found l\n"
        + $"JOIN {contentTable} c ON l.item_hash = c.hash\n"
        + $"WHERE l.item_type = '{itemType}'\n"
        + $"  AND {nameCondition contentTable}\n")
      |> String.concat "UNION ALL\n"

    // Resolve the branch's whole-item docs once, before filtering on any token.
    let docColumn, docJoin =
      if searchDocs then
        let docs = Layers.view "@" Layers.docs
        ", doc.text AS doc",
        $"LEFT JOIN ({docs}
                     SELECT owner, modules, name, item_kind, text FROM visible
                     WHERE kind = 'item' AND within = '') doc
            ON doc.owner = l.owner AND doc.modules = l.modules AND doc.name = l.name
           AND doc.item_kind = l.item_type"
      else
        "", ""

    overVisible ""
    + ",\n  found AS MATERIALIZED (\n"
    + $"    SELECT l.item_type, l.item_hash, l.owner, l.modules, l.name{docColumn}\n"
    + $"    FROM visible l {docJoin}\n"
    + "    WHERE l.item_hash <> ''\n"
    + $"      AND l.item_type IN ({itemTypes})\n"
    + $"      AND ({locationCondition}))\n"
    + perKind
    // Deterministic order; SQLite's default is rowid order, which shifts whenever
    // the package set changes.
    + "ORDER BY kind, owner, modules, name"
    |> Sql.query store
    |> Sql.parameters (
      [ "owner",
        Sql.string (List.tryHead query.currentModule |> Option.defaultValue "")
        "rest",
        Sql.string (
          match query.currentModule with
          | _ :: rest -> String.concat "." rest
          | [] -> ""
        )
        "modules", Sql.string currentModule
        "searchText", Sql.string query.text ]
      @ tokenParams
      @ Layers.sqlParams store branch true
    )
    |> Sql.executeRows (fun read ->
      (read.int64 "kind",
       Hash(read.string "lookup_id"),
       readLocation read,
       (if withDefinition then Some(read.bytes "pt_def") else None)))


/// Every requested kind's search rows: for each, the kind's position in `searchKinds`, its hash and
/// location, and its definition when <param withDefinition> is set. Rows come back by kind, then by
/// name.
let private searchRows
  (store : Store)
  (branch : PT.BranchId)
  (query : PT.Search.SearchQuery)
  (withDefinition : bool)
  : List<int64 * Hash * PT.ItemLocation * Option<byte[]>> =
  if
    query.text = ""
    && not query.exactMatch
    && query.searchDepth = PT.Search.SearchDepth.OnlyDirectDescendants
    && not (List.isEmpty query.currentModule)
  then
    listingRows store branch query withDefinition
  elif
    query.exactMatch
    && query.text <> ""
    && not (query.text.Contains ".")
    && query.searchDepth = PT.Search.SearchDepth.OnlyDirectDescendants
    && not (List.isEmpty query.currentModule)
  then
    exactRows store branch query withDefinition
  elif
    query.exactMatch
    && query.text.Contains "."
    && query.searchDepth = PT.Search.SearchDepth.AllDescendants
    && List.isEmpty query.currentModule
  then
    qualifiedRows store branch query withDefinition
  else
    viewRows store branch query withDefinition

/// The rows of one kind, named by its item type, in the order they came.
let private rowsOf
  (rows : List<int64 * Hash * PT.ItemLocation * Option<byte[]>>)
  (itemType : string)
  : List<Hash * PT.ItemLocation * Option<byte[]>> =
  let index = searchKinds |> List.findIndex (fun (t, _, _) -> t = itemType) |> int64
  rows
  |> List.choose (fun (i, hash, location, definition) ->
    if i = index then Some(hash, location, definition) else None)


let search
  (store : Store)
  (branch : PT.BranchId)
  (query : PT.Search.SearchQuery)
  : PT.Search.SearchResults =
  let submodules = searchSubmodules store branch query
  let rows = searchRows store branch query true

  let located itemType deserialize =
    rowsOf rows itemType
    |> List.map (fun (hash, location, definition) ->
      ({ entity = deserialize hash (Option.get definition); location = location }
      : PT.LocatedItem<_>))

  { submodules = submodules
    types = located "type" BS.PT.PackageType.deserialize
    values = located "value" BS.PT.PackageValue.deserialize
    fns = located "fn" BS.PT.PackageFn.deserialize
    traits = located "trait" BS.PT.Trait.deserialize
    impls = located "impl" BS.PT.TraitImpl.deserialize
    tests = located "test" BS.PT.PackageTest.deserialize
    secrets = located "secret" BS.PT.PackageSecret.deserialize }


/// `search`'s answer with only the name and hash of each item, and only the direct children of the
/// query's module: what a listing reads. Each submodule comes with the (name, hash) of the items
/// directly in it when they were asked for, and with none otherwise.
type NamesAndHashes =
  { submodules : List<string * List<string * Hash>>
    types : List<string * Hash>
    values : List<string * Hash>
    fns : List<string * Hash>
    traits : List<string * Hash>
    impls : List<string * Hash>
    tests : List<string * Hash> }

let private readNamesAndHashes
  (store : Store)
  (branch : PT.BranchId, query : PT.Search.SearchQuery, withSubmoduleItems : bool)
  : NamesAndHashes =
  let inSubmodules =
    if withSubmoduleItems then submoduleItems store branch query else Map.empty
  let submodules =
    searchChildModules store branch query
    |> List.map (fun name ->
      (name, Map.tryFind name inSubmodules |> Option.defaultValue []))
  let rows = searchRows store branch query false

  let pairs itemType =
    rowsOf rows itemType
    |> List.map (fun (hash, location, _) -> (location.name, hash))

  { submodules = submodules
    types = pairs "type"
    values = pairs "value"
    fns = pairs "fn"
    traits = pairs "trait"
    impls = pairs "impl"
    tests = pairs "test" }

let private namesAndHashesCached =
  Caching.perStore (fun store key -> readNamesAndHashes store key |> Some)

/// <see cref="search"/>, the same rows in the same order, without reading any definition.
let searchNamesAndHashes
  (store : Store)
  (branch : PT.BranchId)
  (query : PT.Search.SearchQuery)
  (withSubmoduleItems : bool)
  : NamesAndHashes =
  namesAndHashesCached store (branch, query, withSubmoduleItems) |> Option.get


/// The full path (`Owner.Module.Name`) of every impl at or below <param modulePath>, without
/// reading any definition: what `search` needs to tell an impl's methods from other fns.
let implPathsBelow
  (store : Store)
  (branch : PT.BranchId)
  (modulePath : List<string>)
  : List<string> =
  let query : PT.Search.SearchQuery =
    { currentModule = modulePath
      text = ""
      searchDepth = PT.Search.SearchDepth.AllDescendants
      entityTypes = [ PT.Search.EntityType.TraitImpl ]
      exactMatch = false }
  let rows = searchRows store branch query false
  rows
  |> List.map (fun (_, _, location, _) ->
    String.concat "." (location.owner :: location.modules @ [ location.name ]))
