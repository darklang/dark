module LibDB.Queries

open System.Threading.Tasks

open Prelude
open LibExecution.ProgramTypes

open Fumble
open LibDB.Sqlite

module PT = LibExecution.ProgramTypes
module BS = LibSerialization.Binary.Serialization



/// Make sure new edits get timestamps after everything already saved.
let ensureAuthoringClockIsCurrent (store : Store) : unit =
  let latest =
    Sql.query
      store
      "SELECT MAX(stamp) AS stamp FROM
       (SELECT MAX(origin_ts) AS stamp FROM package_ops
        UNION ALL SELECT MAX(origin_ts) AS stamp FROM commits)"
    |> Sql.executeRow (fun row -> row.stringOrNone "stamp")
  latest |> Option.iter OriginTs.observe


/// A dependency relationship between package items.
/// For dependents: itemHash is the item that has the dependency.
/// For dependencies: itemHash is what the item depends on.
type PackageDep = { itemHash : Hash; itemKind : PT.ItemKind }


/// Get Hashes that the given item depends on (forward dependencies / "what does this
/// use?" / uses)
let getDependencies (store : Store) (itemHash : Hash) : List<PackageDep> =
  let (Hash itemHashStr) = itemHash

  Sql.query
    store
    """
      SELECT DISTINCT pd.depends_on_hash, l.item_type
      FROM package_dependencies pd
      INNER JOIN locations l ON pd.depends_on_hash = l.item_hash
      WHERE pd.item_hash = @item_hash
        AND pd.depends_on_item_type = l.item_type
        AND l.live = 1
      ORDER BY pd.depends_on_hash
      """
  |> Sql.parameters [ "item_hash", Sql.string itemHashStr ]
  |> Sql.executeRows (fun read ->
    { itemHash = Hash(read.string "depends_on_hash")
      itemKind = read.string "item_type" |> PT.ItemKind.fromString })


/// A dependent found via location-keyed lookup, paired with its own active location, so
/// propagation can drive the next cascade level without an extra hash -> location lookup.
type LocationDependent =
  { itemHash : Hash; itemKind : PT.ItemKind; itemLocation : PT.ItemLocation }

type LocationTarget =
  { itemKind : PT.ItemKind; location : PT.ItemLocation; hashes : List<Hash> }


/// Find items whose dep edges point at any of the given target package items.
///
/// Primary match: the edge's target kind + location equals one of the targets, which is what
/// keeps same-hash and same-location cross-kind cascades apart.
///
/// Fallback match: edges with no name (`depends_on_owner = ''`) match by `(item kind,
/// depends_on_hash)` instead -- there is no FQN to filter by, so a hash collision can still
/// produce a false positive there. Propagation passes prior hashes for this reason.
///
/// Both sides bind their targets as one JSON parameter and join it, which is what lets SQLite use the
/// location index and the hash index: a row-value `IN` over an `OR` of the two scanned every edge in
/// the store, on every level of every propagation.
let getDependentHashesByTargets
  (store : Store)
  (targets : List<LocationTarget>)
  : List<string> =
  if List.isEmpty targets then
    []
  else
    let locations =
      targets
      |> List.map (fun t ->
        [ t.itemKind.toString ()
          t.location.owner
          String.concat "." t.location.modules
          t.location.name ])
      |> List.distinct
    let hashes =
      targets
      |> List.collect (fun t ->
        t.hashes |> List.map (fun (Hash h) -> [ t.itemKind.toString (); h ]))
      |> List.distinct
    // Hashes only, by design: a branch's dependents are resolved to names in the caller's view.
    // Only callers some name still binds: every superseded revision of a caller keeps its
    // dependency rows, and no view can bind one that no live row holds.
    Sql.query
      store
      "SELECT item_hash FROM (
         SELECT pd.item_hash FROM json_each(@locations) j CROSS JOIN package_dependencies pd
           ON pd.depends_on_item_type = json_extract(j.value, '$[0]')
          AND pd.depends_on_owner = json_extract(j.value, '$[1]')
          AND pd.depends_on_modules = json_extract(j.value, '$[2]')
          AND pd.depends_on_name = json_extract(j.value, '$[3]')
         UNION
         SELECT pd.item_hash FROM json_each(@hashes) j CROSS JOIN package_dependencies pd
           ON pd.depends_on_hash = json_extract(j.value, '$[1]')
          AND pd.depends_on_item_type = json_extract(j.value, '$[0]')
         WHERE pd.depends_on_owner = '') d
       WHERE EXISTS (SELECT 1 FROM locations l WHERE l.item_hash = d.item_hash AND l.live = 1)
       ORDER BY 1"
    |> Sql.parameters
      [ "locations", Sql.string (jsonRows locations)
        "hashes", Sql.string (jsonRows hashes) ]
    |> Sql.executeRows (fun read -> read.string "item_hash")


/// Group (key, value) pairs into a list-valued map, preserving order within each key.
let private groupToMap
  (pairs : List<'k * 'v>)
  : Map<'k, List<'v>> when 'k : comparison =
  pairs
  |> List.fold
    (fun (m : Map<'k, List<'v>>) (k, v) ->
      let existing = Map.tryFind k m |> Option.defaultValue []
      Map.add k (existing @ [ v ]) m)
    Map.empty

/// Where each of <param hashes> lives on <param branch>, for the hashes still live there.
///
/// LIST-valued on purpose: content-addressing means one hash can be live at SEVERAL names
/// (every `(x: Int64): Int64 = x + 1L` in the store is literally the same item). Collapsing
/// to one location drops the other dependents from a propagation.
let getLiveLocationsForHashes
  (store : Store)
  (branch : PT.BranchId)
  (hashes : List<string>)
  : Map<string, List<PT.ItemKind * PT.ItemLocation>> =
  if List.isEmpty hashes then
    Map.empty
  else
    let ps = hashes |> List.mapi (fun i h -> ($"h_{i}", Sql.string h))
    let inClause = hashes |> List.mapi (fun i _ -> $"@h_{i}") |> String.concat ", "

    let rows =
      Sql.query
        store
        (Layers.view "@" Layers.locations
         + $"""
          SELECT item_hash, item_type, owner, modules, name
          FROM visible
          WHERE item_hash IN ({inClause})
          """)
      |> Sql.parameters (ps @ Layers.sqlParams store branch true)
      |> Sql.executeRows (fun read ->
        let modulesStr = read.string "modules"
        read.string "item_hash",
        (read.string "item_type" |> PT.ItemKind.fromString,
         { owner = read.string "owner"
           modules = ItemLocation.modulesOfColumn modulesStr
           name = read.string "name" }))

    groupToMap rows




/// Main's DRAFT: main's ops not yet committed. This is what
/// `WipRefresh` re-resolves and rewrites. It deliberately excludes committed ops, because the
/// hash-stabilization it feeds keys items by name and keeps ONE version per name. That is right for
/// a draft, whose newest edit is the one that counts, and it destroys history the moment committed
/// ops go through it: every earlier committed version of every name disappears from the log.
///
/// Each row's id, `op_kind` and blob, undecoded: `WipRefresh` decodes only the ops it needs.
/// Every row read, decodable or not, is what `Inserts.rewriteDraftIfUnchanged` checks the draft
/// against.
let getDraftRows (store : Store) : List<System.Guid * string * byte[]> =
  Sql.query
    store
    $"SELECT id, op_kind, op_blob FROM package_ops WHERE {Inserts.mainDraftWhere}
      ORDER BY rowid"
  |> Sql.executeRows (fun read ->
    (read.uuid "id", read.string "op_kind", read.bytes "op_blob"))

let getDraftOps (store : Store) : List<PT.PackageOp> =
  getDraftRows store
  |> List.choose (fun (id, _, blob) -> BS.PT.PackageOp.tryDeserialize id blob)


/// Map of WIP op id -> its current origin_ts, so WipRefresh can PRESERVE authoring stamps
/// across a discard+reinsert: an op that survives re-stabilization unchanged keeps its
/// original stamp. Without it a whole-store reinsert pushes `lastOriginTs` into the future
/// (the clock advances ~1ms per op), which makes the next genuine update look stale to LWW.
let getWipOpOriginTs (store : Store) : Map<System.Guid, string> =
  let rows =
    Sql.query
      store
      """
        SELECT id, origin_ts
        FROM package_ops
        WHERE branch_id = @main
        """
    |> Sql.parameters [ "main", Sql.string (string PT.BranchId.Main) ]
    |> Sql.executeRows (fun read -> (read.uuid "id", read.string "origin_ts"))
  Map.ofList rows


/// What deprecation stands for an item at a name as <param branchId> sees it: None when it is not
/// deprecated there, else the kind and message of the newest statement.
let getCurrentDeprecationFor
  (store : Store)
  (branchId : PT.BranchId)
  (location : PT.PackageLocation)
  (held : Option<Hash>)
  : Option<PT.DeprecationKind * string> =
  Deprecations.standing store branchId location held

/// <fn getCurrentDeprecationFor> on main.
let getCurrentDeprecation
  (store : Store)
  (location : PT.ItemLocation)
  (itemHash : Hash)
  (itemKind : PT.ItemKind)
  : Option<PT.DeprecationKind * string> =
  Deprecations.standing
    store
    PT.BranchId.Main
    (PT.PackageLocation.ofItem itemKind location)
    (Some itemHash)


/// Deprecation info for `ls`/`tree`/`search`: the full deprecated-hash set plus the subset
/// hidden by default (deprecated AND with no live direct caller; "live" = not itself
/// deprecated).
///
/// Direct only, no transitive walk: if live A calls deprecated B which calls deprecated C,
/// C is hidden and B is shown.
///
/// `names` is every deprecated name, as `Owner.Modules.name#hash`: a listing is of names, and a
/// deleted name whose content a twin still holds is not deprecated content.
type DeprecationSets =
  { allDeprecated : Set<Hash>; hidden : Set<Hash>; names : Set<string> }

/// <param branchId>'s deprecation sets.
let getDeprecationSetsFor
  (store : Store)
  (branchId : PT.BranchId)
  : DeprecationSets =
  let rows = Deprecations.deprecatedIn store branchId
  let atNames = Deprecations.deprecatedNamesIn store branchId
  let names =
    atNames
    |> List.map (fun r ->
      let path = if r.modules = "" then r.owner else $"{r.owner}.{r.modules}"
      $"{path}.{r.name}#{r.hash}")
    |> Set.ofList
  let deprecatedStrs = rows |> List.map (fun (h, _, _) -> h) |> Set.ofList
  if Set.isEmpty deprecatedStrs then
    { allDeprecated = Set.empty; hidden = Set.empty; names = names }
  else
    // (target, caller) pairs -- "target" is deprecated by construction.
    // Caller is live iff it's not itself in deprecatedStrs.
    let edges =
      Sql.query
        store
        """
          SELECT depends_on_hash AS target, item_hash AS caller
          FROM package_dependencies
          WHERE depends_on_hash IN (SELECT value FROM json_each(@hashes))
          """
      |> Sql.parameters
        [ "hashes", Sql.string (jsonStrings (Set.toList deprecatedStrs)) ]
      |> Sql.executeRows (fun read -> (read.string "target", read.string "caller"))

    let hasLiveCaller =
      edges
      |> List.filter (fun (_, caller) -> not (Set.contains caller deprecatedStrs))
      |> List.map fst
      |> Set.ofList

    { allDeprecated = deprecatedStrs |> Set.map Hash
      hidden =
        deprecatedStrs
        |> Set.filter (fun h -> not (Set.contains h hasLiveCaller))
        |> Set.map Hash
      names = names }

/// How many items call each of <param hashes>, for ranking search results by use. A caller
/// counts when some name holds it now and it is not a test or in a `Tests` module, so old
/// versions and test fixtures do not count. Hashes nothing calls are left out.
let callerCounts (store : Store) (hashes : List<Hash>) : List<Hash * int64> =
  if List.isEmpty hashes then
    []
  else
    let rows =
      Sql.query
        store
        """
          SELECT d.depends_on_hash AS target, COUNT(DISTINCT d.item_hash) AS callers
          FROM package_dependencies d
          WHERE d.depends_on_hash IN (SELECT value FROM json_each(@hashes))
            AND EXISTS (
              SELECT 1 FROM locations l
              WHERE l.item_hash = d.item_hash
                AND l.live = 1
                AND l.item_type <> 'test'
                AND ('.' || l.modules || '.') NOT LIKE '%.Tests.%')
          GROUP BY d.depends_on_hash
          """
      |> Sql.parameters
        [ "hashes", Sql.string (jsonStrings (hashes |> List.map (fun (Hash h) -> h))) ]
      |> Sql.executeRows (fun read ->
        (Hash(read.string "target"), read.int64 "callers"))
    rows

/// When each impl was added, by the stamp of its `AddTraitImpl` op. Selection orders two
/// impls of one trait for one type by it (`LibExecution.Lww`), so the same call picks the
/// same impl on every instance. A row written before the column answers "", and a pair of
/// unstamped rivals is reported rather than picked.
let getTraitImplStamps (store : Store) : Map<string, string> =
  let rows =
    Sql.query store "SELECT hash, origin_ts FROM package_trait_impls"
    |> Sql.executeRows (fun read -> (read.string "hash", read.string "origin_ts"))
  Map.ofList rows

/// `getTraitImplStamps` for <param hashes> only.
let getTraitImplStampsFor
  (store : Store)
  (hashes : List<string>)
  : Map<string, string> =
  let rows =
    Sql.query
      store
      "SELECT hash, origin_ts FROM package_trait_impls
       WHERE hash IN (SELECT value FROM json_each(@hashes))"
    |> Sql.parameters [ "hashes", Sql.string (jsonStrings hashes) ]
    |> Sql.executeRows (fun read -> (read.string "hash", read.string "origin_ts"))
  Map.ofList rows


/// The impls <param branchId> sees deprecated. A deprecated impl is not a dispatch candidate:
/// deprecating one of two rivals is how the ambiguity finding says to settle it. The candidate path
/// and the display path both read this, so `dark view` and dispatch agree on a branch.
let getDeprecatedTraitImplHashesFor
  (store : Store)
  (branchId : PT.BranchId)
  : Set<string> =
  let rows = Deprecations.deprecatedIn store branchId
  rows
  |> List.choose (fun (h, kind, _) ->
    if kind = PT.ItemKind.TraitImpl.toString () then Some h else None)
  |> Set.ofList


/// Function and secret hashes blocked by deprecations visible on <param branch>: a harmful fn, or
/// a deleted secret.
///
/// Synchronous on purpose: `PackageManager.isHarmful` answers before every package call and
/// cannot wait. It used to block on the async form below with `Async.RunSynchronously`, which
/// never returns in a browser tab, where there is one thread and nothing else to run the wait.
/// Boot preloaded the cache to dodge that, but authoring invalidates every cache, so the first
/// package call after any `dark fn` in a tab hung there for good.
let getHarmfulFnHashesSync (store : Store) (branch : PT.BranchId) : Set<Hash> =
  // Harmful is about the code, not the name: any name saying it marks the content.
  Deprecations.deprecatedNames store branch
  |> List.choose (fun r ->
    match r.blob with
    | Some blob when
      (r.kind = PT.ItemKind.Fn.toString ()
       || r.kind = PT.ItemKind.Secret.toString ())
      && Deprecations.isHarmful blob
      ->
      Some(Hash r.hash)
    | _ -> None)
  |> Set.ofList
