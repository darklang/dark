/// THE authoring path: store ops on a branch's draft and fold them, in one transaction. Main is a
/// branch like any other here; the only difference is that a branch also records, per name it
/// touches, what its parent held there (`branch_name_bases`).
module LibDB.Inserts

open System.Threading.Tasks

open Microsoft.Data.Sqlite

open Prelude
open LibExecution.ProgramTypes

open Fumble
open LibDB.Sqlite
open LibDB.PreparedBatch

module PT = LibExecution.ProgramTypes
module BS = LibSerialization.Binary.Serialization
open LibSerialization.Hashing


/// The content-addressed id for a PackageOp. See `Hashing.computeOpRowId`, shared by every path
/// that mints or looks up an op id.
let computeOpHash (op : PT.PackageOp) : System.Guid = Hashing.computeOpRowId op


/// The authoring stamp. Defined once in `LibDB.OriginTs` -- see there for why it's monotonic and
/// why it must not be duplicated.
let nextOriginTs () : string = OriginTs.next ()

/// Main's draft, as a condition on `package_ops`: main's uncommitted ops.
let mainDraftWhere =
  $"branch_id = '{string PT.BranchId.Main}' AND commit_hash IS NULL"

/// Read one text column per row.
let private texts
  (ctx : Ctx)
  (sql : string)
  (bind : SqliteCommand -> unit)
  : List<string * string> =
  let cmd = command ctx sql
  cmd.Parameters.Clear()
  bind cmd
  use reader = cmd.ExecuteReader()
  reader
  |> Sqlite.readRows (fun r ->
    (r.GetString 0, (if r.IsDBNull 1 then "" else r.GetString 1)))


// ------------------------------------------------------------------
// Restating
// ------------------------------------------------------------------

/// Which of <param ids> the log holds, on any branch.
let private heldOn (ctx : Ctx) (ids : List<System.Guid>) : Set<System.Guid> =
  if List.isEmpty ids then
    Set.empty
  else
    let rows =
      texts
        ctx
        "SELECT DISTINCT id, '' FROM package_ops WHERE id IN (SELECT value FROM json_each($ids))"
        (fun cmd -> p cmd "$ids" (jsonStrings (ids |> List.map string)))
    rows |> List.map (fst >> System.Guid.Parse) |> Set.ofList

/// What <param branch> sees at a name, or "" for nothing.
let private boundIn
  (store : Store)
  (ctx : Ctx)
  (branch : PT.BranchId)
  (loc : PT.ItemLocation)
  : string =
  let found =
    textOption
      ctx
      (Layers.view "$" Layers.locations
       + " SELECT item_hash FROM visible
           WHERE owner = $owner AND modules = $modules AND name = $name")
      (fun cmd ->
        pLoc cmd loc
        Layers.bind store cmd branch true)
  Option.defaultValue "" found

/// The text <param branch> sees for a name's doc part, if a name says one of its own.
let private docIn
  (store : Store)
  (ctx : Ctx)
  (branch : PT.BranchId)
  (loc : PT.PackageLocation)
  (part : PT.DocPart)
  : Option<string> =
  textOption
    ctx
    (Layers.view "$" Layers.docs
     + " SELECT text FROM visible
         WHERE owner = $owner AND modules = $modules AND name = $name
           AND item_kind = $item_kind AND kind = $kind AND within = $within")
    (fun cmd ->
      pAt cmd loc
      p cmd "$kind" (Docs.kind part)
      p cmd "$within" (Docs.within part)
      Layers.bind store cmd branch true)

/// The deprecation <param branch> sees standing at a name, on the content it held.
let private deprecationIn
  (store : Store)
  (ctx : Ctx)
  (branch : PT.BranchId)
  (loc : PT.PackageLocation)
  (target : Option<Hash>)
  : Option<PT.DeprecationKind * string> =
  let h = target |> Option.map string |> Option.defaultValue ""
  let found =
    bytesOption
      ctx
      (Layers.view "$" Layers.deprecations
       + " SELECT CASE WHEN state = 'deprecated' THEN annotation_blob ELSE NULL END
           FROM visible WHERE owner = $owner AND modules = $modules AND name = $name
             AND item_hash = $item_hash AND item_kind = $item_kind")
      (fun cmd ->
        pAt cmd loc
        p cmd "$item_hash" h
        Layers.bind store cmd branch true)
  found |> Option.bind Deprecations.deserializeAnnotation

/// An op the log already holds can only be said again by a DISTINCT op: ids are content hashes, so
/// putting a name back to an earlier version, a doc back to earlier words, or a deprecation back
/// after an undeprecate, produces the op that already exists. Such an op is re-said with a fresh
/// stamp (`PT.restating`) when what it says is not what <param branch> currently sees, and dropped
/// when it is, which is a re-run of the same command.
let private restateOrDrop
  (store : Store)
  (ctx : Ctx)
  (branch : PT.BranchId)
  (ops : List<PT.PackageOp>)
  : List<PT.PackageOp> =
  let restatable = ops |> List.filter (fun op -> Option.isSome (PT.restating "" op))
  let held = heldOn ctx (restatable |> List.map computeOpHash)
  let out = ResizeArray()
  for op in ops do
    if not (Set.contains (computeOpHash op) held) then
      out.Add op
    else
      let saysSomethingNew =
        match op with
        | PT.PackageOp.SetName(loc, target, _) ->
          let bound = boundIn store ctx branch loc
          let (Hash h) = target.hash
          bound <> h
        | PT.PackageOp.UpdateDoc(loc, part, text, _, _) ->
          let said = docIn store ctx branch loc part
          said <> Some text
        | PT.PackageOp.Deprecate(loc, target, kind, message, _) ->
          let standing = deprecationIn store ctx branch loc target
          standing <> Some(kind, message)
        | PT.PackageOp.Undeprecate(loc, target, _) ->
          let standing = deprecationIn store ctx branch loc target
          standing <> None
        | _ -> false
      if saysSomethingNew then
        out.Add(PT.restating (nextOriginTs ()) op |> Option.defaultValue op)
  List.ofSeq out


// ------------------------------------------------------------------
// Name bases
// ------------------------------------------------------------------

/// The locations a set of ops rebinds or removes. An override counts: a name bound solely by
/// resolving a conflict still needs its base, or it could never conflict again.
let private rebound (ops : List<PT.PackageOp>) : List<PT.ItemLocation> =
  ops
  |> List.collect PT.packageOpBindingEffects
  |> List.choose (fun op ->
    match op with
    | PT.PackageOp.SetName(loc, _, _)
    | PT.PackageOp.Unbind(PT.ItemAt loc, _)
    | PT.PackageOp.Decision(_, loc, _, PT.DecisionKind.Override _) -> Some loc
    | _ -> None)
  |> List.distinct

/// Record, for each name <param ops> touches on <param branch>, what the branch's parent held there
/// ('' when nothing), once: the first touch is the fork point a later merge compares against.
let private recordNameBases
  (store : Store)
  (ctx : Ctx)
  (branch : PT.BranchId)
  (ops : List<PT.PackageOp>)
  : unit =
  for loc in rebound ops do
    exec
      ctx
      (Layers.view "$" Layers.locations
       + " INSERT OR IGNORE INTO branch_name_bases (branch_id, owner, modules, name, base_hash)
           SELECT $vb, $owner, $modules, $name,
             COALESCE((SELECT item_hash FROM visible
                       WHERE owner = $owner AND modules = $modules AND name = $name), '')")
      (fun cmd ->
        pLoc cmd loc
        Layers.bind store cmd branch false)


// ------------------------------------------------------------------
// Authoring
// ------------------------------------------------------------------

/// Store <param ops> on <param branch>, on the caller's connection and inside its transaction, and
/// fold the ones that are new. Returns them. An op the branch already holds is skipped, except for
/// the names its body reached its callees through in THIS parse, which are recorded.
let storeAndFoldOn
  (store : Store)
  (ctx : Ctx)
  (branch : PT.BranchId)
  (source : string)
  (tsFor : System.Guid -> string)
  (commitFor : System.Guid -> Option<string>)
  (ops : List<PT.PackageOp>)
  : List<PT.PackageOp> =
  let inserted = ResizeArray<PT.PackageOp>()
  let ignored = ResizeArray<PT.PackageOp>()
  if not (List.isEmpty ops) then
    exec ctx AppliedOps.holdPending ignore<SqliteCommand>
  for op in ops do
    let opId = computeOpHash op
    let n =
      execRows
        ctx
        "INSERT OR IGNORE INTO package_ops
           (id, branch_id, authored_on, op_blob, op_kind, origin_ts, commit_hash, source)
         VALUES ($id, $branch, $branch, $blob, $kind, $ts, $commit, $source)"
        (fun cmd ->
          pUuid cmd "$id" opId
          p cmd "$branch" (string branch)
          p cmd "$blob" (BS.PT.PackageOp.serialize opId op)
          p cmd "$kind" (BS.PT.PackageOp.kind op)
          p cmd "$ts" (tsFor opId)
          pOpt cmd "$commit" (commitFor opId)
          p cmd "$source" source)
    if n > 0 then inserted.Add op else ignored.Add op

  if not branch.IsMain then recordNameBases store ctx branch (List.ofSeq inserted)

  Telemetry.time "author.fold" [] (fun () ->
    PackageOpPlayback.applyOpsOnConnection
      store
      ctx.conn
      branch
      (List.ofSeq inserted))
  if inserted.Count > 0 then exec ctx AppliedOps.coverAll ignore<SqliteCommand>
  PackageOpPlayback.recordDependenciesOnConnection ctx.conn (List.ofSeq ignored)
  List.ofSeq inserted

/// Run <param f> in one transaction on a connection of its own.
let inTransaction (store : Store) (f : Ctx -> 'a) : 'a =
  WriteGate.hold store (fun () ->
    use conn = LibDB.Sqlite.connect store
    do
      use pragma = conn.CreateCommand()
      pragma.CommandText <- "PRAGMA busy_timeout=5000;"
      Telemetry.count "sql.init"
      pragma.ExecuteNonQuery() |> ignore<int>
    use tx = new LibDB.Sqlite.Transaction(conn)
    let ctx = newCtx conn
    try
      let r = f ctx
      tx.Commit()
      Caching.invalidateAll store
      r
    finally
      disposeCtx ctx)

/// When callers share a body, a rewrite only sees the names in the stored copy.
/// Keep the other names that still refer to the same callees. Each entry in
/// <param edited> gives the source location, kind, old hash and new hash.
let private carryDependencyNames
  (store : Store)
  (ctx : Ctx)
  (edited : List<PT.ItemLocation * PT.ItemKind * Hash * Hash>)
  (repoints : List<PT.PropagateRepoint>)
  : unit =
  let moved =
    edited
    @ (repoints
       |> List.map (fun r ->
         (r.location, r.toRef.kind, r.fromRef.hash, r.toRef.hash)))
  let byLocation =
    moved
    |> List.fold
      (fun m (loc : PT.ItemLocation, kind : PT.ItemKind, _, Hash toHash) ->
        Map.add
          (kind.toString (), loc.owner, String.concat "." loc.modules, loc.name)
          toHash
          m)
      Map.empty
  let byHash =
    moved |> List.fold (fun m (_, _, Hash f, Hash t) -> Map.add f t m) Map.empty
  // A callee recorded without a name moves by hash, through every step: the edit, then the
  // re-hash of a cycle it is in.
  let rec latest (steps : int) (h : string) =
    match Map.tryFind h byHash with
    | Some next when next <> h && steps < List.length moved ->
      latest (steps + 1) next
    | _ -> h
  let hashes =
    repoints
    |> List.collect (fun r -> [ r.fromRef.hash; r.toRef.hash ])
    |> List.distinct
    |> List.map (fun (Hash hash) -> [ hash ])
  let query sql : Sql.SqlProps =
    { store = store
      props = Fumble.Sql.existingConnection ctx.conn |> Fumble.Sql.query sql }
  let dependencies =
    query
      "SELECT d.item_hash, d.depends_on_hash, d.depends_on_item_type, d.depends_on_owner,
              d.depends_on_modules, d.depends_on_name
       FROM json_each(@hashes) j JOIN package_dependencies d
         ON d.item_hash = json_extract(j.value, '$[0]')"
    |> Sql.parameters [ "hashes", Sql.string (jsonRows hashes) ]
    |> Sql.executeRows (fun read ->
      ({ itemHash = read.string "item_hash"
         hash = read.string "depends_on_hash"
         kind = read.string "depends_on_item_type"
         owner = read.string "depends_on_owner"
         modules = read.string "depends_on_modules"
         name = read.string "depends_on_name" }
      : PackageOpPlayback.DependencyRow))
  let previousOf = dependencies |> List.groupBy (fun r -> r.itemHash)
  let target (r : PackageOpPlayback.DependencyRow) = r.itemHash, r.kind, r.hash
  let name (r : PackageOpPlayback.DependencyRow) =
    r.itemHash, r.kind, r.owner, r.modules, r.name
  let targets = dependencies |> List.map target |> Set.ofList
  let names = dependencies |> List.map name |> Set.ofList
  let rows =
    repoints
    |> List.collect (fun r ->
      let (Hash fromHash) = r.fromRef.hash
      let (Hash toHash) = r.toRef.hash
      Map.tryFind fromHash previousOf
      |> Option.defaultValue []
      |> List.map (fun (row : PackageOpPlayback.DependencyRow) ->
        let callee =
          match
            Map.tryFind (row.kind, row.owner, row.modules, row.name) byLocation
          with
          | Some h -> h
          | None when row.owner = "" -> latest 0 row.hash
          | None -> row.hash
        { row with itemHash = toHash; hash = callee }))
    // Two callers can share a body until one of their callees changes.
    // Keep aliases only for versions the new body still uses, and never
    // overwrite a name the new body already resolved.
    |> List.filter (fun row ->
      Set.contains (target row) targets
      && (row.owner = "" || not (Set.contains (name row) names)))
  if not (List.isEmpty rows) then
    PackageOpPlayback.writeDependencies ctx.conn rows

/// Store <param ops> on <param branch>'s draft exactly as given, each stamped by <param tsFor>, and
/// fold them, in one transaction. No restating: for a caller replaying ops that already have their
/// identities and stamps. Returns how many were newly stored.
let authorWith
  (store : Store)
  (branch : PT.BranchId)
  (source : string)
  (tsFor : System.Guid -> string)
  (ops : List<PT.PackageOp>)
  : int64 =
  inTransaction store (fun ctx ->
    let inserted = storeAndFoldOn store ctx branch source tsFor (fun _ -> None) ops
    int64 (List.length inserted))

/// Author and fold a batch inside the caller's transaction.
let private authorIn
  (store : Store)
  (ctx : Ctx)
  (branch : PT.BranchId)
  (source : string)
  (ops : List<PT.PackageOp>)
  : int64 =
  let ops = restateOrDrop store ctx branch ops
  // Stamps in list order, so sequential edits within one millisecond keep their order.
  let stamps =
    ops |> List.map (fun op -> computeOpHash op, nextOriginTs ()) |> Map.ofList
  let inserted =
    storeAndFoldOn
      store
      ctx
      branch
      source
      (fun id -> Map.tryFind id stamps |> Option.defaultWith nextOriginTs)
      (fun _ -> None)
      ops
  int64 (List.length inserted)


/// The repoints and their reference names must land in the same transaction
/// that checked the preview. Each repoint includes the body for its new binding.
let authorPropagation
  (store : Store)
  (ctx : Ctx)
  (branch : PT.BranchId)
  (edited : List<PT.ItemLocation * PT.ItemKind * Hash * Hash>)
  (moved : List<PT.PropagateRepoint>)
  (ops : List<PT.PackageOp>)
  : unit =
  match ReferenceNamesContent.validate store ops with
  | Some reason -> Exception.raiseInternal reason []
  | None ->
    authorIn store ctx branch "propagation" ops |> ignore<int64>
    carryDependencyNames store ctx edited moved
    // A replayed op can leave a previous decision in place. Reassert the
    // binding while we still hold the write lock.
    for r in moved do
      let loc = r.location
      let (Hash hash) = r.toRef.hash
      if boundIn store ctx branch loc <> hash then
        let mods = String.concat "." loc.modules
        let now = System.DateTime.UtcNow.ToString("o")
        let id = $"rebind:{loc.owner}.{mods}.{loc.name}:{hash}:{now}"
        let decision =
          PT.PackageOp.Decision(
            id,
            loc,
            "restore version",
            PT.DecisionKind.Override r.toRef
          )
        authorIn store ctx branch "resolution" [ decision ] |> ignore<int64>


/// Author <param ops> onto <param branch>'s draft, stamped fresh, and fold them. Returns how many
/// were newly stored: an op the branch already holds counts 0. Saved reference names that do not
/// describe their declaration are refused here, whoever wrote them.
let authorOn
  (store : Store)
  (branch : PT.BranchId)
  (source : string)
  (ops : List<PT.PackageOp>)
  : int64 =
  if List.isEmpty ops then
    0L
  else
    match ReferenceNamesContent.validate store ops with
    | Some reason -> Exception.raiseInternal reason []
    | None -> inTransaction store (fun ctx -> authorIn store ctx branch source ops)


let reservedOwnerViolation = OpValidation.reservedOwnerViolation

/// Detect a parser placeholder instead of a real content hash. Placeholders
/// are empty or contain the package location; real hashes contain only hex
/// digits and are produced during stabilization.
let private isPlaceholderHash (PT.Hash hash : PT.Hash) : bool =
  hash = "" || hash |> Seq.exists (fun c -> not (System.Uri.IsHexDigit c))

/// A rejection reason when a package operation still has a placeholder hash.
/// `None` means all hashes are content hashes.
let placeholderHashViolation (ops : List<PT.PackageOp>) : Option<string> =
  let hashesOf (op : PT.PackageOp) : List<PT.Hash> =
    match op with
    | PT.PackageOp.AddType t -> [ t.hash ]
    | PT.PackageOp.AddValue v -> [ v.hash ]
    | PT.PackageOp.AddFn f -> [ f.hash ]
    | PT.PackageOp.AddTrait t -> [ t.hash ]
    | PT.PackageOp.AddTraitImpl i -> [ i.hash ]
    | PT.PackageOp.AddTest test -> [ test.hash ]
    | PT.PackageOp.AddSecret s -> [ s.hash ]
    | PT.PackageOp.SetName(_, target, _)
    | PT.PackageOp.Rename(_, _, target, _, _) -> [ target.hash ]
    | _ -> []
  ops
  |> List.collect hashesOf
  |> List.tryFind isPlaceholderHash
  |> Option.map (fun (PT.Hash h) ->
    $"cannot store package ops with the placeholder hash \"{h}\"; stabilize them first (WrittenTypesToProgramTypes.stabilizePackageOps)")

/// A rejection reason when an op binds a name to content that neither <param ops> declares nor the
/// store holds: the name would resolve and find nothing. `None` means every binding has its body.
let missingContentViolation
  (store : Store)
  (ops : List<PT.PackageOp>)
  : Option<string> =
  let declared = ops |> List.choose PT.declaredReference |> Set.ofList
  let stored (target : PT.Reference) =
    let table =
      match target.kind with
      | PT.ItemKind.Fn -> "package_functions"
      | PT.ItemKind.Type -> "package_types"
      | PT.ItemKind.Value -> "package_values"
      | PT.ItemKind.Trait -> "package_traits"
      | PT.ItemKind.TraitImpl -> "package_trait_impls"
      | PT.ItemKind.Test -> "package_tests"
      | PT.ItemKind.Secret -> "package_secrets"
    let (Hash h) = target.hash
    Sql.query store $"SELECT 1 FROM {table} WHERE hash = @hash"
    |> Sql.parameters [ "hash", Sql.string h ]
    |> Sql.executeExists
  ops
  |> List.collect PT.packageOpBindingEffects
  |> List.choose (fun effect ->
    match effect with
    | PT.PackageOp.SetName(_, target, _)
    | PT.PackageOp.Decision(_, _, _, PT.DecisionKind.Override target) -> Some target
    | _ -> None)
  |> List.distinct
  |> List.tryFind (fun target -> not (Set.contains target declared || stored target))
  |> Option.map (fun target ->
    let (Hash h) = target.hash
    $"cannot bind a name to {target.kind.toString ()} {h}: no such content is stored")

let insertAndApplyOps (store : Store) (ops : List<PT.PackageOp>) : int64 =
  authorOn store PT.BranchId.Main "op" ops

let private insertCheckedOps
  (store : Store)
  (reservedOwnersAllowed : bool)
  (branch : PT.BranchId)
  (ops : List<PT.PackageOp>)
  : Result<int64, string> =
  // Reserved names on every branch: bundled code changes only by propagation, which does not come
  // through here, and by `insertBundledOps`. Placeholder hashes are main's question; a branch
  // repairs them before a merge.
  let reserved = if reservedOwnersAllowed then None else reservedOwnerViolation ops
  let violation =
    (if branch.IsMain then
       Option.orElse (placeholderHashViolation ops) reserved
     else
       reserved)
    |> Option.orElseWith (fun () -> missingContentViolation store ops)
  match violation with
  | Some reason -> Error reason
  | None ->
    match ReferenceNamesContent.validate store ops with
    | Some reason -> Error reason
    | None ->
      let count = authorOn store branch "op" ops
      Ok count

/// Safely insert package operations submitted by RUNNING Dark code. On main, rejects protected
/// `Darklang` bindings and unstabilized hashes before insertion; trusted seeding does not come through
/// here.
let insertUntrustedOps
  (store : Store)
  (branch : PT.BranchId)
  (ops : List<PT.PackageOp>)
  =
  insertCheckedOps store false branch ops

/// `insertUntrustedOps` that lets `Darklang` names change, for `LocalExec apply-package-edits`
/// alone: the dev build landing edits to `packages/`, the source a reload loads them from. No
/// `dark` process can reach it.
let insertBundledOps
  (store : Store)
  (branch : PT.BranchId)
  (ops : List<PT.PackageOp>)
  =
  insertCheckedOps store true branch ops


/// <param ops>, with each `Add*` of <param ops0> that they leave out but still bind put back just
/// before its first binding. Without it the log loses a body a name still points at: an alias whose
/// `SetName` shares another declaration's `AddFn` keeps its hash when that declaration is refreshed,
/// and a re-fold of the log would then bind the alias to nothing.
let private keepBoundContent
  (ops0 : List<PT.PackageOp>)
  (ops : List<PT.PackageOp>)
  : List<PT.PackageOp> =
  let added = ops |> List.choose PT.declaredReference |> Set.ofList
  let dropped =
    ops0
    |> List.choose (fun op ->
      PT.declaredReference op
      |> Option.filter (fun target -> not (Set.contains target added))
      |> Option.map (fun target -> target, op))
    |> Map.ofList
  let bound (op : PT.PackageOp) =
    PT.packageOpBindingEffects op
    |> List.choose (fun effect ->
      match effect with
      | PT.PackageOp.SetName(_, target, _)
      | PT.PackageOp.Decision(_, _, _, PT.DecisionKind.Override target) ->
        Some target
      | _ -> None)
  ops
  |> List.mapFold
    (fun dropped op ->
      let needed = bound op |> List.distinct
      let restored =
        needed |> List.choose (fun target -> Map.tryFind target dropped)
      restored @ [ op ],
      List.fold (fun dropped target -> Map.remove target dropped) dropped needed)
    dropped
  |> fst
  |> List.concat

/// Replace the ops <param ops0> of main's draft with <param ops>, but only if the draft still holds
/// exactly the rows `draftAsRead` lists, checked under the write lock. A caller that read the draft, worked on it, and then deleted
/// it would otherwise delete whatever another author added in between. `None` means the draft moved
/// and nothing was written; read it again.
let rewriteDraftIfUnchanged
  (store : Store)
  (draftAsRead : List<System.Guid>)
  (ops0 : List<PT.PackageOp>)
  (tsFor : System.Guid -> string)
  (ops : List<PT.PackageOp>)
  : Option<int64> =
  inTransaction store (fun ctx ->
    let current =
      texts
        ctx
        $"SELECT id, '' FROM package_ops WHERE {mainDraftWhere} ORDER BY rowid"
        (fun _ -> ())
    if (current |> List.map (fst >> System.Guid.Parse)) <> draftAsRead then
      None
    else
      // only from the first op that changes: the ones before it would go back as they were,
      // and every op rewritten is time under the write lock
      let ops = keepBoundContent ops0 ops
      let unchanged =
        Seq.zip ops0 ops
        |> Seq.takeWhile (fun (before, after) ->
          computeOpHash before = computeOpHash after)
        |> Seq.length
      // Only what was read as an op: an op this build cannot decode is spared, not skipped, so a
      // build that can read it still will.
      let replaced =
        ops0
        |> List.skip unchanged
        |> List.map (computeOpHash >> string)
        |> jsonStrings
      let bindIds (cmd : SqliteCommand) = p cmd "$ids" replaced
      Layers.dropRowsOf
        ctx
        PT.BranchId.Main
        "op_id IN (SELECT value FROM json_each($ids))"
        bindIds
      exec
        ctx
        $"DELETE FROM package_ops WHERE {mainDraftWhere}
            AND id IN (SELECT value FROM json_each($ids))"
        bindIds
      let inserted =
        ops
        |> List.skip unchanged
        |> storeAndFoldOn store ctx PT.BranchId.Main "op" tsFor (fun _ -> None)
      Some(int64 (List.length inserted)))


/// Commit every currently-uncommitted MAIN op into one commit. The package RELOAD path uses this:
/// the `.dark` files on disk are the shipped baseline, not your uncommitted draft, so leaving them
/// uncommitted would open every `dark status` on "5,000 items changed".
///
/// The hash is derived from what it commits (message + count + newest stamp), so two instances that
/// reload the same packages compute the same id rather than inventing divergent ones.
///
/// DEV CAVEAT: a reload sweeps a genuine un-committed local draft into the baseline commit too.
/// That's tolerable only because reload is a dev-loop tool.
let commitAllAsBaseline (store : Store) (message : string) : string =
  inTransaction store (fun ctx ->
    let count =
      scalarInt
        ctx
        $"SELECT COUNT(*) FROM package_ops WHERE {mainDraftWhere}"
        (fun _ -> ())
    let latest =
      textOption
        ctx
        $"SELECT MAX(origin_ts) FROM package_ops WHERE {mainDraftWhere}"
        (fun _ -> ())

    if count = 0L then
      ""
    else
      let material = $"""{message}|{count}|{Option.defaultValue "" latest}"""
      let hash =
        material
        |> System.Text.Encoding.UTF8.GetBytes
        |> System.Security.Cryptography.SHA256.HashData
        |> System.Convert.ToHexString
        |> fun h -> h.Substring(0, 16).ToLowerInvariant()

      exec ctx "INSERT OR REPLACE INTO commits (hash, branch_id, message, origin_ts)
         VALUES ($hash, $branch, $message, $ts)" (fun cmd ->
        p cmd "$branch" (string PT.BranchId.Main)
        p cmd "$hash" hash
        p cmd "$message" message
        p cmd "$ts" (nextOriginTs ()))
      exec
        ctx
        $"UPDATE package_ops SET commit_hash = $hash WHERE {mainDraftWhere}"
        (fun cmd -> p cmd "$hash" hash)
      Layers.commitRowsOf
        ctx
        PT.BranchId.Main
        "op_id IN (SELECT id FROM package_ops WHERE branch_id = $branch AND commit_hash = $hash)"
        (fun cmd -> p cmd "$hash" hash)
      hash)
