/// Resolve references in main's draft when their declarations become available,
/// then update the affected hashes and saved reference names.
/// Keep older versions needed by renames, reference snapshots, or undo.
///
/// Only main's uncommitted operations are read here. Other branches' drafts and
/// committed operations stay unchanged.
module LibDB.WipRefresh

open System.Threading.Tasks

open Prelude

module PT = LibExecution.ProgramTypes
module HS = LibDB.HashStabilization
module DR = LibDB.DeferredResolver
module BS = LibSerialization.Binary.Serialization
module ItemLocation = LibDB.ItemLocation


/// Resolve missing references using each declaration's owner and module.
/// The steps run through `List.map`, which is iterative, so a large draft doesn't
/// build up nested tasks.
let private reResolveAllItems
  (store : Store)
  (pm : PT.PackageManager)
  (ops : List<PT.PackageOp>)
  : List<PT.PackageOp> =
  let referenceNames = ReferenceNames.load store PT.BranchId.Main
  let referenceNames =
    ops
    // For a -> b -> c, copy reference names back from c to b, then b to a.
    // That gives the original declaration the names used after both renames.
    |> List.rev
    |> List.fold
      (fun state op ->
        match op with
        | PT.PackageOp.Rename(oldLocation, newLocation, target, _, _) ->
          match Map.tryFind (newLocation, target) state with
          | Some names -> Map.add (oldLocation, target) names state
          | None -> state
        | _ -> state)
      referenceNames
  // The declaration of an Add+SetName pair, re-resolved where it is bound; None for anything else.
  let reResolve
    (declaration : PT.PackageOp)
    (binding : PT.PackageOp)
    : Option<unit -> PT.PackageOp> =
    match declaration, binding with
    | PT.PackageOp.AddType t, PT.PackageOp.SetName(loc, PT.PackageType _, _) ->
      Some(fun () ->
        ReferenceNames.patchType referenceNames loc t
        |> DR.reResolveType pm loc.owner loc.modules
        |> PT.PackageOp.AddType)
    | PT.PackageOp.AddFn f, PT.PackageOp.SetName(loc, PT.PackageFn _, _) ->
      Some(fun () ->
        ReferenceNames.patchFn referenceNames loc f
        |> DR.reResolveFn pm loc.owner loc.modules
        |> PT.PackageOp.AddFn)
    | PT.PackageOp.AddValue v, PT.PackageOp.SetName(loc, PT.PackageValue _, _) ->
      Some(fun () ->
        ReferenceNames.patchValue referenceNames loc v
        |> DR.reResolveValue pm loc.owner loc.modules
        |> PT.PackageOp.AddValue)
    | PT.PackageOp.AddTrait t, PT.PackageOp.SetName(loc, PT.PackageTrait _, _) ->
      Some(fun () ->
        ReferenceNames.patchTrait referenceNames loc t
        |> DR.reResolveTrait pm loc.owner loc.modules
        |> PT.PackageOp.AddTrait)
    | PT.PackageOp.AddTraitImpl impl,
      PT.PackageOp.SetName(loc, PT.PackageTraitImpl _, _) ->
      Some(fun () ->
        ReferenceNames.patchImpl referenceNames loc impl
        |> DR.reResolveImpl pm loc.owner loc.modules loc.name
        |> PT.PackageOp.AddTraitImpl)
    | PT.PackageOp.AddTest test, PT.PackageOp.SetName(loc, PT.PackageTest _, _) ->
      Some(fun () ->
        ReferenceNames.patchTest referenceNames loc test
        |> DR.reResolveTest pm loc.owner loc.modules
        |> PT.PackageOp.AddTest)
    | _ -> None

  // One step per Add+SetName pair or other op, in order; each yields the ops it is rewritten to.
  let rec steps (acc : List<unit -> List<PT.PackageOp>>) ops =
    match ops with
    | [] -> List.rev acc
    | op :: rest ->
      let paired =
        match rest with
        | binding :: afterPair ->
          reResolve op binding
          |> Option.map (fun declaration -> (binding, declaration, afterPair))
        | [] -> None
      match paired with
      | Some(binding, declaration, afterPair) ->
        let step () = declaration () |> (fun d -> [ d; binding ])
        steps (step :: acc) afterPair
      | None -> steps ((fun () -> [ op ]) :: acc) rest

  let rewritten = steps [] ops |> List.map (fun step -> step ())
  List.concat rewritten


/// A draft op as read. A declaration (`Add*`) says its kind in its row, and is decoded only when
/// asked for: the ones later edits replaced are most of a long draft and rarely needed.
type private DraftOp =
  { declares : Option<PT.ItemKind>; op : Lazy<Option<PT.PackageOp>> }

let private decoded (op : PT.PackageOp) : DraftOp =
  { declares = PT.declaredReference op |> Option.map _.kind
    op = Lazy<_>.CreateFromValue(Some op) }

let private ofRow
  (
    id : System.Guid,
    kind : string,
    blob : byte[]
  ) : Option<DraftOp> =
  if kind.StartsWith "add-" then
    Some
      { declares = Some(PT.ItemKind.fromString (kind.Substring 4))
        op = lazy (BS.PT.PackageOp.tryDeserialize id blob) }
  else
    BS.PT.PackageOp.tryDeserialize id blob |> Option.map decoded

/// A non-declaration's op; None for a declaration, which stays undecoded.
let private named (d : DraftOp) : Option<PT.PackageOp> =
  if Option.isSome d.declares then None else d.op.Value

/// Find each declaration's name after the renames that follow it.
let private currentDeclarationLocations (ops : List<DraftOp>) =
  let indexed = List.indexed ops
  let renames =
    indexed
    |> List.choose (fun (i, d) ->
      match named d with
      | Some(PT.PackageOp.Rename(oldLocation, newLocation, target, _, _)) ->
        Some(i, oldLocation, newLocation, target)
      | _ -> None)
  indexed
  |> List.pairwise
  |> List.choose (fun ((_, declaration), (i, binding)) ->
    let pair =
      match declaration.declares, named binding with
      | Some kind, Some(PT.PackageOp.SetName(location, target, _)) when
        target.kind = kind
        ->
        Some(location, target)
      | _ -> None
    pair
    |> Option.map (fun (location, target) ->
      let current =
        renames
        |> List.fold
          (fun current (j, oldLocation, newLocation, renamed) ->
            if j > i && current = oldLocation && target = renamed then
              newLocation
            else
              current)
          location
      i, current))
  |> Map.ofList

/// The indexes of the declarations later edits replaced, and of their bindings.
let private frozenIndexes (ops : List<DraftOp>) : Set<int> =
  let locations = currentDeclarationLocations ops
  let live =
    ops
    |> List.choose named
    |> List.collect PT.packageOpBindingEffects
    |> List.fold
      (fun bindings op ->
        match op with
        | PT.PackageOp.SetName(location, target, _)
        | PT.PackageOp.Decision(_, location, _, PT.DecisionKind.Override target) ->
          Map.add location target bindings
        | PT.PackageOp.Unbind(PT.ItemAt location, _) -> Map.remove location bindings
        | _ -> bindings)
      Map.empty
  let latest =
    List.indexed ops
    |> List.choose (fun (i, d) ->
      match named d, Map.tryFind i locations with
      | Some(PT.PackageOp.SetName(_, target, _)), Some location when
        Map.tryFind location live = Some target
        ->
        Some(location, i)
      | _ -> None)
    |> Map.ofList
  locations
  |> Map.toList
  |> List.collect (fun (i, location) ->
    if Map.tryFind location latest = Some i then [] else [ i - 1; i ])
  |> Set.ofList

/// The ops a refresh works on: all but the replaced declarations, which are left undecoded.
let private activeOps (ops : List<DraftOp>) : List<PT.PackageOp> =
  let frozen = frozenIndexes ops
  ops
  |> List.indexed
  |> List.filter (fun (i, _) -> not (Set.contains i frozen))
  |> List.choose (fun (_, d) -> d.op.Value)

/// Select the declaration each name currently binds, including restored versions.
/// Return a function that puts the refreshed declarations back into the original
/// operation list, keeping older versions unchanged.
let private refreshableOps (ops : List<PT.PackageOp>) =
  let indexed = List.indexed ops
  let frozen = frozenIndexes (List.map decoded ops)
  indexed
  |> List.filter (fun (i, _) -> not (Set.contains i frozen))
  |> List.map snd,
  fun (refreshed : List<PT.PackageOp>) ->
    let active = indexed |> List.filter (fun (i, _) -> not (Set.contains i frozen))
    let replacements =
      List.zip active refreshed
      |> List.map (fun ((i, _), replacement) -> i, replacement)
      |> Map.ofList
    indexed
    |> List.map (fun (i, op) -> Map.tryFind i replacements |> Option.defaultValue op)

/// Calculate hashes using the declarations' current names so recursive calls
/// still connect to the declarations they refer to after a rename.
/// Then put the original SetName locations back so the saved renames replay in order.
let private stabilizeAtCurrentNames ops =
  let indexed = List.indexed ops
  let locations = currentDeclarationLocations (List.map decoded ops)
  let forHashing =
    indexed
    |> List.map (fun (i, op) ->
      match op, Map.tryFind i locations with
      | PT.PackageOp.SetName(_, target, previous), Some location ->
        PT.PackageOp.SetName(location, target, previous)
      | _ -> op)
  HS.computeRealHashes forHashing
  |> List.map2
    (fun original refreshed ->
      match original, refreshed with
      | PT.PackageOp.SetName(location, _, _),
        PT.PackageOp.SetName(_, target, previous) ->
        PT.PackageOp.SetName(location, target, previous)
      | _ -> refreshed)
    ops

/// Update bindings and saved reference names to match the refreshed declarations.
/// Update undo's revision IDs too, since changing an operation changes its ID.
/// The caller keeps the original timestamps when saving these operations.
let private refreshSnapshots before after =
  let replacements =
    List.zip (List.pairwise before) (List.pairwise after)
    |> List.choose
      (fun ((oldDeclaration, oldBinding), (newDeclaration, newBinding)) ->
        match
          PT.tryDeclarationBinding (oldDeclaration, oldBinding),
          PT.tryDeclarationBinding (newDeclaration, newBinding)
        with
        | Some(location, oldTarget), Some(_, newTarget) when oldTarget <> newTarget ->
          Some(
            (location, oldTarget),
            (newTarget,
             ReferenceNamesContent.refreshNames oldDeclaration newDeclaration)
          )
        | _ -> None)
    |> Map.ofList
  // A declaration can move more than once before its forward references resolve.
  // Carry its refreshed version through each rename, so a -> b -> c updates c too.
  let replacements =
    after
    |> List.fold
      (fun replacements op ->
        match op with
        | PT.PackageOp.Rename(oldLocation, newLocation, target, _, _) ->
          match Map.tryFind (oldLocation, target) replacements with
          | Some replacement ->
            Map.add (newLocation, target) replacement replacements
          | None -> replacements
        | _ -> replacements)
      replacements
  let snapshot (snapshot : PT.ReferenceNamesSnapshot) =
    match Map.tryFind (snapshot.location, snapshot.target) replacements with
    | Some(target, refreshNames) ->
      { snapshot with target = target; names = refreshNames snapshot.names }
    | None -> snapshot
  let updated =
    after
    |> List.map (function
      | PT.PackageOp.SetName(location, target, previous) ->
        let target =
          Map.tryFind (location, target) replacements
          |> Option.map fst
          |> Option.defaultValue target
        PT.PackageOp.SetName(location, target, previous)
      | PT.PackageOp.Decision(id, location, reason, PT.DecisionKind.Override target) ->
        let target =
          Map.tryFind (location, target) replacements
          |> Option.map fst
          |> Option.defaultValue target
        PT.PackageOp.Decision(id, location, reason, PT.DecisionKind.Override target)
      | PT.PackageOp.Rename(oldLocation, newLocation, target, snapshots, stamp) ->
        let newTarget =
          Map.tryFind (oldLocation, target) replacements
          |> Option.map fst
          |> Option.defaultValue target
        let snapshots =
          snapshots
          |> List.map (fun original ->
            let updated = snapshot original
            if original.location = newLocation && original.target = target then
              match Map.tryFind (oldLocation, target) replacements with
              | Some(target, refreshNames) ->
                { updated with
                    target = target
                    names = refreshNames original.names }
              | None -> updated
            else
              updated)
        PT.PackageOp.Rename(oldLocation, newLocation, newTarget, snapshots, stamp)
      | PT.PackageOp.SetReferenceNames(location, target, names, restating) ->
        let updated =
          snapshot
            { location = location
              target = target
              names = names
              restating = restating }
        PT.PackageOp.SetReferenceNames(
          updated.location,
          updated.target,
          updated.names,
          updated.restating
        )
      | PT.PackageOp.Decision(id,
                              location,
                              reason,
                              PT.DecisionKind.Restore(revision, target, names)) ->
        let saved =
          snapshot
            { location = location; target = target; names = names; restating = None }
        PT.PackageOp.Decision(
          id,
          location,
          reason,
          PT.DecisionKind.Restore(revision, saved.target, saved.names)
        )
      | op -> op)
  let revisions =
    List.zip before updated
    |> List.map (fun (oldOp, newOp) ->
      Inserts.computeOpHash oldOp, Inserts.computeOpHash newOp)
    |> Map.ofList
  updated
  |> List.map (function
    | PT.PackageOp.Decision(id,
                            location,
                            reason,
                            PT.DecisionKind.Restore(revision, target, names)) ->
      let revision = Map.tryFind revision revisions |> Option.defaultValue revision
      PT.PackageOp.Decision(
        id,
        location,
        reason,
        PT.DecisionKind.Restore(revision, target, names)
      )
    | op -> op)


/// Read main's draft, resolve missing references, and update hashes and saved names.
/// Save the refreshed draft only if nobody has changed it since we read it.
/// Return the number of new hashes, or None if another edit means we need to retry.
let private refreshOnce
  (store : Store)
  (afterRead : unit -> unit)
  (retype : List<PT.PackageOp> -> List<PT.PackageOp>)
  (pm : PT.PackageManager)
  : Option<int64> =
  // Only the draft: committed ops never go through stabilization.
  let rows = Queries.getDraftRows store
  afterRead ()
  let draftIds = rows |> List.map (fun (id, _, _) -> id)
  let draft = List.choose ofRow rows

  if List.isEmpty draft then
    Some 0L
  // Resolved references stay pinned, so usually nothing changes: tell that from the live
  // declarations alone, before decoding the ones later edits replaced.
  else if
    (let active = activeOps draft
     (reResolveAllItems store) pm active = active)
  then
    Some 0L
  else
    let wipOps = draft |> List.choose (fun d -> d.op.Value)
    // Refresh live declarations, retaining inactive revisions for undo.
    let activeOps, restore = refreshableOps wipOps
    let reResolvedOps = reResolveAllItems store pm activeOps

    // A declaration whose names just resolved can now tell what its bare numbers are: `f(0)`,
    // saved before `f`, was an Int64 until `f` said otherwise.
    let unchanged =
      System.Collections.Generic.HashSet<PT.PackageOp>(
        activeOps,
        HashIdentity.Structural
      )
    let changedAt =
      reResolvedOps
      |> List.indexed
      |> List.filter (fun (_, op) -> not (unchanged.Contains op))
      |> List.map fst
    let reResolvedOps =
      if List.isEmpty changedAt then
        reResolvedOps
      else
        let retyped =
          retype (changedAt |> List.map (fun i -> List.item i reResolvedOps))
        let replacements = List.zip changedAt retyped |> Map.ofList
        reResolvedOps
        |> List.mapi (fun i op ->
          Map.tryFind i replacements |> Option.defaultValue op)

    // These declarations were hashed when saved. If resolving references changed
    // nothing, we can skip recalculating their hashes and rewriting the draft.
    if reResolvedOps = activeOps then
      Some 0L
    else

      // Recalculate hashes together so mutually recursive declarations stay connected.
      let stabilizedOps =
        stabilizeAtCurrentNames reResolvedOps |> restore |> refreshSnapshots wipOps

      // Compare the hashes referenced by SetName operations before and after refresh.
      let oldHashes = HS.extractAllHashes wipOps |> Set.ofList
      let newHashes = HS.extractAllHashes stabilizedOps |> Set.ofList

      // Check the operation count too, so removing older declarations counts as a change.
      // Use the binding hashes rather than temporary hashes on Add operations.
      if oldHashes = newHashes && List.length stabilizedOps = List.length wipOps then
        Some 0L
      else
        // Count the new hashes introduced by refresh.
        let changedCount = Set.difference newHashes oldHashes |> Set.count |> int64

        // Replace the draft in one transaction so a failure cannot leave it half-written.
        // Preserve timestamps even when an operation's ID changes, so earlier edits
        // keep their place in history. The operations remain uncommitted.
        // A write failure reaches the caller instead of reporting that nothing changed.
        let preserveTs = Queries.getWipOpOriginTs store
        let preserveTs =
          List.zip wipOps stabilizedOps
          |> List.fold
            (fun stamps (oldOp, newOp) ->
              match Map.tryFind (Inserts.computeOpHash oldOp) preserveTs with
              | Some ts -> Map.add (Inserts.computeOpHash newOp) ts stamps
              | None -> stamps)
            preserveTs
        // Resolving forward references can make two bodies identical.
        // Save their reference names before those bodies are combined.
        let referenceOps =
          ReferenceNames.captureForStorage store PT.BranchId.Main stabilizedOps
        let stabilizedOps = stabilizedOps @ referenceOps
        match
          (Inserts.rewriteDraftIfUnchanged store)
            draftIds
            wipOps
            (fun opId ->
              match Map.tryFind opId preserveTs with
              | Some ts -> ts
              | None -> Inserts.nextOriginTs ())
            stabilizedOps
        with
        | Some _ -> Some changedCount
        | None -> None

/// Run afterRead between reading and rewriting the draft, so tests can save
/// another edit at that point and check that refresh retries safely.
let refreshWith
  (store : Store)
  (afterRead : unit -> unit)
  (retype : List<PT.PackageOp> -> List<PT.PackageOp>)
  (pm : PT.PackageManager)
  : int64 =
  Telemetry.time "author.wipRefresh" [] (fun () ->
    // Retry if another edit changed the draft while we were refreshing it.
    // Stop after ten attempts rather than retrying indefinitely.
    // a retry holds the write turn from its read to its write, so only another process can move
    // the draft under it. with every parallel test saving into one draft, retries kept losing
    let rec attempt (attempts : int) : int64 =
      let once () = refreshOnce store afterRead retype pm
      match
        if attempts = 1 then once () else LibDB.Sqlite.WriteGate.hold store once
      with
      | Some n -> n
      | None when attempts < 10 -> attempt (attempts + 1)
      | None ->
        // The edit is already saved; refreshing the surrounding draft is what failed.
        // This message follows "Could not save <item>:", so explain that distinction.
        Exception.raiseInternal
          ("it is stored, but the draft kept changing while names across it were "
           + $"being re-resolved ({attempts} tries), usually another save or your own "
           + "editor, so references waiting on it may not be linked yet. Run the same "
           + "save again to finish.")
          []
    attempt 1)

/// <param retype> is the at-rest checker's save-time pass, for a declaration whose names resolved.
let refreshRetyping
  (store : Store)
  (retype : List<PT.PackageOp> -> List<PT.PackageOp>)
  (pm : PT.PackageManager)
  : int64 =
  refreshWith store (fun () -> ()) retype pm

let refresh (store : Store) (pm : PT.PackageManager) : int64 =
  refreshRetyping store (fun ops -> ops) pm
