/// Where the kernel and the store disagree. Either kind is a call that raises at run time: a ref
/// the F# runtime resolves by name that no live item binds, or a builtin some store body calls
/// that the kernel doesn't register.
module LibDB.KernelStore

open Prelude
open Fumble
open LibDB.Sqlite

module PT = LibExecution.ProgramTypes
module CallGraph = LibExecution.CallGraph
module PM = LibDB.PackageManager

/// Every live item: hash, owner, modules, name, item type.
let rows (store : Store) : List<string * string * string * string * string> =
  Sql.query
    store
    "SELECT item_hash, owner, modules, name, item_type FROM locations
     WHERE live = 1 AND item_hash <> '' AND item_type <> 'module'"
  |> Sql.executeRows (fun read ->
    (read.string "item_hash",
     read.string "owner",
     read.string "modules",
     read.string "name",
     read.string "item_type"))

let label (o : string) (m : string) (n : string) =
  if m = "" then $"{o}.{n}" else $"{o}.{m}.{n}"

/// One entry per fn or value row: its analysis and the values it names, or `None` when its body
/// could not be loaded. Values as well as fns, since a `val` body can name a builtin no fn names.
let bodies
  (store : Store)
  (rows : List<string * string * string * string * string>)
  : List<string * Option<CallGraph.Analysis * Set<string>>> =
  rows
  |> List.choose (fun (h, _, _, _, t) ->
    match t with
    | "fn" ->
      match (PM.pt store).getFn (PT.Hash h) with
      | None -> Some(h, None)
      | Some fn ->
        Some(
          h,
          Some(
            CallGraph.analyzeFn Set.empty fn,
            CallGraph.valueRefs fn.body |> Set.map (fun (PT.Hash v) -> v)
          )
        )
    | "value" ->
      match (PM.pt store).getValue (PT.Hash h) with
      | None -> Some(h, None)
      | Some v ->
        Some(
          h,
          Some(
            CallGraph.analyze Set.empty Set.empty v.body,
            CallGraph.valueRefs v.body |> Set.map (fun (PT.Hash x) -> x)
          )
        )
    | _ -> None)

/// The builtins each loaded body names, as `name_vN`.
let builtinsOf
  (loaded : List<string * (CallGraph.Analysis * Set<string>)>)
  : Map<string, Set<string>> =
  loaded
  |> List.map (fun (h, (a, _)) ->
    (h,
     a.names
     |> List.choose (function
       | PT.FQFnName.Builtin b -> Some $"{b.name}_v{b.version}"
       | _ -> None)
     |> Set.ofList))
  |> Map.ofList

type Disagreements =
  {
    /// Kernel refs no live item binds: name, hash.
    unboundRefs : List<string * string>
    /// Builtins a store body calls that the kernel lacks: builtin, one caller.
    missingBuiltins : List<string * string>
  }

let disagreements
  (registered : Set<string>)
  (nameOf : Map<string, string>)
  (builtinsOf : Map<string, Set<string>>)
  : Disagreements =
  let unboundRefs =
    LibExecution.PackageRefs.named ()
    |> Map.toList
    |> List.filter (fun (_, h) -> not (Map.containsKey h nameOf))
  let callerOf (b : string) =
    builtinsOf
    |> Map.tryFindKey (fun _ bs -> Set.contains b bs)
    |> Option.bind (fun h -> Map.tryFind h nameOf)
    |> Option.defaultValue "?"
  let missingBuiltins =
    Set.difference (builtinsOf |> Map.values |> Set.unionMany) registered
    |> Set.toList
    |> List.map (fun b -> b, callerOf b)
  { unboundRefs = unboundRefs; missingBuiltins = missingBuiltins }

/// The whole check over the store, against the builtins `registered` names.
let check (store : Store) (registered : Set<string>) : Disagreements =
  let rows = rows store
  let nameOf = rows |> List.map (fun (h, o, m, n, _) -> h, label o m n) |> Map.ofList
  let loaded =
    bodies store rows
    |> List.choose (fun (h, b) -> b |> Option.map (fun b -> (h, b)))
  disagreements registered nameOf (builtinsOf loaded)

let report (d : Disagreements) : List<string> =
  [ yield $"kernel refs nothing in the store binds: {List.length d.unboundRefs}"
    for (n, h) in d.unboundRefs do
      yield $"  {n} ({h})"
    yield
      $"builtins the store's code calls that this kernel lacks: {List.length d.missingBuiltins}"
    for (b, caller) in d.missingBuiltins do
      yield $"  {b}, called by {caller}" ]
