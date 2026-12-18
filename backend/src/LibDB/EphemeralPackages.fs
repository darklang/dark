/// Declarations that exist in this process but were never written to the store:
/// the types, values and fns a CLI script declares for itself.
///
/// A runtime error carries content hashes, and it is rendered well after the
/// executor that raised it is gone. The pretty-printer turns a hash back into a
/// name by asking the package manager which locations that hash is bound to, so
/// a declaration the store has never seen renders as a 64-character hash, and a
/// message about the wrong function reads as an ordinary type mismatch.
///
/// Registering the declarations here puts them in reach of that lookup without
/// threading a second package manager through every pretty-printer entry point.
///
/// Registrations accumulate rather than replace, so an error can still name a
/// declaration from an enclosing script after a nested one has run. Growth is
/// bounded by content addressing: a hash is registered once however many times
/// its declaration is parsed, and a REPL session's worth of declarations is
/// small. Two names for one hash mean two names for one declaration, which is
/// the situation `pickLocation` already exists to resolve.
module LibDB.EphemeralPackages

open Prelude

module PT = LibExecution.ProgramTypes

/// Hash to every location it is known by.
type private Registry =
  { types : Map<PT.Hash, List<PT.ItemLocation>>
    values : Map<PT.Hash, List<PT.ItemLocation>>
    fns : Map<PT.Hash, List<PT.ItemLocation>>
    traits : Map<PT.Hash, List<PT.ItemLocation>>
    impls : Map<PT.Hash, List<PT.ItemLocation>> }

let private empty =
  { types = Map.empty
    values = Map.empty
    fns = Map.empty
    traits = Map.empty
    impls = Map.empty }

let private registries = Store.Slot(fun _ -> ref empty)

let private add
  (entries : List<PT.Hash * PT.ItemLocation>)
  (m : Map<PT.Hash, List<PT.ItemLocation>>)
  : Map<PT.Hash, List<PT.ItemLocation>> =
  entries
  |> List.fold
    (fun acc (hash, loc) ->
      let existing = Map.tryFind hash acc |> Option.defaultValue []
      if List.contains loc existing then
        acc
      else
        Map.add hash (existing @ [ loc ]) acc)
    m

/// Make these declarations nameable by hash in <param store> for the rest of the process.
///
/// Locked because this is a read-modify-write: two lowerings racing would
/// silently lose one of them. Reads stay lock-free, each seeing whichever
/// immutable snapshot is current.
let register
  (store : Store)
  (types : List<PT.Hash * PT.ItemLocation>)
  (values : List<PT.Hash * PT.ItemLocation>)
  (fns : List<PT.Hash * PT.ItemLocation>)
  (traits : List<PT.Hash * PT.ItemLocation>)
  (impls : List<PT.Hash * PT.ItemLocation>)
  : unit =
  let registry = registries.Get store
  lock registry (fun () ->
    registry.Value <-
      { types = add types registry.Value.types
        values = add values registry.Value.values
        fns = add fns registry.Value.fns
        traits = add traits registry.Value.traits
        impls = add impls registry.Value.impls })

/// Reverse lookups only. Resolution reads the store directly, and adding a layer
/// to `findType`/`getType` would put this on the parser's hot path for the sake
/// of an error message.
let typeLocations (store : Store) (hash : PT.Hash) : List<PT.ItemLocation> =
  Map.tryFind hash (registries.Get store).Value.types |> Option.defaultValue []

let valueLocations (store : Store) (hash : PT.Hash) : List<PT.ItemLocation> =
  Map.tryFind hash (registries.Get store).Value.values |> Option.defaultValue []

let fnLocations (store : Store) (hash : PT.Hash) : List<PT.ItemLocation> =
  Map.tryFind hash (registries.Get store).Value.fns |> Option.defaultValue []

let traitLocations (store : Store) (hash : PT.Hash) : List<PT.ItemLocation> =
  Map.tryFind hash (registries.Get store).Value.traits |> Option.defaultValue []

let implLocations (store : Store) (hash : PT.Hash) : List<PT.ItemLocation> =
  Map.tryFind hash (registries.Get store).Value.impls |> Option.defaultValue []
