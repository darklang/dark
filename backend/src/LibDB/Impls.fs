/// The store's half of trait dispatch: every impl of a trait, straight off the
/// `package_trait_impls` index (`trait_hash` is a column). The RT conversion drops the
/// ones whose name no longer binds them on the branch being asked.
///
/// Cached per trait and dropped with every other cache when ops fold, so a freshly
/// authored `impl` is dispatchable on its next call.
module LibDB.Impls

open System.Threading.Tasks

open Prelude
open LibExecution.ProgramTypes
open Fumble
open LibDB.Sqlite

module PT = LibExecution.ProgramTypes
module BS = LibSerialization.Binary.Serialization


let private readImpl (read : RowReader) : PT.TraitImpl.TraitImpl =
  let hash = Hash(read.string "hash")
  BS.PT.TraitImpl.deserialize hash (read.bytes "pt_def")

let private implsFor
  (store : Store)
  (traitHash : Hash)
  : List<PT.TraitImpl.TraitImpl> =
  let (Hash h) = traitHash
  // Each impl's definition in the same read as its hash, rather than one query per impl.
  Sql.query
    store
    "SELECT hash, pt_def FROM package_trait_impls WHERE trait_hash = @h"
  |> Sql.parameters [ "h", Sql.string h ]
  |> Sql.executeRows readImpl

/// Impls with a method of this name, for receiver calls. The method names are inside
/// the serialized item, so this reads every impl once; small today, and cached.
let private implsWithMethodNamed
  (store : Store)
  (methodName : string)
  : List<PT.TraitImpl.TraitImpl> =
  // In hash order, the order the hash-only read had from the primary key.
  let impls =
    Sql.query store "SELECT hash, pt_def FROM package_trait_impls ORDER BY hash"
    |> Sql.executeRows readImpl
  impls
  |> List.filter (fun i -> i.methods |> List.exists (fun (m, _) -> m = methodName))

/// `impls` for the stored package manager. The cache holds the whole answer per
/// trait; `Caching.invalidateAll` empties it when the store changes.
let private implsCached = Caching.perStore (fun store h -> implsFor store h |> Some)

let impls (store : Store) (traitHash : Hash) : List<PT.TraitImpl.TraitImpl> =
  match implsCached store traitHash with
  | Some items -> items
  | None -> []

let private implsWithMethodCached =
  Caching.perStore (fun store m -> implsWithMethodNamed store m |> Some)

let implsWithMethod
  (store : Store)
  (methodName : string)
  : List<PT.TraitImpl.TraitImpl> =
  match implsWithMethodCached store methodName with
  | Some items -> items
  | None -> []
