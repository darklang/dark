module LibDB.Caching

open System.Collections.Concurrent
open System.Collections.Generic

open Prelude



/// What a store's caches share: every cache built by `withCache`, so they can all be dropped at
/// once, and how often that happened.
///
/// A cache here answers a question about the STORE, and the store changes underneath a
/// long-lived process (the REPL, the LSP, any daemon). Without a way to drop them, the
/// first answer a process gives for a name is the only answer it will ever give. A
/// one-shot `dark` invocation never notices, because it exits before the second question.
type private Caches =
  {
    clearActions : ConcurrentBag<unit -> unit>
    /// Bumped by every `invalidateAll`, so a memo held outside these caches (the
    /// interpreter's impl selections) can tell that the store moved under it. A cell because
    /// `Interlocked.Increment` needs a byref.
    generation : int ref
    /// What `storeVersion` read last; -1 before the first read.
    seenVersion : int64 ref
  }

let private caches =
  Store.Slot(fun _ ->
    { clearActions = ConcurrentBag(); generation = ref 0; seenVersion = ref -1L })

/// Sign a cache up to be dropped by `invalidateAll`. `withCache` does this for itself;
/// hand-rolled caches have to say so, or they go stale for the life of
/// the process.
let register (store : Store) (clear : unit -> unit) : unit =
  (caches.Get store).clearActions.Add clear

/// <param store>'s generation, as a reader: asked on every trait dispatch, so it finds the
/// store's caches once rather than per call.
let generationOf (store : Store) : unit -> int =
  let c = caches.Get store
  fun () -> System.Threading.Volatile.Read(&c.generation.contents)

/// Drop every cache of <param store>. Called whenever ops fold or `locations` is written directly.
///
/// Blunt on purpose. These caches all derive from the same tables, an author touches an
/// unpredictable set of names (propagation repoints things you didn't name), and re-reading
/// a row from SQLite is cheap next to answering with a stale version.
let invalidateAll (store : Store) : unit =
  let c = caches.Get store
  System.Threading.Interlocked.Increment(&c.generation.contents) |> ignore<int>
  for clear in c.clearActions do
    clear ()

/// The store's change counter (`Sqlite.DataVersion`). When it moved since the last read, another
/// process wrote, so every cache is dropped before the answer goes back. Our own writes drop them
/// as they fold.
let storeVersion (store : Store) : int64 =
  let now = Sqlite.DataVersion.current store
  let c = caches.Get store
  let before = System.Threading.Interlocked.Exchange(&c.seenVersion.contents, now)
  if before <> -1L && before <> now then invalidateAll store
  now

/// A lookup can finish after a save clears the cache and put an old answer back.
/// Check whether the cache was cleared while we were looking up the answer, and again
/// after adding it. We might remove a newer answer too, but it can be looked up again.
let private addIfStillCurrent
  (generation : unit -> int)
  (cache : ConcurrentDictionary<'key, 'value>)
  (generationAtStart : int)
  (key : 'key)
  (value : 'value)
  : unit =
  if generation () = generationAtStart then
    cache.TryAdd(key, value) |> ignore<bool>
    if generation () <> generationAtStart then
      cache.TryRemove(key) |> ignore<bool * 'value>

/// <param f> once for callers that miss <param key> at the same time: parallel workers ask for the
/// same items, and each of them reading the store made a run's statement count depend on timing.
let private once
  (inFlight : ConcurrentDictionary<'key, Lazy<'value>>)
  (f : 'key -> 'value)
  (key : 'key)
  (store : 'value -> unit)
  : 'value =
  let lookup = inFlight.GetOrAdd(key, (fun k -> lazy (f k)))
  try
    let result = lookup.Value
    store result
    result
  finally
    inFlight.TryRemove(KeyValuePair(key, lookup)) |> ignore<bool>

let withCache (store : Store) (f : 'key -> Option<'value>) =
  // Holds the `Some` wrapper rather than the value, so a hit hands back the same option object instead
  // of building a fresh one. `None` still isn't cached: a lookup that missed the store might succeed
  // later, and this cache has no way to hear about it.
  let cache = ConcurrentDictionary<'key, Option<'value>>()
  let inFlight = ConcurrentDictionary<'key, Lazy<Option<'value>>>()
  register store (fun () -> cache.Clear())
  let generation = generationOf store

  fun (key : 'key) ->
    match Lookup.tryFindV key cache with
    | ValueSome cached -> cached
    | ValueNone ->
      let generationAtStart = generation ()
      once inFlight f key (fun result ->
        match result with
        | Some _ -> addIfStillCurrent generation cache generationAtStart key result
        | None -> ())


/// `withCache` that also remembers a miss, for a lookup where the miss is the common
/// case: name resolution tries each name at several modules, and as a trait method,
/// and most of those tries miss, each a query.
/// Safe for the same reason the positive entries are: every fold and every direct
/// write to `locations` calls `invalidateAll`, which drops this too.
let withNegativeCache (store : Store) (f : 'key -> Option<'value>) =
  let cache = ConcurrentDictionary<'key, Option<'value>>()
  let inFlight = ConcurrentDictionary<'key, Lazy<Option<'value>>>()
  register store (fun () -> cache.Clear())
  let generation = generationOf store

  fun (key : 'key) ->
    match Lookup.tryFindV key cache with
    | ValueSome cached -> cached
    | ValueNone ->
      let generationAtStart = generation ()
      once inFlight f key (addIfStillCurrent generation cache generationAtStart key)


/// `withCache` for a module-level lookup: one cache per store, made on its first call.
let perStore
  (f : Store -> 'key -> Option<'value>)
  : Store -> 'key -> Option<'value> =
  let slot = Store.Slot(fun store -> withCache store (f store))
  fun store -> slot.Get store
