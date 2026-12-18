/// Counts of things that can be wrong with the STORE itself, as opposed to with your code.
///
/// What each count means, and which ones a reload fixes, is `Darklang.SCM.StoreHealth`'s
/// business; this only counts. Read-only.
module LibDB.StoreHealth

open System.Threading.Tasks

open Fumble
open LibDB.Sqlite

open Prelude

type Counts =
  {
    /// ops stamped more than a day ahead of now: some instance's clock is wrong
    futureStamped : int64
    /// ops the fold never applied
    unfolded : int64
    /// live names bound to a hash with no content
    danglingBindings : int64
  }

/// One count, 0 when it cannot be answered: a health check that fails takes `dark status`
/// down with it, and that is worse than one missing line.
let private count (store : Store) (sql : string) : int64 =
  try
    let n = Sql.query store sql |> Sql.executeRow (fun read -> read.int64 "n")
    n
  with _ ->
    0L

let counts (store : Store) : Counts =
  let futureStamped =
    count
      store
      "SELECT count(*) AS n FROM package_ops
       WHERE origin_ts > strftime('%Y-%m-%dT%H:%M:%fZ','now','+1 day')"

  let pending = AppliedOps.pending "p.rowid"
  let unfolded = count store $"SELECT count(*) AS n FROM ({pending})"

  // Each name looked up only in its own kind's table.
  let danglingBindings =
    count
      store
      "SELECT count(*) AS n FROM locations l
       WHERE l.live = 1 AND l.item_hash <> ''
         AND NOT EXISTS (SELECT 1 FROM package_functions f WHERE l.item_type = 'fn' AND f.hash = l.item_hash)
         AND NOT EXISTS (SELECT 1 FROM package_types t WHERE l.item_type = 'type' AND t.hash = l.item_hash)
         AND NOT EXISTS (SELECT 1 FROM package_values v WHERE l.item_type = 'value' AND v.hash = l.item_hash)
         AND NOT EXISTS (SELECT 1 FROM package_traits tr WHERE l.item_type = 'trait' AND tr.hash = l.item_hash)
         AND NOT EXISTS (SELECT 1 FROM package_trait_impls i WHERE l.item_type = 'impl' AND i.hash = l.item_hash)
         AND NOT EXISTS (SELECT 1 FROM package_tests test WHERE l.item_type = 'test' AND test.hash = l.item_hash)
         AND NOT EXISTS (SELECT 1 FROM package_secrets s WHERE l.item_type = 'secret' AND s.hash = l.item_hash)"

  { futureStamped = futureStamped
    unfolded = unfolded
    danglingBindings = danglingBindings }
