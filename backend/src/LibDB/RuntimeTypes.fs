module LibDB.RuntimeTypes

open Prelude
open LibExecution.RuntimeTypes

open Microsoft.Data.Sqlite
open Fumble
open LibDB.Sqlite

module RT = LibExecution.RuntimeTypes
module PT = LibExecution.ProgramTypes
module PT2RT = LibExecution.ProgramTypesToRuntimeTypes
module BS = LibSerialization.Binary.Serialization


/// Bracket a package-item load, splitting "the query" from "turning bytes into a runtime value": different
/// problems with different fixes, and an aggregate can't tell them apart.
///
/// Gated: `Stopwatch.GetTimestamp()` costs ~1.27us on an HPET clocksource, so this is not something to
/// pay when nobody is measuring.
module private LoadTiming =
  let inline enabled () = Telemetry.isEnabled ()

  let inline now (on : bool) =
    if on then System.Diagnostics.Stopwatch.GetTimestamp() else 0L

  let record (on : bool) (kind : string) (t0 : int64) (t1 : int64) (t2 : int64) =
    if on then
      let toUs (a : int64) (b : int64) =
        (b - a) * 1_000_000L / System.Diagnostics.Stopwatch.Frequency
      Telemetry.addUs $"pkg.{kind}.sql" (toUs t0 t1)
      Telemetry.addUs $"pkg.{kind}.deserialize" (toUs t1 t2)


/// Shared body of the three package-item `get`s: count it, run a one-row blob query by
/// @hash inside a `LoadTiming` bracket, deserialize what came back. One query and one
/// deserialize PER ITEM, demand-driven -- counted because the per-item cost only matters
/// once you know the item count (see `Telemetry.count`). Per call site: the telemetry
/// kind, the SQL (table, column, and Value's NULL guard), the column read, and the
/// deserializer.
let private getTimed
  (store : Store)
  (kind : string)
  (sql : string)
  (column : string)
  (deserialize : Hash -> byte[] -> 'a)
  (hash : Hash)
  : Option<'a> =
  Telemetry.count $"pkg.{kind}.get"
  let (Hash hashStr) = hash
  let on = LoadTiming.enabled ()
  let t0 = LoadTiming.now on
  let bytes =
    Sql.query store sql
    |> Sql.parameters [ "hash", Sql.string hashStr ]
    |> Sql.executeRowOption (fun read -> read.bytes column)
  let t1 = LoadTiming.now on
  let result = bytes |> Option.map (deserialize hash)
  let t2 = LoadTiming.now on
  LoadTiming.record on kind t0 t1 t2
  result


module Type =
  let get (store : Store) (hash : Hash) : Option<RT.PackageType.PackageType> =
    getTimed
      store
      "type"
      "SELECT rt_def FROM package_types WHERE hash = @hash"
      "rt_def"
      BS.RT.PackageType.deserialize
      hash


module Value =
  /// The kept result of the value at <param hash>, or None if there's no such value OR it hasn't been
  /// evaluated yet. `rt_dval` is NULL until the value is first read (`Execution.packageValues`), and
  /// again whenever the row is rebuilt; the `IS NOT NULL` guard reads that as None rather than
  /// throwing on the NULL blob.
  let get (store : Store) (hash : Hash) : Option<RT.PackageValue.PackageValue> =
    getTimed
      store
      "value"
      "SELECT rt_dval FROM package_values WHERE hash = @hash AND rt_dval IS NOT NULL"
      "rt_dval"
      BS.RT.PackageValue.deserialize
      hash

  /// The value at <param hash> that has no result yet: its name, for messages, and its body.
  let getUnevaluated
    (store : Store)
    (hash : Hash)
    : Option<string * RT.Instructions> =
    let (Hash h) = hash
    Sql.query
      store
      """
      SELECT pv.pt_def, l.owner, l.modules, l.name
      FROM package_values pv
      LEFT JOIN locations l ON l.item_hash = pv.hash AND l.live = 1
      WHERE pv.hash = @hash AND pv.rt_dval IS NULL
      LIMIT 1
      """
    |> Sql.parameters [ "hash", Sql.string h ]
    |> Sql.executeRowOption (fun read ->
      let name =
        match read.stringOrNone "owner", read.stringOrNone "name" with
        | Some owner, Some name ->
          let modules = read.stringOrNone "modules" |> Option.defaultValue ""
          if modules = "" then $"{owner}.{name}" else $"{owner}.{modules}.{name}"
        | _ -> h
      (name, read.bytes "pt_def"))
    |> Option.map (fun (name, ptDef) ->
      let value = BS.PT.PackageValue.deserialize (PT.Hash h) ptDef
      (name, PT2RT.Expr.toRT Map.empty 0 None value.body))

  /// How many bytes <param dval> takes written out as a literal: a number its width, text and
  /// bytes their length, a collection what its items take.
  let rec private literalSize (dval : Dval) : int64 =
    match dval with
    | DUnit
    | DBool _
    | DInt8 _
    | DUInt8 _ -> 1L
    | DInt16 _
    | DUInt16 _ -> 2L
    | DInt32 _
    | DUInt32 _
    | DFloat32 _ -> 4L
    | DInt64 _
    | DUInt64 _
    | DFloat64 _ -> 8L
    | DInt128 _
    | DUInt128 _
    | DDecimal _
    | DBigInt _
    | DDateTime _
    | DUuid _
    | DSecret _ -> 16L
    | DChar c -> int64 (System.Text.Encoding.UTF8.GetByteCount c)
    | DStr s -> int64 (System.Text.Encoding.UTF8.GetByteCount s.Value)
    | DBytes b -> b.Length
    | DList(_, items) -> DvalList.fold (fun n d -> n + literalSize d) 0L items
    | DTuple(a, b, rest) ->
      literalSize a + literalSize b + List.sumBy literalSize rest
    | DDict(_, _, entries) ->
      DictMap.fold (fun n k v -> n + literalSize k + literalSize v) 0L entries
    | DRecord(_, _, _, fields) ->
      RecordFields.fold (fun n _ v -> n + literalSize v) 0L fields
    | DEnum(_, _, _, _, fields) -> List.sumBy literalSize fields
    | DApplicable _
    | DStream _
    | DPromise _ -> 0L

  /// Keep <param dval> as the result of the value at <param hash>, with the <param steps> the
  /// interpreter took to evaluate it and its literal size: its bytes saved, so it can be serialized, and no access
  /// captured, so a kept closure cannot keep the authority it was made under. A stream cannot be
  /// kept, and fails the value.
  let keep
    (store : Store)
    (persistBytes : string -> byte[] -> unit)
    (hash : Hash)
    (dval : Dval)
    (steps : int64)
    : PackageValue.PackageValue =
    let dval = LibExecution.Bytes.promote persistBytes dval
    let dval = LibExecution.Dval.stripCapturedAccess dval
    if not (LibExecution.Dval.isPersistable dval) then
      let reason =
        LibExecution.Dval.nonPersistableReason dval
        |> Option.defaultValue "value is not persistable"
      raiseRTE (
        RuntimeError.ValueFailed(
          FQValueName.Package hash,
          RuntimeError.Condition reason
        )
      )
    let value = LibExecution.Dval.packageValue hash dval
    let (Hash h) = hash
    Sql.query
      store
      """
      UPDATE package_values
      SET rt_dval = @rt_dval, value_type = @value_type, eval_steps = @steps,
          literal_size = @size
      WHERE hash = @hash AND rt_dval IS NULL
      """
    |> Sql.parameters
      [ "hash", Sql.string h
        "steps", Sql.int64 steps
        "size", Sql.int64 (literalSize dval)
        "rt_dval", Sql.bytes (BS.RT.PackageValue.serialize hash value)
        "value_type",
        Sql.bytes (BS.RT.ValueType.serialize (RT.Dval.toValueType dval)) ]
    |> Sql.executeStatement
    value

  /// What the kept result of the value at <param hash> cost: the interpreter steps it took, and
  /// its literal size in bytes. None when it has no result, or was kept before these were counted.
  let cost (store : Store) (hash : Hash) : Option<int64 * int64> =
    let (Hash h) = hash
    Sql.query
      store
      "SELECT eval_steps, literal_size FROM package_values
       WHERE hash = @hash AND rt_dval IS NOT NULL
         AND eval_steps IS NOT NULL AND literal_size IS NOT NULL"
    |> Sql.parameters [ "hash", Sql.string h ]
    |> Sql.executeRowOption (fun read ->
      read.int64 "eval_steps", read.int64 "literal_size")

  /// Every value with no result yet.
  let unevaluated (store : Store) : List<Hash> =
    Sql.query store "SELECT hash FROM package_values WHERE rt_dval IS NULL"
    |> Sql.executeRows (fun read -> Hash(read.string "hash"))

  /// Find all value hashes that have the given ValueType (exact match). A value's type is known
  /// once it has a result, so one not yet read is not found.
  let findByValueType (store : Store) (vt : RT.ValueType) : List<Hash> =
    let vtBytes = BS.RT.ValueType.serialize vt
    Sql.query
      store
      """
        SELECT hash
        FROM package_values
        WHERE value_type = @value_type
        """
    |> Sql.parameters [ "value_type", Sql.bytes vtBytes ]
    |> Sql.executeRows (fun read -> Hash(read.string "hash"))


module Fn =
  /// The function, with the symbol table that maps its instructions back to the source.
  ///
  /// One query over both columns rather than two paths. They are separate COLUMNS because the
  /// instruction blob should not carry a table that only matters when something is reading the
  /// code; they are not a separate READ, because one query is simpler than two and the table is
  /// small.
  ///
  /// The symbols are NULL for a function written before the column existed, and for a body with
  /// no calls in it. Both come back empty, which shows no values and runs exactly the same.
  let get (store : Store) (hash : Hash) : Option<RT.PackageFn.PackageFn> =
    let (Hash hashStr) = hash
    Telemetry.count "pkg.fn.get"
    let row =
      Sql.query
        store
        "SELECT rt_instrs, debug_symbols FROM package_functions WHERE hash = @hash"
      |> Sql.parameters [ "hash", Sql.string hashStr ]
      |> Sql.executeRowOption (fun read ->
        (read.bytes "rt_instrs", read.bytesOrNone "debug_symbols"))

    match row with
    | None -> None
    | Some(instrBytes, symbolBytes) ->
      let fn = BS.RT.PackageFn.deserialize hashStr instrBytes
      match symbolBytes with
      | None -> Some fn
      | Some b ->
        // The bytes come back with the row, which is free; turning them into a table is not,
        // and a run that shows nobody anything never asks.
        Some
          { fn with
              symbols = lazy (BS.RT.PackageFn.deserializeDebugSymbols hashStr b) }


/// Content-addressed blob storage — bytes keyed by SHA-256 hash.
module Bytes =
  /// Look up bytes by hash. Returns [None] when the row doesn't exist.
  ///
  /// A blob a trace captured lives in `trace_blobs`, owned by that trace, so a read that misses
  /// `package_blobs` asks there too. Same content under the same hash either way.
  let get (store : Store) (hash : string) : Option<byte[]> =
    Telemetry.count "pkg.blob.get"
    let shared =
      Sql.query
        store
        """
          SELECT bytes
          FROM package_blobs
          WHERE hash = @hash
          """
      |> Sql.parameters [ "hash", Sql.string hash ]
      |> Sql.executeRowOption (fun read -> read.bytes "bytes")
    match shared with
    | Some _ -> shared
    | None ->
      Sql.query store "SELECT bytes FROM trace_blobs WHERE hash = @hash LIMIT 1"
      |> Sql.parameters [ "hash", Sql.string hash ]
      |> Sql.executeRowOption (fun read -> read.bytes "bytes")

  /// Insert bytes under [hash]. If the row already exists (same hash
  /// = same content, by content-addressing invariant), this is a no-op
  /// — `INSERT OR IGNORE` handles dedup.
  let insert (store : Store) (hash : string) (bytes : byte[]) : unit =
    let _ =
      Sql.query
        store
        """
          INSERT OR IGNORE INTO package_blobs (hash, length, bytes)
          VALUES (@hash, @length, @bytes)
          """
      |> Sql.parameters
        [ "hash", Sql.string hash
          "length", Sql.int64 (int64 bytes.Length)
          "bytes", Sql.bytes bytes ]
      |> Sql.executeCount
    ()

  /// Walk a Dval tree and collect every `Persistent` blob hash it
  /// references. Ephemeral blobs aren't rows in `package_blobs` — they
  /// live in the per-ExecutionState byte-store and don't need sweeping.
  let private collectBytesHashes (dv : RT.Dval) : Set<string> =
    let rec go (acc : Set<string>) (dv : RT.Dval) : Set<string> =
      match dv with
      | RT.DBytes(RT.Persistent(hash, _)) -> Set.add hash acc
      | RT.DBytes(RT.Ephemeral _) -> acc
      | RT.DPromise p when p.Task.IsCompletedSuccessfully -> go acc p.Task.Result
      | RT.DStream _
      | RT.DPromise _
      | RT.DSecret _
      | RT.DUnit
      | RT.DBool _
      | RT.DInt8 _
      | RT.DUInt8 _
      | RT.DInt16 _
      | RT.DUInt16 _
      | RT.DInt32 _
      | RT.DUInt32 _
      | RT.DInt64 _
      | RT.DUInt64 _
      | RT.DInt128 _
      | RT.DUInt128 _
      | RT.DBigInt _
      | RT.DFloat64 _
      | RT.DFloat32 _
      | RT.DDecimal _
      | RT.DChar _
      | RT.DStr _
      | RT.DDateTime _
      | RT.DUuid _
      | RT.DApplicable _ -> acc
      | RT.DList(_, RT.Items(items)) -> items |> List.fold go acc
      | RT.DTuple(a, b, rest) ->
        let acc = go acc a
        let acc = go acc b
        rest |> List.fold go acc
      | RT.DDict(_, _, entries) ->
        entries |> RT.DictMap.fold (fun acc k v -> go (go acc k) v) acc
      | RT.DRecord(_, _, _, fields) ->
        fields |> RT.RecordFields.fold (fun acc _ v -> go acc v) acc
      | RT.DEnum(_, _, _, _, fields) -> fields |> List.fold go acc
    go Set.empty dv


  /// Delete `package_blobs` rows whose hashes aren't referenced by any
  /// materialised Dval in `package_values.rt_dval`. Returns the count
  /// of rows deleted. Traces need no scan: they keep their own copy of
  /// every blob they hold (`trace_blobs`).
  ///
  /// Idempotent: re-running after a clean sweep deletes nothing. Safe
  /// to run while the system is live — worst-case race is a concurrent
  /// promote racing the delete, which the foreign-key-style orphan
  /// check prevents (content-addressed re-insert is cheap).
  ///
  /// O(N+M) deserialise passes plus one DELETE per orphan; fine for CLI-triggered
  /// sweeps at current scale.
  let sweepOrphans (store : Store) : int64 =
    // Pull every materialised rt_dval — deserialise and collect
    // hashes referenced anywhere in the tree.
    let valueRows =
      Sql.query
        store
        """
          SELECT hash, rt_dval
          FROM package_values
          WHERE rt_dval IS NOT NULL
          """
      |> Sql.executeRows (fun r -> (r.string "hash", r.bytes "rt_dval"))

    let referenced : Set<string> =
      valueRows
      |> List.fold
        (fun acc (valueHash, rtDvalBytes) ->
          try
            let pv = BS.RT.PackageValue.deserialize (Hash valueHash) rtDvalBytes
            Set.union acc (collectBytesHashes pv.body)
          with _ ->
            // Corrupt / stale row — don't let one bad row block the
            // sweep; skip and carry on.
            acc)
        Set.empty

    // List of candidate hashes in storage.
    let allHashes =
      Sql.query store "SELECT hash FROM package_blobs"
      |> Sql.executeRows (fun r -> r.string "hash")

    let orphans = allHashes |> List.filter (fun h -> not (Set.contains h referenced))

    orphans
    |> List.fold
      (fun deleted h ->
        let count =
          Sql.query store "DELETE FROM package_blobs WHERE hash = @hash"
          |> Sql.parameters [ "hash", Sql.string h ]
          |> Sql.executeCount
        deleted + int64 count)
      0L
