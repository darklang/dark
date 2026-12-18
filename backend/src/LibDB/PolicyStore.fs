/// Host-owned, versioned storage for instance policy and package approvals.
///
/// This file is deliberately outside the package database. Package code can
/// declare effects, but it cannot write the policy that authorizes them.
module LibDB.PolicyStore

open System
open System.IO
open Prelude
open LibSerialization.Binary.Serializers.Common

module P = LibExecution.Permissions
module RT = LibExecution.RuntimeTypes
module Execution = LibExecution.Execution
module PolicyBin = LibSerialization.Binary.Serializers.Permissions
type ProtectedPaths = LibExecution.HostSecurity.ProtectedPaths

/// One named code version and the access reviewed for it.
type Approval =
  {
    hash : string
    policy : P.Policy
    fingerprint : string
    /// Explicit rules carry forward on update; inferred effects are recomputed.
    explicitRules : bool
  }

type ScopedKey = Option<Guid> * string

/// An allow rule that stops applying at `until`, in Unix seconds. `name` is the approval it
/// belongs to; None is the instance policy.
type Expiry =
  { accountID : Option<Guid>; name : Option<string>; rule : P.Rule; until : int64 }

type Policies =
  { instance : P.Policy
    approvals : Map<ScopedKey, Approval>
    expiries : List<Expiry> }

let private scopedKey (accountID : Option<Guid>) (key : string) : ScopedKey =
  accountID, key

let private scopedEntries
  (accountID : Option<Guid>)
  (entries : Map<ScopedKey, 'a>)
  : Map<string, 'a> =
  entries
  |> Map.toList
  |> List.choose (fun ((account, key), value) ->
    if account = accountID then Some(key, value) else None)
  |> Map.ofList

let private magic = "DARK-POLICIES"

/// The format this build writes. Startup upgrades a file in an older one it can read
/// ([readOlder]); anything older is named in a warning ([problem]).
let formatVersion = 13

/// Format 12 is this one without expiries.
let previousFormatVersion = 12

/// The oldest format whose rules can be carried over.
let oldestReadableFormat = 9

let private fileName = "policies.bin"

let empty : Policies =
  { instance = P.Policy.denyAll; approvals = Map.empty; expiries = [] }

// ── codec ─────────────────────────────────────────────────────────────────────

let private writeEntries
  (writer : BinaryWriter)
  (writeKey : BinaryWriter -> 'key -> unit)
  (writeValue : BinaryWriter -> 'a -> unit)
  (entries : Map<'key, 'a>)
  : unit =
  writer.Write entries.Count
  for KeyValue(key, value) in entries do
    writeKey writer key
    writeValue writer value

/// A string that identifies something (a hash, a name); never blank.
let private readIdentifier (reader : BinaryReader) (label : string) : string =
  let value = String.read reader
  if String.IsNullOrWhiteSpace value then
    raiseFormatError $"Invalid empty policy store {label}"
  value

/// A keyed section: count, then (key, value) pairs. Keys must be non-empty
/// and unique; `Map.ofList` alone would silently keep the last duplicate.
let private readEntries
  (reader : BinaryReader)
  (label : string)
  (readKey : BinaryReader -> 'key)
  (readValue : BinaryReader -> 'a)
  : Map<'key, 'a> =
  let count = reader.ReadInt32()
  if count < 0 then raiseFormatError $"Invalid policy store {label} count"
  let pairs =
    [ for _ in 1..count do
        let key = readKey reader
        yield key, readValue reader ]
  if (pairs |> List.map fst |> List.distinct |> List.length) <> count then
    raiseFormatError $"Duplicate policy store {label} key"
  Map.ofList pairs

let private writeScopedKey
  (writer : BinaryWriter)
  ((accountID, key) : ScopedKey)
  : unit =
  Option.write writer Guid.write accountID
  String.write writer key

let private readScopedKey (label : string) (reader : BinaryReader) : ScopedKey =
  Option.read reader Guid.read, readIdentifier reader $"{label} key"

let private writeApproval (writer : BinaryWriter) (approval : Approval) =
  String.write writer approval.hash
  PolicyBin.write writer approval.policy
  String.write writer approval.fingerprint
  writer.Write approval.explicitRules

let private readApproval (reader : BinaryReader) : Approval =
  { hash = readIdentifier reader "function hash"
    policy = PolicyBin.read reader
    fingerprint = readIdentifier reader "fingerprint"
    explicitRules = reader.ReadBoolean() }

let private writeExpiry (writer : BinaryWriter) (expiry : Expiry) =
  Option.write writer Guid.write expiry.accountID
  Option.write writer String.write expiry.name
  PolicyBin.writeRule writer expiry.rule
  writer.Write expiry.until

let private readExpiry (reader : BinaryReader) : Expiry =
  { accountID = Option.read reader Guid.read
    name = Option.read reader String.read
    rule = PolicyBin.readRule reader
    until = reader.ReadInt64() }

let toBytes (policies : Policies) : byte[] =
  use stream = new MemoryStream()
  use writer = new BinaryWriter(stream)
  String.write writer magic
  writer.Write formatVersion
  PolicyBin.write writer policies.instance
  writeEntries writer writeScopedKey writeApproval policies.approvals
  List.write writer writeExpiry policies.expiries
  writer.Flush()
  stream.ToArray()

let fromBytes (bytes : byte[]) : Policies =
  use stream = new MemoryStream(bytes)
  use reader = new BinaryReader(stream)
  if String.read reader <> magic then
    raiseFormatError "Invalid policy store magic"
  let version = reader.ReadInt32()
  if version <> formatVersion && version <> previousFormatVersion then
    raiseFormatError $"Unsupported policy store version: {version}"
  let instance = PolicyBin.read reader
  let approvals =
    readEntries reader "approval" (readScopedKey "approval") readApproval
  let expiries =
    if version = previousFormatVersion then [] else List.read reader readExpiry
  if stream.Position <> stream.Length then
    raiseFormatError "Trailing bytes in policy store"
  { instance = instance; approvals = approvals; expiries = expiries }

/// Opaque identity of the entire reviewed policy, including grants and revocations.
let reviewToken (policies : Policies) : string =
  toBytes policies
  |> System.Security.Cryptography.SHA256.HashData
  |> System.Convert.ToHexString

/// Identify unsupported policy formats for an actionable write error.
let storedVersion (bytes : byte[]) : Option<int> =
  try
    use stream = new MemoryStream(bytes)
    use reader = new BinaryReader(stream)
    if String.read reader = magic then Some(reader.ReadInt32()) else None
  with _ ->
    None

/// A file in an older format this build can read, as a store, and a line for each thing that
/// could not be carried over. Format 9 wrote rules another way and kept approvals in a shape
/// nothing reads now: its rules carry over, its approvals don't.
let readOlder (bytes : byte[]) : Option<Policies * List<string>> =
  match storedVersion bytes with
  | Some version when version = previousFormatVersion -> Some(fromBytes bytes, [])
  | Some 9 ->
    use stream = new MemoryStream(bytes)
    use reader = new BinaryReader(stream)
    String.read reader |> ignore<string>
    reader.ReadInt32() |> ignore<int>
    let instance, dropped = PolicyBin.readFormat9 reader
    // Package policies, function pins and approved roots followed, each starting with its
    // size: all empty is all zeros.
    let rest = reader.ReadBytes(int (stream.Length - stream.Position))
    let approvals =
      if Array.exists (fun b -> b <> 0uy) rest then
        [ "remembered approvals are not carried over; Dark asks again" ]
      else
        []
    Some(
      { empty with instance = instance },
      (dropped |> List.map (fun d -> $"dropped {d}")) @ approvals
    )
  | _ -> None

let private startAgain =
  "Move it aside, then run `dark permissions profile default --yes` to start again from the default permissions."

/// Why a policy file this build can't use grants nothing, naming <param where>.
let private unusable (where : string) (bytes : byte[]) : string =
  match storedVersion bytes with
  | Some version when version > formatVersion ->
    $"The policy file {where} is from a newer Dark (format {version}; this build reads {oldestReadableFormat} to {formatVersion}), so nothing is allowed. {startAgain}"
  | Some version when version < oldestReadableFormat ->
    $"The policy file {where} is from an older Dark (format {version}; this build reads {oldestReadableFormat} to {formatVersion}), so nothing is allowed. {startAgain}"
  | _ -> $"The policy file {where} is damaged, so nothing is allowed. {startAgain}"

// ── file access ───────────────────────────────────────────────────────────────

/// Parsed-store cache keyed on the policy directory and the file's (mtime, ctime, length) stamp.
/// Execution and review read policy repeatedly; without this each read parses the file. Same-process writes invalidate
/// eagerly; another process's write changes the stamp and is picked up on the
/// next read.
let private cacheLock = obj ()

let mutable private cache
  : Option<Result<string, string> *
    Option<struct (int64 * int64 * int64)> *
    int64 *
    Policies> =
  None

let now () : int64 = DateTimeOffset.UtcNow.ToUnixTimeSeconds()

/// When the next of <param store>'s expiries passes: a read after it gets a new store, so whoever
/// keeps a state built from this one (a running server) builds it again.
let private nextExpiry (policies : Policies) : int64 =
  let at = now ()
  policies.expiries
  |> List.map _.until
  |> List.filter (fun until -> until > at)
  |> List.fold min Int64.MaxValue

/// Read the host policy. Missing, malformed, or unreadable state is
/// restrictive and never restores authority.
let get (paths : ProtectedPaths) : Policies =
  // A missing file stamps as None and is cached too — the fresh-install case
  // must not pay a failed open per package-fn resolution.
  let stamp = LocalFile.stamp paths fileName
  lock cacheLock (fun () ->
    match cache with
    | Some(directory, cachedStamp, until, policies) when
      directory = paths.policyDirectory && cachedStamp = stamp && now () < until
      ->
      policies
    | _ ->
      let policies =
        match LocalFile.read paths fileName with
        | LocalFile.Read bytes ->
          try
            fromBytes bytes
          with _ ->
            empty
        // A present but inaccessible policy file must not restore authority.
        | LocalFile.Missing
        | LocalFile.Unreadable _ -> empty
      cache <- Some(paths.policyDirectory, stamp, nextExpiry policies, policies)
      policies)

/// <param store> without the allow rules whose expiry has passed at <param at>.
let withoutExpired (at : int64) (policies : Policies) : Policies =
  let expired = policies.expiries |> List.filter (fun e -> e.until <= at)
  if List.isEmpty expired then
    policies
  else
    let drop accountID name policy =
      let gone =
        expired
        |> List.filter (fun e -> e.accountID = accountID && e.name = name)
        |> List.map _.rule
      let allow, deny = P.Policy.rules policy
      P.Policy.create
        (allow |> List.filter (fun r -> not (List.contains r gone)))
        deny
    { policies with
        instance = drop None None policies.instance
        approvals =
          policies.approvals
          |> Map.mapWithIndex (fun (accountID, name) approval ->
            { approval with policy = drop accountID (Some name) approval.policy }) }

/// The policy as it applies now: what [get] reads, without the rules that expired.
let current (paths : ProtectedPaths) : Policies = withoutExpired (now ()) (get paths)

let private writeFile (paths : ProtectedPaths) (policies : Policies) : unit =
  LocalFile.writeAtomic paths fileName (toBytes policies)
  lock cacheLock (fun () -> cache <- None)

/// Read the store before mutation. A present but invalid file is an error so a
/// write cannot replace approvals and approved versions with an empty store.
let private getForWrite (paths : ProtectedPaths) : Policies =
  // For the messages below: where the file actually is, which follows the store.
  let where = LocalFile.path paths fileName |> Result.defaultValue fileName
  match LocalFile.read paths fileName with
  | LocalFile.Missing -> empty
  | LocalFile.Read bytes ->
    try
      fromBytes bytes
    with _ ->
      // A store condition, not an internal error: the state of a file the person can deal with
      // once told. The path is the real one; the policy directory moves with the store, so
      // `~/.darklang/policy` is not always it.
      Exception.raiseStoreCondition (unusable where bytes) []
  | LocalFile.Unreadable error ->
    // The reason in a few words, not the exception: interpolating it printed a .NET stack trace.
    let why =
      match error with
      | :? System.UnauthorizedAccessException -> "permission denied"
      | e -> e.Message
    Exception.raiseStoreCondition
      $"The policy file {where} exists but cannot be read ({why}); refusing to overwrite it."
      []

/// The allow rules of <param store> an expiry for <param accountID> and <param name> can apply to.
let private allowedFor
  (policies : Policies)
  accountID
  (name : Option<string>)
  : List<P.Rule> =
  let policy =
    match name with
    | None -> Some policies.instance
    | Some name ->
      Map.tryFind (accountID, name) policies.approvals |> Option.map _.policy
  policy |> Option.map (P.Policy.rules >> fst) |> Option.defaultValue []

/// The expiries of <param after>, once a change from <param before>: a rule the change added
/// (an expired one allowed again, too) has none until one is set, a removed rule takes its
/// expiry with it, and an expired one is kept a week to show.
let private settleExpiries (before : Policies) (after : Policies) : Policies =
  let at = now ()
  let was = withoutExpired at before
  let added (e : Expiry) =
    List.contains e.rule (allowedFor after e.accountID e.name)
    && not (List.contains e.rule (allowedFor was e.accountID e.name))
  let holds (e : Expiry) = List.contains e.rule (allowedFor after e.accountID e.name)
  { after with
      expiries =
        after.expiries
        |> List.filter (fun e ->
          not (added e)
          && (holds e || (e.until <= at && e.until > at - 7L * 86400L))) }

/// One locked read-modify-write. The change may refuse (returning `Error`),
/// in which case nothing is written.
let private update
  (paths : ProtectedPaths)
  (change : Policies -> Result<Policies, 'e>)
  : Result<unit, 'e> =
  LocalFile.withExclusiveLock paths (fun () ->
    let before = getForWrite paths
    match change before with
    | Ok policies ->
      writeFile paths (settleExpiries before policies)
      Ok()
    | Error e -> Error e)

/// [update] for a change that never refuses.
let private set (paths : ProtectedPaths) (change : Policies -> Policies) : unit =
  update paths (fun policies -> Ok(change policies)) |> ignore<Result<unit, unit>>

let private nonBlank (label : string) (value : string) : unit =
  if String.IsNullOrWhiteSpace value then
    invalidArg label $"{label} cannot be empty"

// ── first-run seed ──────────────────────────────────────────────

/// A durable marker that this install has been seeded. It lives in the
/// (write-protected) policy directory and survives a deleted policy file, so a
/// genuine first install can be told apart from a deleted or reset one.
let private markerFileName = "initialized"

let private isInitialized (paths : ProtectedPaths) : bool =
  match LocalFile.read paths markerFileName with
  | LocalFile.Read _ -> true
  | _ -> false

let private stampInitialized (paths : ProtectedPaths) : unit =
  LocalFile.writeAtomic paths markerFileName (System.Text.Encoding.UTF8.GetBytes "1")

/// What startup does with the policy file it finds; see [seedInstanceIfMissing].
[<RequireQualifiedAccess>]
type SeedAction =
  /// Leave the file (or its absence) exactly as it is.
  | Leave
  /// Write the usable default instance policy and stamp the marker.
  | WriteDefault
  /// Rewrite a file in the previous format in this one, keeping every grant, with the old
  /// file beside it.
  | Upgrade

/// Seed only a fresh installation, and upgrade a file in an older format [readOlder] reads.
/// Other files are never converted or replaced; missing files in initialized installations
/// grant nothing.
let seedAction (file : LocalFile.ReadResult) (initialized : bool) : SeedAction =
  match file with
  | LocalFile.Missing when not initialized -> SeedAction.WriteDefault
  | LocalFile.Read bytes when
    (match storedVersion bytes with
     | Some version -> version = 9 || version = previousFormatVersion
     | None -> false)
    ->
    SeedAction.Upgrade
  | _ -> SeedAction.Leave

/// Where an upgrade keeps the file it replaced: `policies.bin.format-<n>`, never over another.
let private keptName (paths : ProtectedPaths) (version : int) : string =
  let free name =
    match LocalFile.read paths name with
    | LocalFile.Missing -> true
    | _ -> false
  Seq.initInfinite (fun n -> n)
  |> Seq.map (fun n ->
    if n = 0 then
      $"{fileName}.format-{version}"
    else
      $"{fileName}.format-{version}-{n + 1}")
  |> Seq.find free

/// Apply [seedAction] to the policy file, once at startup. The common case,
/// a current file, is decided from a plain read so that a read-only home (a
/// sandbox, a shared account) can still run read-only commands; the lock,
/// which creates and secures the directory, is taken only when there is
/// something to write, and the classification is repeated under it.
///
/// Answers what to tell the person: an upgrade, and anything it could not carry over.
let seedInstanceIfMissing
  (paths : ProtectedPaths)
  (instance : P.Policy)
  : List<string> =
  match seedAction (LocalFile.read paths fileName) (isInitialized paths) with
  | SeedAction.Leave -> []
  | _ ->
    LocalFile.withExclusiveLock paths (fun () ->
      let file = LocalFile.read paths fileName
      match seedAction file (isInitialized paths), file with
      | SeedAction.WriteDefault, _ ->
        writeFile paths { empty with instance = instance }
        stampInitialized paths
        []
      | SeedAction.Upgrade, LocalFile.Read bytes ->
        match
          (try
            readOlder bytes
           with _ ->
             None),
          storedVersion bytes
        with
        | Some(policies, notes), Some version ->
          let kept = keptName paths version
          LocalFile.writeAtomic paths kept bytes
          writeFile paths policies
          let where = LocalFile.path paths fileName |> Result.defaultValue fileName
          $"upgraded the policy file {where} from format {version} to {formatVersion}; the old one is kept as {kept}"
          :: notes
        // a damaged file is left for [problem] to name
        | _ -> []
      | _ -> [])

/// Why the policy grants nothing, when that was no one's choice: a file in a format this build
/// can't read, a damaged or unreadable one, or one deleted after it was made. Such a file reads as
/// deny-all, so without this every refusal looks chosen.
let problem (paths : ProtectedPaths) : Option<string> =
  let where = LocalFile.path paths fileName |> Result.defaultValue fileName
  match LocalFile.read paths fileName with
  | LocalFile.Read bytes ->
    try
      fromBytes bytes |> ignore<Policies>
      None
    with _ ->
      Some(unusable where bytes)
  | LocalFile.Unreadable error ->
    let why =
      match error with
      | :? System.UnauthorizedAccessException -> "permission denied"
      | e -> e.Message
    Some($"The policy file {where} can't be read ({why}), so nothing is allowed.")
  | LocalFile.Missing when isInitialized paths ->
    Some(
      $"The policy file {where} is missing, so nothing is allowed. `dark permissions profile default --yes` starts again from the default permissions."
    )
  | LocalFile.Missing -> None

// ── approval metadata fingerprint ─────────────────────────────────────────────
// The fingerprint records the builtin-effect classification used for each
// approval. A changed fingerprint requires review before the named grant
// can be used again.

/// This binary's builtin declarations, hashed with the analyzer version. An approval records
/// it, and a different one marks the approval stale.
let builtinFingerprint
  (builtIn : System.Collections.Generic.Dictionary<RT.FQFnName.Builtin, RT.BuiltInFn>)
  : string =
  let lines =
    $"analysis={LibExecution.CallGraph.analysisVersion}"
    :: (builtIn
        |> Seq.map (fun (KeyValue(k, b)) -> k, b)
        |> List.ofSeq
        |> List.sortBy fst
        |> List.map (fun (k, b) ->
          let effects =
            LibExecution.Effects.permissionEffects b.callEffects
            |> Set.toList
            |> List.map LibExecution.Effects.name
            |> List.sort
            |> String.concat ","
          $"{k.name}@{k.version}={effects}"))
  use sha = System.Security.Cryptography.SHA256.Create()
  sha.ComputeHash(System.Text.Encoding.UTF8.GetBytes(String.concat "\n" lines))
  |> Array.take 8
  |> Array.map (fun b -> b.ToString("x2"))
  |> String.concat ""

/// Pure staleness check behind [approvalsAreStale]. True when any approved
/// root's fingerprint differs from `current`. Per-root, so re-approving one
/// root leaves the others' staleness intact.
let approvalsAreStaleInStore (current : string) (policies : Policies) : bool =
  policies.approvals
  |> Map.exists (fun _ approval -> approval.fingerprint <> current)

/// True when any approved root was reviewed under a different builtin-effect
/// fingerprint than `current` — a re-review signal.
let approvalsAreStale (paths : ProtectedPaths) (current : string) : bool =
  approvalsAreStaleInStore current (get paths)

// ── reads ─────────────────────────────────────────────────────────────────────

let instancePolicy (paths : ProtectedPaths) : P.Policy = (current paths).instance

/// Return only this account's approvals from the supplied store.
let namedApprovalsInStore accountID (policies : Policies) : Map<string, Approval> =
  scopedEntries accountID policies.approvals

let namedApprovals (paths : ProtectedPaths) accountID : Map<string, Approval> =
  namedApprovalsInStore accountID (current paths)

let packagePolicies (paths : ProtectedPaths) accountID : Map<string, P.Policy> =
  namedApprovals paths accountID |> Map.map (fun approval -> approval.policy)

let approvedVersion (paths : ProtectedPaths) accountID location : Option<string> =
  namedApprovals paths accountID |> Map.tryFind location |> Option.map _.hash

// ── writes ────────────────────────────────────────────────────────────────────

let setInstancePolicy (paths : ProtectedPaths) (policy : P.Policy) : unit =
  set paths (fun policies -> { policies with instance = policy })

/// Save the instance policy only if permissions have not changed since review.
let commitInstancePolicyInStore
  expected
  (policy : P.Policy)
  (policies : Policies)
  : Result<Policies, string> =
  if reviewToken policies <> expected then
    Error "Permissions changed during review. Review the edit again."
  else
    Ok { policies with instance = policy }

let commitInstancePolicy
  (paths : ProtectedPaths)
  expected
  policy
  : Result<unit, string> =
  update paths (commitInstancePolicyInStore expected policy)

/// Remove the selected approvals together, from this account only.
let removeApprovalsInStore
  accountID
  expected
  names
  (policies : Policies)
  : Result<Policies, string> =
  if reviewToken policies <> expected then
    Error "Permissions changed during review. Review the removal again."
  else
    let remaining =
      names
      |> List.fold
        (fun approvals name -> Map.remove (scopedKey accountID name) approvals)
        policies.approvals
    Ok { policies with approvals = remaining }

let removeApprovals
  (paths : ProtectedPaths)
  accountID
  expected
  names
  : Result<unit, string> =
  update paths (removeApprovalsInStore accountID expected names)

/// Compare the complete policy reviewed before the prompt, then install one entry.
let recordApprovalInStore
  accountID
  location
  expected
  (approval : Approval)
  (policies : Policies)
  : Result<Policies, string> =
  if reviewToken policies <> expected then
    Error "Permissions changed during review. Review the approval again."
  else
    Ok
      { policies with
          approvals =
            Map.add (scopedKey accountID location) approval policies.approvals }

let recordApproval
  (paths : ProtectedPaths)
  accountID
  location
  expected
  (approval : Approval)
  : Result<unit, string> =
  nonBlank "location" location
  nonBlank "hash" approval.hash
  update paths (recordApprovalInStore accountID location expected approval)

/// Change saved rules only if permissions have not changed since review.
/// Keep its approved code version and permission-analysis fingerprint.
let commitApprovalPolicyInStore
  accountID
  name
  expected
  (policy : P.Policy)
  (policies : Policies)
  : Result<Policies, string> =
  if reviewToken policies <> expected then
    Error "Permissions changed during review. Review the edit again."
  else
    let key = scopedKey accountID name
    match Map.tryFind key policies.approvals with
    | None -> Error $"{name} has no remembered approval."
    | Some approval ->
      let edited = { approval with policy = policy; explicitRules = true }
      Ok { policies with approvals = Map.add key edited policies.approvals }

/// Save the reviewed edit without changing other approvals or instance rules.
let commitApprovalPolicy
  (paths : ProtectedPaths)
  accountID
  name
  expected
  policy
  : Result<unit, string> =
  nonBlank "name" name
  update paths (commitApprovalPolicyInStore accountID name expected policy)

/// Remember exactly the reviewed requests, merging only grants for this same
/// entry version. The whole prompt is committed atomically or not at all.
let rememberReviewed
  (paths : ProtectedPaths)
  (expected : Policies)
  accountID
  name
  hash
  fingerprint
  (rules : List<P.Rule>)
  : unit =
  set paths (fun policies ->
    if policies <> expected then
      Exception.raiseInternal
        "Permissions changed during review; nothing was saved."
        []
    let key = scopedKey accountID name
    let oldRules, oldDenies =
      match Map.tryFind key policies.approvals with
      | Some approval when
        approval.hash = hash && approval.fingerprint = fingerprint
        ->
        P.Policy.rules approval.policy
      | _ -> [], []
    let policy = P.Policy.create (List.distinct (oldRules @ rules)) oldDenies
    let approval =
      { hash = hash
        policy = policy
        fingerprint = fingerprint
        explicitRules = true }
    { policies with approvals = Map.add key approval policies.approvals })

/// Make <param rules> of the instance policy (<param name> None) or of the approval <param name>
/// stop applying at <param until>, or, with None, apply until removed.
let setExpiry
  (paths : ProtectedPaths)
  (accountID : Option<Guid>)
  (name : Option<string>)
  (rules : List<P.Rule>)
  (until : Option<int64>)
  : unit =
  let accountID = if Option.isNone name then None else accountID
  set paths (fun policies ->
    let others =
      policies.expiries
      |> List.filter (fun e ->
        not (
          e.accountID = accountID && e.name = name && List.contains e.rule rules
        ))
    let added =
      match until with
      | Some until ->
        rules
        |> List.map (fun rule ->
          { accountID = accountID; name = name; rule = rule; until = until })
      | None -> []
    { policies with expiries = others @ added })

/// The expiries for the instance policy and <param accountID>'s approvals.
let expiries (paths : ProtectedPaths) (accountID : Option<Guid>) : List<Expiry> =
  (get paths).expiries
  |> List.filter (fun e -> Option.isNone e.name || e.accountID = accountID)

// ── guest execution ───────────────────────────────────────────────────────────

/// Build a guest invocation from instance defaults and named approvals.
/// Explicit denies bound every grant. Guest code cannot administer policy.
let guestState
  (accountID : Option<Guid>)
  (ownFns : List<RT.Hash>)
  (state : RT.ExecutionState)
  : RT.ExecutionState =
  let bundled = state.isBundledPackageFn
  let snapshot = current state.host.protectedPaths
  let fingerprint = lazy (builtinFingerprint state.fns.builtIn)
  let own = Set.ofList ownFns
  let lookup name (RT.Hash hash as fnHash) =
    // A user alias of bundled code still has its own named approval.
    let bundledName =
      name |> Option.forall (fun (n : string) -> n.StartsWith("Darklang."))
    if (bundledName && bundled fnHash) || Set.contains fnHash own then
      None
    else
      let policy =
        name
        |> Option.bind (fun name ->
          let key = scopedKey accountID name
          match Map.tryFind key snapshot.approvals with
          | Some approval when
            approval.hash = hash && approval.fingerprint = fingerprint.Value
            ->
            Some approval.policy
          | _ -> None)
      Some(policy |> Option.defaultValue P.Policy.denyAll)
  { state with
      accountID = accountID
      canManagePolicies = false
      packagePolicy = lookup }
  |> Execution.setInstancePolicy snapshot.instance

/// Test runs have an allow-all instance boundary without changing the saved
/// installation policy. Restrictions captured by a caller still apply.
let testState
  (accountID : Option<Guid>)
  (state : RT.ExecutionState)
  : RT.ExecutionState =
  guestState accountID [] state |> Execution.setInstancePolicy P.Policy.allowAll

/// Disposable test workers and any CLI children they start use the same test
/// instance policy. Only this serialized copy is widened; never write it back.
let testWorkerStore (paths : ProtectedPaths) : byte[] =
  { get paths with instance = P.Policy.allowAll } |> toBytes

/// The hash a named applicable calls, for the approval root. A lambda or a builtin has none.
let rootOf (applicable : RT.Applicable) : List<RT.Hash> =
  match applicable with
  | RT.AppNamedFn { name = RT.FQFnName.Package hash } -> [ hash ]
  | _ -> []

/// The state a package function runs under when it is the approval root of its own run (a
/// handler a server calls, a view a host runs, a function the editor re-runs for live values):
/// explicit instance denies and `invokerAccess` remain binding. With no root (a
/// lambda) the state is the caller's.
let rootState
  (state : RT.ExecutionState)
  (invokerAccess : P.Access)
  (roots : List<RT.Hash>)
  : RT.ExecutionState =
  match roots with
  | [] -> state
  | _ ->
    let guest = guestState state.accountID [] state
    { guest with access = guest.access |> P.Access.constrainBy invokerAccess }
