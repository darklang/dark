/// Secret values, kept per machine beside the instance policy and never in the package store.
///
/// A secret is declared in the package tree (`secret name`), which gives it a key. The value is
/// set here, filed under that key, so a rename of the declaration keeps it. Only a sink reads it, at the point of use. It is never in a Dval, an op,
/// a commit, a sync or a trace.
module LibExecution.HostSecrets

open System
open System.IO

type Version =
  {
    number : int64
    /// Unix milliseconds.
    setAt : int64
    value : byte[]
  }

/// Each secret's versions, newest first, by its declaration's key.
type Vault = Map<Guid, List<Version>>

let fileName = "secrets.bin"

let private magic = "DARK-SECRETS"
let private formatVersion = 2

/// How many versions are kept: the current one, and the one before it to go back to while the
/// provider still takes it.
let private kept = 2

let empty : Vault = Map.empty

let toBytes (vault : Vault) : byte[] =
  use stream = new MemoryStream()
  use w = new BinaryWriter(stream)
  w.Write magic
  w.Write formatVersion
  w.Write vault.Count
  for KeyValue(key, versions) in vault do
    w.Write(key.ToByteArray())
    w.Write(List.length versions)
    for v in versions do
      w.Write v.number
      w.Write v.setAt
      w.Write v.value.Length
      w.Write v.value
  w.Flush()
  stream.ToArray()

let fromBytes (bytes : byte[]) : Vault =
  use stream = new MemoryStream(bytes)
  use r = new BinaryReader(stream)
  if r.ReadString() <> magic then invalidOp "not a secrets file"
  let version = r.ReadInt32()
  if version <> formatVersion then
    invalidOp $"unsupported secrets file format {version}"
  let readVersion () =
    let number = r.ReadInt64()
    let setAt = r.ReadInt64()
    let value = r.ReadBytes(r.ReadInt32())
    { number = number; setAt = setAt; value = value }
  List.init (r.ReadInt32()) (fun _ ->
    let key = Guid(r.ReadBytes 16)
    key, List.init (r.ReadInt32()) (fun _ -> readVersion ()))
  |> Map.ofList

let path (paths : HostSecurity.ProtectedPaths) : Result<string, string> =
  paths.policyDirectory |> Result.map (fun dir -> Path.Combine(dir, fileName))

/// The vault on this machine. Missing is empty; one that can't be read is an error, so a
/// write never replaces it with an empty one.
let read (paths : HostSecurity.ProtectedPaths) : Result<Vault, string> =
  match path paths with
  | Error e -> Error e
  | Ok file ->
    try
      if File.Exists file then Ok(fromBytes (File.ReadAllBytes file)) else Ok empty
    with e ->
      Error $"the secrets file {file} can't be read ({e.Message})"

let current (key : Guid) (vault : Vault) : Option<Version> =
  Map.tryFind key vault |> Option.bind List.tryHead

/// Add a version under <param key>, numbered after the last one.
let set (key : Guid) (value : byte[]) (now : int64) (vault : Vault) : Vault * int64 =
  let versions = Map.tryFind key vault |> Option.defaultValue []
  let number =
    versions
    |> List.tryHead
    |> Option.map (fun v -> v.number + 1L)
    |> Option.defaultValue 1L
  let added = { number = number; setAt = now; value = value }
  Map.add key (added :: versions |> List.truncate kept) vault, number

/// Drop version <param number> of <param key>, so the one before it is current again. Whether
/// there was one.
let removeVersion (key : Guid) (number : int64) (vault : Vault) : Vault * bool =
  match Map.tryFind key vault with
  | Some versions when versions |> List.exists (fun v -> v.number = number) ->
    match versions |> List.filter (fun v -> v.number <> number) with
    | [] -> Map.remove key vault, true
    | rest -> Map.add key rest vault, true
  | _ -> vault, false

/// Drop every version of <param key>. Whether there was one.
let remove (key : Guid) (vault : Vault) : Vault * bool =
  Map.remove key vault, Map.containsKey key vault
