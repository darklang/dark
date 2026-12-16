/// Secret values, kept per machine beside the instance policy and never in the package store.
///
/// A secret is declared in the package tree (`Stdlib.Secret.Secret`): its name and the hosts it
/// may be sent to. The value is set here, one version per set, and only the host reads it, at
/// the point of use. It is never in an op, a commit, a sync or a trace.
///
/// Each version keeps the hosts its declaration had when it was set. A use goes only to a host
/// both those and the declaration allow, so a declaration that gains a host (an edit, a merge)
/// widens nothing until the value is set again.
module LibExecution.HostSecrets

open System
open System.IO

type Version =
  {
    number : int64
    /// Unix milliseconds.
    setAt : int64
    hosts : List<string>
    value : byte[]
  }

/// Each secret's versions, newest first.
type Vault = Map<string, List<Version>>

let fileName = "secrets.bin"

let private magic = "DARK-SECRETS"
let private formatVersion = 1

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
  for KeyValue(name, versions) in vault do
    w.Write name
    w.Write(List.length versions)
    for v in versions do
      w.Write v.number
      w.Write v.setAt
      w.Write(List.length v.hosts)
      for h in v.hosts do
        w.Write h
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
    let hosts = List.init (r.ReadInt32()) (fun _ -> r.ReadString())
    let value = r.ReadBytes(r.ReadInt32())
    { number = number; setAt = setAt; hosts = hosts; value = value }
  List.init (r.ReadInt32()) (fun _ ->
    let name = r.ReadString()
    name, List.init (r.ReadInt32()) (fun _ -> readVersion ()))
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

let current (name : string) (vault : Vault) : Option<Version> =
  Map.tryFind name vault |> Option.bind List.tryHead

/// Add a version of <param name>, numbered after the last one.
let set
  (name : string)
  (hosts : List<string>)
  (value : byte[])
  (now : int64)
  (vault : Vault)
  : Vault * int64 =
  let versions = Map.tryFind name vault |> Option.defaultValue []
  let number =
    versions
    |> List.tryHead
    |> Option.map (fun v -> v.number + 1L)
    |> Option.defaultValue 1L
  let added = { number = number; setAt = now; hosts = hosts; value = value }
  Map.add name (added :: versions |> List.truncate kept) vault, number
