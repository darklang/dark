/// Secret values, kept per machine in the policy directory and never in the package store.
///
/// A secret is declared in the package tree (`secret name`), which gives it a key. The value is
/// set here, filed under that key, so a rename of the declaration keeps it. Only a sink reads it,
/// at the point of use. It is never in a Dval, an op, a commit, a sync or a trace.
///
/// The vault file is sealed with AES-GCM under a key kept in a second file beside it, so a copy
/// or backup of the vault alone carries no value. Both files are 0600.
module LibExecution.HostSecrets

open System
open System.IO

/// What a secret's bytes are: what `dark secrets set` checks, and how a peek or reveal shows it.
type Kind =
  | Text
  | Bytes
  | Json

type Version =
  {
    number : int64
    /// Unix milliseconds.
    setAt : int64
    value : byte[]
  }

/// One secret's values here, newest first, and the name and kind it was last set under: what an
/// orphan (a value whose declaration is gone) is known by.
type Entry = { name : string; kind : Kind; versions : List<Version> }

/// Each secret's entry, by its declaration's key.
type Vault = Map<Guid, Entry>

let fileName = "secrets.bin"
let keyFileName = "secrets.key"
let logFileName = "secrets.log"

let private magic = "DARK-SECRETS"
let formatVersion = 3

/// How many versions are kept: the current one, and the one before it to go back to while the
/// provider still takes it.
let private kept = 2

let empty : Vault = Map.empty

let private kindByte (kind : Kind) : byte =
  match kind with
  | Text -> 0uy
  | Bytes -> 1uy
  | Json -> 2uy

let private kindOfByte (b : byte) : Kind =
  match b with
  | 1uy -> Bytes
  | 2uy -> Json
  | _ -> Text

let toBytes (vault : Vault) : byte[] =
  use stream = new MemoryStream()
  use w = new BinaryWriter(stream)
  w.Write vault.Count
  for KeyValue(key, entry) in vault do
    w.Write(key.ToByteArray())
    w.Write entry.name
    w.Write(kindByte entry.kind)
    w.Write(List.length entry.versions)
    for v in entry.versions do
      w.Write v.number
      w.Write v.setAt
      w.Write v.value.Length
      w.Write v.value
  w.Flush()
  stream.ToArray()

let fromBytes (bytes : byte[]) : Vault =
  use stream = new MemoryStream(bytes)
  use r = new BinaryReader(stream)
  let readVersion () =
    let number = r.ReadInt64()
    let setAt = r.ReadInt64()
    let value = r.ReadBytes(r.ReadInt32())
    { number = number; setAt = setAt; value = value }
  List.init (r.ReadInt32()) (fun _ ->
    let key = Guid(r.ReadBytes 16)
    let name = r.ReadString()
    let kind = kindOfByte (r.ReadByte())
    let versions = List.init (r.ReadInt32()) (fun _ -> readVersion ())
    key, { name = name; kind = kind; versions = versions })
  |> Map.ofList

let storedVersion (bytes : byte[]) : Option<int> =
  try
    use stream = new MemoryStream(bytes)
    use r = new BinaryReader(stream)
    if r.ReadString() = magic then Some(r.ReadInt32()) else None
  with _ ->
    None

/// From each older format to the next: frozen once a stable release has written the older one.
/// A new format adds a step here and a line in `backend/testfiles/persisted-formats.txt`.
let upgrades : Map<int, byte[] -> byte[]> = Map.empty

/// A new machine key: what seals the vault.
let newKey () : byte[] = Security.Cryptography.RandomNumberGenerator.GetBytes 32

/// <param vault> sealed under <param machineKey> with <param nonce>: a header, the nonce, the
/// tag, then the ciphertext.
let sealWith (machineKey : byte[]) (nonce : byte[]) (vault : Vault) : byte[] =
  let plain = toBytes vault
  let cipher = Array.zeroCreate<byte> plain.Length
  let tag = Array.zeroCreate<byte> 16
  use aes = new Security.Cryptography.AesGcm(machineKey, 16)
  aes.Encrypt(nonce, plain, cipher, tag)
  Array.Clear plain
  use stream = new MemoryStream()
  use w = new BinaryWriter(stream)
  w.Write magic
  w.Write formatVersion
  w.Write nonce
  w.Write tag
  w.Write cipher
  w.Flush()
  stream.ToArray()

let seal (machineKey : byte[]) (vault : Vault) : byte[] =
  sealWith machineKey (Security.Cryptography.RandomNumberGenerator.GetBytes 12) vault

/// Read a sealed file in this format, or one a step in `upgrades` brings up to it.
let unseal (machineKey : byte[]) (bytes : byte[]) : Vault =
  let bytes = Prelude.FormatSteps.upgrade storedVersion formatVersion upgrades bytes
  use stream = new MemoryStream(bytes)
  use r = new BinaryReader(stream)
  if r.ReadString() <> magic then invalidOp "not a secrets file"
  let version = r.ReadInt32()
  if version <> formatVersion then
    invalidOp $"unsupported secrets file format {version}"
  let nonce = r.ReadBytes 12
  let tag = r.ReadBytes 16
  let cipher = r.ReadBytes(int (stream.Length - stream.Position))
  let plain = Array.zeroCreate<byte> cipher.Length
  use aes = new Security.Cryptography.AesGcm(machineKey, 16)
  aes.Decrypt(nonce, cipher, tag, plain)
  let vault = fromBytes plain
  Array.Clear plain
  vault

let private inPolicy
  (paths : HostSecurity.ProtectedPaths)
  (name : string)
  : Result<string, string> =
  paths.policyDirectory |> Result.map (fun dir -> Path.Combine(dir, name))

let path (paths : HostSecurity.ProtectedPaths) : Result<string, string> =
  inPolicy paths fileName

/// This machine's key, if it has one yet.
let readKey (paths : HostSecurity.ProtectedPaths) : Result<Option<byte[]>, string> =
  inPolicy paths keyFileName
  |> Result.bind (fun file ->
    try
      if File.Exists file then
        let key = File.ReadAllBytes file
        if key.Length = 32 then
          Ok(Some key)
        else
          Error $"{file} is not a secrets key"
      else
        Ok None
    with e ->
      Error $"{file} can't be read ({e.Message})")

/// The vault on this machine. Missing is empty; one that can't be read is an error, so a
/// write never replaces it with an empty one.
let read (paths : HostSecurity.ProtectedPaths) : Result<Vault, string> =
  match path paths, readKey paths with
  | Error e, _
  | _, Error e -> Error e
  | Ok file, Ok key ->
    try
      match File.Exists file, key with
      | false, _ -> Ok empty
      | true, None ->
        Error $"the secrets file {file} has no key beside it ({keyFileName})"
      | true, Some key -> Ok(unseal key (File.ReadAllBytes file))
    with e ->
      Error $"the secrets file {file} can't be read ({e.Message})"

let current (key : Guid) (vault : Vault) : Option<Version> =
  Map.tryFind key vault |> Option.bind (fun e -> List.tryHead e.versions)

/// Add a version under <param key>, numbered after the last one, and remember the name and kind
/// it was set under.
let set
  (key : Guid)
  (name : string)
  (kind : Kind)
  (value : byte[])
  (now : int64)
  (vault : Vault)
  : Vault * int64 =
  let versions =
    Map.tryFind key vault
    |> Option.map (fun e -> e.versions)
    |> Option.defaultValue []
  let number =
    versions
    |> List.tryHead
    |> Option.map (fun v -> v.number + 1L)
    |> Option.defaultValue 1L
  let added = { number = number; setAt = now; value = value }
  let entry =
    { name = name; kind = kind; versions = added :: versions |> List.truncate kept }
  Map.add key entry vault, number

/// Drop version <param number> of <param key>, or every version when None, so the one before
/// it is current again. Whether there was one.
let drop (key : Guid) (number : Option<int64>) (vault : Vault) : Vault * bool =
  match Map.tryFind key vault, number with
  | None, _ -> vault, false
  | Some _, None -> Map.remove key vault, true
  | Some entry, Some n when entry.versions |> List.exists (fun v -> v.number = n) ->
    match entry.versions |> List.filter (fun v -> v.number <> n) with
    | [] -> Map.remove key vault, true
    | rest -> Map.add key { entry with versions = rest } vault, true
  | Some _, Some _ -> vault, false

/// File <param from>'s entry under <param into>, renamed: a value set before a merge picked
/// another declaration of the same secret. Whether there was one to move.
let refile
  (from : Guid)
  (into : Guid)
  (name : string)
  (vault : Vault)
  : Vault * bool =
  match Map.tryFind from vault, Map.containsKey into vault with
  | Some entry, false ->
    (vault |> Map.remove from |> Map.add into { entry with name = name }), true
  | _ -> vault, false


// -- What a person sees of a value --

let private sha256Short (value : byte[]) : string =
  Security.Cryptography.SHA256.HashData value
  |> Convert.ToHexString
  |> fun h -> h.Substring(0, 8).ToLowerInvariant()

/// A glance at <param value> that gives nothing useful away: the last four characters of a text
/// (dots when it is that short), a fingerprint of bytes, and a JSON object's keys and
/// fingerprint.
let peek (kind : Kind) (value : byte[]) : string =
  match kind with
  | Text ->
    let text = Text.Encoding.UTF8.GetString value
    let chars = Globalization.StringInfo.ParseCombiningCharacters text
    if chars.Length <= 4 then
      "••••"
    else
      "…" + text.Substring(chars[chars.Length - 4])
  | Bytes -> $"{value.Length} bytes, sha256 {sha256Short value}"
  | Json ->
    try
      use doc = Text.Json.JsonDocument.Parse(value)
      match doc.RootElement.ValueKind with
      | Text.Json.JsonValueKind.Object ->
        let names =
          doc.RootElement.EnumerateObject()
          |> Seq.map (fun p -> p.Name)
          |> List.ofSeq
        let shown = names |> List.truncate 3 |> String.concat ", "
        let more = if names.Length > 3 then ", …" else ""
        "{" + shown + more + "} sha256 " + sha256Short value
      | _ -> $"sha256 {sha256Short value}"
    with _ ->
      $"sha256 {sha256Short value}"

/// <param value> as a person reads it: the text, bytes as base64, JSON indented.
let reveal (kind : Kind) (value : byte[]) : string =
  match kind with
  | Text -> Text.Encoding.UTF8.GetString value
  | Bytes -> Convert.ToBase64String value
  | Json ->
    try
      use doc = Text.Json.JsonDocument.Parse(value)
      Text.Json.JsonSerializer.Serialize(
        doc.RootElement,
        Text.Json.JsonSerializerOptions(WriteIndented = true)
      )
    with _ ->
      Text.Encoding.UTF8.GetString value

let private isHex (s : string) = s.Length % 2 = 0 && s |> Seq.forall Uri.IsHexDigit

/// What was typed or piped, as <param kind>'s bytes, or why it isn't one: text is UTF-8, bytes
/// are written as hex or base64, JSON has to parse.
let parseInput (kind : Kind) (input : byte[]) : Result<byte[], string> =
  let asText () =
    try
      Ok((Text.UTF8Encoding(false, true)).GetString input)
    with _ ->
      Error "it is not UTF-8 text"
  match kind with
  | Text -> asText () |> Result.map (fun _ -> input)
  | Bytes ->
    asText ()
    |> Result.bind (fun text ->
      let text = text.Trim()
      if isHex text then
        Ok(Convert.FromHexString text)
      else
        try
          Ok(Convert.FromBase64String text)
        with _ ->
          Error "bytes are written as hex or base64")
  | Json ->
    try
      use _ = Text.Json.JsonDocument.Parse(input)
      Ok input
    with e ->
      Error $"it is not JSON ({e.Message})"


// -- The log of where values went --

/// One line of the log: a use at a sink, or a person revealing or copying a value. Names,
/// versions and where, never a value.
type LogEntry =
  { at : int64; key : Guid; version : int64; event : string; target : string }

let private maxLogBytes = 256L * 1024L

let private clean (s : string) = s.Replace('\t', ' ').Replace('\n', ' ')

/// Append <param entries> to the log. A log that can't be written loses the line, never the use.
let note (paths : HostSecurity.ProtectedPaths) (entries : List<LogEntry>) : unit =
  match entries, inPolicy paths logFileName with
  | [], _
  | _, Error _ -> ()
  | _, Ok file ->
    try
      let lines =
        entries
        |> List.map (fun e ->
          $"{e.at}\t{e.key}\t{e.version}\t{clean e.event}\t{clean e.target}\n")
        |> String.concat ""
      let fresh = not (File.Exists file)
      File.AppendAllText(file, lines)
      if fresh && (OperatingSystem.IsLinux() || OperatingSystem.IsMacOS()) then
        File.SetUnixFileMode(file, UnixFileMode.UserRead ||| UnixFileMode.UserWrite)
      if FileInfo(file).Length > maxLogBytes then
        let all = File.ReadAllLines file
        File.WriteAllLines(file, Array.skip (all.Length / 2) all)
    with _ ->
      ()

/// The log's entries for <param key>, newest first.
let logFor (paths : HostSecurity.ProtectedPaths) (key : Guid) : List<LogEntry> =
  match inPolicy paths logFileName with
  | Error _ -> []
  | Ok file ->
    try
      if not (File.Exists file) then
        []
      else
        File.ReadAllLines file
        |> Array.choose (fun line ->
          match line.Split '\t' with
          | [| at; k; version; event; target |] when k = string key ->
            Some
              { at = int64 at
                key = key
                version = int64 version
                event = event
                target = target }
          | _ -> None)
        |> Array.rev
        |> List.ofArray
    with _ ->
      []
