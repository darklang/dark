/// Boundary for guest code that accesses the operating system.
///
/// A scoped builtin builds a normalized `Operation` and passes it to
/// `perform`. `perform` derives the matching permission `Request`, checks it
/// against `Access`, and executes that same operation only when authorized.
/// This keeps authorization and execution in sync. Ambient effects and
/// deliberately unscoped `Native` builtins are checked by the interpreter
/// before their bodies run.
///
/// Host types are in `HostTypes`; host-owned subsystems live in the other
/// `Host*` modules. Keeping this module below `RuntimeTypes` avoids depending
/// on VM state.
module LibExecution.Host

open System.Runtime.InteropServices
open System.Threading.Tasks

open Prelude

module Permission = LibExecution.Permissions

// The boundary's vocabulary, under the name callers use for the door.
type Operation = HostTypes.Operation
type Response = HostTypes.Response
type FailureKind = HostTypes.FailureKind
type Failure = HostTypes.Failure
type Outcome = HostTypes.Outcome

// Keep construction inside the checked host even in optimized builds. Pure
// executions need no descriptor dictionaries or child-resource bookkeeping.
[<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
let createDescriptorSession () : HostDescriptors.Session =
  new HostDescriptors.Session(HostPosix.fdClose)

let createLazyDescriptorSession () : Lazy<HostDescriptors.Session> =
  lazy (createDescriptorSession ())

/// What the host decides once at startup, carried on the execution state (`ExecutionState.host`).
type Config =
  {
    /// The client guest HTTP goes through, with its guards.
    guestHttp : HostHttp.Profile
    /// The executable a worker runs, when it is not this one (the test runner's CLI).
    processLauncher : Option<string>
    /// The executable test workers run as, when it is not the launcher (`--cli-under-test`).
    cliUnderTest : Option<string>
    /// The rundir whose process table (`HostRegistry`) `ps` reads. `None` lists nothing.
    registry : Option<string>
    /// Every host operation and its outcome, once each, at the one choke point (`perform`).
    audit : Operation -> Outcome -> unit
    /// The store's data version, cheap enough to call five times a second, for the
    /// scheduler's `StoreChanged` poll and the spreads that check it. `None` never changes.
    storeVersion : Option<unit -> int64>
    /// The store's per-run settings (`exec.*` caps, spread, `trace.*`), read afresh on each
    /// call, so a run picks up a `config set` made after this process started. `None` keeps the
    /// state's own.
    settings : Option<unit -> Map<string, string>>
    /// The policy directory and package store guest file operations may never touch.
    protectedPaths : HostSecurity.ProtectedPaths
  }

  static member defaults(protectedPaths : HostSecurity.ProtectedPaths) : Config =
    { guestHttp = HostHttp.defaultGuest
      processLauncher = None
      cliUnderTest = None
      registry = None
      audit = fun _ _ -> ()
      storeVersion = None
      settings = None
      protectedPaths = protectedPaths }

// ── response extractors ───────────────────────────────────────────────────────
// A builtin knows which shape its operation produces; anything else is an
// interpreter bug, not a guest-visible error.

let private unexpected (response : Response) : 'a =
  Exception.raiseInternal "unexpected host response" [ "got", response ]

let expectBytes (response : Response) : byte[] =
  match response with
  | Response.Bytes bytes -> bytes
  | other -> unexpected other

let expectPath (response : Response) : string =
  match response with
  | Response.Path path -> path
  | other -> unexpected other

let expectEnvValue (response : Response) : Option<string> =
  match response with
  | Response.EnvValue value -> value
  | other -> unexpected other

let expectEnvEntries (response : Response) : List<string * string> =
  match response with
  | Response.EnvEntries entries -> entries
  | other -> unexpected other

let expectHttpServerHandle (response : Response) : int64 =
  match response with
  | Response.HttpServerHandle handle -> handle
  | other -> unexpected other

let expectHttp
  (response : Response)
  : Result<HostTypes.HttpResponse, HostTypes.HttpRequestError> =
  match response with
  | Response.Http result -> result
  | other -> unexpected other

let expectHttpStream
  (response : Response)
  : Result<HostTypes.HttpStreamHead, HostTypes.HttpRequestError> =
  match response with
  | Response.HttpStream result -> result
  | other -> unexpected other

let expectDescriptor (response : Response) : bigint =
  match response with
  | Response.Fd fd -> bigint fd
  | Response.Descriptor token -> token
  | other -> unexpected other

let expectOffset (response : Response) : int64 =
  match response with
  | Response.Offset offset -> offset
  | other -> unexpected other

let expectWritten (response : Response) : int =
  match response with
  | Response.Written count -> count
  | other -> unexpected other

let expectOptionalText (response : Response) : Option<string> =
  match response with
  | Response.OptionalText text -> text
  | other -> unexpected other

// ── failures ──────────────────────────────────────────────────────────────────

/// A kernel failure. ENOENT, EPERM and EACCES carry the same numbers on Linux
/// and macOS, so the kind can be read off the errno.
let failureOfErrno (errno : int, message : string) : Failure =
  let kind =
    match errno with
    | 2 -> FailureKind.NotFound
    | 1
    | 13 -> FailureKind.OsAccessDenied
    | _ -> FailureKind.Other
  { kind = kind; errno = errno; message = message }

// HTTP listeners remain host-owned until a checked bind returns. An opaque
// handle keeps HostTypes transport-shaped for a future process boundary.
let private httpServerListeners =
  System.Collections.Concurrent.ConcurrentDictionary<int64, System.Net.HttpListener>()

let mutable private nextHttpServerHandle = 0L

let takeHttpServerListener (handle : int64) : System.Net.HttpListener =
  match httpServerListeners.TryRemove handle with
  | true, listener -> listener
  | false, _ ->
    Exception.raiseInternal
      "unknown or already-claimed HTTP server handle"
      [ "handle", string handle ]

let private startHttpListener
  (hosts : List<string>)
  (port : int)
  : Result<System.Net.HttpListener, System.Net.HttpListenerException> =
  let listener = new System.Net.HttpListener()
  for host in hosts do
    listener.Prefixes.Add($"http://{host}:{port}/")
  try
    listener.Start()
    Ok listener
  with :? System.Net.HttpListenerException as e ->
    listener.Close()
    Error e

// .NET's own HttpListener, which Linux and macOS use, can't listen on IPv6: a prefix can't name
// an IPv6 address, and `*` binds 0.0.0.0 only. So IPv6 gets a socket of its own, and each
// connection on it is relayed to the listener on IPv4.

/// The header a relayed request carries its own Host in: the listener answers a loopback Host only,
/// or cuts an IPv6 one short.
let relayedHostHeader = "X-Dark-Host"

/// Listeners reached through a relay that rewrites Host.
let private hostRewritten =
  System.Collections.Concurrent.ConcurrentDictionary<System.Net.HttpListener, unit>()

let isHostRewritten (listener : System.Net.HttpListener) : bool =
  hostRewritten.ContainsKey listener

/// The head of a request, up to its blank line, and what was read past it. None when the
/// connection closes first or sends more than <param buffer> holds.
let rec private readHeadInto
  (stream : System.Net.Sockets.NetworkStream)
  (buffer : byte[])
  (read : int)
  (token : System.Threading.CancellationToken)
  : Task<Option<byte[] * byte[]>> =
  task {
    let! n =
      stream.ReadAsync(
        System.Memory<byte>(buffer, read, buffer.Length - read),
        token
      )
    let read = read + n
    let ends =
      if n = 0 then
        -1
      else
        System.Text.Encoding.Latin1.GetString(buffer, 0, read).IndexOf "\r\n\r\n"
    if ends >= 0 then return Some(buffer[.. ends + 3], buffer[ends + 4 .. read - 1])
    elif n = 0 || read = buffer.Length then return None
    else return! readHeadInto stream buffer read token
  }

/// A request's head, within 64 KiB and 30 s.
let private readHead
  (stream : System.Net.Sockets.NetworkStream)
  : Task<Option<byte[] * byte[]>> =
  task {
    use timeout = new System.Threading.CancellationTokenSource(30_000)
    try
      return! readHeadInto stream (Array.zeroCreate 65536) 0 timeout.Token
    with _ ->
      return None
  }

/// <param head> sent to <param authority> on loopback: its own Host moved to `relayedHostHeader`,
/// and the connection closed after one answer, since the next request would carry the old Host.
let private rewriteHead (head : byte[]) (authority : string) : byte[] =
  let lines =
    System.Text.Encoding.Latin1.GetString(head).Split("\r\n")
    |> Array.filter (fun l -> l <> "")
    |> List.ofArray
  let named (name : string) (line : string) =
    line.StartsWith(name + ":", System.StringComparison.OrdinalIgnoreCase)
  match lines with
  | [] -> head
  | requestLine :: headers ->
    let host =
      headers
      |> List.tryFind (named "Host")
      |> Option.map (fun l -> l.Substring(5).Trim())
    let kept =
      headers
      |> List.filter (fun l ->
        not (named "Host" l || named "Connection" l || named relayedHostHeader l))
    let added =
      [ $"Host: {authority}"; "Connection: close" ]
      @ (host |> Option.map (fun h -> $"{relayedHostHeader}: {h}") |> Option.toList)
    (requestLine :: kept @ added |> String.concat "\r\n") + "\r\n\r\n"
    |> System.Text.Encoding.Latin1.GetBytes

/// Relay one connection to <param target>, both ways, until the listener's side closes.
let private relay
  (client : System.Net.Sockets.Socket)
  (target : System.Net.IPEndPoint)
  (rewriteTo : Option<string>)
  : Task =
  task {
    use client = client
    use upstream =
      new System.Net.Sockets.Socket(
        target.AddressFamily,
        System.Net.Sockets.SocketType.Stream,
        System.Net.Sockets.ProtocolType.Tcp
      )
    try
      do! upstream.ConnectAsync target
      use fromClient = new System.Net.Sockets.NetworkStream(client)
      use toListener = new System.Net.Sockets.NetworkStream(upstream)
      let! started =
        match rewriteTo with
        | None -> Task.FromResult true
        | Some authority ->
          task {
            match! readHead fromClient with
            | None -> return false
            | Some(head, rest) ->
              do! toListener.WriteAsync(rewriteHead head authority)
              do! toListener.WriteAsync(rest)
              return true
          }
      if started then
        let upload =
          task {
            try
              do! fromClient.CopyToAsync toListener
              upstream.Shutdown System.Net.Sockets.SocketShutdown.Send
            with _ ->
              ()
          }
        do! toListener.CopyToAsync fromClient
        // closing a socket with a read pending resets it, dropping what is still unsent: end
        // the answer, and wait for the client to hang up first
        client.Shutdown System.Net.Sockets.SocketShutdown.Send
        let! _ = Task.WhenAny(upload, Task.Delay 30_000)
        ()
    with _ ->
      ()
  }
  :> Task

/// Accept on <param front> and relay each connection to <param target>, until <param listener>
/// stops; then close <param front>.
let private relayFrom
  (front : System.Net.Sockets.Socket)
  (target : System.Net.IPEndPoint)
  (rewriteTo : Option<string>)
  (listener : System.Net.HttpListener)
  : unit =
  task {
    try
      while listener.IsListening do
        let! client = front.AcceptAsync()
        relay client target rewriteTo |> ignore<Task>
    with _ ->
      ()
  }
  |> ignore<Task<unit>>
  task {
    while listener.IsListening do
      do! Task.Delay 500
    front.Close()
    hostRewritten.TryRemove listener |> ignore<bool * unit>
  }
  |> ignore<Task<unit>>

/// A socket listening on <param address>, IPv6 only.
let private listenV6
  (address : System.Net.IPAddress)
  (port : int)
  : Result<System.Net.Sockets.Socket, System.Net.HttpListenerException> =
  let socket =
    new System.Net.Sockets.Socket(
      System.Net.Sockets.AddressFamily.InterNetworkV6,
      System.Net.Sockets.SocketType.Stream,
      System.Net.Sockets.ProtocolType.Tcp
    )
  try
    socket.DualMode <- false
    socket.Bind(System.Net.IPEndPoint(address, port))
    socket.Listen 512
    Ok socket
  with :? System.Net.Sockets.SocketException as e ->
    socket.Close()
    Error(System.Net.HttpListenerException(int e.SocketErrorCode, e.Message))

/// Every address, IPv4 and IPv6, on <param port>; IPv4 alone where IPv6 can't be bound.
let private startDualStack
  (port : int)
  : Result<System.Net.HttpListener, System.Net.HttpListenerException> =
  match startHttpListener [ "*" ] port with
  | Error e -> Error e
  | Ok listener when System.OperatingSystem.IsWindows() -> Ok listener
  | Ok listener ->
    match listenV6 System.Net.IPAddress.IPv6Any port with
    | Error _ -> Ok listener
    | Ok front ->
      // the listener cuts Host at its first ':', so an IPv6 Host is rewritten here too
      hostRewritten.TryAdd(listener, ()) |> ignore<bool>
      relayFrom
        front
        (System.Net.IPEndPoint(System.Net.IPAddress.Loopback, port))
        (Some $"127.0.0.1:{port}")
        listener
      Ok listener

/// One IPv6 address on <param port>: the listener sits on a free loopback port, and Host is
/// rewritten on the way, since a loopback listener answers no other Host.
let private startOnV6
  (address : System.Net.IPAddress)
  (port : int)
  : Result<System.Net.HttpListener, System.Net.HttpListenerException> =
  let rec onFreePort (tries : int) =
    let probe = new System.Net.Sockets.TcpListener(System.Net.IPAddress.Loopback, 0)
    probe.Start()
    let inner = (probe.LocalEndpoint :?> System.Net.IPEndPoint).Port
    probe.Stop()
    match startHttpListener [ "127.0.0.1" ] inner with
    | Error _ when tries > 0 -> onFreePort (tries - 1)
    | started -> started |> Result.map (fun l -> l, inner)
  match listenV6 address port with
  | Error e -> Error e
  | Ok front ->
    match onFreePort 10 with
    | Error e ->
      front.Close()
      Error e
    | Ok(listener, inner) ->
      hostRewritten.TryAdd(listener, ()) |> ignore<bool>
      relayFrom
        front
        (System.Net.IPEndPoint(System.Net.IPAddress.Loopback, inner))
        (Some $"127.0.0.1:{inner}")
        listener
      Ok listener

let private bindHttpServer
  (address : string)
  (port : int)
  : Result<Response, int * string> =
  let started =
    match address with
    | "0.0.0.0" -> startHttpListener [ "*" ] port
    | "::" -> startDualStack port
    // HttpListener matches the Host header and binds `localhost` on ::1, so a 127.0.0.1
    // server answered http://localhost:N with its own 404. Serve both, or just the one
    // asked for when ::1 can't be bound
    | "127.0.0.1"
    | "localhost" ->
      match startHttpListener [ "127.0.0.1"; "localhost" ] port with
      | Ok listener -> Ok listener
      | Error _ -> startHttpListener [ address ] port
    | _ ->
      match System.Net.IPAddress.TryParse address with
      | true, ip when
        ip.AddressFamily = System.Net.Sockets.AddressFamily.InterNetworkV6
        ->
        startOnV6 ip port
      | _ -> startHttpListener [ address ] port
  match started with
  | Ok listener ->
    let handle = System.Threading.Interlocked.Increment(&nextHttpServerHandle)
    if httpServerListeners.TryAdd(handle, listener) then
      Ok(Response.HttpServerHandle handle)
    else
      listener.Close()
      Error(-1, "could not allocate an HTTP server handle")
  | Error e ->
    let inUse =
      List.contains e.ErrorCode [ 98; 48; 183; 32 ]
      || e.Message.Contains("Address already in use")
      || e.Message.Contains("address already in use")
    if inUse then
      Error(
        e.ErrorCode,
        $"port {port} is already in use — something else is listening there. "
        + "Stop it, or serve on another port."
      )
    else
      Error(e.ErrorCode, $"couldn't listen on port {port}: {e.Message}")

/// An exception out of an execution. `HostPosix.openSafely` reports an open
/// failure as a `Win32Exception` carrying the errno, so on Linux every file
/// read that fails comes through here that way; read the kind off the errno
/// as `failureOfErrno` does, or ENOENT and EACCES both collapse into `Other`.
/// A .NET exception has no errno to report.
let private classify (e : exn) : Failure =
  match e with
  | :? System.ComponentModel.Win32Exception as e ->
    failureOfErrno (e.NativeErrorCode, e.Message)
  | _ ->
    let kind =
      match e with
      | :? System.IO.FileNotFoundException
      | :? System.IO.DirectoryNotFoundException -> FailureKind.NotFound
      | :? System.UnauthorizedAccessException -> FailureKind.OsAccessDenied
      | _ -> FailureKind.Other
    { kind = kind; errno = -1; message = e.Message }

// ── input normalization ───────────────────────────────────────────────────────

/// Whether the file at `path` has been written since `since`. For a resume's stale-read warning
/// (`Interpreter.ReplayPolicy`); a path that is not a file answers false.
let fileChangedSince (path : string) (since : System.DateTime) : bool =
  try
    System.IO.File.Exists path && System.IO.File.GetLastWriteTimeUtc path > since
  with _ ->
    false


/// The path used by both the permission check and the filesystem call:
/// lexically resolved, then with every symlinked ancestor replaced by its
/// target (`Permissions.FilePath`), so `/tmp/x` on macOS is checked and
/// opened as `/private/tmp/x`. Resolving once here prevents relative-path or
/// link tricks from splitting the checked target from the used target; an
/// ancestor that could not be resolved stays a link and is rejected below.
let normalizeFilePath (path : string) : string =
  try
    HostSecurity.FilePath.canonicalAncestors path
  with _ ->
    path

/// Resolve the file itself for a read. Check and open this captured path,
/// never the original link; the no-follow open refuses any later link swap.
/// A resolution failure must be returned without opening its diagnostic path.
let normalizeFileReadPath (path : string) : HostSecurity.FilePath.ReadTarget =
  try
    HostSecurity.FilePath.readTarget path
  with error ->
    { path = normalizeFilePath path; failure = Some(22, error.Message) }

/// After normalization no resolvable ancestor is a link; one that still is
/// (dangling, cyclic, inaccessible) must not reach an OS API. Fail-closed for
/// inaccessible path components as well. On POSIX this pre-check is advisory:
/// the POSIX host adapter walks the directories again with O_NOFOLLOW at operation
/// time, so a link swapped in between is met and refused there. On Windows
/// the .NET calls run behind this check alone.
let private pathContainsLink (includeFinal : bool) (path : string) : bool =
  try
    let full = System.IO.Path.GetFullPath path
    let root = System.IO.Path.GetPathRoot full
    if System.String.IsNullOrWhiteSpace root then
      true
    else
      let parts =
        full
          .Substring(root.Length)
          .Split(
            [| System.IO.Path.DirectorySeparatorChar
               System.IO.Path.AltDirectorySeparatorChar |],
            System.StringSplitOptions.RemoveEmptyEntries
          )
      let parts =
        if includeFinal || parts.Length = 0 then
          parts
        else
          Array.take (parts.Length - 1) parts
      let mutable current = root
      let mutable linked = false
      for part in parts do
        if not linked then
          current <- System.IO.Path.Combine(current, part)
          try
            let attributes = System.IO.File.GetAttributes current
            linked <- attributes.HasFlag(System.IO.FileAttributes.ReparsePoint)
          with
          | :? System.IO.FileNotFoundException
          | :? System.IO.DirectoryNotFoundException -> ()
          | _ -> linked <- true
      linked
  with _ ->
    true

/// Resolve a program name the way the OS would: absolute and
/// separator-containing paths lexically, bare names against PATH. Both the
/// permission check and the spawn receive this result, so lookup cannot
/// diverge from execution.
let private resolveExecutable (program : string) : string =
  let containsSeparator =
    program.Contains System.IO.Path.DirectorySeparatorChar
    || program.Contains System.IO.Path.AltDirectorySeparatorChar
  if System.IO.Path.IsPathFullyQualified program || containsSeparator then
    System.IO.Path.GetFullPath program
  else
    let path =
      System.Environment.GetEnvironmentVariable "PATH"
      |> Option.ofObj
      |> Option.defaultValue ""
    let candidates =
      path.Split(System.IO.Path.PathSeparator)
      |> Array.toList
      |> List.map (fun dir -> System.IO.Path.Combine(dir, program))
    match List.tryFind System.IO.File.Exists candidates with
    | Some candidate -> System.IO.Path.GetFullPath candidate
    | None -> program

/// Checks paths that are always protected, regardless of the final-component
/// symlink rule.
let private protectedPathGuard
  (paths : HostSecurity.ProtectedPaths)
  (write : bool)
  (path : string)
  : Option<string> =
  if write && HostSecurity.canAffectPolicyPath paths path then
    Some
      $"permission denied: mutating `{path}` could replace protected host policy state"
  elif not write && HostSecurity.isPolicyPath paths path then
    Some $"permission denied: `{path}` is protected host policy state"
  elif HostSecurity.isPackageDbPath paths path then
    Some $"permission denied: `{path}` is the host-owned package store"
  else
    None

/// Guards shared by every filesystem operation. Produce the complete error
/// message, or None to proceed.
let fileGuard
  (paths : HostSecurity.ProtectedPaths)
  (write : bool)
  (path : string)
  : Option<string> =
  match protectedPathGuard paths write path with
  | Some message -> Some message
  | None when pathContainsLink true path ->
    Some
      $"permission request rejected: filesystem path contains a symlink or reparse point: {path}"
  | None -> None

/// Operations on a directory entry itself (readlink/unlink/rename) may name a
/// symlink as their final component without following it. Ancestor links are
/// still rejected, as are protected policy and package-store paths.
let private fileEntryGuard
  (paths : HostSecurity.ProtectedPaths)
  (write : bool)
  (path : string)
  : Option<string> =
  match protectedPathGuard paths write path with
  | Some message -> Some message
  | None when pathContainsLink false path ->
    Some
      $"permission request rejected: filesystem path contains a symlink or reparse point: {path}"
  | None -> None

// ── resolution ────────────────────────────────────────────────────────────────

/// The execution half of an operation: runs only after its checks pass. An
/// `Error` is an OS-level failure the guest sees as a Result; an exception
/// is classified into the same shape by `perform`.
type private Execute =
  /// On the thread that asked.
  | Now of (unit -> Result<Response, Failure>)
  /// On the pool, so the thread that asked is free meanwhile.
  | Pooled of (unit -> Result<Response, Failure>)
  /// Asynchronous already.
  | Later of (unit -> Task<Result<Response, Failure>>)

/// What `perform` needs to know about one operation: the exact requests to
/// check (each with the description used in denial messages), and how to
/// execute it. Most operations check one request; a read-write POSIX
/// operation checks two; one authorized elsewhere checks none.
type private Resolved =
  { checks : List<Permission.Request * string>; execute : Execute }

let private rejected (message : string) : string =
  $"permission request rejected: {message}"

/// Collect an operation's requests in order, rejecting on the first
/// malformed one, and pair them with its execution.
let private withChecks
  (checks : List<Result<Permission.Request, string> * string>)
  (execute : Execute)
  : Result<Resolved, string> =
  let rec collect acc remaining =
    match remaining with
    | [] -> Ok { checks = List.rev acc; execute = execute }
    | (Error message, _) :: _ -> Error(rejected message)
    | (Ok request, resource) :: rest -> collect ((request, resource) :: acc) rest
  collect [] checks

/// Environment variables readable without an `env-read` grant. Each is not a secret and is needed
/// under deny-all: the permission prompt has to know its terminal, and whether anyone is there.
let terminalConventions : Set<string> = Set.ofList [ "TERM"; "CI" ]

/// Run without further permission checks; still audited.
let private unchecked (execute : Execute) : Result<Resolved, string> =
  Ok { checks = []; execute = execute }

/// A synchronous execution that cannot fail short of an exception.
let private produce (make : unit -> Response) : Execute = Now(fun () -> Ok(make ()))

/// A synchronous execution whose failure is an (errno, message) pair — a
/// POSIX call, or a spawn that can time out.
let private attempt (call : unit -> Result<Response, int * string>) : Execute =
  Now(fun () -> call () |> Result.mapError failureOfErrno)

/// An execution that waits on another OS process (a run to completion, a
/// round of input and output): on the pool, so the thread that asked, which
/// is a scheduler's when a Dark process asked, is free to run its other
/// processes meanwhile. A file or POSIX call is not moved: those finish in
/// microseconds and the hop would cost more than the wait.
let private blocking (call : unit -> Result<Response, int * string>) : Execute =
  Pooled(fun () -> call () |> Result.mapError failureOfErrno)

let private unitOk
  (result : Result<unit, int * string>)
  : Result<Response, int * string> =
  result |> Result.map (fun () -> Response.Unit)

let private fileCheck
  (access : Permission.AccessKind)
  (path : string)
  : Result<Permission.Request, string> * string =
  let verb = if access = Permission.AccessKind.Write then "writing" else "reading"
  // Callers have resolved the path they will use. Re-resolving it here could
  // check a different target, especially for a descriptor held across a rename.
  let request = Permission.Request.fileAtResolvedPath access path
  (request, $"{verb} `{path}`")

let private envCheck
  (access : Permission.AccessKind)
  (name : string)
  : Result<Permission.Request, string> * string =
  let verb = if access = Permission.AccessKind.Write then "setting" else "reading"
  (Permission.Request.env access name, $"{verb} env `{name}`")

/// An empty path names nothing, so it fails as the OS fails it (ENOENT), with nothing to check.
/// Every guard below would otherwise refuse it: no full path resolves from it.
let private emptyPath : Result<Resolved, string> =
  unchecked (Now(fun () -> Error(failureOfErrno (2, "No such file or directory"))))

/// Normalize and guard a path before its requests are built; the
/// continuation receives the normalized path both the check and the OS call
/// use.
let private guarded
  (paths : HostSecurity.ProtectedPaths)
  (write : bool)
  (rawPath : string)
  (resolve : string -> Result<Resolved, string>)
  : Result<Resolved, string> =
  let path = normalizeFilePath rawPath
  if rawPath = "" then
    emptyPath
  else
    match fileGuard paths write path with
    | Some message -> Error message
    | None -> resolve path

let private guardedEntry
  (paths : HostSecurity.ProtectedPaths)
  (write : bool)
  (rawPath : string)
  (resolve : string -> Result<Resolved, string>)
  : Result<Resolved, string> =
  let path = normalizeFilePath rawPath
  if rawPath = "" then
    emptyPath
  else
    match fileEntryGuard paths write path with
    | Some message -> Error message
    | None -> resolve path

/// For an operation that moves or removes a directory ENTRY -- rename, rmdir,
/// unlink, delete -- refuse an ancestor of the package store: moving the
/// directory that contains the store carries the store with it, to a path the
/// exact-match guard does not know. Only these operations get the ancestor
/// rule. A `mkdir` or `chmod` naming an existing ancestor cannot displace the
/// store, and refusing them would break `mkdir -p` under every ancestor, as
/// the policy directory's broader rule already does under `$HOME`.
let private mutatingEntry
  (paths : HostSecurity.ProtectedPaths)
  (rawPath : string)
  (proceed : unit -> Result<Resolved, string>)
  : Result<Resolved, string> =
  let path = normalizeFilePath rawPath
  if rawPath = "" then
    emptyPath
  elif HostSecurity.canAffectPackageDbPath paths path then
    Error
      $"permission denied: mutating `{path}` could move or replace the host-owned package store"
  else
    proceed ()

let private resolveFile
  (paths : HostSecurity.ProtectedPaths)
  (access : Permission.AccessKind)
  (rawPath : string)
  (execute : string -> Execute)
  : Result<Resolved, string> =
  guarded paths (access = Permission.AccessKind.Write) rawPath (fun path ->
    withChecks [ fileCheck access path ] (execute path))

/// A .NET file mutation: the write request, then a unit result.
let private unitFile
  (paths : HostSecurity.ProtectedPaths)
  (rawPath : string)
  (action : string -> unit)
  : Result<Resolved, string> =
  resolveFile paths Permission.AccessKind.Write rawPath (fun path ->
    produce (fun () ->
      action path
      Response.Unit))

let private posixPath
  (paths : HostSecurity.ProtectedPaths)
  (access : Permission.AccessKind)
  (rawPath : string)
  (call : string -> Result<Response, int * string>)
  : Result<Resolved, string> =
  resolveFile paths access rawPath (fun path -> attempt (fun () -> call path))

/// Like `posixPath`, but the syscall operates on the final directory entry
/// rather than following it. This is what makes readlink and unlink usable
/// without allowing symlinked ancestors.
let private posixEntry
  (paths : HostSecurity.ProtectedPaths)
  (access : Permission.AccessKind)
  (rawPath : string)
  (call : string -> Result<Response, int * string>)
  : Result<Resolved, string> =
  guardedEntry paths (access = Permission.AccessKind.Write) rawPath (fun path ->
    withChecks [ fileCheck access path ] (attempt (fun () -> call path)))

/// mkstemp/mkdtemp create a random sibling of the prefix, so authorizing the
/// prefix would check a different path from the one used. Authorize and guard
/// the containing directory, which necessarily contains the generated entry.
let private posixTemp
  (paths : HostSecurity.ProtectedPaths)
  (rawPrefix : string)
  (call : string -> Result<Response, int * string>)
  : Result<Resolved, string> =
  let prefix = normalizeFilePath rawPrefix
  match System.IO.Path.GetDirectoryName prefix |> Option.ofObj with
  | None -> Error(rejected "temporary path has no containing directory")
  | Some directory ->
    guarded paths true directory (fun directory ->
      withChecks
        [ fileCheck Permission.AccessKind.Write directory ]
        (attempt (fun () -> call prefix)))

/// Reading stdin is the `stdin` grant; any other descriptor is a raw POSIX operation.
let private descriptorCheck
  (fd : HostTypes.FileDescriptor)
  : Result<Permission.Request, string> * string =
  match fd with
  | HostTypes.FileDescriptor.Raw 0 -> (Ok Permission.Request.stdin, "stdin")
  | _ -> (Permission.Request.native "raw POSIX operation", "raw POSIX operation")

/// Raw descriptors and process state require Native at this boundary too.
/// Do not rely solely on a builtin's coarse effect metadata: scoped handle
/// continuations will eventually enter this boundary without that gate.
let private native
  (call : unit -> Result<Response, int * string>)
  : Result<Resolved, string> =
  withChecks
    [ (Permission.Request.native "raw POSIX operation", "raw POSIX operation") ]
    (attempt call)

/// The spawn is authorized against the real program. Confining the child at
/// the OS level (a launcher wrapper) is the deferred OS-sandbox layer's job,
/// not this runtime-authorization boundary's.
let private resolveProcess
  (program : string)
  (args : List<string>)
  (execute : string -> List<string> -> Execute)
  : Result<Resolved, string> =
  let resolved = resolveExecutable program
  if System.IO.Path.IsPathFullyQualified resolved then
    withChecks
      [ (Permission.Request.processSpawn resolved args, $"running `{program}`") ]
      (execute resolved args)
  else
    // A bare name PATH does not hold. There is no program to authorize, so this
    // is ENOENT, the Result error a missing absolute path also gets, rather than
    // a rejection raised for the unresolved name. Nothing runs, and whether a
    // name is on PATH was already visible in the denial for one that is.
    unchecked (attempt (fun () -> Error(2, $"command not found: {program}")))

/// Validate an HTTP request against its profile; a validation failure is a
/// guest-visible typed error that completes immediately, a valid one checks
/// the exact method + canonical URI before any network IO. A loopback URL the guard refuses goes
/// through when <param access> has a rule naming that host exactly.
let private resolveHttp
  (access : Permission.Access)
  (profile : HostHttp.Profile)
  (method : string)
  (url : string)
  (headers : List<string * string>)
  (error : HostTypes.HttpRequestError -> Response)
  (execute : HostHttp.Profile -> string -> Execute)
  : Result<Resolved, string> =
  let prepared =
    match HostHttp.prepare profile method url headers with
    | Error(HostTypes.HttpRequestError.BadUrl HostTypes.HttpBadUrl.Loopback) as refused ->
      let opened = HostHttp.loopbackOpened profile
      match HostHttp.prepare opened method url headers with
      | Ok canonicalUri ->
        match Permission.Request.http method canonicalUri with
        | Ok request when Permission.Access.namesHttpHost request access ->
          Ok(opened, canonicalUri)
        | _ -> refused |> Result.map (fun uri -> profile, uri)
      | Error _ -> refused |> Result.map (fun uri -> profile, uri)
    | other -> other |> Result.map (fun uri -> profile, uri)
  match prepared with
  | Error typedError -> unchecked (produce (fun () -> error typedError))
  | Ok(profile, canonicalUri) ->
    withChecks
      [ (Permission.Request.http method canonicalUri,
         $"{method.ToUpperInvariant()} {HostTypes.redactUrl canonicalUri}") ]
      (execute profile canonicalUri)

// The POSIX twins mirror the checks their builtins performed inline: the
// read-grade guard and a read request for chdir, a write check on the link
// path for symlink creation, and read-write for every mutating path op. The
// raw handle and process-state ops also check Native here, independently of
// the interpreter's ambient builtin gate.
let private rawDescriptor =
  function
  | HostTypes.FileDescriptor.Raw fd -> fd
  | HostTypes.FileDescriptor.Scoped _ ->
    Exception.raiseInternal "scoped descriptor escaped normalization" []

let private resolvePosix
  (paths : HostSecurity.ProtectedPaths)
  (session : Option<HostDescriptors.Session>)
  (op : HostTypes.PosixOp)
  : Result<Resolved, string> =
  let read = Permission.AccessKind.Read
  let write = Permission.AccessKind.Write
  let queue fd =
    match session with
    | None -> Response.Fd fd
    | Some owner ->
      owner.Register
        { fd = fd; paths = []; processes = []; reads = true; writes = false }
      |> Response.Descriptor
  match op with
  | HostTypes.PosixOp.InotifyInit1 flags ->
    unchecked (attempt (fun () -> HostPosix.inotifyInit1 flags |> Result.map queue))
  | HostTypes.PosixOp.Kqueue ->
    unchecked (attempt (fun () -> HostPosix.kqueue () |> Result.map queue))
  | HostTypes.PosixOp.KeventVnode(fd, changes, capacity, timeout) ->
    let changes =
      changes
      |> List.map (fun (source, flags, mask) -> rawDescriptor source, flags, mask)
    withChecks
      [ (Permission.Request.native "raw POSIX operation", "raw POSIX operation")
        (Ok Permission.Request.clock, "waiting for vnode events") ]
      (blocking (fun () ->
        HostPosix.keventVnode (rawDescriptor fd) changes capacity timeout
        |> Result.map (fun bytes ->
          session
          |> Option.iter (fun owner ->
            owner.WatchDescriptors(
              rawDescriptor fd,
              changes |> List.map (fun (source, _, _) -> source)
            ))
          Response.Bytes bytes)))
  | HostTypes.PosixOp.InotifyAddWatch(fd, path, mask) ->
    guarded paths false path (fun path ->
      withChecks
        [ fileCheck read path
          (Permission.Request.native "raw POSIX operation", "raw POSIX operation") ]
        (attempt (fun () ->
          HostPosix.inotifyAddWatch (rawDescriptor fd) path mask
          |> Result.map (fun wd ->
            session
            |> Option.iter (fun owner -> owner.WatchPath(rawDescriptor fd, path))
            Response.Written wd))))
  | HostTypes.PosixOp.Ppoll(fds, timeout)
  | HostTypes.PosixOp.PollDarwin(fds, timeout) ->
    let darwin =
      match op with
      | HostTypes.PosixOp.PollDarwin _ -> true
      | _ -> false
    withChecks
      [ (Permission.Request.native "raw POSIX operation", "raw POSIX operation")
        (Ok Permission.Request.clock, "waiting for descriptor events") ]
      (blocking (fun () ->
        HostPosix.pollDescriptors
          darwin
          (fds |> List.map (fun (fd, events) -> rawDescriptor fd, events))
          timeout
        |> Result.map Response.Bytes))
  | HostTypes.PosixOp.Chdir path ->
    resolveFile paths read path (fun path ->
      attempt (fun () -> HostPosix.chdir path |> unitOk))
  | HostTypes.PosixOp.Mkdir(path, mode) ->
    posixPath paths write path (fun path -> HostPosix.mkdir path mode |> unitOk)
  | HostTypes.PosixOp.Rmdir path ->
    mutatingEntry paths path (fun () ->
      posixPath paths write path (HostPosix.rmdir >> unitOk))
  | HostTypes.PosixOp.Unlink path ->
    mutatingEntry paths path (fun () ->
      posixEntry paths write path (HostPosix.unlink >> unitOk))
  | HostTypes.PosixOp.UnlinkAt(path, flags) ->
    mutatingEntry paths path (fun () ->
      posixEntry paths write path (fun path ->
        HostPosix.unlinkAt path flags |> unitOk))
  | HostTypes.PosixOp.Rename(oldPath, newPath) ->
    // Rename mutates both directory entries without following either final
    // symlink. Each endpoint therefore needs a write rule, and neither may be
    // an ancestor of the package store.
    mutatingEntry paths oldPath (fun () ->
      mutatingEntry paths newPath (fun () ->
        guardedEntry paths true oldPath (fun oldPath ->
          guardedEntry paths true newPath (fun newPath ->
            withChecks
              [ fileCheck write oldPath; fileCheck write newPath ]
              (attempt (fun () -> HostPosix.rename oldPath newPath |> unitOk))))))
  | HostTypes.PosixOp.Chmod(path, mode) ->
    posixPath paths write path (fun path -> HostPosix.chmod path mode |> unitOk)
  | HostTypes.PosixOp.UtimensAt(path, a, an, m, mn) ->
    posixPath paths write path (fun path ->
      HostPosix.utimensAt path a an m mn |> unitOk)
  | HostTypes.PosixOp.SetattrlistTimes(path, a, an, m, mn) ->
    posixPath paths write path (fun path ->
      HostPosix.setattrlistTimes path a an m mn |> unitOk)
  | HostTypes.PosixOp.Symlink(target, linkPath) ->
    // The target is data stored in the link, not a resource being accessed;
    // creating the link is a write at linkPath.
    resolveFile paths write linkPath (fun linkPath ->
      attempt (fun () -> HostPosix.symlink target linkPath |> unitOk))
  | HostTypes.PosixOp.ReadlinkBytes(path, count) ->
    posixEntry paths read path (fun path ->
      HostPosix.readlinkBytes path count |> Result.map Response.Bytes)
  | HostTypes.PosixOp.Mkstemp prefix ->
    posixTemp paths prefix (HostPosix.mkstemp >> Result.map Response.FdPath)
  | HostTypes.PosixOp.Mkdtemp prefix ->
    posixTemp paths prefix (HostPosix.mkdtemp >> Result.map Response.Path)
  | HostTypes.PosixOp.ListDir path ->
    posixPath paths read path (HostPosix.listDir >> Result.map Response.Entries)
  | HostTypes.PosixOp.Stat path ->
    posixPath paths read path (HostPosix.stat >> Result.map Response.StatInfo)
  | HostTypes.PosixOp.StatBuffer path ->
    posixPath paths read path (HostPosix.statBuffer >> Result.map Response.Bytes)
  | HostTypes.PosixOp.DirectoryBytes(fd, count) ->
    native (fun () ->
      HostPosix.directoryBytes (rawDescriptor fd) count |> Result.map Response.Bytes)
  | HostTypes.PosixOp.CopyFileRange(source, destination, count) ->
    native (fun () ->
      HostPosix.copyFileRange
        (rawDescriptor source)
        (rawDescriptor destination)
        count
      |> Result.map Response.Offset)
  | HostTypes.PosixOp.CloneFile(source, destination) ->
    native (fun () ->
      HostPosix.cloneFile (rawDescriptor source) (rawDescriptor destination)
      |> unitOk)
  | HostTypes.PosixOp.FclonefileAt(source, destination, flags) ->
    guarded paths true destination (fun path ->
      withChecks
        [ fileCheck write path
          (Permission.Request.native "raw POSIX operation", "raw POSIX operation") ]
        (attempt (fun () ->
          HostPosix.fclonefileAt (rawDescriptor source) path flags |> unitOk)))
  | HostTypes.PosixOp.Ftruncate(fd, length) ->
    native (fun () -> HostPosix.ftruncate (rawDescriptor fd) length |> unitOk)
  | HostTypes.PosixOp.Fsync fd ->
    native (fun () -> HostPosix.fsync (rawDescriptor fd) |> unitOk)
  | HostTypes.PosixOp.Fchmod(fd, mode) ->
    native (fun () -> HostPosix.fchmod (rawDescriptor fd) mode |> unitOk)
  | HostTypes.PosixOp.Fstat fd ->
    native (fun () ->
      HostPosix.fstat (rawDescriptor fd) |> Result.map Response.Bytes)
  | HostTypes.PosixOp.Getentropy count ->
    unchecked (
      attempt (fun () -> HostPosix.getentropy count |> Result.map Response.Bytes)
    )
  | HostTypes.PosixOp.ClockGettime clock ->
    withChecks
      [ (Ok Permission.Request.clock, "reading clock") ]
      (attempt (fun () -> HostPosix.clockGettime clock |> Result.map Response.Bytes))
  | HostTypes.PosixOp.Gettimeofday ->
    withChecks
      [ (Ok Permission.Request.clock, "reading clock") ]
      (attempt (fun () -> HostPosix.gettimeofday () |> Result.map Response.Bytes))
  | HostTypes.PosixOp.MachAbsoluteTime ->
    withChecks
      [ (Ok Permission.Request.clock, "reading clock") ]
      (attempt (fun () -> HostPosix.machAbsoluteTime () |> Result.map Response.Bytes))
  | HostTypes.PosixOp.MachTimebaseInfo ->
    withChecks
      [ (Ok Permission.Request.clock, "reading clock") ]
      (attempt (fun () -> HostPosix.machTimebaseInfo () |> Result.map Response.Bytes))
  | HostTypes.PosixOp.Nanosleep(seconds, nanos) ->
    withChecks
      [ (Ok Permission.Request.clock, "sleeping") ]
      (blocking (fun () ->
        let rc, remaining = HostPosix.nanosleep seconds nanos
        Ok(Response.KernelSleep(rc, remaining))))
  | HostTypes.PosixOp.UnameBytes ->
    unchecked (
      attempt (fun () -> HostPosix.unameBytes () |> Result.map Response.Bytes)
    )
  | HostTypes.PosixOp.SysctlBytes(mib, count) ->
    let run () = HostPosix.sysctlBytes mib count |> Result.map Response.Bytes
    // These are the host facts exposed by Sys. Other sysctl keys can expose
    // process/environment data and require unscoped Native authority.
    if List.contains mib [ [ 1; 1 ]; [ 1; 10 ]; [ 6; 1 ]; [ 6; 3 ] ] then
      unchecked (attempt run)
    else
      native run
  | HostTypes.PosixOp.SchedGetaffinity(pid, count) ->
    let run () = HostPosix.schedGetaffinity pid count |> Result.map Response.Bytes
    if pid = 0 then unchecked (attempt run) else native run
  | HostTypes.PosixOp.Pread(fd, count, offset) ->
    native (fun () ->
      HostPosix.pread (rawDescriptor fd) count offset |> Result.map Response.Bytes)
  | HostTypes.PosixOp.Pwrite(fd, bytes, offset) ->
    native (fun () ->
      HostPosix.pwrite (rawDescriptor fd) bytes offset
      |> Result.map Response.Written)
  | HostTypes.PosixOp.Open(path, flags, mode) ->
    let opened (path : string) (fd : int) : Response =
      match session with
      | None -> Response.Fd fd
      | Some owner ->
        let accessMode = flags &&& 3
        let token =
          owner.Register
            { fd = fd
              paths = [ path ]
              processes = []
              reads =
                accessMode = HostPosix.O_RDONLY || accessMode = HostPosix.O_RDWR
              writes =
                accessMode = HostPosix.O_WRONLY || accessMode = HostPosix.O_RDWR }
        Response.Descriptor token
    let accessMode = flags &&& 3
    let reads, writes = HostPosix.openAccess flags
    if not reads && not writes then
      Error(rejected $"unsupported open access mode: {accessMode}")
    elif path = "" then
      emptyPath
    else
      let originalPath = normalizeFilePath path
      let path, resolutionFailure =
        if reads && not writes && flags &&& HostPosix.O_NOFOLLOW = 0 then
          let target = normalizeFileReadPath path
          target.path, target.failure
        else
          originalPath, None
      let protectedPath =
        match protectedPathGuard paths writes originalPath with
        | Some message -> Some message
        | None when path <> originalPath -> protectedPathGuard paths writes path
        | None -> None
      match protectedPath with
      | Some message -> Error message
      | None ->
        // Authorize the resolved target and keep it on the descriptor. The
        // kernel still refuses links in this path, including ones swapped in
        // after resolution. Writes and explicit O_NOFOLLOW keep the link path.
        withChecks
          [ if reads then fileCheck read path
            if writes then fileCheck write path ]
          (attempt (fun () ->
            match resolutionFailure with
            | Some failure -> Error failure
            | None -> HostPosix.openFile path flags mode |> Result.map (opened path)))
  | HostTypes.PosixOp.GetcwdBytes count ->
    // Knowing the working directory's path does not grant access to its contents.
    unchecked (
      attempt (fun () -> HostPosix.getcwdBytes count |> Result.map Response.Bytes)
    )
  | HostTypes.PosixOp.FcntlGetPath fd ->
    // A directory may have been renamed since open. Check the returned path
    // as well as the descriptor's original grant before releasing any bytes.
    match HostPosix.fcntlGetPath (rawDescriptor fd) with
    | Error e -> native (fun () -> Error e)
    | Ok bytes ->
      let length =
        bytes |> Array.tryFindIndex ((=) 0uy) |> Option.defaultValue bytes.Length
      let path = System.Text.Encoding.UTF8.GetString(bytes, 0, length)
      guarded paths false path (fun path ->
        withChecks
          [ (Permission.Request.native "raw POSIX operation", "raw POSIX operation")
            fileCheck read path ]
          (produce (fun () -> Response.Bytes bytes)))
  | HostTypes.PosixOp.Kill(pid, signal) ->
    native (fun () -> HostPosix.kill pid signal |> unitOk)
  | HostTypes.PosixOp.FdRead(fd, count) ->
    let read () =
      HostPosix.fdRead (rawDescriptor fd) count |> Result.map Response.Bytes
    // a wait goes to the pool, so a scheduler runs its other processes meanwhile
    let execute =
      if HostPosix.readable (rawDescriptor fd) then attempt read else blocking read
    withChecks [ descriptorCheck fd ] execute
  | HostTypes.PosixOp.Poll(fd, timeoutMs) ->
    let poll () =
      HostPosix.pollWithin (rawDescriptor fd) timeoutMs
      |> Result.map (fun ready -> Response.Bytes(if ready then [| 1uy |] else [||]))
    let execute =
      if timeoutMs = 0 || HostPosix.readable (rawDescriptor fd) then
        attempt poll
      else
        blocking poll
    withChecks [ descriptorCheck fd ] execute
  | HostTypes.PosixOp.FdSeek(fd, offset, whence) ->
    withChecks
      [ descriptorCheck fd ]
      (attempt (fun () ->
        HostPosix.fdSeek (rawDescriptor fd) offset whence
        |> Result.map Response.Offset))
  | HostTypes.PosixOp.FdWrite(fd, data) ->
    native (fun () ->
      HostPosix.fdWrite (rawDescriptor fd) data |> Result.map Response.Written)
  | HostTypes.PosixOp.FdClose fd ->
    native (fun () -> HostPosix.fdClose (rawDescriptor fd) |> unitOk)
  | HostTypes.PosixOp.Flock(fd, operation) ->
    native (fun () -> HostPosix.flock (rawDescriptor fd) operation |> unitOk)
  | HostTypes.PosixOp.FileOwner path ->
    posixPath paths read path (HostPosix.fileOwner >> Result.map Response.Text)
  | HostTypes.PosixOp.HomeDir home ->
    // Darklang selected a candidate; exposing it still requires path authorization.
    resolveFile paths read home (fun home ->
      produce (fun () -> Response.OptionalText(Some home)))

let private httpProfile (config : Config) (profile : HostTypes.HttpProfile) =
  match profile with
  | HostTypes.HttpProfile.Guest -> config.guestHttp

let private resolve
  (config : Config)
  (access : Permission.Access)
  (op : Operation)
  : Result<Resolved, string> =
  let read = Permission.AccessKind.Read
  let paths = config.protectedPaths
  match op with
  | Operation.FileRead path ->
    // Symlink rejection is atomic with the open: openat2(RESOLVE_NO_SYMLINKS)
    // on Linux, the O_NOFOLLOW directory walk elsewhere on POSIX.
    resolveFile paths read path (fun path ->
      produce (fun () -> Response.Bytes(HostPosix.readAllBytes path)))
  | Operation.FileWrite(path, contents) ->
    unitFile paths path (fun path -> HostPosix.writeAllBytes path contents)
  | Operation.FileAppendText(path, content) ->
    unitFile paths path (fun path -> HostPosix.appendAllText path content)
  | Operation.FileDelete path ->
    mutatingEntry paths path (fun () ->
      if HostPosix.isPosix then
        resolveFile paths Permission.AccessKind.Write path (fun path ->
          attempt (fun () -> HostPosix.unlink path |> unitOk))
      else
        unitFile paths path System.IO.File.Delete)
  | Operation.FileStat path ->
    resolveFile paths read path (fun path ->
      if HostPosix.isPosix then
        attempt (fun () ->
          HostPosix.statEntry path
          |> Result.map (fun (exists, isDirectory) ->
            Response.Stat(exists, isDirectory)))
      else
        produce (fun () ->
          let isDirectory =
            try
              (System.IO.File.GetAttributes path)
                .HasFlag(System.IO.FileAttributes.Directory)
            with _ ->
              false
          let exists =
            System.IO.File.Exists path || System.IO.Directory.Exists path
          Response.Stat(exists, isDirectory)))
  | Operation.DirectoryCurrent ->
    unchecked (
      produce (fun () -> Response.Path(System.IO.Directory.GetCurrentDirectory()))
    )
  | Operation.DirectoryList path ->
    resolveFile paths read path (fun path ->
      if HostPosix.isPosix then
        attempt (fun () ->
          HostPosix.listDir path
          |> Result.map (fun names ->
            names
            |> List.map (fun name -> System.IO.Path.Combine(path, name))
            |> Response.Entries))
      else
        produce (fun () ->
          System.IO.Directory.EnumerateFileSystemEntries path
          |> Seq.toList
          |> Response.Entries))
  | Operation.CurrentExecutablePath ->
    // The answer is a path, so it is a read of that path.
    let path = HostProcess.currentExecutablePath ()
    resolveFile paths read path (fun path -> produce (fun () -> Response.Path path))
  | Operation.ProcessLauncherPath ->
    withChecks
      [ (Permission.Request.native "process launcher", "finding the process launcher") ]
      (attempt (fun () ->
        Ok(
          Response.Path(
            HostProcess.cliUnderTestPath config.cliUnderTest config.processLauncher
          )
        )))
  | Operation.RuntimeHash ->
    // Public runtime identity, like the build hash or CPU count. Callers cannot
    // choose a path or read file contents through this operation.
    unchecked (attempt (fun () -> Ok(Response.Text(HostProcess.runtimeHash ()))))
  | Operation.EnvGet name when terminalConventions.Contains name ->
    unchecked (
      produce (fun () ->
        System.Environment.GetEnvironmentVariable name
        |> Option.ofObj
        |> Response.EnvValue)
    )
  | Operation.EnvGet name ->
    withChecks
      [ envCheck read name ]
      (produce (fun () ->
        System.Environment.GetEnvironmentVariable name
        |> Option.ofObj
        |> Response.EnvValue))
  | Operation.EnvList ->
    withChecks
      [ (Ok Permission.Request.envList, "reading the environment") ]
      (produce (fun () ->
        System.Environment.GetEnvironmentVariables()
        |> Seq.cast<System.Collections.DictionaryEntry>
        |> Seq.map (fun kv -> (string kv.Key, string kv.Value))
        |> Seq.toList
        |> Response.EnvEntries))
  | Operation.HttpRequest(profile, method, url, headers, body, timeoutMs, decompress) ->
    resolveHttp
      access
      (httpProfile config profile)
      method
      url
      headers
      (Error >> Response.Http)
      (fun profile uri ->
        Later(fun () ->
          task {
            let! result =
              HostHttp.send profile method uri headers body timeoutMs decompress
            return Ok(Response.Http result)
          }))
  | Operation.HttpStreamOpen(profile,
                             method,
                             url,
                             headers,
                             body,
                             timeoutMs,
                             decompress) ->
    resolveHttp
      access
      (httpProfile config profile)
      method
      url
      headers
      (Error >> Response.HttpStream)
      (fun profile uri ->
        Later(fun () ->
          task {
            let! result =
              HostHttp.openStream
                profile
                method
                uri
                headers
                body
                timeoutMs
                decompress
            return Ok(Response.HttpStream result)
          }))
  | Operation.HttpServerBind(address, port) ->
    withChecks
      [ (Permission.Request.httpServer address port,
         $"binding HTTP server {address}:{port}") ]
      (attempt (fun () ->
        match Permission.Request.serverAddress address with
        | Error message -> Error(-1, message)
        | Ok address when
          System.OperatingSystem.IsWindows()
          && address <> "0.0.0.0"
          && address <> "::"
          ->
          Error(
            -1,
            "Address-scoped HTTP binding is not supported by the Windows listener"
          )
        | Ok address -> bindHttpServer address port))
  | Operation.Posix op -> resolvePosix paths None op
  | Operation.ChildStart _
  | Operation.ChildDescriptors _
  | Operation.ChildPoll _
  | Operation.ChildWait _
  | Operation.ChildKill _
  | Operation.ChildClose _
  | Operation.ChildClosePort _
  | Operation.ChildBufferGet _
  | Operation.ChildBufferSet _ ->
    Error "child operation requires execution ownership"
  | Operation.FileSnapshot prepare ->
    withChecks
      [ (Permission.Request.native "file snapshot", "preparing a file snapshot") ]
      (attempt (fun () ->
        Ok(Response.FileSnapshot(HostProcess.fileSnapshot prepare))))
  | Operation.ProcessRunInWorkspace(prefix, prepare, timeoutMs) ->
    withChecks
      [ (Permission.Request.native "child process", "running a supervised process") ]
      (Later(fun () ->
        Task.Run<Result<Response, Failure>>(fun () ->
          task {
            let! outcome =
              HostProcess.runInWorkspace
                (HostProcess.processLauncherPath config.processLauncher)
                prefix
                prepare
                timeoutMs
            return
              outcome
              |> Result.map Response.WorkspaceProcessOutcome
              |> Result.mapError failureOfErrno
          })))

// ── perform ───────────────────────────────────────────────────────────────────

/// Every request in order; the first denial that stands decides. The
/// suggested fix comes structurally from the denied request, which already
/// encodes the exact access (read vs write).
let private firstDenial
  (access : Permission.Access)
  (checks : List<Permission.Request * string>)
  : Option<Outcome> =
  checks
  |> List.tryPick (fun (request, resource) ->
    Permission.Access.decide request access
    |> Option.map (fun denial ->
      Outcome.Denied(
        denial.layer,
        denial.reason,
        resource,
        Permission.Request.suggestRule request,
        request
      )))

let private outcomeOf (result : Result<Response, Failure>) : Outcome =
  match result with
  | Ok response -> Outcome.Success response
  | Error failure -> Outcome.Failed failure

/// A call that is not asynchronous, on this thread.
let private executeHere (run : Execute) : Outcome =
  match run with
  | Now call
  | Pooled call ->
    try
      outcomeOf (call ())
    with e ->
      Outcome.Failed(classify e)
  | Later _ -> Exception.raiseInternal "an asynchronous call cannot run in place" []

let private execute (run : Execute) : Task<Outcome> =
  match run with
  | Now _ -> Task.FromResult(executeHere run)
  | Pooled _ -> Task.Run(fun () -> executeHere run)
  | Later call ->
    task {
      try
        let! result = Task.offLoop call
        return outcomeOf result
      with e ->
        return Outcome.Failed(classify e)
    }

/// A tab has no processes and no listening sockets, and the .NET exceptions for both are
/// unreadable: `dark serve` reported `SystemNetHttpListener_PlatformNotSupported`, and
/// running a program
/// surfaced an internal error with a .NET stack. Refuse here instead, with the text a person
/// should read. `HostPosix` already does this for POSIX calls it cannot make (errno 38,
/// "not available in the browser").
///
/// Only what genuinely cannot work. Files, directories and environment variables work in the
/// browser against emscripten's in-memory filesystem (descriptor calls through `HostPosix`'s
/// managed table, the rest through `System.IO`), nothing of it survives a reload, and HTTP
/// requests work over `fetch` for hosts that allow it.
let private browserRefusal (op : Operation) : Option<Outcome> =
  if not (System.OperatingSystem.IsBrowser()) then
    None
  else
    match op with
    | Operation.ChildStart _
    | Operation.ChildDescriptors _
    | Operation.ChildPoll _
    | Operation.ChildWait _
    | Operation.ChildKill _
    | Operation.ChildClose _
    | Operation.ChildClosePort _
    | Operation.ChildBufferGet _
    | Operation.ChildBufferSet _ ->
      Some(
        Outcome.Rejected
          "running another program is not available in the browser: a tab has no processes"
      )
    // A failure rather than a rejection: `serve` already answers a failed bind with a
    // Result error, which the CLI prints. A rejection raises, and at the interactive
    // prompt a raise from a command ends the session, so the refusal took the tab with it.
    | Operation.HttpServerBind _ ->
      Some(
        Outcome.Failed
          { kind = FailureKind.Other
            errno = 38
            message =
              "serving HTTP is not available in the browser: a tab cannot listen on a "
              + "port. A page can still make requests, so Http client calls do work here." }
      )
    | _ -> None


type private KernelOs =
  | Linux
  | Darwin

/// The one table of kernel operations that exist on only one OS. Elsewhere an allowed call fails
/// with that host's ENOSYS instead of reaching the kernel, so a package fn over one runs on every
/// OS and fails as Unsupported where the OS lacks it.
let private onlyOn (op : HostTypes.PosixOp) : Option<KernelOs> =
  match op with
  | HostTypes.PosixOp.UtimensAt _
  | HostTypes.PosixOp.CopyFileRange _
  | HostTypes.PosixOp.CloneFile _
  | HostTypes.PosixOp.UnameBytes
  | HostTypes.PosixOp.SchedGetaffinity _
  | HostTypes.PosixOp.ClockGettime _
  | HostTypes.PosixOp.InotifyInit1 _
  | HostTypes.PosixOp.InotifyAddWatch _
  | HostTypes.PosixOp.Ppoll _
  | HostTypes.PosixOp.GetcwdBytes _ -> Some Linux
  | HostTypes.PosixOp.SetattrlistTimes _
  | HostTypes.PosixOp.FclonefileAt _
  | HostTypes.PosixOp.SysctlBytes _
  | HostTypes.PosixOp.MachAbsoluteTime
  | HostTypes.PosixOp.MachTimebaseInfo
  | HostTypes.PosixOp.PollDarwin _
  | HostTypes.PosixOp.Kqueue
  | HostTypes.PosixOp.KeventVnode _
  | HostTypes.PosixOp.FcntlGetPath _ -> Some Darwin
  | _ -> None

let private hostKernelOs : Option<KernelOs> =
  if System.OperatingSystem.IsMacOS() then Some Darwin
  elif System.OperatingSystem.IsLinux() then Some Linux
  else None

let private otherOsRefusal (op : Operation) : Option<Outcome> =
  match op, hostKernelOs with
  | Operation.Posix posix, Some host ->
    match onlyOn posix with
    | Some os when os <> host ->
      Some(Outcome.Failed(failureOfErrno (HostPosix.ENOSYS, "not on this OS")))
    | _ -> None
  | _ -> None


type private DescriptorRight =
  | Read
  | Write
  | Metadata
  | Cleanup

let private descriptorUses (op : HostTypes.PosixOp) =
  let read fd = [ fd, Read ]
  let write fd = [ fd, Write ]
  match op with
  | HostTypes.PosixOp.FclonefileAt(source, _, _) -> read source
  | HostTypes.PosixOp.KeventVnode(queue, changes, _, _) ->
    (queue, Metadata) :: (changes |> List.map (fun (fd, _, _) -> fd, Read))
  | HostTypes.PosixOp.InotifyAddWatch(fd, _, _) -> [ fd, Metadata ]
  | HostTypes.PosixOp.Ppoll(fds, _)
  | HostTypes.PosixOp.PollDarwin(fds, _) ->
    fds |> List.map (fun (fd, _) -> fd, Metadata)
  | HostTypes.PosixOp.FdRead(fd, _)
  | HostTypes.PosixOp.Poll(fd, _)
  | HostTypes.PosixOp.DirectoryBytes(fd, _)
  | HostTypes.PosixOp.Pread(fd, _, _) -> read fd
  | HostTypes.PosixOp.FdWrite(fd, _)
  | HostTypes.PosixOp.Pwrite(fd, _, _)
  | HostTypes.PosixOp.Ftruncate(fd, _)
  | HostTypes.PosixOp.Fchmod(fd, _) -> write fd
  | HostTypes.PosixOp.Fstat fd
  | HostTypes.PosixOp.Fsync fd
  | HostTypes.PosixOp.FcntlGetPath fd
  | HostTypes.PosixOp.FdSeek(fd, _, _)
  | HostTypes.PosixOp.Flock(fd, _) -> [ fd, Metadata ]
  | HostTypes.PosixOp.FdClose fd -> [ fd, Cleanup ]
  | HostTypes.PosixOp.CopyFileRange(source, destination, _)
  | HostTypes.PosixOp.CloneFile(source, destination) ->
    [ source, Read; destination, Write ]
  | _ -> []

let private mapDescriptors map (op : HostTypes.PosixOp) =
  match op with
  | HostTypes.PosixOp.FclonefileAt(source, destination, flags) ->
    HostTypes.PosixOp.FclonefileAt(map source, destination, flags)
  | HostTypes.PosixOp.KeventVnode(queue, changes, capacity, timeout) ->
    HostTypes.PosixOp.KeventVnode(
      map queue,
      changes |> List.map (fun (fd, flags, mask) -> map fd, flags, mask),
      capacity,
      timeout
    )
  | HostTypes.PosixOp.InotifyAddWatch(fd, path, mask) ->
    HostTypes.PosixOp.InotifyAddWatch(map fd, path, mask)
  | HostTypes.PosixOp.Ppoll(fds, timeout) ->
    HostTypes.PosixOp.Ppoll(
      fds |> List.map (fun (fd, events) -> map fd, events),
      timeout
    )
  | HostTypes.PosixOp.PollDarwin(fds, timeout) ->
    HostTypes.PosixOp.PollDarwin(
      fds |> List.map (fun (fd, events) -> map fd, events),
      timeout
    )
  | HostTypes.PosixOp.FdRead(fd, n) -> HostTypes.PosixOp.FdRead(map fd, n)
  | HostTypes.PosixOp.Poll(fd, ms) -> HostTypes.PosixOp.Poll(map fd, ms)
  | HostTypes.PosixOp.DirectoryBytes(fd, n) ->
    HostTypes.PosixOp.DirectoryBytes(map fd, n)
  | HostTypes.PosixOp.Pread(fd, n, offset) ->
    HostTypes.PosixOp.Pread(map fd, n, offset)
  | HostTypes.PosixOp.FdWrite(fd, data) -> HostTypes.PosixOp.FdWrite(map fd, data)
  | HostTypes.PosixOp.Pwrite(fd, data, offset) ->
    HostTypes.PosixOp.Pwrite(map fd, data, offset)
  | HostTypes.PosixOp.Ftruncate(fd, n) -> HostTypes.PosixOp.Ftruncate(map fd, n)
  | HostTypes.PosixOp.Fchmod(fd, n) -> HostTypes.PosixOp.Fchmod(map fd, n)
  | HostTypes.PosixOp.Fstat fd -> HostTypes.PosixOp.Fstat(map fd)
  | HostTypes.PosixOp.Fsync fd -> HostTypes.PosixOp.Fsync(map fd)
  | HostTypes.PosixOp.FcntlGetPath fd -> HostTypes.PosixOp.FcntlGetPath(map fd)
  | HostTypes.PosixOp.FdSeek(fd, offset, whence) ->
    HostTypes.PosixOp.FdSeek(map fd, offset, whence)
  | HostTypes.PosixOp.Flock(fd, operation) ->
    HostTypes.PosixOp.Flock(map fd, operation)
  | HostTypes.PosixOp.FdClose fd -> HostTypes.PosixOp.FdClose(map fd)
  | HostTypes.PosixOp.CopyFileRange(source, destination, n) ->
    HostTypes.PosixOp.CopyFileRange(map source, map destination, n)
  | HostTypes.PosixOp.CloneFile(source, destination) ->
    HostTypes.PosixOp.CloneFile(map source, map destination)
  | _ -> op

let private invalidDescriptor =
  Outcome.Failed
    { kind = FailureKind.Other
      errno = 9
      message = "descriptor is closed, foreign, or incompatible with its open mode" }

/// Called under the descriptor leases; they cannot be closed or reused until the
/// syscall completes. Current access is checked on every use, not just open.
///
/// Returns checks for both retained descriptor resources and the operation.
/// Both must be allowed by the current invocation.
let private resolveSessionPosix
  (paths : HostSecurity.ProtectedPaths)
  (session : Option<HostDescriptors.Session>)
  (op : HostTypes.PosixOp)
  : Result<List<Permission.Request * string> * Resolved, Outcome> =
  let uses = descriptorUses op
  let rec collect checks bindings raw remaining =
    match remaining with
    | [] -> Ok(checks, bindings, raw)
    | (HostTypes.FileDescriptor.Raw _, _) :: rest ->
      collect checks bindings true rest
    | (HostTypes.FileDescriptor.Scoped token, right) :: rest ->
      match session |> Option.bind (fun owner -> owner.Find token) with
      | None -> Error invalidDescriptor
      | Some entry ->
        let compatible =
          match right with
          | Read -> entry.reads
          | Write -> entry.writes
          | Metadata
          | Cleanup -> true
        if not compatible then
          Error invalidDescriptor
        else
          let checks =
            match right with
            | Cleanup -> checks
            | _ ->
              let access =
                match right with
                | Read -> Permission.AccessKind.Read
                | Write -> Permission.AccessKind.Write
                | Metadata ->
                  if entry.writes then
                    Permission.AccessKind.Write
                  else
                    Permission.AccessKind.Read
                | Cleanup ->
                  Exception.raiseInternal "cleanup has no resource check" []
              (entry.paths |> List.map (fileCheck access))
              @ (entry.processes
                 |> List.map (fun (program, args) ->
                   Permission.Request.processSpawn program args,
                   $"using child `{program}`"))
              @ checks
          collect checks (Map.add token entry.fd bindings) raw rest
  // A scoped queue cannot retain authority for an unowned raw vnode: its
  // checked path is unknown. Fully raw calls remain available behind Native.
  let unownedVnode =
    match op with
    | HostTypes.PosixOp.KeventVnode(HostTypes.FileDescriptor.Scoped _, changes, _, _) ->
      changes
      |> List.exists (function
        | HostTypes.FileDescriptor.Raw _, _, _ -> true
        | _ -> false)
    | _ -> false
  match
    (if unownedVnode then
       Error invalidDescriptor
     else
       collect [] Map.empty false uses)
  with
  | Error outcome -> Error outcome
  | Ok(checks, bindings, raw) ->
    let normalized =
      mapDescriptors
        (function
        | HostTypes.FileDescriptor.Raw fd -> HostTypes.FileDescriptor.Raw fd
        | HostTypes.FileDescriptor.Scoped token ->
          match Map.tryFind token bindings with
          | Some fd -> HostTypes.FileDescriptor.Raw fd
          | None -> Exception.raiseInternal "validated descriptor is missing" [])
        op
    match resolvePosix paths session normalized with
    | Error message -> Error(Outcome.Rejected message)
    | Ok resolved ->
      match withChecks (List.rev checks) resolved.execute with
      | Error message -> Error(Outcome.Rejected message)
      | Ok scoped ->
        let baseChecks =
          if uses <> [] && not raw then
            resolved.checks
            |> List.filter (fun (request, _) ->
              Permission.Request.effect request
              <> LibExecution.Effects.Effect.Native)
          else
            resolved.checks
        // Waiting for owned child IO is already authorized by that child's
        // retained executable/argv grant, just like the managed launcher was.
        // Raw descriptors and file/watch queues still require Clock. This keeps
        // Process.run usable under a narrow process-only policy.
        let ownedChildPoll =
          match op with
          | HostTypes.PosixOp.Ppoll(descriptors, _)
          | HostTypes.PosixOp.PollDarwin(descriptors, _) ->
            descriptors <> []
            && (descriptors
                |> List.forall (function
                  | HostTypes.FileDescriptor.Scoped token, _ ->
                    session
                    |> Option.bind (fun owner -> owner.Find token)
                    |> Option.exists (fun entry ->
                      entry.paths = [] && entry.processes <> [])
                  | _ -> false))
          | _ -> false
        let baseChecks =
          if ownedChildPoll then
            baseChecks
            |> List.filter (fun (request, _) ->
              Permission.Request.effect request <> LibExecution.Effects.Effect.Clock)
          else
            baseChecks
        let consumed () =
          match op, session with
          | HostTypes.PosixOp.FdClose(HostTypes.FileDescriptor.Scoped token),
            Some owner -> owner.Consume token
          | _ -> ()
        let execute =
          match resolved.execute with
          | Now call ->
            Now(fun () ->
              consumed ()
              call ())
          | Pooled call ->
            Pooled(fun () ->
              consumed ()
              call ())
          | Later call ->
            Later(fun () ->
              consumed ()
              call ())
        Ok(scoped.checks, { checks = baseChecks; execute = execute })

/// Check and perform one host operation, then audit it exactly once. Derives
/// the requests from the operation itself, checks them against the access,
/// and executes.
let private performWithSession
  (config : Config)
  (session : Option<HostDescriptors.Session>)
  (access : Permission.Access)
  (op : Operation)
  : Task<Outcome> =
  task {
    let! outcome =
      match browserRefusal op with
      | Some refused -> Task.FromResult refused
      | None ->
        match op with
        | Operation.ChildStart(program, args, inheritTerminal, env) ->
          match session with
          | None -> Task.FromResult invalidDescriptor
          | Some owner ->
            match
              resolveProcess program args (fun program args ->
                blocking (fun () ->
                  HostProcess.startChild program args inheritTerminal env
                  |> owner.RegisterChild
                  |> Response.ChildHandle
                  |> Ok))
            with
            | Error message -> Task.FromResult(Outcome.Rejected message)
            | Ok resolved ->
              match firstDenial access resolved.checks with
              | Some denied -> Task.FromResult denied
              | None -> execute resolved.execute
        | Operation.ChildWait handle ->
          let prepare () =
            match session |> Option.bind (fun owner -> owner.FindChild handle) with
            | None -> Error invalidDescriptor
            | Some entry ->
              match
                withChecks
                  [ Permission.Request.processSpawn
                      entry.child.program
                      entry.child.args,
                    $"waiting for child `{entry.child.program}`" ]
                  (produce (fun () -> Response.Unit))
              with
              | Error message -> Error(Outcome.Rejected message)
              | Ok resolved ->
                match firstDenial access resolved.checks with
                | Some denied -> Error denied
                | None -> Ok(HostProcess.prepareChildWait entry.child)
          Task.Run(fun () ->
            try
              let prepared =
                match session with
                | Some owner -> owner.WithChildLease(handle, prepare)
                | None -> prepare ()
              match prepared with
              | Error outcome -> outcome
              | Ok wait -> Outcome.Success(Response.ChildStatus(Some(wait ())))
            with e ->
              Outcome.Failed(classify e))
        | Operation.ChildDescriptors handle
        | Operation.ChildPoll handle
        | Operation.ChildKill handle
        | Operation.ChildClose handle
        | Operation.ChildClosePort(handle, _)
        | Operation.ChildBufferGet(handle, _)
        | Operation.ChildBufferSet(handle, _, _) ->
          let run () =
            match session |> Option.bind (fun owner -> owner.FindChild handle) with
            | None -> invalidDescriptor
            | Some entry ->
              let checks =
                match op with
                | Operation.ChildClose _
                | Operation.ChildClosePort _ -> []
                | _ ->
                  let request =
                    match
                      Permission.Request.processSpawn
                        entry.child.program
                        entry.child.args
                    with
                    | Ok request -> request
                    | Error message ->
                      Exception.raiseInternal
                        "invalid retained process grant"
                        [ "message", message ]
                  [ request, $"using child `{entry.child.program}`" ]
              match firstDenial access checks with
              | Some denied -> denied
              | None ->
                try
                  match op with
                  | Operation.ChildDescriptors _ ->
                    Outcome.Success(Response.ChildDescriptors entry.ports)
                  | Operation.ChildPoll _ ->
                    Outcome.Success(
                      Response.ChildStatus(HostProcess.pollChild entry.child)
                    )
                  | Operation.ChildKill _ ->
                    HostProcess.killChild entry.child
                    Outcome.Success Response.Unit
                  | Operation.ChildClose _ ->
                    session |> Option.iter (fun owner -> owner.CloseChild handle)
                    Outcome.Success Response.Unit
                  | Operation.ChildClosePort(_, index) ->
                    match session with
                    | Some owner ->
                      match owner.CloseChildPort(handle, index) with
                      | Ok() -> Outcome.Success Response.Unit
                      | Error(errno, message) ->
                        Outcome.Failed
                          { kind = FailureKind.Other
                            errno = errno
                            message = message }
                    | None -> invalidDescriptor
                  | Operation.ChildBufferGet(_, index) ->
                    if index < 0 || index > 1 then
                      invalidDescriptor
                    else
                      Outcome.Success(Response.Bytes entry.buffers[index])
                  | Operation.ChildBufferSet(_, index, bytes) ->
                    if index < 0 || index > 1 then
                      invalidDescriptor
                    else
                      entry.buffers[index] <- bytes
                      Outcome.Success Response.Unit
                  | _ -> Exception.raiseInternal "unexpected child operation" []
                with e ->
                  Outcome.Failed(classify e)
          Task.Run(fun () ->
            match session with
            | Some owner -> owner.WithChildLease(handle, run)
            | None -> run ())
        | Operation.Posix posix ->
          let resolve () = resolveSessionPosix config.protectedPaths session posix
          let denial (retained, resolved : Resolved) =
            match firstDenial access retained with
            | Some denied -> Some denied
            | None -> firstDenial access resolved.checks
          let run () =
            match resolve () with
            | Error outcome -> outcome
            | Ok((_, resolved) as prepared) ->
              match denial prepared |> Option.orElse (otherOsRefusal op) with
              | Some refused -> refused
              | None ->
                // POSIX adapters are synchronous. Keep the descriptor lease
                // through the kernel call, including close and multi-fd copy.
                executeHere resolved.execute
          let tokens =
            descriptorUses posix
            |> List.choose (function
              | HostTypes.FileDescriptor.Scoped token, _ -> Some token
              | _ -> None)
          if tokens <> [] then
            // Waiting reads/polls must not occupy the interpreter's execution
            // thread or serialize operations on unrelated owned descriptors.
            Task.Run(fun () ->
              match session with
              | Some owner -> owner.WithLeases(tokens, run)
              | None -> run ())
          else
            match resolve () with
            | Error outcome -> Task.FromResult outcome
            | Ok((_, resolved) as prepared) ->
              match denial prepared |> Option.orElse (otherOsRefusal op) with
              | Some refused -> Task.FromResult refused
              | None -> execute resolved.execute
        | _ ->
          match resolve config access op with
          | Error message -> Task.FromResult(Outcome.Rejected message)
          | Ok resolved ->
            match firstDenial access resolved.checks with
            | Some denied -> Task.FromResult denied
            | None -> execute resolved.execute
    try
      config.audit op outcome
    with _ ->
      () // auditing must never change the result of a host operation
    return outcome
  }

let perform config access op = performWithSession config None access op

let performInSession config session access op =
  performWithSession config (Some session) access op

// ── stream-handle continuations ───────────────────────────────────────────────
// Used by the HTTP client's DStream closures. The open operation already made
// the policy decision; chunk reads and disposal use the resulting host handle.

let httpStreamRead (handle : int64) (maxBytes : int) : Task<Option<byte[]>> =
  task {
    try
      return! Task.offLoop (fun () -> HostHttp.readChunk handle maxBytes)
    with e ->
      return
        Exception.raiseInternal "http stream read failed" [ "message", e.Message ]
  }

let httpStreamClose (handle : int64) : unit = HostHttp.closeStream handle

// ── host facts ────────────────────────────────────────────────────────────────

/// The platform value of one open() flag.
let openFlag (flag : HostTypes.OpenFlag) : int =
  match flag with
  | HostTypes.OpenFlag.ReadOnly -> HostPosix.O_RDONLY
  | HostTypes.OpenFlag.WriteOnly -> HostPosix.O_WRONLY
  | HostTypes.OpenFlag.ReadWrite -> HostPosix.O_RDWR
  | HostTypes.OpenFlag.Create -> HostPosix.O_CREAT
  | HostTypes.OpenFlag.Truncate -> HostPosix.O_TRUNC
  | HostTypes.OpenFlag.Append -> HostPosix.O_APPEND

/// The kernel's current window size for a terminal descriptor, as
/// (columns, rows). None when the descriptor is not a terminal, on Windows,
/// and on macOS, where the ioctl bridge is unsafe (see `HostPosix`).
let terminalWindowSize (fd : int) : Option<int64 * int64> =
  HostPosix.tryTerminalWindowSize fd

/// Put a terminal in raw mode, or back in the mode it started in (`HostPosix.terminalMode`).
/// Not checked: like the size, it is how the terminal is driven, not what is read from it.
let terminalMode (fd : int) (raw : bool) : Result<unit, int> =
  HostPosix.terminalMode fd raw |> Result.mapError fst

/// Trusted host-owned policy storage; never exposed as a Darklang builtin.
let syncPolicyDirectory (directory : string) : unit =
  HostPosix.syncDirectory directory

/// `performInSession` on `clock`. A virtual one answers clock reads and sleeps itself, under the
/// same checks, and stands still while any other operation is out, until its answer is back on
/// the loop.
let performOnClock
  (config : Config)
  (clock : HostClock.Clock)
  (session : HostDescriptors.Session)
  (access : Permission.Access)
  (op : Operation)
  : Task<Outcome> =
  match clock, op with
  | HostClock.Real, _ -> performInSession config session access op
  | HostClock.Virtual v, Operation.Posix posix when HostClock.answers posix ->
    task {
      let! outcome =
        match resolve config access op with
        | Error message -> Task.FromResult(Outcome.Rejected message)
        | Ok resolved ->
          match firstDenial access resolved.checks with
          | Some denied -> Task.FromResult denied
          | None -> HostClock.answer v posix |> Task.map Outcome.Success
      try
        config.audit op outcome
      with _ ->
        ()
      return outcome
    }
  | HostClock.Virtual v, _ ->
    v.Hold(fun () -> performInSession config session access op)
