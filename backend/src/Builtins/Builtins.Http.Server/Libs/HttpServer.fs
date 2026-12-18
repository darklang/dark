/// HTTP server builtin: starts a listener, hands every request to a Dark
/// handler fn, writes the response. All routing lives Dark-side.
module Builtins.Http.Server.Libs.HttpServer

open System
open System.IO
open System.Net
open System.Threading
open System.Threading.Tasks

open Prelude
open LibExecution.RuntimeTypes
open LibExecution.Builtin.Shortcuts
open LibExecution.Effects

module Dval = LibExecution.Dval
module Execution = LibExecution.Execution
module NR = LibExecution.RuntimeTypes.NameResolution
module Http = Builtins.Http.Server.Http
module AT = LibExecution.AnalysisTypes
module Tracing = LibDB.Tracing


/// Default request body cap (30 MB).
let defaultMaxBodyBytes : int64 = 30L * 1024L * 1024L

/// How long a request's handler may run before the server answers 504 and cancels it, when the
/// store's `http.requestTimeoutMs` is unset (30 s). 0 means no limit.
let defaultRequestTimeoutMs : int = 30_000

/// A server's handler time limit: its config's, else the store's `http.requestTimeoutMs`, else
/// 30 s. 0 is no limit.
let requestTimeoutFor
  (fromConfig : Option<int64>)
  (stored : unit -> Option<string>)
  : int =
  match fromConfig with
  | Some ms when ms >= 0L -> int (min ms (int64 System.Int32.MaxValue))
  | _ ->
    match stored () with
    | Some s ->
      match System.Int32.TryParse s with
      | true, n when n >= 0 -> n
      | _ -> defaultRequestTimeoutMs
    | None -> defaultRequestTimeoutMs

let private optionalInt64 (dv : Dval) : Option<int64> =
  match dv with
  | DEnum(_, _, _, "Some", [ DInt64 ms ]) -> Some ms
  | _ -> None

/// How long a stopping server waits for the requests it is already serving before it closes
/// anyway. Short enough that it exits on its own before a service manager gives up and kills it.
let drainGraceMs : int = 8_000


// ───────── pure stateless helpers ─────────

/// Read the request body up to `maxBytes`. Returns `Error()` when the
/// declared `Content-Length` exceeds the cap, OR when the actual stream
/// grows past it (covers chunked encoding where C-L is absent / -1).
let private readRequestBodyWithLimit
  (req : HttpListenerRequest)
  (maxBytes : int64)
  : Task<Result<byte[], unit>> =
  if req.ContentLength64 > maxBytes then
    Task.FromResult(Error())
  // A GET has no body. Without this arm, discovering that costs a read buffer, a `MemoryStream` and
  // its internal buffer, on every request.
  elif req.ContentLength64 = 0L then
    Task.FromResult(Ok [||])
  // A declared length means the size is known, so read straight into an array of exactly that size:
  // no MemoryStream, no copy out of it, no scratch buffer.
  elif req.ContentLength64 > 0L then
    task {
      let body = Array.zeroCreate (int req.ContentLength64)
      let mutable read = 0
      let mutable eof = false
      while read < body.Length && not eof do
        let! n = req.InputStream.ReadAsync(body, read, body.Length - read)
        if n = 0 then eof <- true else read <- read + n
      // A client that declared more than it sent gets what arrived.
      return Ok(if read = body.Length then body else Array.sub body 0 read)
    }
  else
    // Chunked, so the length is unknown (`ContentLength64` is -1) and it has to be accumulated.
    task {
      use ms = new MemoryStream()
      let buffer = Array.zeroCreate 8192
      let mutable totalRead = 0L
      let mutable keepReading = true
      let mutable overLimit = false
      while keepReading && not overLimit do
        let! n = req.InputStream.ReadAsync(buffer, 0, buffer.Length)
        if n = 0 then
          keepReading <- false
        else
          totalRead <- totalRead + int64 n
          if totalRead > maxBytes then
            overLimit <- true
          else
            do! ms.WriteAsync(buffer, 0, n)
      if overLimit then return Error() else return Ok(ms.ToArray())
    }


/// Bodies below this are left alone: gzip's own framing plus the header costs more than it saves,
/// and it makes every small response allocate a stream for nothing.
let private compressionFloor = 1024


/// Compress a response body IF the client asked for it, returning the body to send and the
/// `Content-Encoding` to declare.
///
/// **Brotli when offered, gzip otherwise.** Both were measured on a real sync page rather than chosen by
/// reputation, and the reason brotli wins here is specific: gzip's window is 32KB and a page is ~2.9MB,
/// so gzip cannot see that the same hashes and names recur throughout it. A large-window coder can.
///
///     raw          2,883,465
///     gzip         499,655   5.8x   14ms
///     brotli       280,064  10.3x   19ms
let private maybeCompress
  (req : HttpListenerRequest)
  (body : byte[])
  : byte[] * Option<string> =
  let accepts =
    match req.Headers["Accept-Encoding"] with
    | null -> ""
    | value -> value.ToLowerInvariant()

  let compressWith (makeStream : System.IO.Stream -> System.IO.Stream) : byte[] =
    use out = new System.IO.MemoryStream()

    (use coder = makeStream out
     coder.Write(body, 0, body.Length))

    out.ToArray()

  if body.Length < compressionFloor then
    body, None
  elif accepts.Contains "br" then
    let encode (out : System.IO.Stream) : System.IO.Stream =
      new System.IO.Compression.BrotliStream(
        out,
        System.IO.Compression.CompressionLevel.Optimal
      )

    compressWith encode, Some "br"
  elif accepts.Contains "gzip" then
    let encode (out : System.IO.Stream) : System.IO.Stream =
      new System.IO.Compression.GZipStream(
        out,
        System.IO.Compression.CompressionLevel.Fastest
      )

    compressWith encode, Some "gzip"
  else
    body, None


/// Flatten HttpListener's NameValueCollection into the (key, value) list
/// shape that `Http.Request` expects. Multi-value keys become multiple
/// entries.
let private extractHeaders (req : HttpListenerRequest) : List<string * string> =
  [ for key in req.Headers.AllKeys do
      if not (isNull key) then
        let values = req.Headers.GetValues(key)
        if not (isNull values) then for value in values -> key, value ]


/// HSTS, as `Stdlib.HttpServer.Middleware.standardHeaders` adds it.
let private hstsHeaderValue = "max-age=31536000; includeSubDomains"


/// A POST or PUT with neither a Content-Length nor a chunked body. `HttpListener` answers these
/// with its own 411 and closes the response, but still hands the request over.
let answeredWith411
  (method : string)
  (headers : System.Collections.Specialized.NameValueCollection)
  : bool =
  let chunked =
    match headers["Transfer-Encoding"] with
    | null -> false
    | te -> te.Trim().ToLowerInvariant() = "chunked"
  (String.equalsCaseInsensitive method "POST"
   || String.equalsCaseInsensitive method "PUT")
  && isNull headers["Content-Length"]
  && not chunked


/// The method and path for the log line and telemetry. Not the query, which may carry a token.
let private methodAndPath (ctx : HttpListenerContext) : string * string =
  let path =
    try
      ctx.Request.Url.AbsolutePath
    with _ ->
      "?"
  (ctx.Request.HttpMethod, path)

/// A line on the server's stderr: where the run that started it prints.
let private logLine (state : ExecutionState) (line : string) : unit =
  NonBlockingConsole.write None state.output NonBlockingConsole.Err (line + "\n")

/// A line on stderr for a response the server wrote itself (413, 500, 503, 504), whatever the
/// middleware: a handler's own responses are the middleware's to log
/// (`Stdlib.HttpServer.Middleware.logRequests`), and it never sees these. Never fails the request.
let private logRequest
  (state : ExecutionState)
  (ctx : HttpListenerContext)
  (status : int)
  (started : System.DateTime)
  : unit =
  try
    let durationMs = (System.DateTime.UtcNow - started).TotalMilliseconds |> int64
    let (methodStr, path) = methodAndPath ctx
    logLine state $"[HttpServer] {methodStr} {path} {status} {durationMs}ms"
  with _ ->
    ()

/// The `httpserver.request` telemetry event, for every request. Never fails the request.
let private requestEvent
  (ctx : HttpListenerContext)
  (status : int)
  (started : System.DateTime)
  : unit =
  try
    let durationMs = (System.DateTime.UtcNow - started).TotalMilliseconds |> int64
    let (methodStr, path) = methodAndPath ctx
    Telemetry.event
      "httpserver.request"
      [ "method", methodStr
        "path", path
        "status", string status
        "duration_ms", string durationMs ]
  with _ ->
    ()


// ───────── how a request finds its handler ─────────

/// A server that follows edits keeps a Dark value between requests and asks Dark, per request, which
/// handler to run. The DECISION is Dark's (`LanguageTools.Live`: did the store move, is the newest version
/// usable, else the last one that was); only the holding is here, because a Dark value cannot outlive
/// the call that made it and requests are separate calls.
///
/// `step : 's -> ('s * Result<Request -> Response, String>)`. Two requests in flight at once may both
/// run it against the same state and both write back; the step is idempotent (a poll and, at most, a
/// check of one declaration), so the race costs a repeated check and never a wrong answer.
type private LiveRouting =
  {
    step : Applicable
    mutable state : Dval
    /// The guest state built for the router hash last handed out, and the policy store it was built
    /// from. Rebuilt when the hash moves, since the router is the approval root and the root is a
    /// hash, and when the policy store changes, so an approval counts from the next request.
    mutable guest : Option<(Hash * LibDB.PolicyStore.Policies) * ExecutionState>
    /// The state the routing step runs under: the caller of `serve`, whose code the step is.
    /// `None` until `serve` sets it; the router's guest state is no place to run it.
    mutable stepState : Option<ExecutionState>
    /// `serve --live`: an open page reloads when the router it came from moves. `GET /__live` is an
    /// event stream that says so, and every HTML response carries the six-line script that listens.
    dev : bool
  }

type private Routing =
  /// One handler for the server's life. With the policy store the server's state was built from,
  /// the state is rebuilt for a request once the store has changed (an approval, a policy edit);
  /// without one (the tests' entry point), it runs under the state as given.
  | Fixed of Applicable * builtFrom : Option<LibDB.PolicyStore.Policies>
  | Live of LiveRouting

let private rootOf = LibDB.PolicyStore.rootOf

/// Use the router's saved approval if it has a name.
/// Instance denies and the caller's restrictions still take priority.
/// Anonymous handlers use the instance and caller's permissions.
let private guestStateFor
  (exeState : ExecutionState)
  (invokerAccess : LibExecution.Permissions.Access)
  (handler : Applicable)
  : ExecutionState =
  match rootOf handler with
  | [] ->
    let guest = LibDB.PolicyStore.guestState exeState.accountID [] exeState
    { guest with
        access =
          guest.access |> LibExecution.Permissions.Access.constrainBy invokerAccess }
  | roots -> LibDB.PolicyStore.rootState exeState invokerAccess roots

/// Whether <param store> is the policy store as it is now. The store is read through a cache that
/// hands back the same value until the file changes, so this is one stat and a reference check.
let private policyIsStill
  (paths : LibExecution.HostSecurity.ProtectedPaths)
  (store : LibDB.PolicyStore.Policies)
  : bool =
  obj.ReferenceEquals(store, LibDB.PolicyStore.get paths)

/// The state a fixed handler runs under. Once the policy store has changed since the server
/// started, the request runs under the policy as it is now; every request after a change pays for
/// that rebuild, which is a few map copies.
let private fixedState
  (serverState : ExecutionState)
  (invokerAccess : LibExecution.Permissions.Access)
  (handler : Applicable)
  (builtFrom : Option<LibDB.PolicyStore.Policies>)
  : ExecutionState =
  match builtFrom with
  | Some builtFrom when not (policyIsStill serverState.host.protectedPaths builtFrom) ->
    guestStateFor serverState invokerAccess handler
  | _ -> serverState

/// The guest state a live handler runs under: the one last built, while the router hash and the
/// policy store are what it was built for, and otherwise a new one, kept for the next request.
let private liveGuestState
  (serverState : ExecutionState)
  (invokerAccess : LibExecution.Permissions.Access)
  (live : LiveRouting)
  (handler : Applicable)
  : ExecutionState =
  let root = rootOf handler
  match live.guest, root with
  | Some((h, builtFrom), guest), [ hash ] when
    h = hash && policyIsStill serverState.host.protectedPaths builtFrom
    ->
    guest
  | _, _ ->
    // Read before building, so a change that lands during the build is seen next time.
    let builtFrom = LibDB.PolicyStore.get serverState.host.protectedPaths
    let guest = guestStateFor serverState invokerAccess handler
    live.guest <-
      (root |> List.tryHead |> Option.map (fun h -> ((h, builtFrom), guest)))
    guest

/// Which handler this request runs, and under what state. `Error` carries what Dark said when no
/// version is usable, which becomes a 503 rather than a crash.
let private resolveRouting
  (serverState : ExecutionState)
  (invokerAccess : LibExecution.Permissions.Access)
  (routing : Routing)
  : Task<Result<ExecutionState * Applicable, string>> =
  task {
    match routing with
    | Fixed(handler, builtFrom) ->
      return Ok(fixedState serverState invokerAccess handler builtFrom, handler)
    | Live live ->
      let stepState = defaultArg live.stepState serverState
      let! stepped =
        Execution.executeApplicable
          stepState
          stepState.access
          live.step
          (NEList.singleton live.state)
      match stepped with
      | Ok(DTuple(next, DEnum(_, _, _, "Ok", [ DApplicable handler ]), [])) ->
        live.state <- next
        return Ok(liveGuestState serverState invokerAccess live handler, handler)
      | Ok(DTuple(next, DEnum(_, _, _, "Error", [ DString msg ]), [])) ->
        live.state <- next
        return Error msg
      | Ok other ->
        let shown = Dval.toDebugString other
        return Error $"live routing step returned an unexpected shape: {shown}"
      | Error(rte, _) ->
        let! errorStr = Execution.runtimeErrorMessage serverState rte
        return Error $"live routing step failed: {errorStr}"
  }


// ───────── per-request dispatch ─────────

/// What a handler's process came to: a value for `toHttpResponse`, or a response the server
/// writes itself because there is no value (the handler failed, timed out, or was stopped).
type private HandlerOutcome =
  | Value of Dval
  | Direct of Http.Response.HttpResponse

let private textResponse
  (status : int)
  (text : string)
  : Http.Response.HttpResponse =
  { statusCode = status
    body = UTF8.toBytes text
    headers = [ "Content-Type", "text/plain; charset=utf-8" ] }

/// Run the handler for one request as a PROCESS of its own, on a worker (`docs/processes.md`,
/// "Cores"): `ps` shows it with the server as its parent and its own frames, the budget can
/// preempt it, a read in it stays a value in flight, and the handler does not run inline on the
/// thread that took the request (the routing step still does; it is a poll and at most one
/// check). The server's own process holds its thread on the listener, which is why the handler
/// cannot run there; a worker is where it goes. `Await` is the process's completion.
///
/// The state is the per-request one (its own tracer); the spawn keeps that and stamps the process
/// id on it. The access is the guest's, narrowed by the frame that called `serve`.
///
/// The handler as it runs: `Stdlib.HttpServer.Middleware.__handle(middleware, handler, request)`,
/// so the server's middleware wraps it in Dark while `handler` itself stays what the approval
/// root and the trace's entry hash are read from (`rootOf`). No middleware, no wrapping.
let private wrapHandler (middleware : Dval) (handler : Applicable) : Applicable =
  match middleware with
  | DList(_, l) when DvalList.isEmpty l -> handler
  | _ ->
    AppNamedFn
      { name =
          FQFnName.fqPackage (
            LibExecution.PackageRefs.Fn.Stdlib.HttpServer.handle ()
          )
        typeSymbolTable = TST.empty
        typeArgs = []
        access = None
        approvalName = None
        argsSoFar = [ middleware; DApplicable handler ]
        boundImpls = [] }

/// The 500 for a handler that answered something other than a response, which says what it was.
let private notAResponse
  (exeState : ExecutionState)
  (answered : Dval)
  : Task<HandlerOutcome> =
  task {
    let! response = Http.Response.toHttpResponse exeState answered
    return Direct response
  }

/// The package fns and builtins `dv` can call: a named function itself, a lambda's own body (the
/// calls its instructions load, and the lambdas it makes), and the functions either holds, in its
/// captures, its arguments so far, or any list, tuple, record, dict or enum among them. A lambda
/// read back from storage has no instructions, and names none from its body.
let rec private callablesIn
  (state : ExecutionState)
  (dv : Dval)
  : List<FQFnName.FQFnName> =
  let within = List.collect (callablesIn state)
  match dv with
  | DApplicable(AppNamedFn named) -> named.name :: within named.argsSoFar
  | DApplicable(AppLambda lambda) ->
    let body =
      match lambda.impl with
      | HasCode impl -> callablesInBody state impl
      | NoCode -> []
    body @ within (lambda.closedRegisters |> Captures.toList |> List.map snd)
  | DList(_, items) -> within (DvalList.toList items)
  | DTuple(first, second, rest) -> within (first :: second :: rest)
  | DRecord(_, _, _, fields) ->
    within (fields |> RecordFields.toList |> List.map snd)
  | DDict(_, _, entries) -> within (entries |> DictMap.toList |> List.map snd)
  | DEnum(_, _, _, _, fields) -> within fields
  | _ -> []

and private callablesInBody
  (state : ExecutionState)
  (impl : LambdaImpl)
  : List<FQFnName.FQFnName> =
  callablesInInstructions state impl.instructions

and private callablesInInstructions
  (state : ExecutionState)
  (instructions : Instructions)
  : List<FQFnName.FQFnName> =
  instructions.instructions
  |> List.collect (fun instruction ->
    match instruction with
    | LoadVal(_, value) -> callablesIn state value
    | CreateLambda(_, inner) -> callablesInBody state inner
    | _ -> [])

/// The package fns the lambdas in `dv` were written in, through captures and lists.
let rec private writtenIn (dv : Dval) : List<FQFnName.FQFnName> =
  match dv with
  | DApplicable(AppLambda lambda) ->
    let own =
      match lambda.writtenIn with
      | ValueSome(Function name) -> [ name ]
      | _ -> []
    own
    @ (lambda.closedRegisters |> Captures.toList |> List.collect (snd >> writtenIn))
  | DList(_, items) -> items |> DvalList.toList |> List.collect writtenIn
  | _ -> []

/// Whether the server's middleware holds the standard headers
/// (`Stdlib.HttpServer.Middleware.standardHeaders`), so the responses the server writes itself
/// carry what a handler's would.
let servesStandardHeaders (middleware : Dval) : bool =
  let standard =
    FQFnName.fqPackage (
      LibExecution.PackageRefs.Fn.Stdlib.HttpServer.standardHeaders ()
    )
  List.contains standard (writtenIn middleware)

/// The response header naming the trace a served request left, while recording.
let traceIdHeader = "x-darklang-trace-id"

/// What a response the server writes itself (413, 500, 503, 504) adds to its own headers: HSTS,
/// when the middleware gives every other response it. `Server` is on every response anyway.
let private serverHeaders (middleware : Dval) : List<string * string> =
  if servesStandardHeaders middleware then
    [ "Strict-Transport-Security", hstsHeaderValue ]
  else
    []

/// The effects the server's middleware can reach, from what it calls
/// (`LibDB.PackagePermissions.permissionRequirements`, as an approval reviews a function). A
/// function the script itself defines is not in the store, so its body is walked here instead.
let middlewareEffects (exeState : ExecutionState) (middleware : Dval) : Set<Effect> =
  let callEffectsFor (name, version) =
    let key : FQFnName.Builtin = { name = name; version = version }
    match exeState.fns.builtIn.TryGetValue key with
    | true, builtin -> Some builtin.callEffects
    | _ -> None
  let rec reach
    (seen : Set<Hash>, effects : Set<Effect>)
    (name : FQFnName.FQFnName)
    : Set<Hash> * Set<Effect> =
    match name with
    | FQFnName.Builtin b ->
      let found = callEffectsFor (b.name, b.version) |> Option.defaultValue Set.empty
      seen, Set.union effects found
    | FQFnName.Package hash when Set.contains hash seen -> seen, effects
    | FQFnName.Package(Hash h as hash) ->
      let seen = Set.add hash seen
      match
        (LibDB.PackageManager.pt exeState.store)
          .getFn (LibExecution.ProgramTypes.Hash h),
        exeState.fns.package hash
      with
      | None, Some scriptFn ->
        callablesInInstructions exeState scriptFn.body
        |> List.distinct
        |> List.fold reach (seen, effects)
      | _ ->
        let required =
          (LibDB.PackagePermissions.permissionRequirements
            (LibDB.PackagePermissions.Load.fromStore exeState.store)
            callEffectsFor
            h)
            .requiredEffects
        seen, Set.union effects required
    | FQFnName.TraitMethod _ -> seen, effects
  callablesIn exeState middleware
  |> List.distinct
  |> List.fold reach (Set.empty, Set.empty)
  |> snd

/// A handler that runs past `requestTimeoutMs` is cancelled (politely: what it has on the host
/// completes, then it stops, its children with it) and the client gets a 504. A handler stopped
/// from outside (`dark ps cancel`/`kill`) gets a 503 naming the reason. A handler that raises
/// gets a 500 with the error, not a complaint about the response's type.
let private executeHandler
  (requestTimeoutMs : int)
  (exeState : ExecutionState)
  (handler : Applicable)
  (arg : Dval)
  : Task<HandlerOutcome> =
  task {
    let scheduler = LibExecution.Scheduler.Scheduler.CurrentOrShared
    let parent =
      LibExecution.Scheduler.Scheduler.CurrentProcess |> Option.map (fun p -> p.id)
    let p =
      scheduler.SpawnApply(
        exeState,
        handler,
        arg,
        parent,
        exeState.access,
        keepResult = false
      )
    let! result =
      task {
        if requestTimeoutMs <= 0 then
          let! r = scheduler.Await p
          return Some r
        else
          return!
            scheduler.AwaitWithin(p, requestTimeoutMs, LibExecution.HostClock.Real)
      }
    match result with
    | None ->
      scheduler.Cancel p.id |> ignore<bool>
      Telemetry.event "httpserver.timeout" [ "ms", string requestTimeoutMs ]
      return
        Direct(
          textResponse
            504
            ($"The handler ran for more than {requestTimeoutMs} ms and was cancelled. "
             + "If it needs longer: `dark config set http.requestTimeoutMs <ms>` (0 for no limit).")
        )
    | Some(Ok dval) when not (Http.Response.isResponse dval) ->
      return! notAResponse exeState dval
    | Some(Ok dval) -> return Value dval
    // The handler answered something that is not a response, and the middleware it runs inside
    // (`Middleware.__handle`) noticed first: said as if there were no middleware.
    | Some(Error(RuntimeError.Apply(RuntimeError.Applications.LambdaResultNotExpectedType(FQFnName.Package fn,
                                                                                          _,
                                                                                          _,
                                                                                          _,
                                                                                          _,
                                                                                          _,
                                                                                          answered)),
                 _)) when
      fn = Hash(LibExecution.PackageRefs.Fn.Stdlib.HttpServer.handle ())
      && not (Http.Response.isResponse answered)
      ->
      return! notAResponse exeState answered
    | Some(Error(rte, _callStack)) ->
      match p.stop with
      | None ->
        let! errorStr = Execution.runtimeErrorMessage exeState rte
        // The terminal is where the 500 page sends you, so the error has to be there too.
        logLine exeState $"[HttpServer] the handler failed: {errorStr}"
        return Direct(textResponse 500 $"The handler failed: {errorStr}")
      | Some stop ->
        return Direct(textResponse 503 $"The request was stopped: {stop.reason}.")
  }


/// The per-request state, built outside `handleRequest`'s task: a record copy of
/// `ExecutionState` inside the resumable block keeps the Release compiler from
/// reducing the state machine (FS3511).
let private perRequestStateFor
  (exeState : ExecutionState)
  (tracer : Tracing.T)
  : ExecutionState =
  { exeState with tracing = tracer.executionTracing }


// ───────── serve --live: the page reloads when the router moves ─────────

/// The listener a page carries, told which version served it (`from`), so a save that lands
/// between this response and the browser's connect is still reported: the stream compares
/// against the page's version, not against whatever is current when it connects.
let private liveScriptFrom (servedBy : string) =
  $"<script>(function(){{var s=new EventSource('/__live?from={servedBy}');s.onmessage=function(){{location.reload()}};s.onerror=function(){{s.close();setTimeout(function(){{location.reload()}},1500)}}}})()</script>"

/// The router hash a live routing currently hands out, if any.
let private currentRouterHash
  (serverState : ExecutionState)
  (invokerAccess : LibExecution.Permissions.Access)
  (routing : Routing)
  : Task<Option<Hash>> =
  task {
    match! resolveRouting serverState invokerAccess routing with
    | Ok(_, handler) -> return List.tryHead (rootOf handler)
    | Error _ -> return None
  }

/// `GET /__live`: hold the connection, look at the router every half second, say `reload` once its
/// hash is not the one this page was served from, and end. The page reconnects after reloading.
/// A change nobody's page cares about costs one comparison per open tab per half second.
let private serveLiveEvents
  (serverState : ExecutionState)
  (invokerAccess : LibExecution.Permissions.Access)
  (routing : Routing)
  (ctx : HttpListenerContext)
  : Task<unit> =
  task {
    ctx.Response.StatusCode <- 200
    ctx.Response.ContentType <- "text/event-stream"
    ctx.Response.Headers.Add("Cache-Control", "no-cache")
    ctx.Response.SendChunked <- true
    let write (line : string) =
      task {
        let bytes = UTF8.toBytes line
        do! ctx.Response.OutputStream.WriteAsync(bytes, 0, bytes.Length)
        do! ctx.Response.OutputStream.FlushAsync()
      }
    // The version the page was served from, when it said (`?from=<hash>`); else the one
    // current as this stream opens.
    let! startedOn =
      match ctx.Request.QueryString["from"] with
      | null
      | "" -> currentRouterHash serverState invokerAccess routing
      | from -> Task.FromResult(Some(Hash from))
    do! write ": live\n\n"
    let mutable waiting = true
    let mutable ticks = 0
    while waiting do
      do! Task.Delay 500
      ticks <- ticks + 1
      let! now = currentRouterHash serverState invokerAccess routing
      if now <> startedOn then
        do! write "data: reload\n\n"
        // An outcome, in the log, beside the request lines: the wait itself is not a request,
        // and logged as one it would read as a slow `GET /__live`.
        logLine serverState "[live] page told to reload"
        waiting <- false
      elif ticks % 30 = 0 then
        // A comment every 15 s keeps proxies from closing an idle stream.
        do! write ": still here\n\n"
  }

/// The listening script, appended to an HTML body under `--live`. Only HTML: a JSON or image
/// response must reach the client untouched.
///
/// A failure (5xx) that is not HTML is made into a page that carries it too: the handler that
/// failed is exactly the one an edit is about to fix, and a tab stuck on a plain-text error
/// with no listener would not see the fix.
let private withLiveScript
  (servedBy : string)
  (status : int)
  (headers : List<string * string>)
  (body : byte[])
  : List<string * string> * byte[] =
  let liveScript = liveScriptFrom servedBy
  let contentType =
    headers
    |> List.tryFind (fun (k, _) -> String.equalsCaseInsensitive k "Content-Type")
    |> Option.map snd
  match contentType with
  | Some ct when ct.Contains "text/html" ->
    headers, Array.append body (UTF8.toBytes liveScript)
  | _ when status >= 500 ->
    let text = System.Net.WebUtility.HtmlEncode(UTF8.ofBytesWithReplacement body)
    let page =
      $"<!doctype html><html><head><meta charset=\"utf-8\"><title>{status} from dark serve</title></head><body><pre>{text}</pre><p>Fix it and save: this page reloads on its own. The serve terminal has the diagnostic.</p>{liveScript}</body></html>"
    let others =
      headers
      |> List.filter (fun (k, _) ->
        not (String.equalsCaseInsensitive k "Content-Type"))
    ("Content-Type", "text/html; charset=utf-8") :: others, UTF8.toBytes page
  | _ -> headers, body


/// Process a single request: parse → dispatch → write response. Errors
/// surface as 500s; full detail goes to the serve terminal rather than the wire.
let private handleRequest
  (exeState : ExecutionState)
  (invokerAccess : LibExecution.Permissions.Access)
  (routing : Routing)
  (maxBodyBytes : int64)
  (requestTimeoutMs : int)
  (middleware : Dval)
  (hostRewritten : bool)
  (ctx : HttpListenerContext)
  : Task<unit> =
  task {
    let started = System.DateTime.UtcNow
    // Ephemeral blobs carry their bytes inline (lifetime is GC), so there's no
    // shared blob store for concurrent requests to race over.
    let dev =
      match routing with
      | Live live -> live.dev
      | Fixed _ -> false
    let isLiveStream = dev && ctx.Request.Url.AbsolutePath = "/__live"
    let lengthRequired = answeredWith411 ctx.Request.HttpMethod ctx.Request.Headers
    // `HttpListener` writes `Server: Microsoft-NetCore/2.0` on any response without a `Server`
    // header, and has no switch to leave it off. So every response starts with `Server: darklang`,
    // including the 413, 500 and 504 written here. A handler's own `Server` replaces it.
    ctx.Response.Headers.Set(HttpResponseHeader.Server, "darklang")
    // Set once this request has a recorder, so the 500 handler below can still write what was
    // recorded before things went wrong. A request that crashed the server is the one you most
    // want to find in `dark traces`, and it is the one that never reached the store.
    let mutable recording : Option<AT.TraceID.T * Tracing.T * ExecutionState> = None
    try
      try
        if isLiveStream then
          do! serveLiveEvents exeState invokerAccess routing ctx
        elif lengthRequired then
          // the client already has the listener's 411; running the handler would do its work
          // for a response nobody gets
          logRequest exeState ctx 411 started
        else
          let! bodyResult = readRequestBodyWithLimit ctx.Request maxBodyBytes
          match bodyResult with
          | Error() ->
            ctx.Response.StatusCode <- 413
            for (key, value) in serverHeaders middleware do
              ctx.Response.Headers.Set(key, value)
            logRequest exeState ctx 413 started
            let msg = UTF8.toBytes "413 Payload Too Large"
            ctx.Response.ContentLength64 <- int64 msg.Length
            do! ctx.Response.OutputStream.WriteAsync(msg, 0, msg.Length)
          | Ok reqBody ->
            // Relayed from IPv6 with Host rewritten (`Host.relayedHostHeader`): the Host it came
            // with is put back.
            let ownHost =
              match ctx.Request.Headers[LibExecution.Host.relayedHostHeader] with
              | null -> None
              | host when hostRewritten -> Some host
              | _ -> None
            let reqHeaders =
              match ownHost with
              | None -> extractHeaders ctx.Request
              | Some host ->
                extractHeaders ctx.Request
                |> List.filter (fun (k, _) ->
                  not (
                    String.Equals(k, "Host", StringComparison.OrdinalIgnoreCase)
                    || String.Equals(
                      k,
                      LibExecution.Host.relayedHostHeader,
                      StringComparison.OrdinalIgnoreCase
                    )
                  ))
                |> List.append [ "Host", host ]
            let authority = ownHost |> Option.defaultValue ctx.Request.Url.Authority
            // `Url.ToString()` decodes and `queryParams` decodes again, so a `%26` in a value became
            // a real `&` and split into a second parameter. `RawUrl` is the target as sent. In
            // origin form (`/a?b`) the absolute URL is rebuilt around it; in absolute form
            // (`GET http://x/a`, as sent to a proxy) it already is one, and gluing the scheme and
            // authority on as well made `http://x:80http://x/a`, whose path read as `//x/a`.
            let rawUrl =
              match ctx.Request.RawUrl with
              | null -> ctx.Request.Url.ToString()
              | raw when not (raw.StartsWith "/") && raw.Contains "://" -> raw
              | raw -> $"{ctx.Request.Url.Scheme}://{authority}{raw}"
            // `X-Forwarded-Proto` is Dark's (`Stdlib.HttpServer.Middleware.trustForwardedProto`).
            let url = rawUrl

            let requestDval =
              Http.Request.fromRequest ctx.Request.HttpMethod url reqHeaders reqBody

            // Per-request tracer — same shape as `eval`/`run` so HTTP traces
            // appear alongside CLI traces with no consumer-side changes.
            let traceID = AT.TraceID.create ()
            let traceDesc =
              try
                $"{ctx.Request.HttpMethod} {ctx.Request.Url.PathAndQuery}"
              with _ ->
                "(http request)"
            let tracer =
              Tracing.createCliTracer
                exeState.store
                exeState.traceCaps
                traceID
                (Tracing.Redact.url traceDesc)
                LibDB.Traces.servedRequestInputName
                (Tracing.Redact.http requestDval)

            // Resolved per request, not per server: this is what makes an edit show up on the next
            // request. For a fixed router it is a match on a constant.
            let! resolved = resolveRouting exeState invokerAccess routing
            let handlerState =
              match resolved with
              | Ok(handlerState, _) -> handlerState
              | Error _ -> exeState
            let perRequestState = perRequestStateFor handlerState tracer
            recording <- Some(traceID, tracer, perRequestState)

            let! outcome =
              match resolved with
              | Ok(_, handler) ->
                executeHandler
                  requestTimeoutMs
                  perRequestState
                  (wrapHandler middleware handler)
                  requestDval
              | Error msg ->
                // No usable version: say so, keep listening. The diagnostic is on stdout already
                // (Dark prints it when the verdict changes), so the wire gets a plain 503.
                Telemetry.event "httpserver.unroutable" [ "reason", msg ]
                Task.FromResult(
                  Direct(textResponse 503 $"Service Unavailable: {msg}")
                )
            let! response =
              match outcome with
              | Value result -> Http.Response.toHttpResponse perRequestState result
              | Direct response ->
                logRequest exeState ctx response.statusCode started
                Task.FromResult
                  { response with
                      headers = response.headers @ serverHeaders middleware }
            tracer.storeTraceResults perRequestState

            // A served request is a run like any other (`dark traces`), so it says how it went
            // and what served it. The recorder's upsert wrote the row with `done`; a 5xx is the
            // one case where the request is worth finding again, so it is marked failed. The
            // handler's hash is what lets `traces show` replay the request against it: a
            // request's input is a record, not source, so there is nothing else to re-run.
            if tracer.enabled then
              let runId = AT.TraceID.toUUID traceID
              // What the handler answered, for the same reason an `eval`'s result is recorded.
              // Through `prepareDvalForStorage` first: a response body is an EPHEMERAL blob,
              // whose bytes die with the request scope, so storing the ref as it stands leaves
              // a row pointing at nothing. The trace keeps the bytes, and they go with it.
              match outcome with
              | Value dv ->
                let prepared =
                  Tracing.prepareDvalForStorage
                    exeState.store
                    (Tracing.TraceStorage.keepBytesIn exeState.store runId)
                    dv
                LibDB.Traces.setResult
                  exeState.store
                  runId
                  (Tracing.Redact.http prepared)
              | Direct _ -> ()
              if response.statusCode >= 500 then
                LibDB.Traces.setStatus exeState.store runId LibDB.Traces.Failed
              match resolved with
              | Ok(_, handler) ->
                match rootOf handler with
                | [ Hash h ] -> LibDB.Traces.setEntryHash exeState.store runId h
                | _ -> ()
              | Error _ -> ()

            // `Server` and HSTS are Dark's (`Stdlib.HttpServer.Middleware.standardHeaders`).
            let respHeaders = response.headers

            // Only when the client asked (`maybeCompress` has the ratios and floor).
            // Never on a body the handler already encoded (double-wrap), and always
            // with `Vary`, or a shared cache hands brotli to a client that didn't ask.
            let alreadyEncoded =
              respHeaders
              |> List.exists (fun (k, _) ->
                String.equalsCaseInsensitive k "Content-Encoding")

            let respHeaders, body =
              if dev && not alreadyEncoded then
                // The version this page was served from: what its listener compares against.
                let servedBy =
                  match resolved with
                  | Ok(_, handler) ->
                    match rootOf handler with
                    | [ Hash h ] -> h
                    | _ -> ""
                  | Error _ -> ""
                withLiveScript servedBy response.statusCode respHeaders response.body
              else
                respHeaders, response.body

            ctx.Response.StatusCode <- response.statusCode
            if
              respHeaders
              |> List.exists (fun (k, _) -> String.equalsCaseInsensitive k "Server")
            then
              ctx.Response.Headers.Remove HttpResponseHeader.Server
            for (key, value) in respHeaders do
              ctx.Response.Headers.Add(key, value)
            // Which trace this request left, so a caller can report it and `dark traces show`
            // can open it.
            if tracer.enabled then
              ctx.Response.Headers.Set(traceIdHeader, string traceID)

            let body, encoding =
              if alreadyEncoded then body, None else maybeCompress ctx.Request body

            match encoding with
            | Some enc ->
              ctx.Response.Headers.Add("Content-Encoding", enc)
              ctx.Response.Headers.Add("Vary", "Accept-Encoding")
            | None -> ()

            ctx.Response.ContentLength64 <- int64 body.Length
            do! ctx.Response.OutputStream.WriteAsync(body, 0, body.Length)
      with ex ->
        // Don't leak ex.Message to the client: it can carry stack hints or sensitive
        // strings. It goes to the serve terminal instead. 4xx + handler-set codes flow through
        // `Response.toHttpResponse`; this path is F#-side failures only.
        logLine exeState $"[HttpServer] internal error: {ex.Message}"
        ctx.Response.StatusCode <- 500
        for (key, value) in serverHeaders middleware do
          ctx.Response.Headers.Set(key, value)
        logRequest exeState ctx 500 started
        match recording with
        | Some(traceID, tracer, _) when tracer.enabled ->
          ctx.Response.Headers.Set(traceIdHeader, string traceID)
        | _ -> ()
        let errorBytes = UTF8.toBytes "Internal server error"
        ctx.Response.ContentLength64 <- int64 errorBytes.Length
        do! ctx.Response.OutputStream.WriteAsync(errorBytes, 0, errorBytes.Length)
        match recording with
        | Some(traceID, tracer, perRequestState) when tracer.enabled ->
          // Best-effort, and swallowed: the client already has its 500, and failing to record
          // a failure must not turn into a second one.
          try
            tracer.storeTraceResults perRequestState
            LibDB.Traces.setStatus
              exeState.store
              (AT.TraceID.toUUID traceID)
              LibDB.Traces.Failed
          with _ ->
            ()
        | _ -> ()
    finally
      if lengthRequired then requestEvent ctx 411 started
      elif not isLiveStream then requestEvent ctx ctx.Response.StatusCode started
      try
        ctx.Response.OutputStream.Close()
        ctx.Response.Close()
      with _ ->
        ()
  }


// ───────── listener loop ─────────

// `HttpListener` stays: a new connection costs about what a raw `TcpListener` does, and it
// brings the parsing defenses (T-E + C-L smuggling, slow-loris timeouts, size caps, malformed
// input) a hand-rolled HTTP/1.1 parser would have to re-implement.


/// The answer to a request that arrives while the server is stopping.
let private refuseWhileStopping
  (state : ExecutionState)
  (middleware : Dval)
  (ctx : HttpListenerContext)
  : unit =
  try
    let started = System.DateTime.UtcNow
    ctx.Response.StatusCode <- 503
    ctx.Response.KeepAlive <- false
    ctx.Response.Headers.Set(HttpResponseHeader.Server, "darklang")
    for (key, value) in serverHeaders middleware do
      ctx.Response.Headers.Set(key, value)
    logRequest state ctx 503 started
    ctx.Response.Close(UTF8.toBytes "The server is stopping.", false)
  with _ ->
    ()

/// Wait until nothing is in flight, or until <param deadline>. Again after each wait, for a
/// request taken just as the stop came. A finished request can still be listed, since its
/// removal is a continuation of its own; waiting on it again would spin on the stack.
let rec drain
  (inFlight : Collections.Concurrent.ConcurrentDictionary<Task, unit>)
  (deadline : Task)
  : Task<unit> =
  task {
    match inFlight.Keys |> Seq.filter (fun t -> not t.IsCompleted) |> List.ofSeq with
    | [] -> ()
    | running ->
      let! first = Task.WhenAny(Task.WhenAll running, deadline)
      if first <> deadline then return! drain inFlight deadline
  }

/// Serve requests off an already-bound listener, until cancelled.
let private runListenerWith
  (exeState : ExecutionState)
  (invokerAccess : LibExecution.Permissions.Access)
  (listener : HttpListener)
  (port : int64)
  (routing : Routing)
  (maxBodyBytes : int64)
  (requestTimeoutMs : int)
  (middleware : Dval)
  (cancellationToken : CancellationToken)
  : Task<unit> =
  task {
    Telemetry.event
      "httpserver.listening"
      [ "port", string port
        "maxBodyBytes", string maxBodyBytes
        "middleware",
        (match middleware with
         | DList(_, ms) -> string (DvalList.length ms)
         | _ -> "?") ]

    // The requests being served, so a stop can wait for them. Not the live-reload stream, which
    // ends only when its tab closes.
    let inFlight = Collections.Concurrent.ConcurrentDictionary<Task, unit>()
    let hostRewritten = LibExecution.Host.isHostRewritten listener

    // Cancellation stops the server: a request that arrives after it gets a 503, the ones
    // already running get `drainGraceMs` to finish, and then the listener closes. Not
    // `listener.Stop()`, which drops the connections of the running ones too. Closing makes a
    // pending GetContextAsync raise HttpListenerException / ObjectDisposedException, caught
    // below as the loop's end.
    use _registration =
      cancellationToken.Register(fun () ->
        task {
          do! drain inFlight (Task.Delay drainGraceMs)
          try
            listener.Close()
          with _ ->
            ()
        }
        |> ignore<Task<unit>>)

    while listener.IsListening do
      try
        let! ctx = listener.GetContextAsync()
        if cancellationToken.IsCancellationRequested then
          refuseWhileStopping exeState middleware ctx
        else
          let request =
            Task.Run(fun () ->
              task {
                try
                  do!
                    handleRequest
                      exeState
                      invokerAccess
                      routing
                      maxBodyBytes
                      requestTimeoutMs
                      middleware
                      hostRewritten
                      ctx
                with _ ->
                  ()
              }
              :> Task)
          if ctx.Request.Url.AbsolutePath <> "/__live" then
            inFlight.TryAdd(request, ()) |> ignore<bool>
            request.ContinueWith(fun (_ : Task) ->
              inFlight.TryRemove request |> ignore<bool * unit>)
            |> ignore<Task>
      with
      | :? HttpListenerException -> ()
      | :? ObjectDisposedException -> ()

    try
      listener.Close()
    with _ ->
      ()

    Telemetry.event "httpserver.shutdown" [ "port", string port ]
  }

/// `runListenerWith` for one fixed handler, under the state as given. The tests' entry point.
let runListener
  (exeState : ExecutionState)
  (listener : HttpListener)
  (port : int64)
  (handler : Applicable)
  (maxBodyBytes : int64)
  (requestTimeoutMs : int)
  (middleware : Dval)
  (cancellationToken : CancellationToken)
  : Task<unit> =
  runListenerWith
    exeState
    exeState.access
    listener
    port
    (Fixed(handler, None))
    maxBodyBytes
    requestTimeoutMs
    middleware
    cancellationToken

/// `runListenerWith` for a handler resolved per request by a Dark `step` (see `LiveRouting`),
/// under the state as given. For the tests; the builtin builds its guest state first.
let runListenerLive
  (exeState : ExecutionState)
  (listener : HttpListener)
  (port : int64)
  (init : Dval)
  (step : Applicable)
  (dev : bool)
  (maxBodyBytes : int64)
  (requestTimeoutMs : int)
  (middleware : Dval)
  (cancellationToken : CancellationToken)
  : Task<unit> =
  runListenerWith
    exeState
    exeState.access
    listener
    port
    (Live { step = step; state = init; guest = None; stepState = None; dev = dev })
    maxBodyBytes
    requestTimeoutMs
    middleware
    cancellationToken


/// Bind, announce, serve until SIGINT. Shared by the fixed and the live builtin; the only thing
/// they differ in is how a request finds its handler.
let private serve
  (exeState : ExecutionState)
  (vm : VMState)
  (address : string)
  (port : int64)
  (routing : Routing)
  (approvalRoot : Applicable)
  (maxBodyBytes : int64)
  (requestTimeout : Option<int64>)
  (middleware : Dval)
  (onListening : Applicable)
  : Task<Dval> =
  task {
    // Run the router and callbacks with guest permissions.
    // Use those permissions both to start listening and to handle requests.
    // Named routers can use their saved approvals; anonymous handlers have none.
    // Instance denies still take priority.
    //
    // Creating the guest state replaces its permissions, so also apply the
    // caller's restrictions. Calling `serve` must not bypass those restrictions
    // when starting the server, logging requests or running callbacks.
    //
    // A live server re-derives this per router hash (`resolveRouting`); the one built here is for
    // the bind, the announce, and the routing step itself. Either kind re-derives it once the
    // policy store has changed, so an approval or a policy edit made while the server runs counts
    // from the next request.
    let invokerAccess = vm.activeAccess
    // `dark serve --port N` names the address and port on its command line, which is the
    // consent a policy rule would record. Only the trusted CLI host can manage policies, so
    // guest code calling `serve` still needs a rule.
    let exeState =
      match LibExecution.Permissions.Request.httpServer address (int port) with
      | Ok request when exeState.canManagePolicies ->
        { exeState with
            runGrants =
              LibExecution.Permissions.Policy.create
                [ LibExecution.Permissions.Rule.forRequest request ]
                [] }
      | _ -> exeState
    match routing with
    | Live live -> live.stepState <- Some { exeState with access = invokerAccess }
    | Fixed _ -> ()
    let builtFrom = LibDB.PolicyStore.get exeState.host.protectedPaths
    let exeState = guestStateFor exeState invokerAccess approvalRoot
    let routing =
      match routing with
      | Fixed(handler, _) -> Fixed(handler, Some builtFrom)
      | Live _ -> routing
    // `Stdlib.HttpServer` refuses a negative maxBodyBytes, and a `Net.Port` is in range.
    if maxBodyBytes < 0L then
      Exception.raiseInternal
        "negative maxBodyBytes"
        [ "maxBodyBytes", maxBodyBytes ]
    if port < int64 IPEndPoint.MinPort || port > int64 IPEndPoint.MaxPort then
      Exception.raiseInternal "port out of range" [ "port", port ]

    use _serveSpan = Telemetry.span "httpserver.serve" [ "port", string port ]
    let requestTimeoutMs =
      requestTimeoutFor requestTimeout (fun () ->
        LibDB.Config.get exeState.store "http.requestTimeoutMs")

    // The middleware runs inside every handler, under the server's grants like the handler's
    // own calls. What it can reach is checked here, before anything binds, so a server whose
    // log line needs the clock says so at start rather than failing every request.
    let needs = middlewareEffects exeState middleware
    LibExecution.PermissionCheck.requireBuiltinEffectsWithAccess
      exeState
      vm
      exeState.access
      needs
      "Config.middleware"

    // Bind through the checked host boundary using the guest access,
    // so the instance policy applies instead of the trusted CLI's.
    let! bound =
      LibExecution.PermissionCheck.performHostWithAccess
        exeState
        vm
        exeState.access
        (LibExecution.Host.Operation.HttpServerBind(address, int port))
    match bound with
    | Error failure ->
      return Dval.resultError KTUnit KTString (DString failure.message)
    | Ok response ->
      use listener =
        response
        |> LibExecution.Host.expectHttpServerHandle
        |> LibExecution.Host.takeHttpServerListener
      let! _ =
        Execution.executeApplicable
          exeState
          exeState.access
          onListening
          (NEList.singleton DUnit)

      // SIGINT or SIGTERM stops the server: no new requests, and the running ones finish
      // (`runListenerWith`) before this returns. A second signal is left alone, so it ends the
      // process at once.
      use cts = new CancellationTokenSource()
      let stop (signal : Runtime.InteropServices.PosixSignalContext) =
        if not cts.IsCancellationRequested then
          signal.Cancel <- true
          cts.Cancel()
      use _interrupt =
        Runtime.InteropServices.PosixSignalRegistration.Create(
          Runtime.InteropServices.PosixSignal.SIGINT,
          stop
        )
      use _terminate =
        Runtime.InteropServices.PosixSignalRegistration.Create(
          Runtime.InteropServices.PosixSignal.SIGTERM,
          stop
        )

      let listenerTask =
        Task.offLoop (fun () ->
          runListenerWith
            exeState
            invokerAccess
            listener
            port
            routing
            maxBodyBytes
            requestTimeoutMs
            middleware
            cts.Token)

      do! listenerTask

      return Dval.resultOk KTUnit KTString DUnit
  }


let private requestType =
  TCustomType(
    FQTypeName.fqPackage (LibExecution.PackageRefs.Type.Stdlib.Http.request ())
    |> NR.ok,
    []
  )

let private responseType =
  TCustomType(
    FQTypeName.fqPackage (LibExecution.PackageRefs.Type.Stdlib.Http.response ())
    |> NR.ok,
    []
  )

let private handlerType = TFn(NEList.singleton requestType, responseType)

let private commonParams =
  [ Param.make
      "maxBodyBytes"
      TInt64
      "Maximum request body size in bytes (over-limit → 413)"
    Param.make
      "requestTimeoutMs"
      (TypeReference.option TInt64)
      "How long a handler may run before a 504, in ms (0: no limit); None uses the store's `http.requestTimeoutMs`"
    Param.make
      "middleware"
      (TList(TFn(NEList.singleton handlerType, handlerType)))
      "Wraps the handler, first listed outermost (`Stdlib.HttpServer.Middleware`); run per request as `Stdlib.HttpServer.Middleware.handle`"
    Param.makeWithArgs
      "onListening"
      (TFn(NEList.singleton TUnit, TUnit))
      "Fired once the port is bound — announce here, so a banner is never printed before it's true"
      [ "unit" ] ]


let fns () : List<BuiltInFn> =
  [ { name = fn "httpServerServe" 0
      typeParams = []
      parameters =
        [ Param.make "address" TString "IPv4 or IPv6 bind address, or localhost"
          Param.make "port" TInt64 "TCP port to listen on"
          Param.makeWithArgs
            "handler"
            handlerType
            "Handler function: request -> response"
            [ "request" ] ]
        @ commonParams
      returnType = TypeReference.result TUnit TString
      description =
        "Start an HTTP server. Calls handler for each request. Runs onListening once the port is bound; "
        + "returns Error with a plain message if the port can't be bound. Blocks until SIGINT."
      fn =
        (function
        | exeState,
          vm,
          _,
          [| DString addressArg
             DInt64 portArg
             DApplicable handler
             DInt64 maxBodyBytesArg
             timeoutArg
             DList(_, _) as middleware
             DApplicable onListening |] ->
          serve
            exeState
            vm
            addressArg
            portArg
            (Fixed(handler, None))
            handler
            maxBodyBytesArg
            (optionalInt64 timeoutArg)
            middleware
            onListening
          |> LibExecution.Pending.ofTask
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.HttpServer; Effect.Stdout; Effect.Clock ]
      deprecated = NotDeprecated }


    // `httpServerServe` for a server that follows edits. The handler is not fixed at start: per request,
    // Dark's `step` is run over a state the server keeps between requests, and answers with the handler
    // to use this time (`LanguageTools.Live` decides: the newest version of the router that passes its checks).
    // The router's hash is the approval root, re-derived when it moves. See `LiveRouting`.
    { name = fn "httpServerServeLive" 0
      typeParams = []
      parameters =
        [ Param.make "address" TString "IPv4 or IPv6 bind address, or localhost"
          Param.make "port" TInt64 "TCP port to listen on"
          Param.make "init" (TVariable "s") "The routing state to start from"
          Param.makeWithArgs
            "step"
            (TFn(
              NEList.singleton (TVariable "s"),
              TTuple(TVariable "s", TypeReference.result handlerType TString, [])
            ))
            "Per request: the next routing state, and the handler for this request (or why there is none)"
            [ "state" ]
          Param.makeWithArgs
            "first"
            handlerType
            "The handler as resolved at start, for the bind-time approval root"
            [ "request" ]
          Param.make
            "dev"
            TBool
            "If true, serve `/__live` as an event stream and add a reload script to HTML responses, so an open page follows edits" ]
        @ commonParams
      returnType = TypeReference.result TUnit TString
      description =
        "Start an HTTP server whose handler is resolved per request by `step` over a state kept "
        + "between requests. Otherwise as `httpServerServe`."
      fn =
        (function
        | exeState,
          vm,
          _,
          [| DString addressArg
             DInt64 portArg
             init
             DApplicable step
             DApplicable first
             DBool dev
             DInt64 maxBodyBytesArg
             timeoutArg
             DList(_, _) as middleware
             DApplicable onListening |] ->
          serve
            exeState
            vm
            addressArg
            portArg
            (Live
              { step = step
                state = init
                guest = None
                stepState = None
                dev = dev })
            first
            maxBodyBytesArg
            (optionalInt64 timeoutArg)
            middleware
            onListening
          |> LibExecution.Pending.ofTask
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.HttpServer; Effect.Stdout; Effect.Clock ]
      deprecated = NotDeprecated } ]


let builtins () = LibExecution.Builtin.make [] (fns ())
