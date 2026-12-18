/// TODO: port these `.test` fixtures to Dark package tests. A port was tried and
/// removed: Dark has no socket API, so it needed a python3 bridge to send and
/// receive raw bytes. Port them once Dark can do that over loopback.
///
/// Tests the CLI's `Http.serve` builtin against the fixtures in
/// `testfiles/http-server/` (byte-exact `.test` files).
///
/// Per-test handlers are assembled into an in-memory router Dval by
/// `buildRouterForTest`; a free port is allocated with
/// `TcpListener(IPAddress.Loopback, 0)` and the listener is stopped via
/// `cts.Cancel()` in teardown. The host is fixed to `"localhost"` —
/// single-app server, no multi-tenant routing.
module Tests.HttpServer

let basePath = "testfiles/http-server"
let dataBasePath = "testfiles/data"

open Expecto

open System.Threading
open System.Threading.Tasks

open System.Net
open System.Net.Sockets

open Prelude

module RT = LibExecution.RuntimeTypes
module PT = LibExecution.ProgramTypes
module PT2RT = LibExecution.ProgramTypesToRuntimeTypes
module Execution = LibExecution.Execution
module HttpServer = Builtins.Http.Server.Libs.HttpServer

open Tests
open TestUtils.TestUtils

type HandlerVersion = | Http

type TestHandler =
  { version : HandlerVersion; route : string; method : string; code : string }

type Test =
  { handlers : List<TestHandler>
    request : byte array
    expectedResponse : byte array }


// Bind test listeners through the production host boundary; test setup is trusted.
let private tryBindListener
  (port : int)
  : Task<Result<System.Net.HttpListener, LibExecution.Host.Outcome>> =
  task {
    let access =
      LibExecution.Permissions.Access.start LibExecution.Permissions.Policy.allowAll
    let! outcome =
      LibExecution.Host.perform
        TestUtils.TestUtils.testHost
        access
        (LibExecution.Host.Operation.HttpServerBind("0.0.0.0", port))
    match outcome with
    | LibExecution.Host.Outcome.Success response ->
      return
        response
        |> LibExecution.Host.expectHttpServerHandle
        |> LibExecution.Host.takeHttpServerListener
        |> Ok
    | other -> return Error other
  }


let newline = byte '\n'

/// Take a byte array and split it by newline, returning a list of lists. The
/// arrays do NOT have the newlines in them.
let splitAtNewlines (bytes : byte array) : byte list list =
  bytes
  |> Array.fold
    (fun state b ->
      if b = newline then
        [] :: state
      else
        match state with
        | [] -> Exception.raiseInternal "can't have no entries" []
        | head :: rest -> (b :: head) :: rest)
    [ [] ]
  |> List.map List.reverse
  |> List.reverse

#nowarn "57" // Negative array index using ^idx

/// Used to parse a .test file
/// See details in `http-server/README.md`
module ParseTest =
  type private TestParsingState =
    | Limbo
    | InHttpHandler
    | InResponse
    | InRequest

  /// Parse the test line-by-line.
  /// We don't use regex here because we want to test more than strings
  let parse (bytes : byte array) : Test =
    let lines : List<List<byte>> = bytes |> splitAtNewlines

    let emptyTest = { handlers = []; request = [||]; expectedResponse = [||] }

    lines
    |> List.fold
      (fun (state : TestParsingState, result : Test) (line : List<byte>) ->
        let asString : string = line |> Array.ofList |> UTF8.ofBytesWithReplacement
        match asString with
        | "[request]" -> (InRequest, result)
        | "[response]" -> (InResponse, result)

        | Regex.Regex "\[http-handler (\S+) (\S+)\]" [ method; route ] ->
          (InHttpHandler,
           { result with
               handlers =
                 { version = Http; route = route; method = method; code = "" }
                 :: result.handlers })

        | Regex.Regex "\<IMPORT_DATA_FROM_FILE=(\S+)\>" [ dataFileToInject ] ->
          let injectedBytes =
            System.IO.File.ReadAllBytes $"{dataBasePath}/{dataFileToInject}"

          match state with
          | InRequest ->
            let updatedRequest =
              Array.concat [| result.request; injectedBytes; [| newline |] |]
            (InRequest, { result with request = updatedRequest })

          | InResponse ->
            let updatedResponse =
              Array.concat
                [| result.expectedResponse; injectedBytes; [| newline |] |]
            (InRequest, { result with expectedResponse = updatedResponse })

          | InHttpHandler
          | Limbo ->
            Exception.raiseInternal
              "Unexpected <IMPORT_DATA_FROM_FILE>"
              [ "line", line ]

        | _ ->
          match state with
          | InHttpHandler ->
            let handlersWithUpdate =
              match result.handlers with
              | [] ->
                Exception.raiseInternal
                  "There should be at least one handler already"
                  []
              | handler :: other ->
                let updatedHandler =
                  { handler with code = handler.code + asString + "\n" }

                updatedHandler :: other
            InHttpHandler, { result with handlers = handlersWithUpdate }
          | InResponse ->
            InResponse,
            { result with
                expectedResponse =
                  Array.concat
                    [| result.expectedResponse; Array.ofList line; [| newline |] |] }
          | InRequest ->
            InRequest,
            { result with
                request =
                  Array.concat
                    [| result.request; Array.ofList line; [| newline |] |] }
          | Limbo ->
            if line.Length = 0 then
              (Limbo, result)
            else
              Exception.raiseInternal
                $"Line received while not in any state"
                [ "line", line ])
      (Limbo, emptyTest)
    |> Tuple2.second
    |> fun test ->
        { test with
            // Remove the superfluously added newline on response
            expectedResponse =
              Array.take (test.expectedResponse.Length - 1) test.expectedResponse
            // Allow separation from the next section with a blank line
            request = Array.take (test.request.Length - 2) test.request }


/// Ask the kernel for a free loopback port, then release it.
let allocateFreePort () : int =
  let listener = new TcpListener(IPAddress.Loopback, 0)
  listener.Start()
  let port = (listener.LocalEndpoint :?> IPEndPoint).Port
  listener.Stop()
  port


/// `HttpListener` cannot bind port 0, so the port is probed and released first, and in a
/// full suite another socket can take it in between: that is the "could not bind test
/// listener" flake. A failed bind tries a fresh port instead of failing the test.
let bindListenerWith (allocate : unit -> int) : Task<int * System.Net.HttpListener> =
  let rec attempt (triesLeft : int) =
    task {
      let port = allocate ()
      match! tryBindListener port with
      | Ok listener -> return (port, listener)
      | Error _ when triesLeft > 1 -> return! attempt (triesLeft - 1)
      | Error outcome ->
        return
          Exception.raiseInternal
            "could not bind test listener"
            [ "port", port; "outcome", outcome ]
    }
  attempt 5

let bindFreshListener () = bindListenerWith allocateFreePort


/// Build a router DApplicable from the test's parsed handlers. Compiles
/// `fun request -> (<body>)` directly — no `routeRequest` wrapping, so a
/// handler that returns the wrong shape still flows through F#'s
/// `toHttpResponse` / `wrongTypeResponse`. All current fixtures have
/// exactly one handler.
/// The server middleware the fixtures run under, as Dark builds it: the url as the client used
/// it behind an https proxy, and the standard headers (`Stdlib.HttpServer.Middleware`). Not the
/// log line, to keep the tests quiet.
let private fixtureMiddleware (exeState : RT.ExecutionState) : Task<RT.Dval> =
  task {
    let source =
      "[ Darklang.Stdlib.HttpServer.Middleware.trustForwardedProto(), Darklang.Stdlib.HttpServer.Middleware.standardHeaders() ]"
    let ptExpr = TestUtils.TestUtils.parsePTExpr source
    let rtInstrs = PT2RT.Expr.toRT Map.empty 0 None ptExpr
    match! Execution.executeExpr exeState rtInstrs with
    | Ok dval -> return dval
    | Error(rte, _) ->
      return Exception.raiseInternal "fixtureMiddleware failed" [ "rte", string rte ]
  }

/// No middleware: the handler's response, as it answered it.
let private noMiddleware = RT.DList(RT.ValueType.Unknown, RT.DvalList.empty)

let private buildRouterForTest
  (exeState : RT.ExecutionState)
  (test : Test)
  : Task<RT.Applicable> =
  task {
    let routerSource =
      match test.handlers |> List.reverse with
      | [] -> "fun request -> Darklang.Stdlib.Http.notFound()"
      | [ h ] -> $"""fun request -> ({h.code})"""
      | many ->
        Exception.raiseInternal
          "buildRouterForTest: multi-handler fixtures aren't supported"
          [ "handlerCount", List.length many ]
    let ptExpr = TestUtils.TestUtils.parsePTExpr routerSource
    let rtInstrs = PT2RT.Expr.toRT Map.empty 0 None ptExpr
    let! result = Execution.executeExpr exeState rtInstrs
    match result with
    | Ok(RT.DApplicable applicable) -> return applicable
    | Ok dval ->
      return
        Exception.raiseInternal
          "buildRouterForTest returned non-DApplicable"
          [ "dval", dval ]
    | Error(rte, _callStack) ->
      let! errStr = Execution.runtimeErrorToString exeState rte
      let asString =
        match errStr with
        | Ok(RT.DString s) -> s
        | _ -> string rte
      return
        Exception.raiseInternal
          "buildRouterForTest failed to evaluate router source"
          [ "source", routerSource; "rte", asString ]
  }


/// Executes a test
module Execution =
  let private normalizeActualHeaders
    (handlerVersion : HandlerVersion)
    (hs : (string * string) list)
    : (string * string) list =
    match handlerVersion with
    | Http ->
      hs
      |> List.filterMap (fun (k, v) ->
        match k, v with
        | "Date", _ -> Some(k, "xxx, xx xxx xxxx xx:xx:xx xxx")
        // HttpListener auto-adds `Connection: close` on error-path
        // responses; fixtures don't include it. Strip so the comparison
        // stays byte-meaningful.
        | "Connection", _ -> None
        | _other -> Some(k, v))
      |> List.sortBy Tuple2.first

  let private normalizeExpectedHeaders
    (handlerVersion : HandlerVersion)
    (headers : (string * string) list)
    (actualBody : byte array)
    : (string * string) list =
    match handlerVersion with
    | Http ->
      headers
      |> List.map (fun (k, v) ->
        match k, v with
        | "Content-Length", "LENGTH" -> (k, string actualBody.Length)
        | _ -> (k, v))
      |> List.sortBy Tuple2.first

  /// create a TCP client, used to make test HTTP requests
  let private createClient (port : int) : Task<TcpClient> =
    task {
      let client = new TcpClient()

      // Listener might not be loaded yet
      let mutable connected = false
      for i in 1..10 do
        try
          if not connected then
            do! client.ConnectAsync("127.0.0.1", port)
            connected <- true
        with _ when i <> 10 ->
          do! System.Threading.Tasks.Task.Delay 100
      return client
    }

  /// Replace `pattern` in the byte array with `replacement` - both are
  /// provided as strings for convenience, but obviously both will be
  /// converted to bytes
  let private replaceByteStrings
    (pattern : string)
    (replacement : string)
    (bytes : byte array)
    : byte array =
    let patternBytes = UTF8.toBytes pattern
    let replacementBytes = UTF8.toBytes replacement |> Array.toList |> List.reverse

    if pattern.Length = 0 || bytes.Length < pattern.Length then
      bytes
    else
      // For each element of bytes, try to match every element of pattern with
      // it. If it matches, add in the relacement and skip the rest of the
      // pattern, otherwise skip
      let mutable result = [] // Add in reverse
      let mutable i = 0
      while i < bytes.Length - pattern.Length do
        let mutable matches = true
        let mutable j = 0
        while j < pattern.Length do
          if bytes[i + j] <> patternBytes[j] then
            matches <- false
            j <- pattern.Length // stop early
          else
            j <- j + 1
        if matches then
          // matched: save replacement, skip rest of pattern
          result <- replacementBytes @ result
          i <- i + pattern.Length
        else
          // not matched, char is in result, look at next char
          result <- bytes[i] :: result
          i <- i + 1
      // Add the final ones we skipped above
      for i = i to bytes.Length - 1 do
        result <- bytes[i] :: result
      // bytes are added in reverse, so one more reverse needed
      result |> List.reverse |> List.toArray

  // VS Code trims trailing whitespace from lines of code; <SPACE> in the
  // fixture survives that round-trip and is replaced here.
  let insertSpaces = replaceByteStrings "<SPACE>" " "

  /// Makes the test request to the server, testing the response matches
  /// expectations.
  let runTestRequest
    (handlerVersion : HandlerVersion)
    (port : int)
    (domain : string)
    (testRequest : byte array)
    (testExpectedResponse : byte array)
    : Task<unit> =
    task {
      let host = $"{domain}:{port}"

      let request =
        testRequest
        |> insertSpaces
        |> replaceByteStrings "HOST" host
        |> replaceByteStrings "DOMAIN" domain
        |> Http.setHeadersToCRLF

      // Check body matches content-length
      let incorrectContentTypeAllowed =
        testRequest
        |> UTF8.ofBytesWithReplacement
        |> String.contains "ALLOW-INCORRECT-CONTENT-LENGTH"
      if not incorrectContentTypeAllowed then
        let parsedTestRequest = Http.split request
        let contentLength =
          parsedTestRequest.headers
          |> List.find (fun (k, _) -> String.toLowercase k = "content-length")
        match contentLength with
        | None -> ()
        | Some(_, v) ->
          if String.contains "ALLOW-INCORRECT-CONTENT-LENGTH" v then
            ()
          else
            Expect.equal parsedTestRequest.body.Length (int v) ""

      // Check input LENGTH not set
      if
        testRequest |> UTF8.ofBytesWithReplacement |> String.contains "LENGTH"
        && not incorrectContentTypeAllowed
      then
        Expect.isFalse true "LENGTH substitution not done on request"

      // Make the request
      use! client = createClient port
      use stream = client.GetStream()
      stream.ReadTimeout <- 1000

      do! stream.WriteAsync(request, 0, request.Length)
      do! stream.FlushAsync()

      // Read the response
      let length = 10000
      let responseBuffer = Array.zeroCreate length
      let! byteCount = stream.ReadAsync(responseBuffer, 0, length)
      stream.Close()
      client.Close()
      let response = Array.take byteCount responseBuffer

      // Prepare expected response
      let expectedResponse =
        testExpectedResponse
        |> splitAtNewlines
        |> List.map (fun l -> List.append l [ newline ])
        |> List.flatten
        |> List.initial // remove final newline which we don't want
        |> List.toArray
        |> insertSpaces
        |> replaceByteStrings "HOST" host
        |> replaceByteStrings "DOMAIN" domain
        |> Http.setHeadersToCRLF

      // Parse and normalize the response
      let actual = Http.split response
      let expected = Http.split expectedResponse
      let expectedHeaders =
        normalizeExpectedHeaders handlerVersion expected.headers actual.body
      let actualHeaders = normalizeActualHeaders handlerVersion actual.headers

      // Compare strings
      match UTF8.ofBytesOpt actual.body, UTF8.ofBytesOpt expected.body with
      | Some actualBody, Some expectedBody ->
        Expect.equal
          (actual.status, actualHeaders, actualBody)
          (expected.status, expectedHeaders, expectedBody)
          $"(string)"
      | _ ->
        Expect.equal
          (actual.status, actualHeaders, actual.body)
          (expected.status, expectedHeaders, expected.body)
          $"(bytes)"
    }


/// Run one test fixture: build a router, start a per-test listener, fire
/// the request, compare, stop the listener.
let private runFixture (test : Test) : Task<unit> =
  task {
    let exeState = executionStateFor pmPT true

    let! handler = buildRouterForTest exeState test
    let! middleware = fixtureMiddleware exeState

    let cts = new CancellationTokenSource()

    let! port, listener = bindFreshListener ()

    let listenerTask =
      HttpServer.runListener
        exeState
        listener
        (int64 port)
        handler
        HttpServer.defaultMaxBodyBytes
        HttpServer.defaultRequestTimeoutMs
        middleware
        cts.Token

    try
      do!
        Execution.runTestRequest
          Http
          port
          "localhost"
          test.request
          test.expectedResponse
    finally
      cts.Cancel()
      // Give the listener a moment to clean up; don't wait forever.
      try
        let waitTask = listenerTask
        if not (waitTask.Wait 2000) then () else ()
      with _ ->
        ()
  }


/// Send <param request> as it stands and read until the server closes the connection.
let private sendRaw (port : int) (request : byte[]) : Task<Http.T> =
  task {
    use client = new TcpClient()
    do! client.ConnectAsync("127.0.0.1", port)
    use stream = client.GetStream()
    do! stream.WriteAsync(request, 0, request.Length)
    do! stream.FlushAsync()
    // Read until the server closes (Connection: close); the cancel guards against a hang
    // if a connection is ever kept alive.
    use ms = new System.IO.MemoryStream()
    let buf = Array.zeroCreate 8192
    use readCts = new CancellationTokenSource(20_000)
    let mutable reading = true
    try
      while reading do
        let! n = stream.ReadAsync(buf, 0, buf.Length, readCts.Token)
        if n = 0 then reading <- false else ms.Write(buf, 0, n)
    with :? System.OperationCanceledException ->
      ()
    return Http.split (ms.ToArray())
  }


/// One server, one router, driven by raw sockets so the requests really are concurrent:
/// `requests` are (path, body) pairs sent with `method`, all at once. Returns each response
/// as `Http.split` parses it, in request order.
let private runParsedRequestsInto
  (output : NonBlockingConsole.Output)
  (maxBodyBytes : int64)
  (requestTimeoutMs : int)
  (routerCode : string)
  (method : string)
  (requests : (string * byte[]) list)
  : Task<Http.T array> =
  task {
    let exeState = { executionStateFor pmPT true with output = output }
    let test =
      { handlers =
          [ { version = Http; route = "/"; method = method; code = routerCode } ]
        request = [||]
        expectedResponse = [||] }
    let! handler = buildRouterForTest exeState test
    let cts = new CancellationTokenSource()
    let! port, listener = bindFreshListener ()
    let listenerTask =
      HttpServer.runListener
        exeState
        listener
        (int64 port)
        handler
        maxBodyBytes
        requestTimeoutMs
        noMiddleware
        cts.Token
    let oneRequest (path : string, body : byte[]) : Task<Http.T> =
      task {
        let header =
          UTF8.toBytes
            $"{method} {path} HTTP/1.1\r\nHost: localhost:{port}\r\nContent-Length: {body.Length}\r\nConnection: close\r\n\r\n"
        return! sendRaw port (Array.append header body)
      }
    try
      // `task { }` is hot, so mapping starts all requests concurrently.
      let! results = requests |> List.map oneRequest |> Task.WhenAll
      return results
    finally
      cts.Cancel()
      try
        listenerTask.Wait 2000 |> ignore<bool>
      with _ ->
        ()
  }

/// `runParsedRequestsInto`, with the server's log lines on the console.
let private runParsedRequestsAgainst =
  runParsedRequestsInto (NonBlockingConsole.Console(NonBlockingConsole.Late()))

/// `runParsedRequestsInto` under the default body limit, as (status line, body).
let private runRequestsInto
  (output : NonBlockingConsole.Output)
  (requestTimeoutMs : int)
  (routerCode : string)
  (method : string)
  (requests : (string * byte[]) list)
  : Task<(string * byte[]) array> =
  task {
    let! results =
      runParsedRequestsInto
        output
        HttpServer.defaultMaxBodyBytes
        requestTimeoutMs
        routerCode
        method
        requests
    return results |> Array.map (fun r -> r.status, r.body)
  }

let private runRequestsAgainst =
  runRequestsInto (NonBlockingConsole.Console(NonBlockingConsole.Late()))

let private textOf (status : string, body : byte[]) : string * string =
  status, UTF8.ofBytesUnsafe body

/// Regression test for the ephemeral-blob HTTP race. The request body becomes an ephemeral
/// blob (`Http.Request.fromRequest`), which the handler reads back and the tracer promotes.
/// Bytes are inline, so there is no shared state for concurrent requests to race over: this
/// fires many overlapping body-echo requests and asserts each one gets ITS OWN body back.
let private concurrentEphemeralBytesRequests =
  testTask "concurrent requests don't lose or cross ephemeral blob bodies" {
    // Distinct, non-trivial body per request so a lost/mis-tagged blob
    // shows up as a wrong or empty echo, not a coincidental match.
    let bodyFor (i : int) : byte[] = UTF8.toBytes (String.replicate 64 $"req{i:D4}-")
    let! results =
      runRequestsAgainst
        HttpServer.defaultRequestTimeoutMs
        "Darklang.Stdlib.Http.response(200, request.body)"
        "POST"
        ([ 1..64 ] |> List.map (fun i -> "/", bodyFor i))
    results
    |> Array.iteri (fun idx (status, body) ->
      let i = idx + 1
      Expect.stringContains
        status
        "200"
        $"request {i}: status 200 (lost blob => 500)"
      Expect.equal
        body
        (bodyFor i)
        $"request {i}: body echoed intact (no cross-request blob)")
  }


/// The path decides: `/slow` sleeps, `/boom` raises, anything else answers at once.
let private pathRouter =
  """(match request.url with
      | url when Darklang.Stdlib.String.contains(url, "/slow") ->
        let _ = Darklang.Stdlib.Cli.Posix.sleep(400.0)
        Darklang.Stdlib.Http.responseWithText(200, "slow done")
      | url when Darklang.Stdlib.String.contains(url, "/boom") ->
        Darklang.Stdlib.Http.responseWithText(200, Darklang.Stdlib.display(1 / 0))
      | _ -> Darklang.Stdlib.Http.responseWithText(200, "fast"))"""

/// `pathRouter` with the answer stamped with the millisecond it was made: `slow <ms>` or
/// `fast <ms>`, so a test can tell which finished first.
let private stampedRouter =
  """(match request.url with
      | url when Darklang.Stdlib.String.contains(url, "/slow") ->
        let _ = Darklang.Stdlib.Cli.Posix.sleep(400.0)
        Darklang.Stdlib.Http.responseWithText(
          200,
          "slow " + Darklang.Stdlib.display(Darklang.Stdlib.DateTime.toMilliseconds(Darklang.Stdlib.DateTime.now())))
      | _ ->
        Darklang.Stdlib.Http.responseWithText(
          200,
          "fast " + Darklang.Stdlib.display(Darklang.Stdlib.DateTime.toMilliseconds(Darklang.Stdlib.DateTime.now()))))"""

let private requestsAreProcesses =
  testSequenced
  <| testList
    "requests as processes"
    [ testTask "a slow handler does not hold up a fast one" {
        // The router stamps each answer with the time it was made, so the order the
        // requests finished in is on the wire, not in a wall-clock guess.
        let! results =
          runRequestsAgainst
            HttpServer.defaultRequestTimeoutMs
            stampedRouter
            "GET"
            [ "/slow", [||]; "/fast", [||]; "/fast", [||]; "/fast", [||] ]
        let results = Array.map textOf results
        Expect.stringContains (fst results[0]) "200" "the slow request completes"
        let stamp (body : string) : int64 = int64 (body.Split(' ')[1])
        Expect.stringStarts (snd results[0]) "slow" "the slow body"
        for i in 1..3 do
          Expect.stringStarts (snd results[i]) "fast" $"fast request {i} answered"
          Expect.isLessThan
            (stamp (snd results[i]))
            (stamp (snd results[0]))
            $"fast request {i} answered before the slow one finished"
      }
      testTask "a handler past the request timeout gets a 504" {
        let! results =
          runRequestsAgainst 200 pathRouter "GET" [ "/slow", [||]; "/fast", [||] ]
        let results = Array.map textOf results
        Expect.stringContains (fst results[0]) "504" "the slow request timed out"
        Expect.stringContains
          (snd results[0])
          "ran for more than 200 ms"
          "the body says why"
        Expect.equal (snd results[1]) "fast" "the fast request was unaffected"
      }
      test "a server's own time limit wins over the store's" {
        let stored = fun () -> Some "1000"
        Expect.equal
          (HttpServer.requestTimeoutFor (Some 0L) stored)
          0
          "Some(0) is no limit"
        Expect.equal
          (HttpServer.requestTimeoutFor (Some 50L) stored)
          50
          "the config's limit"
        Expect.equal
          (HttpServer.requestTimeoutFor None stored)
          1000
          "else the store's"
        Expect.equal
          (HttpServer.requestTimeoutFor None (fun () -> None))
          HttpServer.defaultRequestTimeoutMs
          "else 30 s"
      }
      testTask
        "a handler that raises gets a 500 with the error, not a type complaint" {
        use output = new OutputCapture()
        let! results =
          runRequestsInto
            output.Output
            HttpServer.defaultRequestTimeoutMs
            pathRouter
            "GET"
            [ "/boom", [||] ]
        let results = Array.map textOf results
        Expect.stringContains (fst results[0]) "500" "a failed handler is a 500"
        Expect.stringContains
          (snd results[0])
          "The handler failed"
          "the body names the failure"
        Expect.stringContains (snd results[0]) "divide" "the body carries the error"
        output.Check(fun stdout stderr ->
          Expect.stringStarts
            stderr
            "[HttpServer] the handler failed: Cannot divide by 0\n[HttpServer] GET /boom 500 "
            "the serve terminal carries the handler error too, and the server's log line"
          Expect.equal stdout "" "the handler error stays off stdout")
      } ]


/// `HttpListener` names .NET in a `Server` header on any response that has none. No response
/// may carry it: not the handler's, nor the ones the server writes itself (a handler that
/// returned the wrong type, one that raised, one past its time, a body over the limit).
let private noResponseNamesDotNet =
  testTask "no response carries the .NET server name" {
    use output = new OutputCapture()
    let router =
      """(match request.url with
          | url when Darklang.Stdlib.String.contains(url, "/slow") ->
            let _ = Darklang.Stdlib.Cli.Posix.sleep(400.0)
            Darklang.Stdlib.Http.responseWithText(200, "slow done")
          | url when Darklang.Stdlib.String.contains(url, "/boom") ->
            Darklang.Stdlib.Http.responseWithText(200, Darklang.Stdlib.display(1 / 0))
          | url when Darklang.Stdlib.String.contains(url, "/int") -> 13
          | url when Darklang.Stdlib.String.contains(url, "/own") ->
            Darklang.Stdlib.Http.responseWithHeaders(200, [ ("server", "mine") ], Darklang.Stdlib.Utf8.encode("own"))
          | _ -> Darklang.Stdlib.Http.responseWithText(200, "fast"))"""
    let! answered =
      runParsedRequestsInto
        output.Output
        4L
        HttpServer.defaultRequestTimeoutMs
        router
        "POST"
        [ "/fast", [||]
          "/int", [||]
          "/boom", [||]
          "/fast", UTF8.toBytes "over the limit"
          "/own", [||] ]
    // its own server with a 1 ms deadline, so /slow times out however busy the box is
    let! timedOut =
      runParsedRequestsInto output.Output 4L 1 router "POST" [ "/slow", [||] ]
    let results = Array.append answered timedOut
    let expected =
      [ "200", "darklang"
        "500", "darklang"
        "500", "darklang"
        "413", "darklang"
        "200", "mine"
        "504", "darklang" ]
    results
    |> Array.iteri (fun i (r : Http.T) ->
      let wantStatus, wantServer = expected[i]
      Expect.stringContains r.status wantStatus $"response {i}: status"
      let servers =
        r.headers
        |> List.filter (fun (k, _) -> String.toLowercase k = "server")
        |> List.map snd
      Expect.equal servers [ wantServer ] $"response {i}: one Server header, Dark's"
      r.headers
      |> List.iter (fun (k, v) ->
        Expect.isFalse
          ((k + v).Contains "Microsoft-NetCore")
          $"response {i}: no .NET server name in {k}: {v}"))
    output.Check(fun stdout stderr ->
      Expect.stringContains
        stderr
        "the handler failed: Cannot divide by 0"
        "the raised handler is on the serve terminal"
      Expect.equal stdout "" "nothing on stdout")
  }


/// `HttpListener` answers a POST that has no Content-Length with its own 411 and still hands the
/// request over. The handler must not run for it: its answer would go nowhere.
let private postWithNoLengthSkipsTheHandler =
  testTask "a POST with no Content-Length gets 411 and the handler does not run" {
    use output = new OutputCapture()
    let exeState = { executionStateFor pmPT true with output = output.Output }
    let test =
      { handlers =
          [ { version = Http
              route = "/"
              method = "POST"
              code = "Darklang.Stdlib.Http.responseWithText(200, \"ran\")" } ]
        request = [||]
        expectedResponse = [||] }
    let! handler = buildRouterForTest exeState test
    let cts = new CancellationTokenSource()
    let! port, listener = bindFreshListener ()
    let listenerTask =
      HttpServer.runListener
        exeState
        listener
        (int64 port)
        handler
        HttpServer.defaultMaxBodyBytes
        HttpServer.defaultRequestTimeoutMs
        noMiddleware
        cts.Token
    let request (headers : string) =
      UTF8.toBytes
        $"POST / HTTP/1.1\r\nHost: localhost:{port}\r\n{headers}Connection: close\r\n\r\n"
    try
      let! (noLength : Http.T) = sendRaw port (request "")
      let! (emptyBody : Http.T) = sendRaw port (request "Content-Length: 0\r\n")
      Expect.stringContains noLength.status "411" "no length: the listener's 411"
      Expect.stringContains
        emptyBody.status
        "200"
        "a zero length still reaches the handler"
      Expect.equal (UTF8.ofBytesUnsafe emptyBody.body) "ran" "the handler answers it"
    finally
      cts.Cancel()
      try
        listenerTask.Wait 2000 |> ignore<bool>
      with _ ->
        ()
    output.Check(fun _ stderr ->
      Expect.stringContains stderr "POST / 411" "the 411 is logged"
      Expect.isFalse (stderr.Contains "internal error") "no internal error")
  }

let private answeredWith411Cases =
  testCase "which requests the listener answers with 411" (fun _ ->
    let headers (pairs : List<string * string>) =
      let h = System.Collections.Specialized.NameValueCollection()
      for (k, v) in pairs do
        h.Add(k, v)
      h
    let cases =
      [ "POST", [], true
        "put", [], true
        "POST", [ "Content-Length", "0" ], false
        "POST", [ "Transfer-Encoding", "chunked" ], false
        "GET", [], false
        "DELETE", [], false ]
    for (method, pairs, expected) in cases do
      Expect.equal
        (HttpServer.answeredWith411 method (headers pairs))
        expected
        $"{method} {pairs}")


/// `Stdlib.HttpServer.serve` refuses a negative body limit, which would reject every request,
/// before anything binds.
let private serveRejectsNegativeMaxBodyBytes =
  testTask "serve refuses a negative maxBodyBytes" {
    let exeState = executionStateFor pmPT true
    let ptExpr =
      TestUtils.TestUtils.parsePTExpr (
        "Darklang.Stdlib.HttpServer.serve("
        + "{ Darklang.Stdlib.HttpServer.Config.defaults(Darklang.Stdlib.Net.Port.httpAlt) with maxBodyBytes = -1 }, "
        + "(fun request -> Darklang.Stdlib.Http.notFound()), (fun () -> ()))"
      )
    match!
      Execution.executeExpr exeState (PT2RT.Expr.toRT Map.empty 0 None ptExpr)
    with
    | Ok(RT.DEnum(_, _, _, "Error", [ RT.DString msg ])) ->
      Expect.equal msg "maxBodyBytes must not be negative" "the error"
    | Ok dval -> failtest $"expected an Error, got {dval}"
    | Error(rte, _) -> failtest $"expected an Error, got a runtime error {rte}"
  }


/// What `serve` checks against the server's grants before it binds: the effects its middleware
/// can reach. The default log line reads the clock and prints; the standard headers and the
/// forwarded-proto rewrite only compute.
let private middlewareEffectsAreWhatItReaches =
  testTask "serve checks the effects its middleware can reach" {
    let exeState = executionStateFor pmPT true
    let effectsOf (source : string) =
      task {
        let ptExpr = TestUtils.TestUtils.parsePTExpr source
        match!
          Execution.executeExpr exeState (PT2RT.Expr.toRT Map.empty 0 None ptExpr)
        with
        | Ok middleware ->
          let effects = HttpServer.middlewareEffects exeState middleware
          return LibExecution.Effects.permissionEffects effects
        | Error(rte, _) -> return failtest $"the middleware: {rte}"
      }
    let! defaults = effectsOf "Darklang.Stdlib.HttpServer.Middleware.defaults()"
    Expect.isTrue
      (Set.isSubset
        (set
          [ LibExecution.Effects.Effect.Clock; LibExecution.Effects.Effect.Stdout ])
        defaults)
      $"the log line's clock and stdout: {defaults}"
    let! quiet =
      effectsOf
        "[ Darklang.Stdlib.HttpServer.Middleware.trustForwardedProto(), Darklang.Stdlib.HttpServer.Middleware.standardHeaders() ]"
    Expect.equal quiet Set.empty "the others only compute"
  }

/// The responses the server writes itself get the standard headers when the middleware gives
/// them to every other response, and not otherwise.
let private serverResponsesFollowTheMiddleware =
  testTask "the server's own responses carry HSTS only with standardHeaders" {
    let exeState = executionStateFor pmPT true
    let has (source : string) =
      task {
        let ptExpr = TestUtils.TestUtils.parsePTExpr source
        match!
          Execution.executeExpr exeState (PT2RT.Expr.toRT Map.empty 0 None ptExpr)
        with
        | Ok middleware -> return HttpServer.servesStandardHeaders middleware
        | Error(rte, _) -> return failtest $"the middleware: {rte}"
      }
    let! defaults = has "Darklang.Stdlib.HttpServer.Middleware.defaults()"
    Expect.isTrue defaults "the defaults do"
    let! none = has "[]"
    Expect.isFalse none "no middleware does not"
    let! logOnly = has "[ Darklang.Stdlib.HttpServer.Middleware.logRequests() ]"
    Expect.isFalse logOnly "nor a log line alone"
  }


let private bindRetriesATakenPort =
  testTask "a test listener whose probed port is taken binds on another" {
    let squatter = new TcpListener(IPAddress.Any, 0)
    squatter.Start()
    let taken = (squatter.LocalEndpoint :?> IPEndPoint).Port
    try
      let mutable offered = []
      let allocate () =
        let port = if List.isEmpty offered then taken else allocateFreePort ()
        offered <- port :: offered
        port
      let! (port : int), (listener : System.Net.HttpListener) =
        bindListenerWith allocate
      listener.Close()
      Expect.notEqual port taken "it moved off the taken port"
      Expect.equal (List.last offered) (Some taken) "the taken port was tried first"
    finally
      squatter.Stop()
  }


let private loopbackAnswersBothNames =
  testTask "a server on 127.0.0.1 answers http://localhost too" {
    let port = allocateFreePort ()
    let access =
      LibExecution.Permissions.Access.start LibExecution.Permissions.Policy.allowAll
    let! outcome =
      LibExecution.Host.perform
        TestUtils.TestUtils.testHost
        access
        (LibExecution.Host.Operation.HttpServerBind("127.0.0.1", port))
    let listener =
      match outcome with
      | LibExecution.Host.Outcome.Success response ->
        response
        |> LibExecution.Host.expectHttpServerHandle
        |> LibExecution.Host.takeHttpServerListener
      | other -> Exception.raiseInternal "bind failed" [ "outcome", other ]
    let statusFor (connectTo : string) =
      task {
        let answer =
          task {
            let! ctx = listener.GetContextAsync()
            ctx.Response.StatusCode <- 200
            ctx.Response.Close()
          }
        let client = new TcpClient()
        do! client.ConnectAsync(connectTo, port)
        let stream = client.GetStream()
        let request =
          UTF8.toBytes
            $"GET / HTTP/1.1\r\nHost: {connectTo}:{port}\r\nConnection: close\r\n\r\n"
        do! stream.WriteAsync(request, 0, request.Length)
        let reader = new System.IO.StreamReader(stream)
        let! statusLine = reader.ReadLineAsync()
        client.Close()
        if statusLine = "HTTP/1.1 200 OK" then do! answer
        return statusLine
      }
    try
      let! byIp = statusFor "127.0.0.1"
      let! byName = statusFor "localhost"
      Expect.equal byIp "HTTP/1.1 200 OK" "127.0.0.1 reaches the handler"
      Expect.equal
        byName
        "HTTP/1.1 200 OK"
        "so does localhost, not HttpListener's 404"
    finally
      listener.Close()
  }


/// A listener bound to <param address> through the host boundary, as `serve` binds one.
let private bindAt (address : string) (port : int) : Task<System.Net.HttpListener> =
  task {
    let access =
      LibExecution.Permissions.Access.start LibExecution.Permissions.Policy.allowAll
    let! outcome =
      LibExecution.Host.perform
        TestUtils.TestUtils.testHost
        access
        (LibExecution.Host.Operation.HttpServerBind(address, port))
    return
      match outcome with
      | LibExecution.Host.Outcome.Success response ->
        response
        |> LibExecution.Host.expectHttpServerHandle
        |> LibExecution.Host.takeHttpServerListener
      | other -> Exception.raiseInternal "bind failed" [ "outcome", other ]
  }

/// One GET to <param connectTo>:<param port> asking for <param host>: the status line, and the
/// Host and `X-Dark-Host` headers the listener saw ("" when it saw none). "refused" when the
/// connection is.
let private getVia
  (listener : System.Net.HttpListener)
  (connectTo : IPAddress)
  (port : int)
  (host : string)
  : Task<string * string * string> =
  task {
    use client = new TcpClient(connectTo.AddressFamily)
    try
      do! client.ConnectAsync(connectTo, port)
    with :? SocketException ->
      ()
    if not client.Connected then
      return ("refused", "", "")
    else
      let answer =
        task {
          let! ctx = listener.GetContextAsync()
          let seen (name : string) = ctx.Request.Headers[name] |> Option.ofObj
          let headers =
            (seen "Host" |> Option.defaultValue "",
             seen LibExecution.Host.relayedHostHeader |> Option.defaultValue "")
          ctx.Response.StatusCode <- 200
          ctx.Response.Close()
          return headers
        }
      let stream = client.GetStream()
      let request = UTF8.toBytes $"GET / HTTP/1.1\r\nHost: {host}\r\n\r\n"
      do! stream.WriteAsync(request, 0, request.Length)
      let reader = new System.IO.StreamReader(stream)
      let! statusLine = reader.ReadLineAsync()
      let! first = Task.WhenAny(answer, Task.Delay 10_000)
      let seenHost, seenOwn =
        if first = (answer :> Task) then answer.Result else ("", "")
      return (statusLine, seenHost, seenOwn)
  }

/// Whether this machine can bind ::1. CI containers often can't.
let private hasV6Loopback =
  lazy
    (try
      use socket =
        new Socket(AddressFamily.InterNetworkV6, SocketType.Stream, ProtocolType.Tcp)
      socket.Bind(IPEndPoint(IPAddress.IPv6Loopback, 0))
      true
     with _ ->
       false)

let private needsV6 () =
  if not hasV6Loopback.Value then skiptest "no IPv6 loopback on this machine"

let private dualStackKeepsV4WithoutV6 =
  testTask "a server on :: still serves IPv4 when IPv6 can't be bound" {
    let port = allocateFreePort ()
    // where IPv6 exists, take its side of the port so the server can't
    let blocker =
      new Socket(AddressFamily.InterNetworkV6, SocketType.Stream, ProtocolType.Tcp)
    try
      blocker.DualMode <- false
      blocker.Bind(IPEndPoint(IPAddress.IPv6Any, port))
      blocker.Listen 1
    with _ ->
      ()
    let! listener = bindAt "::" port
    try
      let! v4 = getVia listener IPAddress.Loopback port $"127.0.0.1:{port}"
      Expect.equal v4 ("HTTP/1.1 200 OK", $"127.0.0.1:{port}", "") "IPv4"
      Expect.isFalse
        (LibExecution.Host.isHostRewritten listener)
        "no relay in front of it"
    finally
      listener.Close()
      blocker.Close()
  }

let private dualStackAnswersBoth =
  testTask "a server on :: answers on IPv4 and IPv6, each with its own Host" {
    needsV6 ()
    let port = allocateFreePort ()
    let! listener = bindAt "::" port
    try
      let! v4 = getVia listener IPAddress.Loopback port $"127.0.0.1:{port}"
      let! v6 = getVia listener IPAddress.IPv6Loopback port $"[::1]:{port}"
      Expect.equal v4 ("HTTP/1.1 200 OK", $"127.0.0.1:{port}", "") "IPv4"
      Expect.equal
        v6
        ("HTTP/1.1 200 OK", $"127.0.0.1:{port}", $"[::1]:{port}")
        "IPv6, its own Host beside"
      Expect.isTrue
        (LibExecution.Host.isHostRewritten listener)
        "and the server puts it back"
    finally
      listener.Close()
  }

let private oneV6AddressOnly =
  testTask
    "a server on ::1 answers there with the Host it was asked for, and not on IPv4" {
    needsV6 ()
    let port = allocateFreePort ()
    let! listener = bindAt "::1" port
    try
      let! (status, _, own) =
        getVia listener IPAddress.IPv6Loopback port $"[::1]:{port}"
      let! (v4, _, _) = getVia listener IPAddress.Loopback port $"127.0.0.1:{port}"
      Expect.equal status "HTTP/1.1 200 OK" "::1 reaches the handler"
      Expect.equal own $"[::1]:{port}" "its own Host travels with it"
      Expect.isTrue
        (LibExecution.Host.isHostRewritten listener)
        "and the server puts it back"
      Expect.equal v4 "refused" "127.0.0.1 isn't served"
    finally
      listener.Close()
  }

let private aLargeAnswerOverV6ArrivesWhole =
  testTask "a large answer over IPv6 arrives whole" {
    needsV6 ()
    let port = allocateFreePort ()
    let! (listener : System.Net.HttpListener) = bindAt "::1" port
    try
      let size = 8 * 1024 * 1024
      let answer =
        task {
          let! ctx = listener.GetContextAsync()
          ctx.Response.ContentLength64 <- int64 size
          do! ctx.Response.OutputStream.WriteAsync(Array.create size 120uy, 0, size)
          ctx.Response.Close()
        }
      let client = new TcpClient(AddressFamily.InterNetworkV6)
      do! client.ConnectAsync(IPAddress.IPv6Loopback, port)
      let stream = client.GetStream()
      let request = UTF8.toBytes $"GET / HTTP/1.1\r\nHost: [::1]:{port}\r\n\r\n"
      do! stream.WriteAsync(request, 0, request.Length)
      let received = new System.IO.MemoryStream()
      do! stream.CopyToAsync received
      do! answer
      client.Dispose()
      Expect.isGreaterThan
        received.Length
        (int64 size)
        "the whole body, after its head"
    finally
      listener.Close()
  }

let private v6PortFreedOnClose =
  testTask "an IPv6 server's port is free again once it stops" {
    needsV6 ()
    let port = allocateFreePort ()
    let! (first : System.Net.HttpListener) = bindAt "::1" port
    first.Close()
    let rec rebind tries =
      task {
        let! outcome =
          LibExecution.Host.perform
            TestUtils.TestUtils.testHost
            (LibExecution.Permissions.Access.start
              LibExecution.Permissions.Policy.allowAll)
            (LibExecution.Host.Operation.HttpServerBind("::1", port))
        match outcome with
        | LibExecution.Host.Outcome.Success response -> return Some response
        | _ when tries > 0 ->
          do! Task.Delay 250
          return! rebind (tries - 1)
        | _ -> return None
      }
    let! again = rebind 20
    match again with
    | Some response ->
      let listener : System.Net.HttpListener =
        response
        |> LibExecution.Host.expectHttpServerHandle
        |> LibExecution.Host.takeHttpServerListener
      listener.Close()
    | None -> failtest "the port stayed taken"
  }

let private v6AddressesNormalize =
  testCase "an IPv6 bind address is one address however it is written"
  <| fun () ->
    let ok = LibExecution.Permissions.Request.serverAddress
    Expect.equal (ok "::1") (Ok "::1") "short"
    Expect.equal (ok "[::1]") (Ok "::1") "bracketed"
    Expect.equal (ok "0:0:0:0:0:0:0:1") (Ok "::1") "long"
    Expect.equal (ok "FDAA::1") (Ok "fdaa::1") "upper case"
    Expect.equal (ok "::") (Ok "::") "every address"
    Expect.isError (ok "fe80::1%2") "a zone"
    Expect.isError (ok "[127.0.0.1]") "IPv4 in brackets"

/// While recording, a served request answers with the id of the trace it left, a failed one
/// included; with recording off there is no trace and no header.
let private responsesNameTheirTrace =
  testSequenced
  <| testTask "a recorded request answers with its trace id" {
    let traceIds (r : Http.T) =
      r.headers
      |> List.filter (fun (k, _) -> String.toLowercase k = HttpServer.traceIdHeader)
      |> List.map snd
    let requests = [ "/fast", [||]; "/boom", [||] ]
    try
      LibDB.Config.set store "trace.record" "on"
      let! recorded =
        runParsedRequestsAgainst
          HttpServer.defaultMaxBodyBytes
          HttpServer.defaultRequestTimeoutMs
          pathRouter
          "GET"
          requests
      for r in recorded do
        match traceIds r with
        | [ id ] ->
          Expect.isSome
            (LibDB.Traces.get store (System.Guid.Parse id))
            $"{r.status}: the header names a kept trace"
        | other ->
          failtestf "%s: expected one trace id header, got %A" r.status other
      LibDB.Config.set store "trace.record" "off"
      let! unrecorded =
        runParsedRequestsAgainst
          HttpServer.defaultMaxBodyBytes
          HttpServer.defaultRequestTimeoutMs
          pathRouter
          "GET"
          requests
      for r in unrecorded do
        Expect.isEmpty (traceIds r) $"{r.status}: no header without a trace"
    finally
      LibDB.Config.set store "trace.record" "off"
  }


let tests =
  let t rootDir (filename : string) =
    testTask $"Http files: {filename}" {
      let shouldSkip = String.startsWith "_" filename

      let filenameAbs = $"{rootDir}/{filename}"
      let! contents = System.IO.File.ReadAllBytesAsync filenameAbs

      let test = ParseTest.parse contents

      if shouldSkip then
        let displayName =
          (if shouldSkip then String.dropLeft 1 filename else filename)
          |> String.dropRight (".test".Length)
        skiptest $"underscore test - {displayName}"
      else
        do! runFixture test
    }

  let fileTestLists =
    [ ($"{basePath}", "http") ]
    |> List.map (fun (dir, testListName) ->
      let tests =
        System.IO.Directory.GetFiles(dir, "*.test")
        |> Array.map (System.IO.Path.GetFileName)
        |> Array.toList
        |> List.map (t dir)
      testList testListName tests)
  let drainSkipsFinishedRequests =
    testCase
      "a stop does not wait on a request that has finished but is still listed"
      (fun _ ->
        let inFlight =
          System.Collections.Concurrent.ConcurrentDictionary<Task, unit>()
        inFlight.TryAdd(Task.CompletedTask, ()) |> ignore<bool>
        let never = TaskCompletionSource().Task
        let drained = HttpServer.drain inFlight never
        Expect.isTrue drained.IsCompleted "drain is done")
  testList
    "HttpServer"
    (serveRejectsNegativeMaxBodyBytes
     :: drainSkipsFinishedRequests
     :: responsesNameTheirTrace
     :: middlewareEffectsAreWhatItReaches
     :: serverResponsesFollowTheMiddleware
     :: bindRetriesATakenPort
     :: loopbackAnswersBothNames
     :: dualStackAnswersBoth
     :: dualStackKeepsV4WithoutV6
     :: oneV6AddressOnly
     :: aLargeAnswerOverV6ArrivesWhole
     :: v6PortFreedOnClose
     :: v6AddressesNormalize
     :: noResponseNamesDotNet
     :: postWithNoLengthSkipsTheHandler
     :: answeredWith411Cases
     :: concurrentEphemeralBytesRequests
     :: requestsAreProcesses
     :: fileTestLists)
