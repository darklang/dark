/// TODO: port these `.test` fixtures to Dark package tests. A port was tried and
/// removed: Dark has no socket API, so it needed a python3 bridge to send and
/// receive raw bytes. Port them once Dark can do that over loopback.
///
/// This module coordinates testing of our `HttpClient` builtin functions.
///
/// There are a variety of http client tests located in `../testfiles/httpclient`.
/// They all follow a standard format; this module loads and runs the tests.
/// See the `README.md` in that directory for how the tests are formatted and parsed.
///
/// These work almost exactly as our `LibExecution` tests do, which you can find tests
/// for in `LibExecution.Tests.fs`. It may make sense to merge these 2 test modules.
module Tests.HttpClient

let baseDirectory = "testfiles/httpclient"
let versions = [ "v0" ]

open Expecto
open LibExecution.HostTypes

open System.Threading.Tasks

open System.IO
open System.IO.Compression
open System.Text.RegularExpressions

type ConcurrentDictionary<'a, 'b> =
  System.Collections.Concurrent.ConcurrentDictionary<'a, 'b>

open Prelude

module RT = LibExecution.RuntimeTypes
module Stream = LibExecution.Stream
module PT = LibExecution.ProgramTypes
module PT2RT = LibExecution.ProgramTypesToRuntimeTypes
module RT2DT = LibExecution.RuntimeTypesToDarkTypes
module Exe = LibExecution.Execution
module PackageRefs = LibExecution.PackageRefs
module C2DT = LibExecution.CommonToDarkTypes

open TestUtils.TestUtils

type TestCase =
  {
    /// What we expect the webserver to receive when the HttpClient is used
    expectedRequest : Http.T

    /// The request that our webserver actually receives
    actualRequest : Option<Http.T>

    /// This is the result that our mock HTTP is configured to return for the test,
    /// as set by the test file.
    responseToReturn : Http.T
  }

let testCases : ConcurrentDictionary<string, TestCase> = ConcurrentDictionary()


/// The mock origin, listening on the first free port from 10030, so test runs side by side each
/// get one.
let private listener : System.Net.HttpListener * int =
  let rec start port =
    let listener = new System.Net.HttpListener()
    listener.Prefixes.Add($"http://*:{port}/")
    try
      listener.Start()
      listener, port
    with :? System.Net.HttpListenerException when port < 10130 ->
      listener.Close()
      start (port + 1)
  start 10030

let host = $"test.dlio.localhost:{snd listener}"

let normalizeHeaders
  (body : byte array)
  (headers : (string * string) list)
  : (string * string) list =
  headers
  |> List.map (fun (key, value) ->
    match value with
    // make writing tests easier
    | "HOST" when String.equalsCaseInsensitive "Host" key -> (key, host)
    // optionally change content length for writing responses more easily
    | "LENGTH" when String.equalsCaseInsensitive "Content-length" key ->
      key, string body.Length
    | other -> key, other)

let randomBytes =
  [ 0x2euy; 0x0Auy; 0xE8uy; 0xE6uy; 0xF1uy; 0xE0uy; 0x9Buy; 0xA6uy; 0xEuy ]

let updateBody (body : byte array) : byte array =
  // Test cases are parsed as strings, so we can't "add bytes" to the tests directly.
  // To get around this, we include the string "RANDOM_BYTES" in our test file,
  // and replace that during the test at run-time.
  let randomBytes = List.range 0 255 |> List.map (fun i -> byte i)

  let rec find (bytes : byte list) : byte list =
    match bytes with
    // Note: "51 41 ..." is equivalent to "RANDOM_BYTES"
    | 0x52uy :: 0x41uy :: 0x4Euy :: 0x44uy :: 0x4Fuy :: 0x4Duy :: 0x5Fuy :: 0x42uy :: 0x59uy :: 0x54uy :: 0x45uy :: 0x53uy :: tail ->
      randomBytes @ find tail
    | [] -> []
    | head :: tail -> head :: find tail

  body |> List.fromArray |> find |> List.toArray



module Internal =
  module D = LibExecution.DvalDecoder
  module PT2DT = LibExecution.ProgramTypesToDarkTypes

  module Test =
    type PTTest =
      { name : string; lineNumber : int64; actual : PT.Expr; expected : PT.Expr }

    let fromDT (d : RT.Dval) : PTTest =
      match d with
      | RT.DRecord(_, _, _, fields) ->
        { name = fields |> D.field "name" |> D.string
          lineNumber = fields |> D.field "lineNumber" |> D.int64
          actual = fields |> D.field "actual" |> PT2DT.Expr.fromDT
          expected = fields |> D.field "expected" |> PT2DT.Expr.fromDT }
      | _ -> Exception.raiseInternal "Invalid Test" []


let parseSingleTestFromFile
  (filename : string)
  (test : string)
  : Internal.Test.PTTest =
  let (state : RT.ExecutionState) = executionStateFor pmPT true

  let name =
    RT.FQFnName.fqPackage (PackageRefs.Fn.Internal.Test.parseSingleTestFromFile ())

  let args = NEList.ofList (RT.DString filename) [ RT.DString test ]
  let execResult = (LibExecution.Execution.executeFunction state name [] args).Result

  match execResult with
  | Ok dval ->
    match C2DT.Result.fromDT identity dval identity with
    | Ok testVal -> Internal.Test.fromDT testVal
    | Error(RT.DString errMsg) ->
      Exception.raiseInternal
        $"Error parsing test: {errMsg}"
        [ "filename", filename; "test", test ]
    | Error _ ->
      Exception.raiseInternal
        "Invalid error format from parseSingleTestFromFile"
        [ "dval", dval ]
  | Error(rte, _) ->
    let rteString = (Exe.rteToString RT2DT.RuntimeError.toDT state rte).Result
    Exception.raiseInternal
      "Error executing parseSingleTestFromFile function"
      [ "error", rteString ]

let makeTest versionName filename =
  // Parse the file contents now, rather than later, so that tests that refer to
  // other tests (that is, tests for redirects) will work.
  let shouldSkipTest = String.startsWith "_" filename
  let testName =
    let withoutPrefix =
      if shouldSkipTest then String.dropLeft 1 filename else filename
    withoutPrefix |> String.dropRight 5 // ".test"

  let filename = $"{baseDirectory}/{versionName}/{filename}"
  // Leading `//` lines are comments, e.g. why an `_` file is disabled.
  let content =
    System.IO.File.ReadAllBytes filename
    |> UTF8.ofBytesUnsafe
    |> String.split "\n"
    |> List.skipWhile (String.startsWith "//")
    |> String.concat "\n"

  // Parse Handler code, expected HTTP request, and (static) HTTP response to return
  let expectedRequest, response, darkCode =
    let m =
      Regex.Match(
        content,
        "^(\[expected-request\]\n(.*)\n)\[response\]\n(.*)\n\n\[test\]\n(.*)$",
        RegexOptions.Singleline
      )

    if not m.Success then
      Exception.raiseInternal $"incorrect format" [ "name", testName ]
    let g = m.Groups

    (g[2].Value, g[3].Value, g[4].Value)

  let expected =
    expectedRequest |> UTF8.toBytes |> Http.setHeadersToCRLF |> Http.split
  let newExpectedBody = updateBody expected.body
  let expected =
    { expected with
        headers = normalizeHeaders newExpectedBody expected.headers
        body = newExpectedBody }

  let response = response |> UTF8.toBytes |> Http.setHeadersToCRLF |> Http.split
  let newResponseBody = updateBody response.body
  let response =
    { response with
        headers = normalizeHeaders newResponseBody response.headers
        body = newResponseBody }

  let dictKey = $"{versionName}/{testName}"

  testCases[dictKey] <-
    { expectedRequest = expected; actualRequest = None; responseToReturn = response }


  // Load the testcases first so that redirection works
  testTask testName {
    // debuG "expectedRequest" (toStr expectedRequest)
    // debuG "response" (toStr response)
    // debuG "darkCode" darkCode

    if shouldSkipTest then
      skiptest $"underscore test - {testName}"
    else
      // Set up the canvas
      let exeState = executionStateFor pmPT true

      // Parse the Dark code
      let (test : Internal.Test.PTTest) =
        darkCode
        |> String.replace "URL" $"{host}/{versionName}/{testName}"
        |> String.replace "LENGTH" (string response.body.Length)
        |> parseSingleTestFromFile "httpclient.tests.fs"

      // Run the handler (call the HTTP client)
      // Note: this will update the corresponding value in `testCases` with the
      // actual request received
      let! actual =
        let instrs = test.actual |> PT2RT.Expr.toRT Map.empty 0 None
        Exe.executeExpr exeState instrs

      // First check: expected HTTP request matches actual HTTP request
      let tc = testCases[dictKey]
      match tc.actualRequest with
      | None ->
        // We failed to make a request - almost undoubtedly, the result will be some
        // sort of error
        () //Expect.equal 1 2 "Unexpected - no actual request has been saved"
      | Some actualRequest ->
        Expect.equal actualRequest tc.expectedRequest "requests don't match"

      // Second check: expected result (Dval) matches actual result (Dval)
      let actual = Result.map normalizeDvalResult actual

      let! expected =
        let instrs = test.expected |> PT2RT.Expr.toRT Map.empty 0 None
        Exe.executeExpr exeState instrs

      // Normalize the `headers` field of an HttpClient.Response Dval by
      // sorting tuples by header key. The test webserver below uses
      // System.Net.HttpListener which emits headers in implementation-
      // specific order, so an exact-byte comparison flakes on header
      // re-ordering. Logical equality on the header set is what these
      // tests actually want.
      let normalizeResponseHeaders (dval : RT.Dval) : RT.Dval =
        match dval with
        | RT.DRecord(t1, t2, ta, fields) ->
          match RT.RecordFields.tryFind "headers" fields with
          | Some(RT.DList(elemType, RT.Items(items))) ->
            let sorted =
              items
              |> List.sortBy (fun item ->
                match item with
                | RT.DTuple(RT.DString k, _, _) -> k.ToLowerInvariant()
                | _ -> "")
            let newFields =
              RT.RecordFields.add
                "headers"
                (RT.DList(elemType, RT.Items(sorted)))
                fields
            RT.DRecord(t1, t2, ta, newFields)
          | _ -> dval
        | _ -> dval

      let normalize r =
        match r with
        | Ok dv -> Ok(normalizeResponseHeaders dv)
        | Error _ -> r

      let actual = normalize actual
      let expected = normalize expected

      match actual, expected with
      | Ok actual, Ok expected ->
        return Expect.RT.equalDval actual expected $"Responses don't match"
      | _ -> Expect.equal actual expected $"Responses don't match"
  }


// ---------------
// This is the webserver that we will be testing against. It records
// the received request, and returns the test case output. Backed by
// System.Net.HttpListener.
// ---------------
open System.Net

type Compression =
  | Deflate
  | Brotli
  | Gzip

/// Flatten HttpListener's NameValueCollection of headers into the (key, value)
/// list shape these tests expect. A single header key with multiple values
/// becomes multiple entries.
let private getHeadersWithoutMergingKeys
  (req : HttpListenerRequest)
  : List<string * string> =
  let result = ResizeArray<string * string>()
  for key in req.Headers.AllKeys do
    if not (isNull key) then
      let values = req.Headers.GetValues(key)
      if not (isNull values) then
        for value in values do
          result.Add(key, value)
  List.ofSeq result

let private getBody (req : HttpListenerRequest) : Task<byte[]> =
  task {
    use ms = new System.IO.MemoryStream()
    do! req.InputStream.CopyToAsync(ms)
    return ms.ToArray()
  }

let private setResponseHeader
  (resp : HttpListenerResponse)
  (name : string)
  (value : string)
  : unit =
  // HttpListener treats Content-Type / Content-Length / Date as first-class
  // properties; setting via Headers.Add can throw. Special-case those.
  if String.equalsCaseInsensitive name "Content-Type" then
    resp.ContentType <- value
  elif String.equalsCaseInsensitive name "Content-Length" then
    match System.Int64.TryParse(value) with
    | true, n -> resp.ContentLength64 <- n
    | _ -> ()
  elif String.equalsCaseInsensitive name "Date" then
    // HttpListener sets Date itself; the testcase value is normalized to
    // "xxx, xx xxx xxxx xx:xx:xx xxx" anyway.
    ()
  else
    resp.Headers.Add(name, value)

let runTestHandler (ctx : HttpListenerContext) : Task<unit> =
  task {
    try
      let versionName, testName =
        let segments = ctx.Request.Url.Segments

        let versionName = segments[1]
        let versionName =
          if String.endsWith "/" versionName then
            String.dropRight 1 versionName
          else
            versionName

        let testName = segments[2]
        let testName =
          if String.endsWith "/" testName then
            String.dropRight 1 testName
          else
            testName

        versionName, testName

      let dictKey = $"{versionName}/{testName}"

      let testCase =
        try
          Some testCases[dictKey]
        with _ ->
          None

      // Override HttpListener's default `Server: Microsoft-NetCore/2.0`
      // so fixtures asserting on `Server: kestrel` stay byte-exact.
      ctx.Response.Headers[HttpResponseHeader.Server] <- "kestrel"

      match testCase with
      | None ->
        ctx.Response.StatusCode <- 404
        let body = "intentionally not found" |> UTF8.toBytes
        ctx.Response.ContentLength64 <- int64 body.Length
        do! ctx.Response.OutputStream.WriteAsync(body, 0, body.Length)

      | Some testCase ->
        // If the fixture's [response] block sets Content-Length, emit a
        // Content-Length response; otherwise fall back to chunked
        // transfer for unknown-length bodies. Statuses that forbid a
        // body (204, 304) skip chunked too.
        let testCaseHasContentLength =
          testCase.responseToReturn.headers
          |> List.exists (fun (k, _) ->
            String.equalsCaseInsensitive k "Content-Length")

        let testCaseStatus =
          testCase.responseToReturn.status
          |> String.split " "
          |> List.getAt 1
          |> Exception.unwrapOptionInternal
            "invalid status code"
            [ "status", testCase.responseToReturn.status ]
          |> int

        let bodyForbidden = testCaseStatus = 204 || testCaseStatus = 304

        ctx.Response.SendChunked <-
          (not testCaseHasContentLength) && not bodyForbidden

        // Gather status, headers, and body from the actual request
        let pathAndQuery = ctx.Request.Url.PathAndQuery
        let protocol = $"HTTP/{ctx.Request.ProtocolVersion}"
        let actualStatus = $"{ctx.Request.HttpMethod} {pathAndQuery} {protocol}"
        let actualHeaders = getHeadersWithoutMergingKeys ctx.Request
        let! actualBody = getBody ctx.Request
        let actualRequest : Http.T =
          { status = actualStatus; headers = actualHeaders; body = actualBody }


        // Update the TestCase with the actual request;
        // also, update the PATH in the status line of the expected request
        let updatedTestCase =
          { testCase with
              actualRequest = Some actualRequest
              expectedRequest =
                { testCase.expectedRequest with
                    status =
                      testCase.expectedRequest.status
                      |> String.replace "PATH" ctx.Request.Url.AbsolutePath } }
        testCases[dictKey] <- updatedTestCase


        // Return the response
        let mutable compression = None
        let mutable transcodeToLatin1 = false

        ctx.Response.StatusCode <-
          testCase.responseToReturn.status
          |> String.split " "
          |> List.getAt 1
          |> Exception.unwrapOptionInternal
            "invalid status code"
            [ "status", testCase.responseToReturn.status ]
          |> int

        testCase.responseToReturn.headers
        |> List.iter (fun (k, v) ->
          if String.equalsCaseInsensitive k "Content-Encoding" then
            if v = "deflate" then compression <- Some Deflate
            else if v = "br" then compression <- Some Brotli
            else if v = "gzip" then compression <- Some Gzip
            else ()
          elif String.equalsCaseInsensitive k "Content-Type" then
            if
              v.Contains "charset=iso-8859-1"
              || v.Contains "charset=latin1"
              || v.Contains "us-ascii"
            then
              transcodeToLatin1 <- true

          setResponseHeader ctx.Response k v)

        let data =
          if transcodeToLatin1 then
            System.Text.Encoding.Convert(
              System.Text.Encoding.UTF8,
              System.Text.Encoding.Latin1,
              testCase.responseToReturn.body
            )
          else
            testCase.responseToReturn.body

        match compression with
        | Some algo ->
          // Compressed bodies have unknown serialized length until written;
          // fall back to chunked transfer for these.
          ctx.Response.SendChunked <- true
          let stream : Stream =
            let body = ctx.Response.OutputStream
            match algo with
            | Gzip -> new GZipStream(body, CompressionMode.Compress)
            | Brotli -> new BrotliStream(body, CompressionMode.Compress)
            | Deflate -> new DeflateStream(body, CompressionMode.Compress)
          do! stream.WriteAsync(data, 0, data.Length)
          do! stream.FlushAsync()
          do! stream.DisposeAsync()
        | None ->
          // ContentLength64 has already been set via setResponseHeader if
          // the testcase included Content-Length (whose value may differ
          // from data.Length, e.g. HEAD responses that advertise the
          // length GET would return). Don't override.
          //
          // no empty write: on a chunked response it sends the closing chunk, and Close
          // sends another, which the client reads as the next response's status line
          if ctx.Response.StatusCode <> 304 && data.Length > 0 then
            do! ctx.Response.OutputStream.WriteAsync(data, 0, data.Length)
    with e ->
      // Best-effort: if we can still set status, do so.
      try
        ctx.Response.StatusCode <- 500
      with _ ->
        ()

      let body = $"{e.Message}\n\n{e.StackTrace}"
      print $"{body}-{ctx.Request.Url.AbsolutePath}"
      let body = UTF8.toBytes body

      try
        do! ctx.Response.OutputStream.WriteAsync(body, 0, body.Length)
      with _ ->
        ()
  }


/// Run an HttpListener-backed mock origin until `token` cancels.
let init (token : System.Threading.CancellationToken) : Task =
  task {
    let listener = fst listener

    use _registration =
      token.Register(fun () ->
        try
          listener.Stop()
        with _ ->
          ())

    while not token.IsCancellationRequested do
      try
        let! ctx = listener.GetContextAsync()
        // Fire-and-forget so a slow handler can't stall accept.
        Task.Run(fun () ->
          task {
            try
              try
                do! runTestHandler ctx
              with e ->
                // The task is fire-and-forget, so an exception in it is only visible here. Left
                // unsaid, the response closes empty and the client reports `NetworkError`, which
                // names the symptom and nothing else. The 500 gives the assertion a body to fail
                // on rather than an aborted connection.
                print
                  $"httpclient test server: {ctx.Request.RawUrl} handler threw: {e.Message}"

                try
                  ctx.Response.StatusCode <- 500
                  let body = UTF8.toBytes $"test server handler threw: {e.Message}"
                  ctx.Response.ContentLength64 <- int64 body.Length
                  do! ctx.Response.OutputStream.WriteAsync(body, 0, body.Length)
                with _ ->
                  ()
            finally
              try
                ctx.Response.OutputStream.Close()
                ctx.Response.Close()
              with _ ->
                ()
          }
          :> Task)
        |> ignore<Task>
      with
      | :? HttpListenerException -> ()
      | :? System.ObjectDisposedException -> ()

    try
      listener.Close()
    with _ ->
      ()
  }
  :> Task

let testsFromFiles version =
  System.IO.Directory.GetFiles($"{baseDirectory}/{version}", "*.test")
  |> Array.map (System.IO.Path.GetFileName)
  |> Array.toList
  |> List.map (makeTest version)


// ---------------
// Shared mock-server helpers — register a canned response by URL path,
// then hit `http://{host}/v0/{name}` to retrieve it. Used by both the
// DStream HTTP tests and the file-driven httpclient.tests corpus.
// ---------------
module MockHelpers =
  module HostHttp = LibExecution.HostHttp

  /// The guest profile test states run under; loopback is enabled for mocks.
  let profile () : HostHttp.Profile = testHost.guestHttp

  /// Register a test case in the mock server and return the URL to hit.
  let registerTestCase
    (name : string)
    (responseStatus : int)
    (contentType : string)
    (body : string)
    : string =
    let bodyBytes = UTF8.toBytes body
    let responseHeaders =
      [ ("Date", "xxx")
        ("Content-Type", contentType)
        ("Content-Length", string bodyBytes.Length) ]
    testCases[$"v0/{name}"] <-
      { expectedRequest = { status = ""; headers = []; body = [||] }
        actualRequest = None
        responseToReturn =
          { status = $"HTTP/1.1 {responseStatus} OK"
            headers = responseHeaders
            body = bodyBytes } }
    $"http://{host}/v0/{name}"



// ————————————————————————————————————————————————————————————
// Tests for the DStream-returning `HttpClient.stream` builtin. The
// mock-server infrastructure at the top of this file is reused so
// we exercise the real network path end-to-end. The tests call
// `openStreamingRequest` + construct a FromIO directly to avoid
// standing up a full ExecutionState — the DStream drain path is
// the whole point of the test.
// ————————————————————————————————————————————————————————————
module StreamDvalTests =
  module HostHttp = LibExecution.HostHttp
  module RT = LibExecution.RuntimeTypes
  module VT = LibExecution.ValueType

  /// Build a host-backed stream and expose whether its disposer ran.
  let private buildBodyStream
    (head : LibExecution.HostTypes.HttpStreamHead)
    : RT.Dval * bool ref =
    let nextChunk (maxBytes : int) : ValueTask<Option<byte[]>> =
      ValueTask<Option<byte[]>>(HostHttp.readChunk head.handle maxBytes)
    let disposerRan = ref false
    let disposer () =
      disposerRan.Value <- true
      HostHttp.closeStream head.handle
    Stream.newBytes nextChunk (Some disposer), disposerRan


  let drainToBytes (s : RT.Dval) : Task<byte[]> =
    task {
      use ms = new System.IO.MemoryStream()
      let mutable rest = Some s
      while rest.IsSome do
        let! pulled = Stream.readNext rest.Value
        match pulled with
        | Some(RT.DBytes(RT.Ephemeral chunk), after) ->
          ms.Write(chunk.buffer, chunk.offset, chunk.count)
          rest <- Some after
        | Some _ -> Exception.raiseInternal "expected Bytes" []
        | None -> rest <- None
      return ms.ToArray()
    }


  let tests =
    testList
      "HttpClient.stream (DStream)"
      [ testTask "drain preserves every byte; response length matches" {
          let body = "hello streams"
          let url =
            MockHelpers.registerTestCase "stream-dval-basic" 200 "text/plain" body
          let! setup =
            HostHttp.openStream (MockHelpers.profile ()) "GET" url [] [||] None false
          match setup with
          | Error e -> failtest $"expected Ok, got Error: {e}"
          | Ok head ->
            let (s, (disposerRan : bool ref)) = buildBodyStream head
            let! (bytes : byte[]) = drainToBytes s
            Expect.equal
              (UTF8.ofBytesUnsafe bytes)
              body
              "drained bytes round-trip through the stream"
            Expect.equal
              bytes.Length
              (UTF8.toBytes body).Length
              "drained length matches source"
            Expect.isTrue
              disposerRan.Value
              "drain-to-EOF runs the disposer (frees the response)"
        }

        testTask "large body drains cleanly across buffer refills" {
          // 64 KB reads * 3.5 -> several chunks.
          let body = String.replicate 224000 "x"
          let url =
            MockHelpers.registerTestCase "stream-dval-large" 200 "text/plain" body
          let! setup =
            HostHttp.openStream (MockHelpers.profile ()) "GET" url [] [||] None false
          match setup with
          | Error e -> failtest $"expected Ok, got Error: {e}"
          | Ok head ->
            let (s, _) = buildBodyStream head
            let! (bytes : byte[]) = drainToBytes s
            Expect.equal
              bytes.Length
              body.Length
              "every byte read through several chunks"
        }

        testTask "empty body drains to zero bytes; disposer still runs" {
          let url =
            MockHelpers.registerTestCase "stream-dval-empty" 200 "text/plain" ""
          let! setup =
            HostHttp.openStream (MockHelpers.profile ()) "GET" url [] [||] None false
          match setup with
          | Error e -> failtest $"expected Ok, got Error: {e}"
          | Ok head ->
            let (s, (disposerRan : bool ref)) = buildBodyStream head
            let! (bytes : byte[]) = drainToBytes s
            Expect.equal bytes.Length 0 "empty body = zero bytes"
            Expect.isTrue disposerRan.Value "disposer runs even on empty drain"
        }

        testTask "streamClose before drain disposes the response" {
          let body = "unused"
          let url =
            MockHelpers.registerTestCase "stream-dval-close" 200 "text/plain" body
          let! setup =
            HostHttp.openStream (MockHelpers.profile ()) "GET" url [] [||] None false
          match setup with
          | Error e -> failtest $"expected Ok, got Error: {e}"
          | Ok head ->
            let (s, (disposerRan : bool ref)) = buildBodyStream head
            match s with
            | RT.DStream impl -> Stream.close impl
            | _ -> failtest "expected DStream"
            Expect.isTrue disposerRan.Value "disposer runs on explicit close"
            // Nothing was read before the close, so the stream ends there.
            let! after = Stream.readNext s
            Expect.equal after None "closed stream yields None"
        } ]


/// Try other addresses when one does not answer, without leaking connections.
module AddressFallbackTests =
  open System.Net
  open System.Threading
  module HostHttp = LibExecution.HostHttp

  let addresses = [| IPAddress.IPv6Loopback; IPAddress.Loopback |]

  let tests =
    testList
      "address fallback"
      [ test "address families alternate while retaining resolver preferences" {
          let v6a = IPAddress.Parse "2001:db8::1"
          let v6b = IPAddress.Parse "2001:db8::2"
          let v6c = IPAddress.Parse "2001:db8::3"
          let v4a = IPAddress.Parse "192.0.2.1"
          let v4b = IPAddress.Parse "192.0.2.2"
          Expect.equal
            (HostHttp.alternateIPv4AndIPv6 [| v6a; v6b; v6c; v4a; v4b |])
            [| v6a; v4a; v6b; v4b; v6c |]
            "IPv4 is tried before the second IPv6 address"
          Expect.equal
            (HostHttp.alternateIPv4AndIPv6 [| v4a; v4b; v6a; v6b |])
            [| v4a; v6a; v4b; v6b |]
            "an IPv4 resolver preference is retained"
          Expect.equal
            (HostHttp.alternateIPv4AndIPv6 [| v4a; v4b; v4a |])
            [| v4a; v4b |]
            "one family works and duplicate destinations are removed"
          Expect.equal (HostHttp.alternateIPv4AndIPv6 [||]) [||] "empty answer"
        }
        testTask "an unresponsive first address does not block the next one" {
          return!
            task {
              use deadline = new CancellationTokenSource(5000)
              use expected = new MemoryStream()
              let mutable firstCancelled = false
              let connect ip token : Task<System.IO.Stream> =
                task {
                  if ip = addresses[0] then
                    try
                      do! Task.Delay(Timeout.Infinite, token)
                      return failtest "unreachable"
                    finally
                      firstCancelled <- true
                  else
                    return expected :> System.IO.Stream
                }
              let! actual =
                HostHttp.connectToFirstAvailableAddress
                  1
                  addresses
                  connect
                  deadline.Token
              Expect.isTrue
                (obj.ReferenceEquals(actual, expected))
                "next address won"
              Expect.isTrue
                firstCancelled
                "the first attempt was cancelled and cleaned up"
              Expect.isTrue expected.CanRead "the winner remains open"
            }
        }
        testTask "a working first address stops scheduled attempts" {
          use expected = new MemoryStream()
          let mutable attempted = 0
          let connect _ _ =
            attempted <- attempted + 1
            Task.FromResult(expected :> System.IO.Stream)
          let! actual =
            HostHttp.connectToFirstAvailableAddress
              1000
              addresses
              connect
              CancellationToken.None
          Expect.isTrue (obj.ReferenceEquals(actual, expected)) "first success won"
          Expect.equal attempted 1 "the second connect was never started"
        }
        testTask "same-family fallback also bypasses an unresponsive address" {
          return!
            task {
              use deadline = new CancellationTokenSource(5000)
              use expected = new MemoryStream()
              let ips =
                [| IPAddress.Parse "192.0.2.1"; IPAddress.Parse "192.0.2.2" |]
              let connect ip token : Task<System.IO.Stream> =
                task {
                  if ip = ips[0] then do! Task.Delay(Timeout.Infinite, token)
                  return expected :> System.IO.Stream
                }
              let! actual =
                HostHttp.connectToFirstAvailableAddress 1 ips connect deadline.Token
              Expect.isTrue (obj.ReferenceEquals(actual, expected)) "second IPv4 won"
            }
        }
        testTask "a late successful connection is disposed" {
          use first = new MemoryStream()
          use late = new MemoryStream()
          let firstConnected =
            TaskCompletionSource<System.IO.Stream>(
              TaskCreationOptions.RunContinuationsAsynchronously
            )
          let lateConnected =
            TaskCompletionSource<System.IO.Stream>(
              TaskCreationOptions.RunContinuationsAsynchronously
            )
          let lateCancelled =
            TaskCompletionSource<unit>(
              TaskCreationOptions.RunContinuationsAsynchronously
            )
          let connect ip (token : CancellationToken) =
            if ip = addresses[0] then
              firstConnected.Task
            else
              task {
                use _registration =
                  token.Register(fun () ->
                    lateCancelled.TrySetResult() |> ignore<bool>)
                return! lateConnected.Task
              }
          let pending =
            HostHttp.connectToFirstAvailableAddress
              0
              addresses
              connect
              CancellationToken.None
          firstConnected.SetResult first
          do! lateCancelled.Task.WaitAsync(System.TimeSpan.FromSeconds 5.0)
          lateConnected.SetResult late
          let! actual = pending.WaitAsync(System.TimeSpan.FromSeconds 5.0)
          Expect.isTrue (obj.ReferenceEquals(actual, first)) "first success won"
          Expect.isTrue first.CanRead "winner remains open"
          Expect.isFalse late.CanRead "losing stream was disposed"
        }
        testTask "all failed addresses report a connection error" {
          let mutable attempted = 0
          let connect _ _ : Task<System.IO.Stream> =
            attempted <- attempted + 1
            Task.FromException<System.IO.Stream>(IOException "refused")
          try
            let! _ =
              HostHttp.connectToFirstAvailableAddress
                0
                addresses
                connect
                CancellationToken.None
            failtest "expected a connection failure"
          with :? IOException ->
            ()
          Expect.equal attempted 2 "every resolved address was attempted"
        }
        testTask "an already-cancelled caller opens no connections" {
          return!
            task {
              use cancelled = new CancellationTokenSource()
              cancelled.Cancel()
              let mutable attempted = 0
              let connect _ _ : Task<System.IO.Stream> =
                attempted <- attempted + 1
                Task.FromException<System.IO.Stream>(
                  IOException "unexpected connect"
                )
              try
                let! _ =
                  HostHttp.connectToFirstAvailableAddress
                    1
                    addresses
                    connect
                    cancelled.Token
                failtest "expected cancellation"
              with :? System.OperationCanceledException ->
                ()
              Expect.equal attempted 0 "no work started after cancellation"
            }
        }
        testTask "a connection completing after caller cancellation is disposed" {
          return!
            task {
              use cancelled = new CancellationTokenSource()
              use late = new MemoryStream()
              let connected =
                TaskCompletionSource<System.IO.Stream>(
                  TaskCreationOptions.RunContinuationsAsynchronously
                )
              let connect _ _ = connected.Task
              let pending =
                HostHttp.connectToFirstAvailableAddress
                  1
                  [| addresses[0] |]
                  connect
                  cancelled.Token
              cancelled.Cancel()
              connected.SetResult late
              try
                let! _ = pending.WaitAsync(System.TimeSpan.FromSeconds 5.0)
                failtest "expected cancellation"
              with :? System.OperationCanceledException ->
                ()
              Expect.isFalse late.CanRead "cancelled connect did not leak its stream"
            }
        }
        testTask "caller cancellation stops pending and scheduled attempts" {
          return!
            task {
              use cancellation = new CancellationTokenSource()
              let started =
                TaskCompletionSource<unit>(
                  TaskCreationOptions.RunContinuationsAsynchronously
                )
              let mutable attempted = 0
              let mutable cleanedUp = false
              let connect _ token : Task<System.IO.Stream> =
                task {
                  attempted <- attempted + 1
                  started.TrySetResult() |> ignore<bool>
                  try
                    do! Task.Delay(Timeout.Infinite, token)
                    return failtest "unreachable"
                  finally
                    cleanedUp <- true
                }
              let pending =
                HostHttp.connectToFirstAvailableAddress
                  1000
                  addresses
                  connect
                  cancellation.Token
              do! started.Task.WaitAsync(System.TimeSpan.FromSeconds 5.0)
              cancellation.Cancel()
              try
                let! _ = pending.WaitAsync(System.TimeSpan.FromSeconds 5.0)
                failtest "expected cancellation"
              with :? System.OperationCanceledException ->
                ()
              Expect.equal attempted 1 "scheduled connection did not start"
              Expect.isTrue cleanedUp "active connection cleaned up"
            }
        } ]


/// Check the real request builder using a fake HTTP handler.
/// HTTP/3 must not be offered because it bypasses the checked TCP callback.
module ProtocolPolicyTests =
  open System.Net
  open System.Net.Http
  module HostHttp = LibExecution.HostHttp

  let tests =
    testList
      "protocol policy"
      [ for scheme in [ "http"; "https" ] do
          for version in [ HttpVersion.Version11; HttpVersion.Version20 ] do
            testTask $"{scheme} accepts HTTP {version} response" {
              let mutable requests = 0
              let handler =
                { new HttpMessageHandler() with
                    member _.SendAsync(request, _) =
                      requests <- requests + 1
                      Expect.equal
                        request.RequestUri.Scheme
                        scheme
                        "scheme preserved"
                      Expect.equal
                        request.Version
                        HttpVersion.Version20
                        "offers HTTP/2 through the checked TCP transport"
                      Expect.equal
                        request.VersionPolicy
                        HttpVersionPolicy.RequestVersionOrLower
                        "allows HTTP/1.1 fallback"
                      Task.FromResult(
                        new HttpResponseMessage(
                          HttpStatusCode.OK,
                          Version = version,
                          Content = new StringContent("ok")
                        )
                      ) }
              let client = new HttpClient(handler)
              try
                let profile : HostHttp.Profile =
                  { config =
                      { timeoutInMs = 1000
                        maxConnectionsPerHost = HostHttp.defaultMaxConnectionsPerHost
                        streamIdleTimeoutMs = HostHttp.defaultStreamIdleTimeoutMs
                        allowedIP = fun _ -> true
                        allowedHost = fun _ -> true }
                    client = client }
                let! response =
                  HostHttp.send
                    profile
                    "GET"
                    $"{scheme}://fixture.test/"
                    []
                    [||]
                    None
                    false
                match response with
                | Ok(response : LibExecution.HostTypes.HttpResponse) ->
                  Expect.equal response.statusCode 200 "successful response"
                  Expect.equal
                    (UTF8.ofBytesUnsafe response.body)
                    "ok"
                    "body preserved"
                | Error error -> failtest $"request failed: {error}"
                Expect.equal requests 1 "the real send path used the transport"
              finally
                client.Dispose()
            } ]


module TlsFailureTests =
  open System.Net.Http
  open System.Security.Authentication
  module HostHttp = LibExecution.HostHttp

  /// .NET's two spellings of a failed chain: the full text, and the resource key
  /// the native build carries instead.
  let private chainFailure (status : string) =
    [ AuthenticationException(
        $"The remote certificate is invalid because of errors in the certificate chain: {status}"
      )
      AuthenticationException($"net_ssl_io_cert_chain_validation, {status}") ]

  let private alert =
    AuthenticationException(
      "Authentication failed because the remote party sent a TLS alert: 'HandshakeFailure'."
    )

  let private messageFor (hasRootCAs : bool) (e : AuthenticationException) =
    HostHttp.tlsFailureMessage (fun () -> hasRootCAs) e

  let private expectEach
    (hasRootCAs : bool)
    (failures : List<AuthenticationException>)
    (expected : string)
    =
    for e in failures do
      Expect.equal (messageFor hasRootCAs e) expected e.Message

  let tests =
    testList
      "TLS failures"
      [ testTask "a failed handshake is a TlsError, not a NetworkError" {
          let handler =
            { new HttpMessageHandler() with
                member _.SendAsync(_, _) =
                  raise (
                    HttpRequestException(
                      "The SSL connection could not be established, see inner exception.",
                      AuthenticationException(
                        "net_ssl_io_cert_chain_validation, UntrustedRoot"
                      )
                    )
                  ) }
          return!
            task {
              use client = new HttpClient(handler)
              let profile : HostHttp.Profile =
                { config =
                    { timeoutInMs = 1000
                      maxConnectionsPerHost = HostHttp.defaultMaxConnectionsPerHost
                      streamIdleTimeoutMs = HostHttp.defaultStreamIdleTimeoutMs
                      allowedIP = fun _ -> true
                      allowedHost = fun _ -> true }
                  client = client }
              let! result =
                HostHttp.send
                  profile
                  "GET"
                  "https://fixture.test/"
                  []
                  [||]
                  None
                  false
              match result with
              | Error(LibExecution.HostTypes.HttpRequestError.TlsError _) -> ()
              | other -> failtest $"expected TlsError, got {other}"
            }
        }

        test "an empty trust store names the fix" {
          expectEach
            false
            (chainFailure "PartialChain")
            ("could not verify the server's TLS certificate: no CA certificates "
             + "found; install your distro's ca-certificates package or set "
             + "SSL_CERT_FILE")
        }

        test "an untrusted certificate says no CA trusts it" {
          expectEach
            true
            (chainFailure "UntrustedRoot")
            ("could not verify the server's TLS certificate: "
             + "no CA certificate on this system trusts it (UntrustedRoot)")
        }

        test "an expired certificate says so, not that it is untrusted" {
          expectEach
            true
            (chainFailure "NotTimeValid")
            ("could not verify the server's TLS certificate: "
             + "it has expired or is not yet valid (NotTimeValid)")
        }

        test "a failure that isn't about the certificate keeps .NET's words" {
          // Even with no CA certificates: the store is not what failed.
          for hasRootCAs in [ true; false ] do
            Expect.stringStarts
              (messageFor hasRootCAs alert)
              "TLS handshake with the server failed: "
              "not called a certificate problem"
        } ]


/// The old google.com:79 assertion depended on the network dropping packets.
/// This transport receives the request and waits for its real cancellation token;
/// no DNS, proxy, firewall or remote service can decide the outcome.
module TimeoutTests =
  open System.Net.Http
  open System.Threading
  module HostHttp = LibExecution.HostHttp

  let tests =
    testList
      "timeout"
      [ for method in [ "GET"; "POST" ] do
          testTask $"{method} reports Timeout when the transport never responds" {
            let mutable requests = 0
            // Set where the transport's wait is cancelled. A `Register` callback cannot say
            // it reliably: callbacks run newest first, so `Task.Delay`'s resumes the handler,
            // which disposes the registration before its own callback has run.
            let cancelled = TaskCompletionSource<unit>()
            let handler =
              { new HttpMessageHandler() with
                  member _.SendAsync(request, cancellation) =
                    task {
                      requests <- requests + 1
                      Expect.equal request.Method.Method method "method preserved"
                      try
                        do! Task.Delay(Timeout.Infinite, cancellation)
                      with :? System.OperationCanceledException as e ->
                        cancelled.TrySetResult() |> ignore<bool>
                        raise e
                      return new HttpResponseMessage(System.Net.HttpStatusCode.OK)
                    } }
            let client = new HttpClient(handler)
            try
              let profile : HostHttp.Profile =
                { config =
                    { timeoutInMs = 1000
                      maxConnectionsPerHost = HostHttp.defaultMaxConnectionsPerHost
                      streamIdleTimeoutMs = HostHttp.defaultStreamIdleTimeoutMs
                      allowedIP = fun _ -> true
                      allowedHost = fun _ -> true }
                  client = client }
              let! result =
                (HostHttp.send
                  profile
                  method
                  "http://fixture.test/"
                  []
                  [||]
                  None
                  false)
                  .WaitAsync(System.TimeSpan.FromSeconds 10.0)
              match result with
              | Error LibExecution.HostTypes.HttpRequestError.Timeout -> ()
              | other -> failtest $"expected Timeout, got {other}"
              Expect.equal requests 1 "the request reached the controlled transport"
              let! cancelledInTime =
                task {
                  try
                    do! cancelled.Task.WaitAsync(System.TimeSpan.FromSeconds 5.0)
                    return true
                  with :? System.TimeoutException ->
                    return false
                }
              Expect.isTrue
                cancelledInTime
                "the request deadline cancelled the transport"
            finally
              client.Dispose()
          } ]


  /// The request's own `timeoutMs` (`Stdlib.HttpClient.Middleware.timeout`), over the profile's,
  /// both ways: a shorter one cuts a request the profile would have waited for, and a longer one
  /// lets through a response the profile would have cut.
  let private answeringAfter (delayMs : int) =
    { new HttpMessageHandler() with
        member _.SendAsync(_request, cancellation) =
          task {
            do! Task.Delay(delayMs, cancellation)
            return new HttpResponseMessage(System.Net.HttpStatusCode.OK)
          } }

  let private profileWith (timeoutInMs : int) (handler : HttpMessageHandler) =
    let client = new HttpClient(handler)
    let profile : HostHttp.Profile =
      { config =
          { timeoutInMs = timeoutInMs
            maxConnectionsPerHost = HostHttp.defaultMaxConnectionsPerHost
            streamIdleTimeoutMs = HostHttp.defaultStreamIdleTimeoutMs
            allowedIP = fun _ -> true
            allowedHost = fun _ -> true }
        client = client }
    (profile, client)

  let perRequestTests =
    testList
      "a request's own timeout"
      [ testTask "a shorter one is a Timeout the profile would not have given" {
          let (profile, client) =
            profileWith 60_000 (answeringAfter Timeout.Infinite)
          try
            let started = System.Diagnostics.Stopwatch.StartNew()
            let! result =
              (HostHttp.send
                profile
                "GET"
                "http://fixture.test/"
                []
                [||]
                (Some 200)
                false)
                .WaitAsync(System.TimeSpan.FromSeconds 20.0)
            match result with
            | Error LibExecution.HostTypes.HttpRequestError.Timeout -> ()
            | other -> failtest $"expected Timeout, got {other}"
            Expect.isLessThan
              started.ElapsedMilliseconds
              10_000L
              "cut at the request's deadline, not the profile's"
          finally
            client.Dispose()
        }
        testTask "a longer one waits past the profile's" {
          let (profile, client) = profileWith 100 (answeringAfter 600)
          try
            let! result =
              HostHttp.send
                profile
                "GET"
                "http://fixture.test/"
                []
                [||]
                (Some 10_000)
                false
            match result with
            | Ok(response : LibExecution.HostTypes.HttpResponse) ->
              Expect.equal response.statusCode 200 "answered"
            | Error e -> failtest $"expected the response, got {e}"
            let! cut =
              HostHttp.send profile "GET" "http://fixture.test/" [] [||] None false
            match cut with
            | Error LibExecution.HostTypes.HttpRequestError.Timeout -> ()
            | other -> failtest $"without one, the profile's 100ms cuts it: {other}"
          finally
            client.Dispose()
        }
        testTask "a stream's covers its headers" {
          let (profile, client) =
            profileWith 60_000 (answeringAfter Timeout.Infinite)
          try
            let! result =
              (HostHttp.openStream
                profile
                "GET"
                "http://fixture.test/"
                []
                [||]
                (Some 200)
                false)
                .WaitAsync(System.TimeSpan.FromSeconds 20.0)
            match result with
            | Error LibExecution.HostTypes.HttpRequestError.Timeout -> ()
            | other -> failtest $"expected Timeout, got {other}"
          finally
            client.Dispose()
        } ]


/// Header text reaches the wire as written, so `prepare` refuses any that would end a header line
/// early, before the metadata guard or the network sees it.
module HeaderValidationTests =
  module HostHttp = LibExecution.HostHttp
  module HT = LibExecution.HostTypes

  let private prepare (headers : List<string * string>) =
    HostHttp.prepare testHost.guestHttp "GET" "http://192.0.2.1/" headers

  let private refused name (expected : HT.HttpBadHeader) headers =
    test name {
      match prepare headers with
      | Error(HT.HttpRequestError.BadHeader e) when e = expected -> ()
      | other -> failtest $"expected BadHeader {expected}, got {other}"
    }

  let tests =
    testList
      "header validation"
      [ refused
          "a CRLF in a value is refused"
          HT.HttpBadHeader.InvalidValue
          [ ("X-A", "a\r\nInjected: yes") ]
        refused
          "a metadata header hidden in a value is refused"
          HT.HttpBadHeader.InvalidValue
          [ ("X-A", "a\r\nMetadata-Flavor: Google") ]
        refused
          "a bare LF in a value is refused"
          HT.HttpBadHeader.InvalidValue
          [ ("X-A", "a\nB: c") ]
        refused
          "a NUL in a value is refused"
          HT.HttpBadHeader.InvalidValue
          [ ("X-A", "a\000b") ]
        refused
          "a CRLF in a name is refused"
          HT.HttpBadHeader.InvalidName
          [ ("X-A\r\nB", "c") ]
        refused
          "a space in a name is refused"
          HT.HttpBadHeader.InvalidName
          [ ("X A", "c") ]
        refused
          "a colon in a name is refused"
          HT.HttpBadHeader.InvalidName
          [ ("X:A", "c") ]
        testTask "legitimate odd values reach the transport unchanged" {
          let sent =
            [ ("X-A!#$%&'*+.^_`|~1", "token punctuation in the name")
              ("Authorization",
               "Digest username=\"Mufasa\", realm=\"a@b.com\", nonce=\"dcd9\", uri=\"/x;y=1\", qop=auth, nc=00000001, response=\"6629fae4\"")
              ("User-Agent", "Mozilla/5.0 (X11; Linux x86_64) Gecko/20100101")
              ("X-Name", "Zoë Łódź 東京")
              ("X-Tab", "a\tb")
              ("X-Empty", "") ]
          let mutable received : List<string * string> = []
          let handler =
            { new System.Net.Http.HttpMessageHandler() with
                member _.SendAsync(request, _) =
                  task {
                    received <-
                      [ for h in request.Headers.NonValidated do
                          for v in h.Value do
                            (h.Key, v) ]
                    return
                      new System.Net.Http.HttpResponseMessage(
                        System.Net.HttpStatusCode.OK
                      )
                  } }
          let client = new System.Net.Http.HttpClient(handler)
          try
            let profile : HostHttp.Profile =
              { config = HostHttp.defaultConfig; client = client }
            match prepare sent with
            | Error e -> failtest $"refused: {e}"
            | Ok uri ->
              let! result = HostHttp.send profile "GET" uri sent [||] None false
              Expect.isOk result "sent"
              Expect.equal received sent "every header arrives as written"
          finally
            client.Dispose()
        } ]


/// Real sockets exercise proxy selection and CONNECT without external DNS or
/// changing process-wide proxy environment variables or guest configuration.
module ProxyTests =
  open System.Net
  module HostHttp = LibExecution.HostHttp

  let tests =
    testList
      "proxy"
      [ for scheme in [ "http"; "https" ] do
          testTask $"{scheme} uses a loopback proxy with loopback disabled" {
            return!
              task {
                use listener = new Sockets.TcpListener(IPAddress.Loopback, 0)
                listener.Start()
                let port = (listener.LocalEndpoint :?> IPEndPoint).Port
                let proxy = new WebProxy($"http://127.0.0.1:{port}")
                let profile = HostHttp.profileWithProxy HostHttp.defaultConfig proxy
                use _client = profile.client
                use deadline = new System.Threading.CancellationTokenSource(5000)
                let received =
                  task {
                    use! connection = listener.AcceptTcpClientAsync(deadline.Token)
                    use stream = connection.GetStream()
                    use reader = new StreamReader(stream)
                    let! firstLine = reader.ReadLineAsync(deadline.Token)
                    let mutable line = "header"
                    while line <> "" do
                      let! next = reader.ReadLineAsync(deadline.Token)
                      line <- next
                    // Reject CONNECT after observing it; no TLS fixture is needed.
                    let response =
                      if scheme = "https" then
                        "HTTP/1.1 502 Bad Gateway\r\nContent-Length: 0\r\n\r\n"
                      else
                        "HTTP/1.1 200 OK\r\nContent-Length: 0\r\n\r\n"
                    do! stream.WriteAsync(UTF8.toBytes response, deadline.Token)
                    return firstLine
                  }
                let! result =
                  (HostHttp.send
                    profile
                    "GET"
                    $"{scheme}://fixture.test/zen"
                    []
                    [||]
                    None
                    false)
                    .WaitAsync(deadline.Token)
                let! firstLine = received
                Expect.equal
                  firstLine
                  (if scheme = "https" then
                     "CONNECT fixture.test:443 HTTP/1.1"
                   else
                     "GET http://fixture.test/zen HTTP/1.1")
                  "the selected proxy receives the request"
                if scheme = "http" then
                  match result with
                  | Ok response ->
                    Expect.equal response.statusCode 200 "proxy response"
                  | Error error -> failtest $"proxy request failed: {error}"
              }
          }

        testTask "proxy bypass keeps direct loopback connections blocked" {
          return!
            task {
              use listener = new Sockets.TcpListener(IPAddress.Loopback, 0)
              listener.Start()
              let port = (listener.LocalEndpoint :?> IPEndPoint).Port
              // Even a bypassed destination at the proxy's loopback address and port
              // must pass the direct IP guard. Calling send exercises the DNS guard
              // rather than stopping at prepare's earlier literal-host validation.
              let proxy = new WebProxy($"http://127.0.0.1:{port}")
              proxy.BypassList <- [| ".*" |]
              let profile = HostHttp.profileWithProxy HostHttp.defaultConfig proxy
              use _client = profile.client
              let! result =
                (HostHttp.send
                  profile
                  "GET"
                  $"http://localhost:{port}/"
                  []
                  [||]
                  None
                  false)
                  .WaitAsync(System.TimeSpan.FromSeconds 5.0)
              match result with
              | Error(HttpRequestError.NetworkError failure) ->
                Expect.equal
                  failure
                  (HttpNetworkFailure.ConnectionFailure(
                    HttpNetworkTarget.Destination $"localhost:{port}",
                    None
                  ))
                  "guard refusal has no detail"
              | other -> failtest $"expected blocked direct connection, got {other}"
              Expect.isFalse (listener.Pending()) "no connection reached loopback"
            }
        }

        testTask "proxy DNS failure names the proxy" {
          return!
            task {
              let proxy = new WebProxy("http://no-such-proxy.invalid:1234")
              let profile = HostHttp.profileWithProxy HostHttp.defaultConfig proxy
              use _client = profile.client
              let! result =
                HostHttp.send profile "GET" "http://fixture.test/" [] [||] None false
              match result with
              | Error(HttpRequestError.NetworkError failure) ->
                Expect.equal
                  failure
                  (HttpNetworkFailure.DnsFailure(
                    HttpNetworkTarget.Proxy "no-such-proxy.invalid"
                  ))
                  "DNS failure names the proxy"
              | other -> failtest $"expected a proxy DNS failure, got {other}"
            }
        }

        testTask "a refused proxy tunnel does not print the proxy's password" {
          return!
            task {
              use listener = new Sockets.TcpListener(IPAddress.Loopback, 0)
              listener.Start()
              let port = (listener.LocalEndpoint :?> IPEndPoint).Port
              let seen = System.Collections.Concurrent.ConcurrentQueue<string>()
              // A proxy that refuses every CONNECT, asking for credentials.
              let proxyServer =
                task {
                  for _ in 1..2 do
                    use! client = listener.AcceptTcpClientAsync()
                    use stream = client.GetStream()
                    use reader = new StreamReader(stream)
                    let mutable line = reader.ReadLine()
                    while not (System.String.IsNullOrEmpty line) do
                      seen.Enqueue line
                      line <- reader.ReadLine()
                    let answer =
                      "HTTP/1.1 407 Proxy Authentication Required\r\nProxy-Authenticate: Basic realm=\"p\"\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"
                    do! stream.WriteAsync(System.Text.Encoding.ASCII.GetBytes answer)
                }
              let proxy =
                new WebProxy(System.Uri $"http://alice:secret@127.0.0.1:{port}")
              proxy.Credentials <- NetworkCredential("alice", "secret")
              let profile = HostHttp.profileWithProxy HostHttp.defaultConfig proxy
              use _client = profile.client
              let! result =
                (HostHttp.send
                  profile
                  "GET"
                  "https://fixture.test/"
                  []
                  [||]
                  None
                  false)
                  .WaitAsync(System.TimeSpan.FromSeconds 10.0)
              match result with
              | Error(HttpRequestError.NetworkError failure) ->
                Expect.isFalse
                  ((string failure).Contains "secret")
                  $"the error names the proxy without its password: {failure}"
              | other -> failtest $"expected a refused tunnel, got {other}"
              do! proxyServer.WaitAsync(System.TimeSpan.FromSeconds 10.0)
              Expect.contains
                (List.ofSeq seen)
                "Proxy-Authorization: Basic YWxpY2U6c2VjcmV0"
                "the credentials still reach the proxy"
            }
        }

        testTask "streaming proxy connection failure names the proxy" {
          return!
            task {
              use listener = new Sockets.TcpListener(IPAddress.Loopback, 0)
              listener.Start()
              let port = (listener.LocalEndpoint :?> IPEndPoint).Port
              listener.Stop()
              let proxy = new WebProxy($"http://127.0.0.1:{port}")
              let profile = HostHttp.profileWithProxy HostHttp.defaultConfig proxy
              use _client = profile.client
              let! result =
                HostHttp.openStream
                  profile
                  "GET"
                  "https://fixture.test/"
                  []
                  [||]
                  None
                  false
              match result with
              | Error(HttpRequestError.NetworkError failure) ->
                Expect.equal
                  failure
                  (HttpNetworkFailure.ConnectionFailure(
                    HttpNetworkTarget.Proxy $"127.0.0.1:{port}",
                    Some "Connection refused"
                  ))
                  "connection failure names the proxy"
              | other -> failtest $"expected a proxy connection failure, got {other}"
            }
        }

        testTask "a refused connection says so, naming the host and port" {
          // A port that was just free: nothing listens there now.
          let port =
            let listener = new Sockets.TcpListener(IPAddress.Loopback, 0)
            listener.Start()
            let port = (listener.LocalEndpoint :?> IPEndPoint).Port
            listener.Stop()
            port
          let config =
            { HostHttp.defaultConfig with
                timeoutInMs = 5000
                allowedIP = fun _ -> true
                allowedHost = fun _ -> true }
          return!
            task {
              // Every request bypasses this proxy, so the connection is a direct one.
              let proxy = new WebProxy("http://proxy.invalid:1")
              proxy.BypassList <- [| ".*" |]
              let profile = HostHttp.profileWithProxy config proxy
              use _client = profile.client
              let! result =
                HostHttp.send
                  profile
                  "GET"
                  $"http://127.0.0.1:{port}/"
                  []
                  [||]
                  None
                  false
              match result with
              | Error(HttpRequestError.NetworkError failure) ->
                Expect.equal
                  failure
                  (HttpNetworkFailure.ConnectionFailure(
                    HttpNetworkTarget.Destination $"127.0.0.1:{port}",
                    Some "Connection refused"
                  ))
                  "connection failure names the destination"
              | other -> failtest $"expected a refused connection, got {other}"
            }
        } ]


/// The buffered send is the streaming send drained by the host, so what can go wrong while the
/// body is read has to come back as the same typed errors as the send itself. And the stream
/// carries the request body like the buffered call does.
module BodyTests =
  open System.Net.Http
  module HostHttp = LibExecution.HostHttp
  module HT = LibExecution.HostTypes

  /// A body that hands out `prefix`, then does what `after` says on the next read.
  type private Body
    (prefix : byte[], after : System.Threading.CancellationToken -> Task<int>) =
    inherit System.IO.Stream()
    let mutable sent = false
    override _.CanRead = true
    override _.CanSeek = false
    override _.CanWrite = false
    override _.Length = raise (System.NotSupportedException())
    override _.Position
      with get () = raise (System.NotSupportedException())
      and set _ = raise (System.NotSupportedException())
    override _.Flush() = ()
    override _.Seek(_, _) = raise (System.NotSupportedException())
    override _.SetLength _ = raise (System.NotSupportedException())
    override _.Write(_, _, _) = raise (System.NotSupportedException())
    override this.Read(buffer, offset, count) =
      this.ReadAsync(buffer, offset, count).Result
    override _.ReadAsync(buffer, offset, _count, cancel) =
      if not sent then
        sent <- true
        System.Array.Copy(prefix, 0, buffer, offset, prefix.Length)
        Task.FromResult prefix.Length
      else
        after cancel

  let private profileAnswering (body : unit -> System.IO.Stream) (limit : int64) =
    let handler =
      { new HttpMessageHandler() with
          member _.SendAsync(_, _) =
            Task.FromResult(
              new HttpResponseMessage(
                System.Net.HttpStatusCode.OK,
                Content = new StreamContent(body ())
              )
            ) }
    let client = new HttpClient(handler, MaxResponseContentBufferSize = limit)
    let profile : HostHttp.Profile =
      { config =
          { timeoutInMs = 500
            maxConnectionsPerHost = HostHttp.defaultMaxConnectionsPerHost
            streamIdleTimeoutMs = HostHttp.defaultStreamIdleTimeoutMs
            allowedIP = (fun _ -> true)
            allowedHost = (fun _ -> true) }
        client = client }
    (profile, client)

  let private sendTo
    (body : unit -> System.IO.Stream)
    (limit : int64)
    : Task<Result<HT.HttpResponse, HT.HttpRequestError>> =
    task {
      let (profile, client) = profileAnswering body limit
      try
        return!
          (HostHttp.send profile "GET" "http://fixture.test/" [] [||] None false)
            .WaitAsync(System.TimeSpan.FromSeconds 10.0)
      finally
        client.Dispose()
    }

  let tests =
    testList
      "the body"
      [ testTask "a body that stops arriving is a Timeout" {
          let! result =
            sendTo
              (fun () ->
                new Body(
                  "partial"B,
                  fun cancel ->
                    task {
                      do! Task.Delay(System.Threading.Timeout.Infinite, cancel)
                      return 0
                    }
                )
                :> System.IO.Stream)
              (1024L * 1024L)
          match result with
          | Error HT.HttpRequestError.Timeout -> ()
          | other -> failtest $"expected Timeout, got {other}"
        }

        testTask "a connection that breaks mid-body is a NetworkError" {
          let! result =
            sendTo
              (fun () ->
                new Body(
                  "partial"B,
                  fun _ -> Task.FromException<int>(IOException "connection reset")
                )
                :> System.IO.Stream)
              (1024L * 1024L)
          match result with
          | Error(HT.HttpRequestError.NetworkError failure) ->
            Expect.equal
              failure
              (HttpNetworkFailure.IoFailure("fixture.test", "connection reset"))
              "I/O failure preserves the raw detail"
          | other -> failtest $"expected NetworkError, got {other}"
        }

        testTask "a body over the client's buffer limit is a NetworkError" {
          let! result =
            sendTo
              (fun () ->
                new MemoryStream(Array.zeroCreate<byte> 2048) :> System.IO.Stream)
              1024L
          match result with
          | Error(HT.HttpRequestError.NetworkError(HttpNetworkFailure.IoFailure(authority,
                                                                                detail))) ->
            Expect.equal authority "fixture.test" "request authority"
            Expect.stringStarts detail "Cannot write more bytes" "raw detail"
          | other -> failtest $"expected NetworkError, got {other}"
        }

        testTask "a body at the limit is read whole" {
          let! result =
            sendTo
              (fun () -> new MemoryStream(Array.create 1024 7uy) :> System.IO.Stream)
              1024L
          match result with
          | Ok(response : HT.HttpResponse) ->
            Expect.equal response.body (Array.create 1024 7uy) "every byte"
          | Error e -> failtest $"expected the body, got {e}"
        }

        testTask "a stream sends its request body" {
          let mutable received : byte[] = [||]
          let handler =
            { new HttpMessageHandler() with
                member _.SendAsync(request, _) =
                  task {
                    let! bytes = request.Content.ReadAsByteArrayAsync()
                    received <- bytes
                    return new HttpResponseMessage(System.Net.HttpStatusCode.OK)
                  } }
          let client = new HttpClient(handler)
          try
            let profile : HostHttp.Profile =
              { config = HostHttp.defaultConfig; client = client }
            let! (result : Result<HT.HttpStreamHead, HT.HttpRequestError>) =
              HostHttp.openStream
                profile
                "POST"
                "http://fixture.test/"
                []
                "sent"B
                None
                false
            match result with
            | Ok head -> HostHttp.closeStream head.handle
            | Error e -> failtest $"expected a stream, got {e}"
            Expect.equal received "sent"B "the body reached the transport"
          finally
            client.Dispose()
        } ]


/// A gzip or brotli body, decoded when the request asks (`Middleware.decompress`) and left as it
/// came when it does not; and a stream left unread, whose connection goes back after the idle
/// timeout.
module DecodingTests =
  module HostHttp = LibExecution.HostHttp
  module HT = LibExecution.HostTypes

  let private text = "hello, compressed world"B

  let private gzip (bytes : byte[]) =
    use into = new MemoryStream()
    do
      use z = new GZipStream(into, CompressionLevel.Fastest)
      z.Write(bytes, 0, bytes.Length)
    into.ToArray()

  let private brotli (bytes : byte[]) =
    use into = new MemoryStream()
    do
      use z = new BrotliStream(into, CompressionLevel.Fastest)
      z.Write(bytes, 0, bytes.Length)
    into.ToArray()

  let private profileWith (idleMs : int) (encoding : string) (body : byte[]) =
    let handler =
      { new System.Net.Http.HttpMessageHandler() with
          member _.SendAsync(_, _) =
            let content = new System.Net.Http.ByteArrayContent(body)
            content.Headers.ContentEncoding.Add encoding
            Task.FromResult(
              new System.Net.Http.HttpResponseMessage(
                System.Net.HttpStatusCode.OK,
                Content = content
              )
            ) }
    let client = new System.Net.Http.HttpClient(handler)
    let profile : HostHttp.Profile =
      { config =
          { HostHttp.defaultConfig with
              streamIdleTimeoutMs = idleMs
              allowedIP = (fun _ -> true)
              allowedHost = (fun _ -> true) }
        client = client }
    (profile, client)

  let private hasHeader name (headers : List<string * string>) =
    headers |> List.exists (fun (k, _) -> String.equalsCaseInsensitive k name)

  let private sendWith encoding body decompress =
    task {
      let (profile, client) = profileWith 0 encoding body
      try
        return!
          HostHttp.send profile "GET" "http://fixture.test/" [] [||] None decompress
      finally
        client.Dispose()
    }

  let tests =
    testList
      "decoding"
      [ testTask "a gzip body is decoded when asked" {
          match! sendWith "gzip" (gzip text) true with
          | Ok(r : HT.HttpResponse) ->
            Expect.equal r.body text "the decoded body"
            Expect.isFalse
              (hasHeader "Content-Encoding" r.headers)
              "no encoding left"
            Expect.isFalse (hasHeader "Content-Length" r.headers) "no stale length"
          | Error e -> failtest $"expected the body, got {e}"
        }

        testTask "a brotli body is decoded when asked" {
          match! sendWith "br" (brotli text) true with
          | Ok(r : HT.HttpResponse) -> Expect.equal r.body text "the decoded body"
          | Error e -> failtest $"expected the body, got {e}"
        }

        testTask "a body is left as it came when not asked" {
          match! sendWith "gzip" (gzip text) false with
          | Ok(r : HT.HttpResponse) ->
            Expect.equal r.body (gzip text) "the raw body"
            Expect.isTrue (hasHeader "Content-Encoding" r.headers) "its encoding"
          | Error e -> failtest $"expected the body, got {e}"
        }

        testTask "a body that is not the gzip it says is a NetworkError" {
          match! sendWith "gzip" text true with
          | Error(HT.HttpRequestError.NetworkError(HttpNetworkFailure.IoFailure _)) ->
            ()
          | other -> failtest $"expected NetworkError, got {other}"
        }

        testTask "a stream is decoded when asked" {
          let (profile, client) = profileWith 0 "gzip" (gzip text)
          try
            match!
              HostHttp.openStream
                profile
                "GET"
                "http://fixture.test/"
                []
                [||]
                None
                true
            with
            | Ok head ->
              let! chunk = HostHttp.readChunk head.handle 1024
              HostHttp.closeStream head.handle
              Expect.equal chunk (Some text) "the decoded body"
            | Error e -> failtest $"expected a stream, got {e}"
          finally
            client.Dispose()
        }

        testTask "a stream left unread past the idle timeout is closed" {
          let (profile, client) = profileWith 100 "identity" text
          try
            match!
              HostHttp.openStream
                profile
                "GET"
                "http://fixture.test/"
                []
                [||]
                None
                false
            with
            | Ok head ->
              do! Task.Delay 600
              let! read =
                task {
                  try
                    let! _ = HostHttp.readChunk head.handle 1024
                    return "read"
                  with _ ->
                    return "failed"
                }
              HostHttp.closeStream head.handle
              Expect.equal read "failed" "a read after the timeout fails, not EOF"
            | Error e -> failtest $"expected a stream, got {e}"
          finally
            client.Dispose()
        } ]


/// Sequenced against ITSELF: `testSequencedGroup` runs these one at a time while still running
/// alongside other groups.
///
/// They share one `HttpListener`, which on Linux is .NET's managed implementation and does not take
/// forty concurrent requests well: one goes unaccepted and comes back `NetworkError`. Which one
/// varies, so it presents as a flake. Serialising them is also faster than not.
/// Where a redirect sends the next hop, and with what (`Libs.HttpClient.redirectOf`).
module RedirectTests =
  module C = Builtins.Http.Client.Libs.HttpClient

  let private hop method uri headers : C.Hop =
    { method = method; uri = uri; headers = headers; body = "b"B }

  let private credentials =
    [ "Authorization", "Bearer x"
      "Cookie", "c=1"
      "Proxy-Authorization", "Basic y"
      "Accept", "*/*" ]

  let private next (h : C.Hop) status location =
    match C.redirectOf h status [ "Location", location ] with
    | Some next -> next
    | None -> failtest $"expected a hop for {status}"

  let tests =
    testList
      "redirects"
      [ test "methods follow the fetch and curl -L rule" {
          let method m status =
            (next (hop m "https://a.test/x" []) status "/y").method
          Expect.equal (method "POST" 301) "GET" "a POST after a 301 is a GET"
          Expect.equal (method "POST" 302) "GET" "and after a 302"
          Expect.equal (method "PUT" 301) "PUT" "a PUT after a 301 stays one"
          Expect.equal (method "DELETE" 302) "DELETE" "a DELETE after a 302 too"
          Expect.equal
            (method "PUT" 303)
            "GET"
            "anything but GET or HEAD after a 303 is a GET"
          Expect.equal (method "HEAD" 303) "HEAD" "a HEAD stays one"
          Expect.equal (method "POST" 307) "POST" "a 307 keeps the method"
          Expect.equal (method "POST" 308) "POST" "and a 308"
          Expect.equal
            (next (hop "PUT" "https://a.test/x" []) 301 "/y").body
            "b"B
            "a kept method keeps its body"
        }
        test "credentials stay on their origin" {
          let names (n : C.Hop) = n.headers |> List.map fst
          Expect.equal
            (names (next (hop "GET" "https://a.test/x" credentials) 302 "/y"))
            [ "Authorization"; "Cookie"; "Proxy-Authorization"; "Accept" ]
            "the same origin keeps them"
          Expect.equal
            (names (
              next (hop "GET" "https://a.test/x" credentials) 302 "http://a.test/y"
            ))
            [ "Accept" ]
            "https to http drops them"
          Expect.equal
            (names (
              next (hop "GET" "https://a.test/x" credentials) 302 "https://b.test/y"
            ))
            [ "Accept" ]
            "another host drops them"
          Expect.equal
            (names (
              next
                (hop "GET" "https://a.test/x" credentials)
                302
                "https://a.test:8443/y"
            ))
            [ "Accept" ]
            "another port drops them"
        } ]


/// Which headers meant for one origin a send carries (`Libs.HttpClient.headersFor`), decided
/// for each hop, so a redirect to another origin leaves them behind.
module OriginHeaderTests =
  module C = Builtins.Http.Client.Libs.HttpClient

  let private hop uri headers : C.Hop =
    { method = "GET"; uri = uri; headers = headers; body = [||] }

  let private key = [ "https://api.example.com:443", "X-Api-Key", "k3y" ]

  let private sent uri headers = C.headersFor key (hop uri headers)

  let tests =
    testList
      "origin headers"
      [ test "a header goes to its origin only" {
          let k = [ "X-Api-Key", "k3y" ]
          Expect.equal (sent "https://api.example.com/a" []) k "its origin"
          Expect.equal
            (sent "https://API.example.com:443/b" [])
            k
            "whatever the case, with the port spelled out"
          Expect.equal (sent "http://api.example.com/a" []) [] "not over http"
          Expect.equal
            (sent "https://api.example.com.evil.test/a" [])
            []
            "not to a host that only starts with it"
          Expect.equal
            (sent "https://api.example.com:8443/a" [])
            []
            "not to another port"
          Expect.equal
            (sent "https://api.example.com/a" [ "x-api-key", "mine" ])
            [ "x-api-key", "mine" ]
            "one the request carries is kept"
        }
        test "an IPv6 header matches the address and port" {
          let key = [ "https://[2001:db8::1]:443", "X-Api-Key", "k3y" ]
          let sent uri = C.headersFor key (hop uri [])
          Expect.equal
            (sent "https://[2001:0db8:0:0:0:0:0:1]/a")
            [ "X-Api-Key", "k3y" ]
            "the same address and the default port"
          Expect.equal
            (sent "https://[2001:db8::1]:8443/a")
            []
            "a different port gets no header"
        }
        test "a redirect to another origin leaves it behind" {
          let first = hop "https://api.example.com/a" [ "Accept", "*/*" ]
          let after location =
            match C.redirectOf first 302 [ "Location", location ] with
            | Some next -> C.headersFor key next
            | None -> failtest "expected a hop"
          Expect.equal
            (C.headersFor key first)
            [ "Accept", "*/*"; "X-Api-Key", "k3y" ]
            "the first send carries it"
          Expect.equal
            (after "https://evil.test/steal")
            [ "Accept", "*/*" ]
            "another host does not get it"
          Expect.equal
            (after "/b")
            [ "Accept", "*/*"; "X-Api-Key", "k3y" ]
            "the same origin still does"
        } ]

let tests =
  [ versions |> List.map (fun v -> testList v (testsFromFiles v))
    [ StreamDvalTests.tests
      BodyTests.tests
      DecodingTests.tests
      ProtocolPolicyTests.tests
      AddressFallbackTests.tests
      TlsFailureTests.tests
      ProxyTests.tests
      TimeoutTests.tests
      TimeoutTests.perRequestTests
      HeaderValidationTests.tests
      RedirectTests.tests
      OriginHeaderTests.tests ] ]
  |> List.concat
  |> testList "HttpClient"
  |> testSequencedGroup "httpclient"
