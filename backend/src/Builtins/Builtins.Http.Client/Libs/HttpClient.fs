/// HTTP client builtins: one send each, of the hop Dark asks for.
///
/// - `httpSend` reads the whole response, `body : Bytes`. A GET or HEAD with no body is a read,
///   handed back in flight (`Interpreter.callReadsOnly`); any other method is a write, in program
///   order.
/// - `httpOpen` answers once the response's headers are in, with a `body : Stream<Bytes>` pulled
///   a chunk at a time as it arrives.
///
/// Following redirects, retrying, the headers meant for one origin and decoding a body are Dark's
/// (`Stdlib.HttpClient`). Each hop is a call of its own, so each is checked against the grants and
/// the network guard for wherever it goes.
module Builtins.Http.Client.Libs.HttpClient

open System.Threading.Tasks

open Prelude
open LibExecution
open LibExecution.RuntimeTypes
open LibExecution.Effects
module VT = ValueType
module NR = LibExecution.RuntimeTypes.NameResolution
module Bytes = LibExecution.Bytes
module Stream = LibExecution.Stream
module Host = LibExecution.Host
module PermissionCheck = LibExecution.PermissionCheck
module Interpreter = LibExecution.Interpreter
module SecretUse = LibExecution.SecretUse
module Vault = LibExecution.HostSecrets

let responseOKType () =
  FQTypeName.fqPackage (PackageRefs.Type.Stdlib.HttpClient.response ())
let responseErrorType () =
  FQTypeName.fqPackage (PackageRefs.Type.Stdlib.HttpClient.requestError ())


module BadHeader =
  let toDT (err : HostTypes.HttpBadHeader) : Dval =
    let (caseName, fields) =
      match err with
      | HostTypes.HttpBadHeader.EmptyKey -> "EmptyKey", []
      | HostTypes.HttpBadHeader.InvalidContentType -> "InvalidContentType", []
      | HostTypes.HttpBadHeader.InvalidName -> "InvalidName", []
      | HostTypes.HttpBadHeader.InvalidValue -> "InvalidValue", []
    let typeName =
      FQTypeName.fqPackage (PackageRefs.Type.Stdlib.HttpClient.badHeader ())
    DEnum(typeName, typeName, [], caseName, fields)

module BadUrl =
  let toDT (err : HostTypes.HttpBadUrl) : Dval =
    let (caseName, fields) =
      match err with
      | HostTypes.HttpBadUrl.UnsupportedProtocol -> "UnsupportedProtocol", []
      | HostTypes.HttpBadUrl.InvalidHost -> "InvalidHost", []
      | HostTypes.HttpBadUrl.Loopback -> "Loopback", []
      | HostTypes.HttpBadUrl.PrivateNetwork -> "PrivateNetwork", []
      | HostTypes.HttpBadUrl.InvalidUri -> "InvalidUri", []
      | HostTypes.HttpBadUrl.InvalidRequest -> "InvalidRequest", []

    let typeName =
      FQTypeName.fqPackage (PackageRefs.Type.Stdlib.HttpClient.badUrlDetails ())
    DEnum(typeName, typeName, [], caseName, fields)

module NetworkTarget =
  let toDT (target : HostTypes.HttpNetworkTarget) : Dval =
    let caseName, host =
      match target with
      | HostTypes.HttpNetworkTarget.Destination host -> "Destination", host
      | HostTypes.HttpNetworkTarget.Proxy host -> "Proxy", host
    let typeName =
      FQTypeName.fqPackage (PackageRefs.Type.Stdlib.HttpClient.networkTarget ())
    DEnum(typeName, typeName, [], caseName, [ DString host ])

module NetworkFailure =
  let toDT (failure : HostTypes.HttpNetworkFailure) : Dval =
    let caseName, fields =
      match failure with
      | HostTypes.HttpNetworkFailure.DnsFailure target ->
        "DnsFailure", [ NetworkTarget.toDT target ]
      | HostTypes.HttpNetworkFailure.ConnectionFailure(target, detail) ->
        "ConnectionFailure",
        [ NetworkTarget.toDT target
          Dval.option KTString (detail |> Option.map DString) ]
      | HostTypes.HttpNetworkFailure.IoFailure(authority, detail) ->
        "IoFailure", [ DString authority; DString detail ]
    let typeName =
      FQTypeName.fqPackage (PackageRefs.Type.Stdlib.HttpClient.networkFailure ())
    DEnum(typeName, typeName, [], caseName, fields)

module RequestError =
  let toDT (err : HostTypes.HttpRequestError) : Dval =
    let (caseName, fields) =
      match err with
      | HostTypes.HttpRequestError.BadUrl details ->
        "BadUrl", [ BadUrl.toDT details ]
      | HostTypes.HttpRequestError.Timeout -> "Timeout", []
      | HostTypes.HttpRequestError.BadHeader err ->
        "BadHeader", [ BadHeader.toDT err ]
      | HostTypes.HttpRequestError.NetworkError failure ->
        "NetworkError", [ NetworkFailure.toDT failure ]
      | HostTypes.HttpRequestError.TlsError message ->
        "TlsError", [ DString message ]
      | HostTypes.HttpRequestError.BadMethod -> "BadMethod", []
      | HostTypes.HttpRequestError.NotAvailable -> "NotAvailable", []

    let typeName =
      FQTypeName.fqPackage (PackageRefs.Type.Stdlib.HttpClient.requestError ())
    DEnum(typeName, typeName, [], caseName, fields)


  let secretToDT (err : SecretUse.UseError) : Dval =
    let typeName =
      FQTypeName.fqPackage (PackageRefs.Type.Stdlib.HttpClient.requestError ())
    DEnum(typeName, typeName, [], "Secret", [ SecretUse.useErrorToDT err ])


let headersType = TList(TTuple(TString, TString, []))

let private headersToDval (headers : List<string * string>) : Dval =
  headers
  |> List.map (fun (k, v) ->
    DTuple(
      DString(String.normalizeOutside k),
      DString(String.normalizeOutside v),
      []
    ))
  |> Dval.list (KTTuple(VT.string, VT.string, []))

open LibExecution.Builtin.Shortcuts

let private hopType () =
  FQTypeName.fqPackage (PackageRefs.Type.Stdlib.HttpClient.hop ())
let private sentType () =
  FQTypeName.fqPackage (PackageRefs.Type.Stdlib.HttpClient.sent ())

let private sentTypeOf (bodyType : TypeReference) =
  TCustomType(NR.ok (sentType ()), [ bodyType ])

/// One send, as Dark wrote it (`Stdlib.HttpClient.Hop`).
type private Hop =
  {
    method : string
    url : string
    headers : List<string * string>
    body : Dval
    /// What is left of the exchange's time; `None` is the host's default, 0 or less no limit.
    timeoutMs : Option<int64>
    waitMs : int64
    jitter : bool
  }

let private hopOf (dv : Dval) : Hop =
  match dv with
  | DRecord(_, _, _, fields) ->
    let field name =
      match RecordFields.tryFind name fields with
      | Some v -> v
      | None -> Exception.raiseInternal "a hop is missing a field" [ "field", name ]
    let headers =
      match field "headers" with
      | DList(_, Items items) ->
        items
        |> List.map (function
          | DTuple(DString k, DString v, []) -> (k, v)
          | _ -> Exception.raiseInternal "a header is not a pair of strings" [])
      | _ -> Exception.raiseInternal "a hop's headers are not a list" []
    match field "method", field "url", field "waitMs", field "jitter" with
    | DString method, DString url, DInt64 waitMs, DBool jitter ->
      { method = method
        url = url
        headers = headers
        body = field "body"
        timeoutMs =
          match field "timeoutMs" with
          | DEnum(_, _, _, "Some", [ DInt64 ms ]) -> Some ms
          | _ -> None
        waitMs = waitMs
        jitter = jitter }
    | _ -> Exception.raiseInternal "a hop's fields are not what Hop says" []
  | _ -> incorrectArgs ()

/// Milliseconds as the host takes them. Past `Int32.MaxValue` (24 days) is as good as forever.
let private clampMs (ms : int64) : int =
  int (max 0L (min ms (int64 System.Int32.MaxValue)))

/// The longest a send waits before it goes, whatever it was asked.
let private longestWaitMs = 60_000L

/// The wait `hop` asks for: as given, or with `jitter` a random point in its upper half, so clients
/// that failed together do not all come back together.
let private waitOf (hop : Hop) : int64 =
  let full = min (max 0L hop.waitMs) longestWaitMs
  if hop.jitter then
    full / 2L + System.Random.Shared.NextInt64(full / 2L + 1L)
  else
    full

/// A `Sent<'body>`: the result, what is left of the time (0 when there is no limit) and the host's
/// clock when it came, which a dated `Retry-After` is read against.
let private sentOf
  (bodyType : ValueType)
  (deadline : Option<int64>)
  (result : Dval)
  : Dval =
  let typ = sentType ()
  let left =
    match deadline with
    | Some at -> max 1L (at - System.Environment.TickCount64)
    | None -> 0L
  let fields =
    [ ("result", result)
      ("timeLeftMs", Dval.dint64 left)
      ("atMs", Dval.dint64 (System.DateTimeOffset.UtcNow.ToUnixTimeMilliseconds())) ]
  DRecord(typ, typ, [ bodyType ], RecordFields.ofList fields)

/// `Ok` and `Error` of a `Result<Response<'body>, RequestError>`, for a body of `bodyType`.
let private resultOf (bodyType : ValueType) =
  let ok = KTCustomType(responseOKType (), [ bodyType ])
  let error = KTCustomType(responseErrorType (), [])
  (Dval.resultOk ok error, Dval.resultError ok error)

/// A `Response<'body>` record, headers as the host answered them, from `url`.
let private responseOf
  (bodyType : ValueType)
  (url : string)
  (statusCode : int)
  (headers : List<string * string>)
  (body : Dval)
  : Dval =
  let typ = responseOKType ()
  let fields =
    [ ("statusCode", Dval.dint64 (int64 statusCode))
      ("headers", headersToDval headers)
      ("body", body)
      ("url", DString url) ]
  DRecord(typ, typ, [ bodyType ], RecordFields.ofList fields)

/// Where a secret goes in a request: `Stdlib.HttpClient.SecretPart`.
type private SecretPart =
  | Header of name : string * List<SecretUse.Piece>
  | Query of name : string * List<SecretUse.Piece>
  | Body of List<SecretUse.Piece>

let private secretPartsOf (state : ExecutionState) (dv : Dval) : List<SecretPart> =
  match dv with
  | DList(_, Items items) ->
    items
    |> List.map (fun item ->
      match item with
      | DEnum(_, _, _, "Header", [ DString name; pieces ]) ->
        Header(name, SecretUse.piecesOfDval state pieces)
      | DEnum(_, _, _, "Query", [ DString name; pieces ]) ->
        Query(name, SecretUse.piecesOfDval state pieces)
      | DEnum(_, _, _, "Body", [ pieces ]) ->
        Body(SecretUse.piecesOfDval state pieces)
      | _ -> Exception.raiseInternal "not a Stdlib.HttpClient.SecretPart" [])
  | _ -> incorrectArgs ()

/// One send as it goes out.
type private Out =
  { method : string; url : string; headers : List<string * string>; body : byte[] }

let private originOf (uri : System.Uri) =
  (uri.Scheme.ToLowerInvariant(), uri.IdnHost.ToLowerInvariant(), uri.Port)

/// <param out> with its secrets filled in for where it goes. Headers go to the exchange's first
/// origin only, as an `Authorization` does; query pieces to the first url only; a body while the
/// hop keeps the first's method. Each secret has to be granted for the hop's host.
let private withSecrets
  (deleted : SecretRef -> bool)
  (check : SecretRef -> Option<SecretUse.Target> -> unit)
  (note : string -> Option<SecretUse.Target> -> List<SecretUse.Use> -> unit)
  (vault : Lazy<Result<Vault.Vault, string>>)
  (parts : List<SecretPart>)
  (first : Hop)
  (out : Out)
  : Result<Out, SecretUse.UseError> =
  match parts, System.Uri.TryCreate(out.url, System.UriKind.Absolute) with
  | [], _
  | _, (false, _) -> Ok out
  | _, (true, here) ->
    let sameOrigin =
      match System.Uri.TryCreate(first.url, System.UriKind.Absolute) with
      | true, origin -> originOf origin = originOf here
      | _ -> false
    let target = Some(Permissions.SecretTarget.Host(here.IdnHost.ToLowerInvariant()))
    let render pieces = SecretUse.render deleted check vault target pieces
    let text sink pieces =
      render pieces
      |> Result.bind (fun (bytes, uses) ->
        SecretUse.asText uses bytes
        |> Result.map (fun value ->
          note sink target uses
          value))
    parts
    |> List.fold
      (fun acc part ->
        match acc, part with
        | Error e, _ -> Error e
        | Ok out, Header(name, pieces) when sameOrigin ->
          text "header" pieces
          |> Result.map (fun value ->
            { out with headers = out.headers @ [ (name, value) ] })
        | Ok out, Query(name, pieces) when out.url = first.url ->
          text "query" pieces
          |> Result.map (fun value ->
            let separator = if out.url.Contains "?" then "&" else "?"
            let piece =
              System.Uri.EscapeDataString name
              + "="
              + System.Uri.EscapeDataString value
            { out with url = out.url + separator + piece })
        | Ok out, Body pieces when out.method = first.method ->
          render pieces
          |> Result.map (fun (bytes, uses) ->
            note "body" target uses
            { out with body = bytes })
        | Ok out, _ -> Ok out)
      (Ok out)

/// Send `hop` once: wait what it asks, then perform `operation` under what is left of its time,
/// and answer its `Sent`. Without a wait the operation is named to the interpreter
/// (`requestHost`), as every builtin's is, so `ps` can say what the process waits on; after one it
/// is performed here, from the wait's continuation. The `WithSecrets` twins take the exchange's
/// first hop and the secrets too: the host fills them in, and what comes back is scrubbed of
/// every value they may have sent.
let private sendOnce
  (state : ExecutionState)
  (vm : VMState)
  (bodyType : ValueType)
  (operation : Out -> int -> Host.Operation)
  (answer : List<string> -> Out -> Host.Response -> Dval)
  (args : Dval[])
  : Dval =
  let hopDval, secrets =
    match args with
    | [| hop |] -> hop, None
    | [| hop; first; parts |] -> hop, Some(hopOf first, secretPartsOf state parts)
    | _ -> incorrectArgs ()
  let hop = hopOf hopDval
  let (_, resultError) = resultOf bodyType
  let budget =
    hop.timeoutMs |> Option.defaultValue (int64 HostTypes.defaultHttpTimeoutMs)
  let deadline =
    if budget > 0L then
      Some(System.Environment.TickCount64 + int64 (clampMs budget))
    else
      None
  let access = vm.activeAccess
  let vault = lazy (Vault.read state.host.protectedPaths)
  let values =
    match secrets with
    | None -> []
    | Some(_, parts) ->
      parts
      |> List.collect (function
        | Header(_, pieces)
        | Query(_, pieces)
        | Body pieces -> pieces)
      |> SecretUse.valuesIn vault
  let sent (result : Dval) = sentOf bodyType deadline (SecretUse.scrub values result)
  let failed (err : Dval) = sent (resultError err)
  let wait = waitOf hop
  let fits =
    match deadline with
    | Some at -> System.Environment.TickCount64 + wait < at
    | None -> true
  // What the host takes: what is left of the time, and 0 for no limit.
  let timeoutMs () =
    match deadline with
    | Some at -> max 1 (clampMs (at - System.Environment.TickCount64))
    | None -> 0
  let finish (out : Out) (outcome : Result<Host.Response, Host.Failure>) =
    match outcome with
    | Ok response -> sent (answer values out response)
    | Error failure ->
      let authority =
        match System.Uri.TryCreate(out.url, System.UriKind.Absolute) with
        | true, uri -> uri.Authority
        | _ -> out.url
      HostTypes.HttpRequestError.NetworkError(
        HostTypes.HttpNetworkFailure.IoFailure(authority, failure.message)
      )
      |> RequestError.toDT
      |> failed
  if not fits then
    failed (RequestError.toDT HostTypes.HttpRequestError.Timeout)
  else
    match hop.body with
    | DBytes bodyRef ->
      Bytes.withBytes state bodyRef (fun body ->
        let out =
          { method = hop.method; url = hop.url; headers = hop.headers; body = body }
        let prepared =
          match secrets with
          | None -> Ok out
          | Some(first, parts) ->
            let check (s : SecretRef) target =
              PermissionCheck.requireSecret state vm access s.name target
            withSecrets
              (SecretUse.isDeleted state)
              check
              (SecretUse.note state)
              vault
              parts
              first
              out
        match prepared with
        | Error e -> failed (RequestError.secretToDT e)
        | Ok out ->
          if wait = 0L then
            Interpreter.requestHost vm (operation out (timeoutMs ())) (finish out)
          else
            task {
              do! Task.Delay(clampMs wait)
              let! outcome =
                PermissionCheck.performHostWithAccess
                  state
                  vm
                  access
                  (operation out (timeoutMs ()))
              return finish out outcome
            }
            |> Pending.ofTask)
    | _ -> incorrectArgs ()

let private parameters =
  [ Param.make
      "hop"
      (TCustomType(NR.ok (hopType ()), []))
      "The one send: method, url, headers and body, what is left of the exchange's time, and how long to wait before sending" ]


let private secretPartsType =
  TList(
    TCustomType(
      NR.ok (FQTypeName.fqPackage (PackageRefs.Type.Stdlib.HttpClient.secretPart ())),
      []
    )
  )

/// `plain` under `name`, also sending secrets: the exchange's first hop and the secrets as two
/// more parameters, and the `secret` effect besides `http`.
let private secretTwin (name : string) (plain : BuiltInFn) : BuiltInFn =
  { plain with
      name = fn name 0
      parameters =
        parameters
        @ [ Param.make
              "first"
              (TCustomType(NR.ok (hopType ()), []))
              "The exchange's first hop: a header secret goes to its origin only, a query secret to its url only, and a body secret while the method is its"
            Param.make
              "secrets"
              secretPartsType
              "Headers, query pieces and a body that hold secrets, filled in by the host as the hop goes out. Each secret has to be granted for the hop's host" ]
      description =
        plain.description
        + " The secrets in <param secrets> are filled in by the host, and what comes back is "
        + "scrubbed of their values."
      callEffects = Set.add Effect.Secret plain.callEffects }


let private sendFn : BuiltInFn =
  { name = fn "httpSend" 0
    typeParams = []
    parameters = parameters
    returnType = sentTypeOf TBytes
    description =
      "Send <param hop> once and read the whole response. A GET or HEAD with no body is a "
      + "read: it runs concurrently with what follows and is waited for where the response "
      + "is first looked at. Any other method runs in program order. Redirects, retries and "
      + "decoding are <fn Stdlib.HttpClient.sendRaw>'s."
    fn =
      let (resultOk, resultError) = resultOf VT.bytes
      (fun (struct (state, vm, _, args)) ->
        sendOnce
          state
          vm
          VT.bytes
          (fun out timeoutMs ->
            Host.Operation.HttpRequest(
              HostTypes.HttpProfile.Guest,
              out.method,
              out.url,
              out.headers,
              out.body,
              Some timeoutMs
            ))
          (fun values out response ->
            match Host.expectHttp response with
            | Ok r ->
              responseOf
                VT.bytes
                out.url
                r.statusCode
                r.headers
                (Bytes.newEphemeral (SecretUse.scrubBytes values r.body))
              |> resultOk
            | Error e -> resultError (RequestError.toDT e))
          args)
    previewable = Impure
    callEffects = set [ Effect.Http ]
    deprecated = NotDeprecated }


// The body is not buffered into a byte[]: the host keeps the response in its stream table,
// and the DStream reads chunks through the host-issued handle, each once, kept for every
// holder of the body. Each read is one Bytes element of up to 64 KB.
//
// The disposer releases the host-side response when the body is read to its end, on
// `Builtin.streamClose`, or when the GC finds nothing left that could read it
// (`StreamSource`'s finalizer). Chunk reads and the close go directly to `HostHttp`: the
// transfer was authorized when the stream was opened, and the handle is host-issued.
/// A response body as `Stream<Result<Bytes, RequestError>>`: each chunk read is an `Ok`, and a
/// read that fails ends the stream with an `Error` saying why, so a body cut short is never
/// taken for a whole one. What is read is passed through <param through> first, with the last
/// <param keep> bytes held back until the next read, so a secret split across two reads is
/// scrubbed whole.
let private bodyStream
  (authority : string)
  (through : byte[] -> byte[])
  (keep : int)
  (handle : int64)
  : Dval =
  let errorKT = KTCustomType(responseErrorType (), [])
  let ok (bytes : byte[]) = Dval.resultOk KTBytes errorKT (Bytes.newEphemeral bytes)
  let failed (message : string) =
    HostTypes.HttpRequestError.NetworkError(
      HostTypes.HttpNetworkFailure.IoFailure(authority, message)
    )
    |> RequestError.toDT
    |> Dval.resultError KTBytes errorKT
  // what is held back, or None once the stream has ended
  let rec read (held : Option<byte[]>) : Task<Option<Dval * Option<byte[]>>> =
    task {
      match held with
      | None -> return None
      | Some carry ->
        match! Host.httpStreamRead handle Stream.chunkSize with
        | Error message -> return Some(failed message, None)
        // nothing to scrub: each read is a chunk as it came
        | Ok(Some buf) when buf.Length > 0 && keep = 0 && carry.Length = 0 ->
          return Some(ok (through buf), Some carry)
        | Ok(Some buf) when buf.Length > 0 ->
          let all = through (Array.append carry buf)
          let cut = max 0 (all.Length - keep)
          if cut = 0 then
            return! read (Some all)
          else
            return
              Some(
                ok (Array.sub all 0 cut),
                Some(Array.sub all cut (all.Length - cut))
              )
        | Ok _ when carry.Length = 0 -> return None
        | Ok _ -> return Some(ok carry, None)
    }
  Stream.newFromIOWith
    (ValueType.Known(
      KTCustomType(Dval.resultType (), [ VT.bytes; ValueType.Known errorKT ])
    ))
    read
    (Some [||])
    (Some(fun () -> Host.httpStreamClose handle))

let private chunkType () =
  TypeReference.result TBytes (TCustomType(NR.ok (responseErrorType ()), []))

let private openFn : BuiltInFn =
  { name = fn "httpOpen" 0
    typeParams = []
    parameters = parameters
    returnType = sentTypeOf (TStream(chunkType ()))
    description =
      "Send <param hop> once, in program order, and answer once the response's headers are "
      + "in, with a `body` that is a lazy <type Stream> of chunks, read as they arrive: each "
      + "an {{Ok}}, and an {{Error}} last when the body could not be read to its end. The "
      + "response is released when the stream is read to its end or "
      + "`Builtin.streamClose`d. Redirects and retries are <fn Stdlib.HttpClient.streamRaw>'s."
    fn =
      let streamOfBytes =
        ValueType.Known(
          KTStream(
            ValueType.Known(
              KTCustomType(
                Dval.resultType (),
                [ VT.bytes; ValueType.Known(KTCustomType(responseErrorType (), [])) ]
              )
            )
          )
        )
      let (resultOk, resultError) = resultOf streamOfBytes
      (fun (struct (state, vm, _, args)) ->
        sendOnce
          state
          vm
          streamOfBytes
          (fun out timeoutMs ->
            Host.Operation.HttpStreamOpen(
              HostTypes.HttpProfile.Guest,
              out.method,
              out.url,
              out.headers,
              out.body,
              Some timeoutMs
            ))
          (fun values out response ->
            match Host.expectHttpStream response with
            | Ok head ->
              let authority =
                match System.Uri.TryCreate(out.url, System.UriKind.Absolute) with
                | true, uri -> uri.Authority
                | _ -> out.url
              let body =
                match values with
                | [] -> bodyStream authority (fun bytes -> bytes) 0 head.handle
                | _ ->
                  bodyStream
                    authority
                    (SecretUse.scrubBytes values)
                    (SecretUse.longest values - 1)
                    head.handle
              responseOf streamOfBytes out.url head.statusCode head.headers body
              |> resultOk
            | Error e -> resultError (RequestError.toDT e))
          args)
    previewable = Impure
    callEffects = set [ Effect.Http ]
    deprecated = NotDeprecated }


let fns () : List<BuiltInFn> =
  [ sendFn
    secretTwin "httpSendWithSecrets" sendFn
    openFn
    secretTwin "httpOpenWithSecrets" openFn ]


let builtins () = Builtin.make [] (fns ())
