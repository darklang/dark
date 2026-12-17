/// Standard libraries for reading data from the user via the CLI
module Builtins.Cli.Libs.Stdin

open System
open System.Threading.Tasks

open Prelude

open LibExecution.RuntimeTypes
open LibExecution.Effects
module Builtin = LibExecution.Builtin
module PackageRefs = LibExecution.PackageRefs
module NR = LibExecution.RuntimeTypes.NameResolution
module HE = LibExecution.HostEvents
module Scheduler = LibExecution.Scheduler
module Dval = LibExecution.Dval
module Bytes = LibExecution.Bytes

open Builtin.Shortcuts

module Pending = LibExecution.Pending

/// Read exactly `byteLength` BYTES of input from `reader`, as text.
///
/// The LSP frames each message with a `Content-Length` in bytes, and the header
/// before it is read a line at a time through the same buffered `Console.In`. So
/// the body has to come through that reader too (a raw-stream read would miss
/// whatever it already buffered), and its chars are counted back into the bytes
/// `encoding` decoded them from. Counting chars against a byte count would read
/// one char past the end per multi-byte char, into the next message's header.
///
/// Never asks for more chars than could fit in the bytes left, so it cannot
/// over-read. An `Error` when input ends early, or when the length ends inside a
/// character, which means the sender's count was wrong: the text would be mangled
/// and the stream is already out of step.
let readExactlyBytes
  (reader : IO.TextReader)
  (encoding : Text.Encoding)
  (byteLength : int)
  : Result<string, string> =
  let maxBytesPerChar = encoding.GetMaxByteCount 1
  let sb = Text.StringBuilder()
  let buffer = Array.zeroCreate<char> (max 2 (byteLength / maxBytesPerChar + 1))
  let mutable consumed = 0
  let mutable error = None
  while consumed < byteLength && Option.isNone error do
    let want = max 1 ((byteLength - consumed) / maxBytesPerChar)
    let mutable n = reader.Read(buffer, 0, want)
    // A surrogate pair is one character and encodes as a unit; never count half.
    if n > 0 && Char.IsHighSurrogate buffer[n - 1] then
      if reader.Read(buffer, n, 1) = 1 then n <- n + 1
    if n = 0 then
      error <- Some $"input ended after {consumed} of {byteLength} bytes"
    else
      consumed <- consumed + encoding.GetByteCount(buffer, 0, n)
      sb.Append(buffer, 0, n) |> ignore<Text.StringBuilder>
      if consumed > byteLength then
        error <-
          Some
            $"a length of {byteLength} bytes ends inside a character (read {consumed})"
  match error with
  | Some e -> Error e
  | None -> Ok(sb.ToString())


/// The reader every stdin read goes through. Redirected stdin is decoded strictly, so bytes that
/// are not UTF-8 are an error rather than U+FFFD. A terminal keeps `Console.In`, which echoes and
/// edits the line.
let private input : Lazy<IO.TextReader * Text.Encoding> =
  lazy
    (if Console.IsInputRedirected then
       let utf8 = Text.UTF8Encoding(false, true)
       let reader = new IO.StreamReader(Console.OpenStandardInput(), utf8, false)
       IO.TextReader.Synchronized reader, utf8
     else
       Console.In, Console.InputEncoding)

/// One read of stdin, as the stdin reader thread does it: a line, or a byte count read through
/// the same buffered reader (`readExactlyBytes`). The only place either is read once a scheduler
/// is running, so a header line and the body after it come off one reader in order.
let private readStdinFor (request : HE.StdinRequest) : HE.StdinResult =
  let reader, encoding = input.Force()
  try
    match request with
    | HE.StdinRequest.Line ->
      match reader.ReadLine() with
      | null -> Ok None
      | line -> Ok(Some line)
    | HE.StdinRequest.Bytes 0 -> Ok(Some "")
    | HE.StdinRequest.Bytes n ->
      readExactlyBytes reader encoding n |> Result.map Some
  with :? Text.DecoderFallbackException ->
    Error "stdin is not valid UTF-8"

/// Installed on the first wait for stdin, like the key source. Unlike keys it is installed for
/// redirected stdin too: a pipe is exactly what a language server reads.
let private installStdinSource () : unit =
  if HE.sources.readStdin.IsNone then HE.sources.readStdin <- Some readStdinFor

/// `Stdlib.Host.EventSpec`, as F#.
let private eventSpecOfDval (d : Dval) : HE.EventSpec =
  match d with
  | DEnum(_, _, _, "Key", []) -> HE.EventSpec.Key
  // Waiting goes around the descriptor checks a read makes, so only stdin, which the builtin's
  // `Stdin` effect already allows. Others are waited on with `syscallPoll`.
  | DEnum(_, _, _, "Readable", [ DInt64 0L ]) -> HE.EventSpec.Readable 0
  | DEnum(_, _, _, "Readable", _) ->
    RuntimeError.UncaughtException(
      "hostAwait waits on stdin's descriptor only",
      [ "spec", d ]
    )
    |> raiseRTE
  | DEnum(_, _, _, "Resized", []) -> HE.EventSpec.Resized
  | DEnum(_, _, _, "StoreChanged", []) -> HE.EventSpec.StoreChanged
  | DEnum(_, _, _, "Timer", [ DInt64 ms ]) -> HE.EventSpec.Timer ms
  | DEnum(_, _, _, "ExecDone", [ DUuid id ]) -> HE.EventSpec.ExecDone id
  | DEnum(_, _, _, "StdinLine", []) -> HE.EventSpec.StdinLine
  | DEnum(_, _, _, "StdinBytes", [ DInt64 n ]) when
    n >= 0L && n <= int64 Int32.MaxValue
    ->
    HE.EventSpec.StdinBytes(int n)
  | _ ->
    RuntimeError.UncaughtException("hostAwait: not an EventSpec", [ "spec", d ])
    |> raiseRTE


/// `Stdlib.Host.RawEvent`, from what the queue delivered. `Stdlib.Host.await` turns it into an
/// `Event`, describing a store change on the way.
let private eventToDval (ev : HE.HostEvent) : Dval =
  let typeName = FQTypeName.fqPackage (PackageRefs.Type.Stdlib.Host.rawEvent ())
  let case name fields = DEnum(typeName, typeName, [], name, fields)
  match ev with
  | HE.HostEvent.Key bytes -> case "Key" [ Bytes.newEphemeral bytes ]
  | HE.HostEvent.Readable fd -> case "Readable" [ DInt64(int64 fd) ]
  | HE.HostEvent.Resized -> case "Resized" []
  | HE.HostEvent.StoreChanged -> case "StoreChanged" []
  | HE.HostEvent.Timer _ -> case "Timer" []
  | HE.HostEvent.ExecDone id -> case "ExecDone" [ DUuid id ]
  | HE.HostEvent.Stdin(_, Ok(Some text)) ->
    case "Stdin" [ DString(String.normalizeOutside text) ]
  | HE.HostEvent.Stdin(_, Ok None) -> case "StdinClosed" []
  // Out of step: what comes next cannot be trusted, and a guess would be read as a message.
  | HE.HostEvent.Stdin(_, Error e) ->
    RuntimeError.UncaughtException($"reading stdin: {e}", []) |> raiseRTE
  | HE.HostEvent.Completed _
  | HE.HostEvent.Wake ->
    Exception.raiseInternal
      "an internal event reached a Dark subscriber"
      [ "event", ev ]


/// Wait for the first of `specs` without a scheduler: the thread is held, polling. `ExecDone` can
/// never fire here (no scheduler, no processes) and is ignored; a list of only `ExecDone` specs is
/// an internal error rather than a hang. Nothing pushes keys here, so `Key` answers Escape, which
/// every view takes as "quit".
let private awaitBlockingPolling
  (storeVersion : Option<unit -> int64>)
  (specs : HE.EventSpec list)
  : HE.HostEvent =
  let readable =
    specs
    |> List.choose (fun spec ->
      match spec with
      | HE.EventSpec.Readable fd -> Some fd
      | _ -> None)
  let wantsResize = List.contains HE.EventSpec.Resized specs
  let wantsStore = List.contains HE.EventSpec.StoreChanged specs
  let timer =
    specs
    |> List.tryPick (fun spec ->
      match spec with
      | HE.EventSpec.Timer ms -> Some ms
      | _ -> None)
  if List.contains HE.EventSpec.Key specs then
    HE.HostEvent.Key [| 27uy |]
  else
    if readable.IsEmpty && not wantsResize && not wantsStore && timer.IsNone then
      Exception.raiseInternal
        "hostAwait outside the scheduler with nothing that can fire"
        []
    let started = Diagnostics.Stopwatch.StartNew()
    let versionAt = storeVersion |> Option.map (fun v -> v ())
    let rec wait () =
      match
        HE.readinessSlice readable wantsResize 15, timer, storeVersion, versionAt
      with
      | Some ev, _, _, _ -> ev
      | None, Some ms, _, _ when started.ElapsedMilliseconds >= ms ->
        HE.HostEvent.Timer 0L
      | None, _, Some version, Some before when wantsStore && version () <> before ->
        HE.HostEvent.StoreChanged
      | _ -> wait ()
    wait ()


/// `awaitBlockingPolling`, except that stdin on its own is a plain blocking read. Mixed with
/// anything else it would need the reader thread, which only a scheduler drains, and nothing
/// outside one asks for that.
let private awaitBlocking
  (storeVersion : Option<unit -> int64>)
  (specs : HE.EventSpec list)
  : HE.HostEvent =
  let isStdin (spec : HE.EventSpec) =
    match spec with
    | HE.EventSpec.StdinLine
    | HE.EventSpec.StdinBytes _ -> true
    | _ -> false
  match specs with
  | [ HE.EventSpec.StdinLine ] ->
    HE.HostEvent.Stdin(HE.StdinRequest.Line, readStdinFor HE.StdinRequest.Line)
  | [ HE.EventSpec.StdinBytes n ] ->
    HE.HostEvent.Stdin(
      HE.StdinRequest.Bytes n,
      readStdinFor (HE.StdinRequest.Bytes n)
    )
  | _ when List.exists isStdin specs ->
    Exception.raiseInternal
      "hostAwait outside the scheduler can wait for stdin only on its own"
      [ "specs", specs ]
  | _ -> awaitBlockingPolling storeVersion specs


/// What a read of input answered, to name `dark profile`'s next slice: what was typed, control
/// bytes in caret notation (`^[[B` for Down), or the kind of event.
let private inputName (dv : Dval) : string =
  match dv with
  | DEnum(_, _, _, "Key", [ DBytes(Ephemeral bytes) ]) ->
    LibExecution.Profiler.typedName (bytes.ToArray())
  // named by the read that follows (`Profiler.readStdin`)
  | DEnum(_, _, _, "Readable", _) -> LibExecution.Profiler.stdinReadable
  | DEnum(_, _, _, name, _) -> name
  | _ -> "input"

/// A read of input, for `dark profile` (`LibExecution.Profiler`): the slice so far ends as the
/// wait begins, and the next is named after what arrived.
let private profiledRead (read : unit -> Dval) : Dval =
  if not (LibExecution.Profiler.isOn ()) then
    read ()
  else
    LibExecution.Profiler.waitingForInput ()
    read ()
    |> Pending.andThen (fun dv ->
      LibExecution.Profiler.gotInput (inputName dv)
      dv)


let fns () : List<BuiltInFn> =
  [ { name = fn "hostAwait" 0
      typeParams = []
      parameters =
        [ Param.make
            "specs"
            (TList(
              TCustomType(
                NR.ok (
                  FQTypeName.fqPackage (PackageRefs.Type.Stdlib.Host.eventSpec ())
                ),
                []
              )
            ))
            "" ]
      returnType =
        TCustomType(
          NR.ok (FQTypeName.fqPackage (PackageRefs.Type.Stdlib.Host.rawEvent ())),
          []
        )
      description =
        "Parks the calling process until the first of the given events happens, and returns "
        + "it. The contract every host loop is written against (docs/processes.md)."
      fn =
        (function
        | state, _, _, [| DList(_, Items(specs)) |] ->
          let specs = specs |> List.map eventSpecOfDval
          let isStdin (spec : HE.EventSpec) =
            match spec with
            | HE.EventSpec.StdinLine
            | HE.EventSpec.StdinBytes _ -> true
            | _ -> false
          let isInput (spec : HE.EventSpec) =
            match spec with
            | HE.EventSpec.Key
            | HE.EventSpec.Readable _ -> true
            | _ -> isStdin spec
          if List.exists isStdin specs then installStdinSource ()
          let wait () =
            match
              Scheduler.Scheduler.Current, Scheduler.Scheduler.CurrentProcess
            with
            | Some s, Some p -> s.Subscribe(p, specs) |> Pending.map eventToDval
            | _ -> (eventToDval (awaitBlocking state.host.storeVersion specs))
          if List.exists isInput specs then profiledRead wait else wait ()
        | _ -> incorrectArgs ())
      // Static, so the union of what any spec could need: a key is stdin, a store change is a
      // package read. A `[Timer 10]` alone still declares both; narrowing per call would need
      // the effect check to run inside the body, which nothing else does today.
      previewable = Impure
      callEffects = set [ Effect.Stdin; Effect.PackageRead; Effect.Raise ]
      deprecated = NotDeprecated } ]


let builtins () : Builtins = Builtin.make [] (fns ())
