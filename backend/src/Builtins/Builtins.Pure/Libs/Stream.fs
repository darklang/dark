/// Stream builtins. Surfaces the lazy `DStream` value from `LibExecution.RuntimeTypes` to
/// user code: `unfold`, `next`, `close` and `map`. The rest (`toList`, `filter`, `take`,
/// `concat`) is Dark over these, in `Stdlib.Stream`.
///
/// Alternatives considered but not taken:
/// - Channels (Go-style with separate reader/writer ends and
///   buffering) would add synchronization semantics Dark does not
///   have elsewhere; revisit if fan-in/fan-out becomes a real use
///   case.
/// - Actor mailboxes are not streams: `Exec.spawn` and `Host.await`
///   are the process story, this is the lazy-sequence one.
module Builtins.Pure.Libs.Stream

open System.Threading.Tasks

open Prelude

open LibExecution.RuntimeTypes
open LibExecution.Builtin.Shortcuts

module VT = LibExecution.ValueType
module Dval = LibExecution.Dval
module Interpreter = LibExecution.Interpreter
module Permissions = LibExecution.Permissions
module Stream = LibExecution.Stream
module Pending = LibExecution.Pending


let varA = TVariable "a"


/// Resolve the declared element TypeReference to a concrete
/// ValueType using the program's type table, so a package `T` in
/// `streamNext<T>` resolves too.
let private resolveElemVT (state : ExecutionState) (t : TypeReference) : ValueType =
  LibExecution.RuntimeTypes.TypeReference.toVT
    state.types
    LibExecution.RuntimeTypes.TST.empty
    t


/// An unfold's or a map's callable, with the access of the frame building the stream folded in.
/// The callable runs later, as a frame of whoever pulls or closes, under that frame's access
/// narrowed by what the callable captured (`Interpreter.requestApply`); folding the builder's in
/// keeps a narrow producer's stream narrow when a wider consumer drains it, and it is done once,
/// here, rather than on every pull.
let private narrowedBy
  (access : Permissions.Access)
  (app : Applicable)
  : Applicable =
  match app with
  | AppLambda l ->
    AppLambda { l with access = l.access |> Permissions.Access.constrainBy access }
  | AppNamedFn n ->
    let captured =
      match n.access with
      | Some a -> a |> Permissions.Access.constrainBy access
      | None -> access
    AppNamedFn { n with access = Some captured }


/// Drive a pull to its end from a builtin: a callable the stream hands back is applied as a
/// frame of this process and its answer handed back to the pull, waited for first where the
/// pull looks at it (an `unfold` step) and in flight where it does not (a `map`); native IO is
/// waited for. `k` gets the pulled element, which can be a read in flight.
let rec private drivePull
  (vm : VMState)
  (k : Option<Dval * StreamImpl> -> Dval)
  (step : Stream.PullStep)
  : Dval =
  match step with
  | Stream.Pulled r -> k r
  | Stream.Apply(app, arg, next, looks) ->
    Interpreter.requestApply vm app arg ValueNone (fun dv ->
      if looks then
        Interpreter.withValue vm dv (fun v -> drivePull vm k (next v))
      else
        drivePull vm k (next dv))
  | Stream.Wait t -> t |> Pending.map (drivePull vm k)


let fns () : List<BuiltInFn> =
  [ { name = fn "streamUnfold" 0
      typeParams = [ "s"; "a" ]
      parameters =
        [ Param.make "initial" (TVariable "s") "Initial state."
          Param.makeWithArgs
            "step"
            (TFn(
              NEList.singleton (TVariable "s"),
              TypeReference.option (TTuple(TVariable "a", TVariable "s", []))
            ))
            "Called with the current state; returns Some of a (next element, next
             state) pair to emit another element, or None to end the stream."
            [ "state" ]
          Param.makeWithArgs
            "release"
            (TFn(NEList.singleton (TVariable "s"), TUnit))
            "Run by `streamClose` on the state the closed stream holds, to close what the step reads"
            [ "state" ] ]
      returnType = TStream(TVariable "a")
      description =
        "Constructs a stream from a seed state and a step function. The step is "
        + "called once per pull — return Some of a (value, nextState) tuple to "
        + "yield an element, or None to end the stream. Useful for writing custom "
        + "lazy producers in Dark: file line readers, paginated API iterators, "
        + "protocol parsers like SSE, etc."
      fn =
        (function
        | state,
          vm,
          [ _; outputType ],
          [| initialState; DApplicable app; DApplicable release |] ->
          let elemType = resolveElemVT state outputType
          // The step runs on later pulls, as a frame of whoever is pulling, and the release
          // on a close; the access this frame holds now is folded into both (`narrowedBy`).
          let step = narrowedBy vm.activeAccess app
          let release = narrowedBy vm.activeAccess release
          DStream(Unfold(step, initialState, elemType, Some release))
        | _ -> incorrectArgs ())
      previewable = Pure
      callEffects = Set.empty
      deprecated = NotDeprecated }


    { name = fn "streamNext" 0
      typeParams = [ "a" ]
      parameters = [ Param.make "stream" (TStream varA) "" ]
      returnType = TypeReference.option (TTuple(varA, TStream varA, []))
      description =
        "The first element of <param stream> and the rest of it, or None when it is empty. Does not change <param stream>: calling again on it answers the same."
      fn =
        (function
        | state, vm, [ elemType ], [| s |] ->
          // The element type first: it can wait (a package type), and a request has to be the
          // body's first move or come after the pull's own wait, never after this one.
          let elemVT = resolveElemVT state elemType
          let pairKT = KTTuple(elemVT, ValueType.Known(KTStream elemVT), [])
          let answer r =
            r
            |> Option.map (fun (v, rest) -> DTuple(v, DStream rest, []))
            |> Dval.option pairKT
          drivePull vm answer (Stream.pullNext s)
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = Set.empty
      deprecated = NotDeprecated }


    { name = fn "streamClose" 0
      typeParams = [ "a" ]
      parameters = [ Param.make "stream" (TStream varA) "" ]
      returnType = TUnit
      description =
        "Releases the IO source behind <param stream> (an HTTP response, ...) now, rather "
        + "than at its end or when nothing holds it any more. What was already read stays; "
        + "the rest of the stream ends here. A stream from `streamUnfold` runs its release "
        + "instead. Does nothing to a stream with no IO source, and nothing the second time."
      fn =
        (function
        | _, vm, _, [| DStream impl |] ->
          match Stream.close impl with
          | Some(release, state) ->
            Interpreter.requestApply vm release state ValueNone (fun _ -> DUnit)
          | None -> DUnit
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = Set.empty
      deprecated = NotDeprecated }


    { name = fn "streamMap" 0
      typeParams = [ "a"; "b" ]
      parameters =
        [ Param.make "stream" (TStream varA) ""
          Param.makeWithArgs
            "fn"
            (TFn(NEList.singleton varA, TVariable "b"))
            "Transforms each element of <param stream> by applying <param fn>."
            [ "elem" ] ]
      returnType = TStream(TVariable "b")
      description =
        "Returns a new stream whose elements are <param fn> applied to each "
        + "element of <param stream>. Lazy — <param fn> runs only when the "
        + "returned stream is drained, and what it answers is not waited for."
      fn =
        (function
        | state, vm, [ _; outputType ], [| DStream src; DApplicable app |] ->
          let elemType = resolveElemVT state outputType
          // The callable runs as a frame of whoever drains; this frame's access is folded
          // into it now (`narrowedBy`).
          DStream(Mapped(src, narrowedBy vm.activeAccess app, elemType))
        | _ -> incorrectArgs ())
      previewable = Pure
      callEffects = Set.empty
      deprecated = NotDeprecated } ]


let builtins () = LibExecution.Builtin.make [] (fns ())
