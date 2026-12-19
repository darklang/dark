/// Exact permission checks at host-effect boundaries.
///
/// Static `Effects` describe behavior for analysis. This module is the single
/// runtime access path: a scoped builtin constructs its exact `Request`
/// immediately before using the host resource, and every active policy must
/// allow it. OS-facing builtins go through `performHost`, which hands an
/// `Operation` to the checked host boundary; store-facing builtins such as
/// datastores use the `require*` helpers below. Operations that cannot be
/// scoped honestly, such as arbitrary SQLite SQL, are `Native` instead.
module LibExecution.PermissionCheck

open System.Threading.Tasks

open Prelude
open LibExecution.RuntimeTypes
module Permission = LibExecution.Permissions
module Effect = LibExecution.Effects

/// Record and report a denied operation, including checks before a run starts.
let raiseDenial
  (state : ExecutionState)
  (resource : string)
  (reason : Permission.PolicyDenial)
  (layer : Permission.Layer)
  (suggestion : Permission.Suggestion)
  : 'a =
  // Shared by every process spawned under this state, on any scheduler thread; the host reads
  // the list after the run, so a child's denial has to land in the parent's list, not a copy.
  let explicitlyDenied = reason = Permission.PolicyDenial.ExplicitlyDenied
  lock state.deniedRequests (fun () ->
    state.deniedRequests.Add
      { layer = layer
        resource = resource
        suggestion =
          if explicitlyDenied then None else Permission.Suggestion.rule suggestion
        anyArgsRule =
          if explicitlyDenied then
            None
          else
            Permission.Suggestion.anyArgsRule suggestion })
  RuntimeError.PermissionDenied(resource, reason, layer, suggestion) |> raiseRTE

let private raiseRejected (message : string) : 'a =
  RuntimeError.UncaughtException(message, []) |> raiseRTE

let private checkRequestWithAccess
  (state : ExecutionState)
  (_vm : VMState)
  (access : Permission.Access)
  (resource : unit -> string)
  (request : Permission.Request)
  : unit =
  match Permission.Access.decide request access with
  | None -> ()
  | Some denial ->
    raiseDenial
      state
      (resource ())
      denial.reason
      denial.layer
      (Permission.Request.suggestRule request)

/// Check a use of the secret <param name> with <param target>, which has no host operation of its
/// own: the value is read and used inside the sink.
let requireSecret
  (state : ExecutionState)
  (vm : VMState)
  (access : Permission.Access)
  (name : string)
  (target : Option<Permission.SecretTarget>)
  : unit =
  let resource () =
    match target with
    | None -> $"secret {name}"
    | Some(Permission.SecretTarget.Host host) -> $"secret {name} to {host}"
    | Some(Permission.SecretTarget.Program program) ->
      $"secret {name} to program {program}"
  checkRequestWithAccess
    state
    vm
    access
    resource
    (Permission.Request.secret name target)

/// Perform one host operation through the single checked boundary
/// (`Host.perform`), under the running builtin's access. Malformed requests
/// and policy denials raise runtime errors exactly like the `require*`
/// helpers; OS-level failures come back as structured data for the builtin to
/// surface as a guest-visible Result.
let performHostWithAccess
  (state : ExecutionState)
  (_vm : VMState)
  (access : Permission.Access)
  (op : Host.Operation)
  : Task<Result<Host.Response, Host.Failure>> =
  task {
    let! outcome =
      Host.performOnClock
        state.host
        state.clock
        state.random
        state.descriptorSession.Value
        access
        op
    match outcome with
    | Host.Outcome.Success response -> return Ok response
    | Host.Outcome.Failed failure -> return Error failure
    | Host.Outcome.Rejected message -> return raiseRejected message
    | Host.Outcome.Denied(layer, reason, resource, suggestion, _) ->
      return raiseDenial state resource reason layer suggestion
  }

let performHost
  (state : ExecutionState)
  (vm : VMState)
  (op : Host.Operation)
  : Task<Result<Host.Response, Host.Failure>> =
  performHostWithAccess state vm vm.activeAccess op

/// Check ambient effects against an explicitly supplied access. Builtins that
/// create a child guest state use this before host-side work performed on that
/// child's behalf; the invoking VM may belong to a broader trusted caller.
let requireBuiltinEffectsWithAccess
  (state : ExecutionState)
  (vm : VMState)
  (access : Permission.Access)
  (effects : Set<Effect.Effect>)
  (builtinName : string)
  : unit =
  // not permissionEffects: that builds a new set on every impure call
  for effect in effects do
    if
      not (Set.contains effect Effect.informationOnly)
      && not (Effect.isScoped effect)
    then
      checkRequestWithAccess
        state
        vm
        access
        (fun () ->
          match Effect.plainWords effect with
          | Some words -> $"`{builtinName}` ({Effect.name effect}: {words})"
          | None -> $"`{builtinName}` ({Effect.name effect})")
        (Permission.Request.ofAmbientEffect effect builtinName)

/// Whether the policy already allows a builtin's ambient effects, recording nothing: for a
/// spread chunk, which leaves a denial to the serial run.
let allowsBuiltinEffects
  (vm : VMState)
  (effects : Set<Effect.Effect>)
  (builtinName : string)
  : bool =
  let access = vm.activeAccess
  Effect.permissionEffects effects
  |> Set.forall (fun effect ->
    Effect.isScoped effect
    || Option.isNone (
      Permission.Access.decide
        (Permission.Request.ofAmbientEffect effect builtinName)
        access
    ))

/// Check a builtin's ambient effects — the ones with no resource parameter —
/// before its body runs. Scoped effects are checked by the body (or by the
/// host boundary from the `Operation` it constructs).
let requireBuiltinEffects
  (state : ExecutionState)
  (vm : VMState)
  (effects : Set<Effect.Effect>)
  (builtinName : string)
  : unit =
  requireBuiltinEffectsWithAccess state vm vm.activeAccess effects builtinName
