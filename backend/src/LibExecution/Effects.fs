/// Static effects attached to functions.
///
/// Effects describe behavior; they do not grant runtime permission. Keep this
/// module independent of RuntimeTypes so it can be used by both ProgramTypes
/// and RuntimeTypes without introducing a compile-order cycle.
module LibExecution.Effects

open Prelude

/// A deliberately small initial vocabulary. Add a case only when callers need
/// to distinguish it for typechecking, viewing, replay, or scheduling.
[<RequireQualifiedAccess>]
type Effect =
  | Http
  | HttpServer
  | FileRead
  | FileWrite
  | EnvRead
  | EnvWrite
  | Stdin
  | Stdout
  | Clock
  | Random
  | Process
  | PackageRead
  | PackageWrite
  | TraceRead
  | TraceWrite
  /// Using a secret's value: sending it, signing with it, or handing it to a program. The value
  /// never reaches Dark code, and a grant names the secret, and may name where it goes.
  | Secret
  /// Starting a process that runs beside this one (`Exec.spawn`). Information, not a permission:
  /// the child runs under the spawner's access, so a grant would give it nothing.
  | Concurrency
  /// Changing this process's own in-memory state: dropping its package caches, arming its store
  /// watch. Nothing persistent, nothing another process sees, but it is what a live host does to
  /// take up an edit, so it is named rather than slipped in as a store write. Off by default, like
  /// every other class: a person turns it on with `dark permissions allow runtime`.
  | Runtime
  /// The effect for a builtin nobody can scope: it can reach anything on the
  /// host, and no rule could honestly say otherwise. `Sqlite.query` is the
  /// canonical case: it is given one database path, but the SQL it runs can
  /// say `ATTACH '/home/you/.ssh/id_rsa' AS x` and open any file on the
  /// machine. Checking the database path alone would pretend to confine
  /// something the runtime cannot see, so the builtin declares `Native`
  /// instead, which means "granting this hands over the keys". The same
  /// applies to raw descriptors and process handles (the operation names a
  /// number, not a resource). Plain host facts such as `uname` are not this:
  /// they name nothing and declare no effect at all. There is deliberately no
  /// scoped form: a policy grants it whole, with `allow native`, or not at all.
  | Native
  /// A call can stop with a runtime error: dividing by zero, an argument out of range, `unwrap`
  /// of a `None`. Information for a reader, not a permission: no policy grants or denies it, and
  /// a call that only raises is still pure.
  | Raise

let name (effect : Effect) : string =
  match effect with
  | Effect.Http -> "http"
  | Effect.HttpServer -> "http-server"
  | Effect.FileRead -> "file-read"
  | Effect.FileWrite -> "file-write"
  | Effect.EnvRead -> "env-read"
  | Effect.EnvWrite -> "env-write"
  | Effect.Stdin -> "stdin"
  | Effect.Stdout -> "stdout"
  | Effect.Clock -> "clock"
  | Effect.Random -> "random"
  | Effect.Process -> "process"
  | Effect.PackageRead -> "package-read"
  | Effect.PackageWrite -> "package-write"
  | Effect.TraceRead -> "trace-read"
  | Effect.TraceWrite -> "trace-write"
  | Effect.Secret -> "secret"
  | Effect.Concurrency -> "concurrency"
  | Effect.Runtime -> "runtime"
  | Effect.Native -> "native"
  | Effect.Raise -> "raise"

/// The case name, which is also the Dark case name and the source spelling in a
/// `:{Http, Clock}` row. Spelled out: `%A` needs reflection that a release build
/// does not keep.
let caseName (effect : Effect) : string =
  match effect with
  | Effect.Http -> "Http"
  | Effect.HttpServer -> "HttpServer"
  | Effect.FileRead -> "FileRead"
  | Effect.FileWrite -> "FileWrite"
  | Effect.EnvRead -> "EnvRead"
  | Effect.EnvWrite -> "EnvWrite"
  | Effect.Stdin -> "Stdin"
  | Effect.Stdout -> "Stdout"
  | Effect.Clock -> "Clock"
  | Effect.Random -> "Random"
  | Effect.Process -> "Process"
  | Effect.PackageRead -> "PackageRead"
  | Effect.PackageWrite -> "PackageWrite"
  | Effect.TraceRead -> "TraceRead"
  | Effect.TraceWrite -> "TraceWrite"
  | Effect.Secret -> "Secret"
  | Effect.Concurrency -> "Concurrency"
  | Effect.Runtime -> "Runtime"
  | Effect.Native -> "Native"
  | Effect.Raise -> "Raise"

/// What a refusal of this effect is refusing, in words, where the name alone does not say.
let plainWords (effect : Effect) : Option<string> =
  match effect with
  | Effect.Runtime ->
    Some
      "changing this process's own caches and store watch, which following an edit needs"
  | _ -> None

/// Every effect, in declaration order.
let all : List<Effect> =
  [ Effect.Http
    Effect.HttpServer
    Effect.FileRead
    Effect.FileWrite
    Effect.EnvRead
    Effect.EnvWrite
    Effect.Stdin
    Effect.Stdout
    Effect.Clock
    Effect.Random
    Effect.Process
    Effect.PackageRead
    Effect.PackageWrite
    Effect.TraceRead
    Effect.TraceWrite
    Effect.Secret
    Effect.Concurrency
    Effect.Runtime
    Effect.Native
    Effect.Raise ]

let fromName (wanted : string) : Option<Effect> =
  all |> List.tryFind (fun effect -> name effect = wanted)

/// Whether any of these effects touches the world. `Raise` alone does not, so it asks no
/// permission, is not logged, and orders nothing.
let performsAny (effects : Set<Effect>) : bool =
  Set.exists (fun effect -> effect <> Effect.Raise) effects

/// Effects shown to a reader that no policy grants or denies.
let informationOnly : Set<Effect> = set [ Effect.Raise; Effect.Concurrency ]

/// The effects a permission policy decides on: all but the information-only ones.
let permissionEffects (effects : Set<Effect>) : Set<Effect> =
  Set.difference effects informationOnly

/// A read effect observes the world without changing it, so calls whose effects are all reads
/// may run concurrently and complete in any order; the interpreter hands such a call back as a
/// promise when it has to wait (`docs/processes.md`, "Reads are concurrent"). `Http` is not one
/// here, since the one word covers every method and a policy grants it whole; the GET and HEAD
/// call is named a read below (`readsByMethod`). `Stdin` consumes input, so it is not one either.
/// `Clock` and `Random` are left out on purpose: reading the clock or a random number never
/// waits, so nothing is gained, and the one `Clock` call that does wait, `sleep`, is a wait the
/// program means to take, not a read to overlap.
let isRead (effect : Effect) : bool =
  match effect with
  | Effect.FileRead
  | Effect.EnvRead
  | Effect.PackageRead
  | Effect.TraceRead -> true
  | Effect.Http
  | Effect.HttpServer
  | Effect.FileWrite
  | Effect.EnvWrite
  | Effect.Stdin
  | Effect.Stdout
  | Effect.Clock
  | Effect.Random
  | Effect.Process
  | Effect.PackageWrite
  | Effect.TraceWrite
  | Effect.Secret
  | Effect.Concurrency
  | Effect.Runtime
  | Effect.Native
  | Effect.Raise -> false

/// Whether every call of a builtin with these effects is a read: non-empty, and nothing but
/// reads. What decides if a call whose result is not ready is handed back as a promise rather
/// than parking the process; `readsByMethod` names the builtins with calls that are reads too.
let readsOnly (effects : Set<Effect>) : bool =
  performsAny effects
  && Set.forall (fun effect -> isRead effect || effect = Effect.Raise) effects

/// Builtins whose declared effect is not a read but some of whose calls are: the HTTP client's
/// buffered call, whose GET or HEAD with no body is a read (`isReadMethod`; the interpreter
/// reads the arguments). `Http` stays one word in the permission language (a policy allows a
/// URL, not a method), so the read-ness of a GET is stated here, by the call, rather than by a
/// second effect name every policy would have to know. The streaming call is not one: an open
/// stream is not a value a read can hand back. A GET that carries a body is sent in order.
let readsByMethod (builtinName : string) : bool =
  builtinName = "httpClientRequest"
  || builtinName = "httpClientRequestWithSecrets"

/// GET or HEAD, in any case.
let isReadMethod (method : string) : bool =
  System.String.Equals(method, "GET", System.StringComparison.OrdinalIgnoreCase)
  || System.String.Equals(method, "HEAD", System.StringComparison.OrdinalIgnoreCase)

/// A scoped effect names a resource (a path, a URL, a variable, an executable),
/// so its exact request can only be built by the builtin body — or, for the
/// OS-facing ones, by the checked host boundary from the `Operation`. An
/// ambient effect has no resource and is checked once, from the builtin's
/// declared effects, before the body runs.
let isScoped (effect : Effect) : bool =
  match effect with
  | Effect.Http
  | Effect.HttpServer
  | Effect.FileRead
  | Effect.FileWrite
  | Effect.EnvRead
  | Effect.EnvWrite
  | Effect.Secret
  | Effect.Process -> true
  | Effect.Stdin
  | Effect.Stdout
  | Effect.Clock
  | Effect.Random
  | Effect.PackageRead
  | Effect.PackageWrite
  | Effect.TraceRead
  | Effect.TraceWrite
  | Effect.Concurrency
  | Effect.Runtime
  | Effect.Native
  | Effect.Raise -> false
