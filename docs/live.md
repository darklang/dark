# Live programming: running things follow your edits

A process that stays up (a TUI, `dark serve`, a daemon) keeps running the code you
had when it started, unless something tells it the store changed and it resolves its
entry names again. This is that something, and the rules a host follows once it has
heard.

`dark docs live` is the short, user-facing version of this document: a live
view (`dark ps --watch`, `dark traces show <fn> --watch`), a `serve --live`, live values
in the editor. This is the design and the rules a host follows.

---

## The idea in one paragraph

Reload is name resolution, not code replacement. An edit never overwrites a version:
it binds a name to a new hash, and the old hash stays in the store. So a host goes
live by dropping its name caches, resolving its entry name again and calling whatever
hash that is now. In-flight work keeps the hashes it started with. A fn reference held
as a value (a closure, a router handed to a server at start) keeps its hash until
someone resolves the name again, which is why `serve` holds the router's LOCATION and
resolves per request, and why a daemon written as one long-running fn needs a restart
(Daemons, below).

## The signal (how a process learns)

`LibDB.Sqlite.DataVersion.current ()`, read through `LibDB.Caching.storeVersion` (which drops the
name caches when it moved), `Builtin.storeVersion`, `LanguageTools.Live.version`.

`PRAGMA data_version` is a per-connection counter that moves when a commit lands
through any OTHER connection, in this process or another. LibDB opens a pooled
connection per query, so the pragma is asked on one connection held for the life of
the process (one per store, since tests swap stores and back). The number itself means
nothing; "same as last time" or "moved" does, and only within one process.

A config write or a trace write moves it too. `LanguageTools.Live.poll` tells those apart from
an edit by asking the op log what landed (below), and answers `None` for them.

## What changed (`LanguageTools.Live.poll`, `SCM.PackageOps.landedSince`)

A `Watch` is a branch, the last counter seen, the newest insert time (`created_at`,
millisecond resolution) seen so far, and the ids already seen at that instant.
`poll` returns the next `Watch` and, when something landed, a `Change`: the ops, the
names they bound or unbound (`touched`), or `unknown` when it will not describe them
(more than 500 ops in one poll, which a host treats as "everything changed").

Why insert time and not the origin stamp or the rowid: the origin stamp is a logical
clock that traces ahead after a big batch (a package reload mints thousands of stamps a
millisecond apart), so an op authored in the next process can carry a stamp EARLIER
than the log's newest and never sort as "after" it; a peer's ops arrive with the peer's
clock. A rowid is reused after a delete. Insert time only moves forward on this store.

What insert time cannot do is tell a new op from an old one handed back by a draft
rewrite: `WipRefresh` deletes and re-inserts main's draft (with a fresh insert time and
the same ids) when a forward reference resolves. That is rare; when it happens the poll
sees a flood and reports `unknown`, and the host re-runs everything. Correct, not
precise. A rewrite that preserved `created_at` for unchanged ops (it already preserves
`origin_ts`) would make it precise; that is a `LibDB/Inserts.fs` change and is not done.

Every poll reads from that instant on, the instant itself included, and drops the ids
it has already seen there. The clock moving past the instant does not close it: writes
take the store's one write lock in turn, so a transaction still in flight stamps no
earlier than what is committed, but it can stamp the same instant and commit after the
clock has moved on. A watch that stopped reading an instant once the clock passed it
missed such an op for good. The stamps are milliseconds so that the ids held are a
handful: at second resolution a reload put thousands in one second, and reading them
back on every poll cost 400 ms a poll.

The watch's next instant and ids come from the rows that poll read, not from the log
read again, so an op that lands between the two reads is still ahead of the watch.

Reading the store's version drops the name caches (`LibDB.Caching.storeVersion` calls
`invalidateAll` when the counter moved), so by the time `poll` reports a change the caller's
next name lookup sees the store as it is. That is the whole reload.

## Which caches drop, which survive

| cache | keyed by | on a change |
|---|---|---|
| `LibDB.PackageManager.pt.findFn` / `findType` / `findValue` | location | dropped by `invalidateAll`; the next lookup reads the new binding |
| `LibDB.PackageManager.ptForBranch` per-branch lookups | branch id, location | dropped by `invalidateAll` |
| `LibDB.PackageManager.harmfulCache` | none (a set of hashes) | dropped by `invalidateAll` |
| `LibDB.PackageManager.rt.getFn` / `getType` / `getValue`, `pt.getFn` ... | hash | dropped by `invalidateAll` too, harmlessly: a hash's body never changes, the entry refills on the next call |
| `ExecutionState.packageFnCallCache` | hash | survives; correct, a hash's call data never changes |
| `ExecutionState.lambdaInstrCache` | lambda id | survives; `CreateLambda` overwrites the entry, so it holds the newest version that ran |
| `VMState.lambdaInstrDataCache`, the spread oracle's lambda memo | lambda id, with the impl it was built from | survives; an entry for another impl is rebuilt, since a new version of a fn keeps its lambdas' ids and a pooled VM outlives a reload |
| `RuntimeTypes.Types` `DeclCache` | type hash | survives |
| `Interpreter` package-policy memo | hash, per call data | survives; keyed on the policy fn's identity |

The rule: name-keyed answers drop, hash-keyed answers stay. The test
`tests/Interpreter/Reload` pins the consequence: a fn reference held before an edit
runs the old body afterwards, a fresh lookup of the name runs the new one.

## Does it reach what I'm showing (`LanguageTools.Live.affects`)

`affects change entry` is true when `entry` is one of the touched names or depends,
transitively, on one of them. Reverse edges from `package_dependencies`, matched by
NAME (`SCM.Deps.dependentsOf`), so a caller still pointing at the previous version of
a name is found, which is exactly the caller a live host is. Over-approximates
(a dependent through a branch that never runs is still a dependent) and never misses.
An `unknown` change affects everything; a walk past 2,000 names answers true.

## Which version to run (`LanguageTools.Live.LastGood`)

`LastGood` holds an entry LOCATION, the hash the host is on, and, when the newest
version is not that hash, the at-rest report that says why. `refresh branchId landed
lg` looks the name up again and:

- checks at rest (`AtRestTypeChecker.checkPackageOps`, against the store's closure) the
  newest version when its hash differs from the one held, AND every declaration in
  `landed` (the change's ops);
- on `Failed`, keeps the previous hash and carries the report;
- otherwise adopts the newest hash.

The second half is what catches a broken CALLEE. Propagation repoints the entry at the
new callee, and the entry's own body still checks clean against the callee's unchanged
signature; checking the entry alone would adopt a version that fails on its first call.
So a broken save never blanks a screen or a site: the previous version is still in the
store, and it still runs, on the callees it was built against.

`Live.applicable(lg)` is the callable for the held hash (`Builtin.applicableByHash`;
`Live.applicableByName` gets one by name, by evaluating the name). `Live.diagnostic(lg)` is the one line for a band or
a log.

## `serve` follows edits

`dark serve <router>` resolves the router by name at start (`Live.applicableByName`, which
evaluates the name: the "no such fn" check and the bind-time approval root), then hands `Stdlib.HttpServer.serveLive` a
`LanguageTools.Live.Router.State` and `Router.step`. Per request the server runs `step` over
the state it keeps between requests; `step` polls, and when the change reaches the
router it refreshes `LastGood` and answers with the handler for this request. The
decision is Dark's; F# only holds the state between requests, because a Dark value
cannot outlive the call that made it. Two requests in flight may both run the step;
it is idempotent (a poll and at most one check), so the race costs a repeated check.

The router's hash is the approval root, so the guest state is re-derived when the hash
moves. With or without `--live`, it is also re-derived once the policy file has changed,
so an approval or a `permissions` edit made while the server runs counts from the next
request; the check is the policy store's cached read, one stat per request. A newly broken version is said once on stderr (`[live] <entry>: still on the
last good version; the newest has a type error: <why>`), and the fix too (`[live] now
on the new version of <entry>`), beside the `[HttpServer] ...` request lines; the
wire keeps getting the last good one. Without `--live` the version resolved at start serves
until a restart. What a request answers when its handler is slow, raises or
is stopped (504, 500, 503, and `http.requestTimeoutMs`) is in `docs/processes.md`, "An
HTTP request is a process".

Under the scheduler `serve` is a process that holds its thread on the listener, and
each request is a process of its own (`Scheduler.SpawnApply` from the thread that took
the request, with the server's process as its parent, so `dark ps` inside a handler shows
the request under the server). The per-request `Router.step` still polls for itself
rather than reading the scheduler's queue: the store-change source posts to processes
that are parked on `Host.await`, and a request process is never parked on it, so there
is nothing for it to read. Making the poll an event would mean a builtin that hands a
process the scheduler's latest store generation; the poll is one `PRAGMA data_version`
on a held connection, so that trade is not worth its builtin yet.

`--live` also brings the browser half: `GET /__live` is an event stream that holds the
connection, compares the router's hash every half second to the one the page was served
from (the page's own listener says which, `/__live?from=<hash>`, so an edit that lands
between the response and the connect is still reported), says `reload` once it moved (`[live] page told to reload` in the log; the wait
itself is not logged as a request), and ends; every HTML response carries a short
script that listens and reloads. Not for production: one comparison per open tab per
half second, and a script in every page.

Test: `tests/CliWorkspace/live/serve follows edits and keeps the last good version`.

## The `Node` tree

A view is `Model -> Stdlib.Cli.UI.Node.Node<'msg>`: `Text`, `Styled`, `Row`, `Column`,
`Table`, `ListOf`, `Input`, `Button`, `Link`, `Region`, `Band`, `Rows` (an escape hatch for
views written as lines), `Empty`. Data, not drawing, except `Input.edited`, which has to
turn the new text into the app's message. `Node.measure` is the natural size;
`Node.toSpans tree region focus` paints it into a `Layout.Region` for the terminal (a
`Column` stacks by natural rows and clips, a `Row` lays out by natural width, a `Region`
fixes a box); `Html.render` writes the same tree as markup with `dark-` classes, `Button`
and `Input` as forms posting the message. Focus is an index into `Node.focusable`,
followed by id across frames.

## The host loop

Every TUI host is written against one contract, the scheduler's event queue behind
`Stdlib.Host.await`:

```
let rec loop(model, watch) =
  let r = Host.await(watch, [Key, StoreChanged])
  match r.event with
  | StoreChanged(c) when Live.affects(c.locations, entry) ->
      let model = reload(entry, model)    // last-good rule applies
      loop(render(model), r.watch)
  | Key(k) -> loop(render(update(model, k)), r.watch)
  | _ -> loop(model, r.watch)
```

`Stdlib.Host.await(watch, [Key, StoreChanged, Timer(ms), ExecDone(id)])` returns the first that
fired: `Key(KeyRead)` (the runtime's read: a key, a paste, a burst with its repeat
count), `StoreChanged(Live.Change)`, `Timer`, `ExecDone(id)` (a process finished; ask
`Exec.await` how). It is `Builtin.hostAwait` (`docs/processes.md`: under the scheduler
the calling process parks on the event queue, fed by a reader thread, timers and a
store poll over `LibDB.Caching.storeVersion`; outside a scheduler the thread is held,
polling) plus one thing the runtime cannot do: say which ops landed. The poll posts that
the store MOVED; `await` describes it with `Live.poll` from the watch the loop passed in,
and hands back the moved watch with the event (`Awaited { watch; event }`); a move that
carried no op (a config write) is absorbed and the wait goes on. Each loop keeps its own
watch in its state: `Host.begin()` makes one before the loop resolves its entries, so an
edit during startup is not missed, and a view opened from the CLI does not take the
CLI's changes.

A view of something that moves on its own (`ps --watch`) sets `View.every = Some ms`;
the host then adds `Timer ms` to every wait and hands the view an `Event.Tick`, which its
`update` must match. A view with `every = None` never sees a tick.

The loop itself is `cli/liveview/host.dark`. A `View` is three fns by name (`init : Unit ->
'model`, `update : 'model -> Host.Event<'msg> -> 'model`, `render : 'model -> Node`), named on a
`LiveView.Model.View`, which is what `dark ps --watch` and `dark traces show <fn> --watch` build.
One turn: a store change that reaches the view's entries (`Live.affects`) re-resolves
them through `LastGood` and re-renders, with a toast naming what moved; a key goes to
the focused `Input` or `Button`, else to `update`. `render` failing at rest or at run
keeps the last frame with the reason in a `Band` under it. The model is the only app
state and survives every swap in memory; Ctrl-S snapshots it as a `val` under the render
fn's module (`<Module>.Sessions.s<stamp>`, through the REPL's capture, the one path that
knows which values have a literal form) and the host's `prepareWith` can start from it. A tree taller than the pane is windowed: PageUp/PageDown move the window and
drop the focus, Tab pulls the focused node into view. `Live.call` (over `Builtin.applicableTryApply`)
is how an RTE from user code becomes a value, and it runs the fn as the approval root
of its call, as `serve` does the router: a fresh version of a view is not asked to be
approved again before it may print.

The CLI's own loop (`cli/loop.dark`) waits through the same `await`, and hands a
`StoreChanged` to the current page (`SubApp.onStoreChanged`, `Component.onStoreChanged`).
Under `--live` the workbench re-reads its item list and the SCM picture and says what moved
in the footer, so an edit from another process or an agent shows up in the detail pane while
you look at it.

Tests: `tests/CliWorkspace/live` drives the loop one turn at a time as a process on a
scheduler the test owns (`CliTestHarness.loopDriver`, `stepOn`): `pushKey` posts a key
to its queue as the reader thread would, `pushTick` posts a store change as the poll
would. The guarantee the loop rests on (a parked process resumed after an edit finishes
on the hash it started with; a fresh one gets the new) is `tests/scheduler`'s
`editDoesNotReachAParkedProcess`.

The workbench's `Processes` pane is the process table (`LanguageTools.Exec.list`) as a tree, with the
selected process's stack (`LanguageTools.Exec.inspect`) beside it: live's first consumer of the
scheduler's data. Every workbench, live view and daemon is a process; a slow `render` budget-yields, and keys typed during it are read after it,
not lost: the runtime reads them as one chunk (its paste path), and the host loop hands
`update` one key event per character, each carrying its own `char` and the chunk's key
and modifiers, unless an `Input` has focus, which wants the chunk whole.

A save that puts a name back on a version it held before lands as a decision (a second
`SetName` would be the op that already exists); `Live.touchedBy` counts it, the CLI says
"Put ... back to an earlier version", and the dependents follow.

## Daemons

A daemon that follows edits is a step, `step : 's -> 's`, run by `Cli.LiveView.Runner`:
once per interval, waiting through `Host.await(watch, [StoreChanged, Timer])` in between, so an
edit that reaches the step is resolved through `LastGood` before the next tick and a
broken version is skipped with the reason in the log. A daemon written as one
long-running fn cannot follow anything, scheduler or not: its frames call callees by
hash, and only a name lookup (`Live`, `Live.applicableByName`) sees a new binding, so the
budget yield changes nothing for it.

Nothing in the tree launches a daemon today. The runner is here because it is one of the three
live hosts (this, the view host above, and `serve` below), and the next thing that starts a
background step should run on it rather than grow a fourth.

A daemon's pidfile and log go under `~/.darklang/run`; when that cannot be written (a
`~/.darklang` some other user created first, no home), the fallback is the instance's
rundir, then `/tmp/darklang-run`, probing with a real write so the launcher and the daemon
agree on the answer. This describes what a daemon mechanism should do; there is no daemon
library to call today.

## The agent channel

An agent authors through the same `addAuthored` a person's save goes through, on a
branch you watch, so nothing in the loop above is agent-specific: the store-change event
fires, `affects` picks the views it touched, a broken intermediate state (the agent's
normal case) keeps the last good frame, `dark diff` on the branch is the review. Two
things are for the agent's side, both in `LanguageTools.Live` and neither needs the agent
harness.

`Live.show(view)` points every host loop on this instance at a view (a module with
`init`, `update` and `render`): it writes `live.show` in the store's config (`config_v0`),
which moves the store counter, so an open live view wakes and switches on its next turn. The watch carries what `live.show` said at its last poll,
so a poll that finds the counter moved and nothing landed can tell a show from a trace
write and report only the show, as a change that touched nothing. A setting rather than
an event on the queue, on purpose: an event reaches the loops that are running now, a
setting also reaches the one you open next, and there is no session to scope it to until
sessions persist.

`Live.observe(branchId, view)` is the view without a terminal: `{ report, render, rte }`.
Each of `init` and `render` is taken at its newest version that passes its at-rest
checks (the store's history is the memory, `versionsNewestFirst`; nothing is kept
between calls), `init` runs for the model, `render` for the tree, and the tree goes
through `Stdlib.Cli.UI.Text.render`, the third renderer beside the terminal and HTML:
plain lines, a table as its rows, `- ` before list items, `[ go ]` for a button, `!
boom` for a band that is not merely informative. `report` is the newest version's
at-rest report when it failed and an older version is what rendered; `rte` is the
runtime error when the newest passing version raised, with the version before it as the
picture when one renders. So after each edit the agent reads the same two things you
would see: the frame and what is wrong with the newest code.

An agent harness gets two tools, `observe(view)` and `show(view)`, and calls `observe`
after every save; the trace of that call is a recorded execution, so `Live.Values.replay`
adds per-expression values to the frame. Not wired: the harness is not in this branch.
Test: `tests/CliWorkspace/live/observe renders a view headless and show points a host at
it`.

## Live values

Beside each call in a function, the value it produced the last time the function ran.
Not from the recording: from running the current code again on the recorded inputs. So an
edit to a callee shows up in the caller's values without anyone calling it again, and a
value beside a call is always the value of the code you are looking at.

`LanguageTools.Live.Values.replay(accountID, branchId, location)` uses the viewing account's current
approvals (`None` selects anonymous approvals). It finds the newest recorded run that went
through the function (`trace_fns`, name and hash per function), replays THAT WHOLE RUN
with every impure call answered from its own log and none performed, and returns `Values`:
`byExpr`, the value of every call keyed by the id of the `EApply` that made it -- calls inside
callees too, under their own ids -- and `problem`, the reason the replay stopped early if it did,
with the values up to that point still in `byExpr`. `None` means no recorded trace went through
the function, which is not an error: there is nothing to show yet. `skipped` says the newest run
was too large to replay at all (over 75 ms, or through more than 500 functions; a replay costs
many times the run); `byExpr` is then empty, and `replayWithin` takes other limits. `newestRun`
and `replayRun` are the two halves, for a caller that keeps values per run.

Two consequences worth stating, because they are the point. Because the whole run is replayed
rather than one function called, **nothing is performed**: a handler that charges a card does not
charge it again while you look at it. And because the pure code is recomputed rather than read
back, **the values follow an edit**: change a callee, look again, and the numbers move.

The runtime side is a symbol table, not an instruction. `PT2RT` emits a `TraceExpr(exprId,
reg)` marker after every call and every infix, and `DebugSymbols.split` (`RuntimeTypes.fs`)
takes them all back out into `exprAt`, keyed by the program counter of the instruction that
produced the value. The table is stored in its own column and decoded only when something
asks for it. When a view's tracer wants values (`collectExprValues`), the interpreter's
`noteValue` looks up the counter and hands the register to `tracing.storeExprResult`. The
RECORDER never asks: a recorded trace stores no per-expression values, because the replay
recomputes them.

Where they show:

- The printer. `PrettyPrinter.ProgramTypes.Context.liveValues` (expr id -> rendered
  text) makes `packageFn` write `// = value` after a call that ends a line: a `let`'s
  right-hand side, a statement, a match arm's body, the body's last expression. Not
  inside an argument or an interpolated string, where a comment would break the code.
  The annotation is zero columns wide for layout (a `Styled` with an empty middle), so
  the code breaks exactly as it does without the values.
- The workbench. The Matter view's detail pane refreshes the values whenever the
  selected function or the draft changes (`refreshLiveValues`), not on every key, and prints
  with them; a skipped run is a comment line under the code. It keeps the values of the last
  few functions by their newest run, so moving back to one whose newest run has not changed
  does not replay it. `dark traces show
  <fn> --watch` is the same thing as a panel of its own, with the traces to pick from and
  up/down to move between them (`cli/traceWatch.dark`).

All three go through `Live.Values.replay`, so none of them can drift into showing something the
others do not, and any recorded trace will do: there is no second setting to turn on first.

The cost to know about: a request replays once per function shown that has a recorded trace,
and there is no cache shared between them. A detail pane over many recorded functions pays
many replays. Each performs nothing, so it is CPU and not risk, up to a point: a replay holds
a frame for every call the recorded run made, so its memory grows with that run, and nothing but
the limits above stops it. A store that records every run (`config/dev` does) makes the newest run
through `List.map` whatever script or `eval` ran last, and dev stores hold runs of a minute or more.

## The demos

```
demo 1, TUI follows edits
  terminal A:  dark ps --watch
  terminal B:  spawn something, or cancel one
  A repaints on the next turn without being asked.
  terminal B:  edit a fn the view renders through, with a type error in it
  A keeps the last frame; a band under it shows the diagnostic.
  terminal B:  fix it
  A repaints, band gone.

```

The same beats on one machine, by hand: `dark fn Me.Demo.page '(): String = "v1"'`, `dark fn
Me.Demo.router '(req: Stdlib.Http.Request): Stdlib.Http.Response =
Stdlib.Http.responseWithText(200, Me.Demo.page())'`, `dark permissions allow http-server
127.0.0.1 9095`, `dark serve Me.Demo.router --port 9095 --live`; then `dark fn Me.Demo.page '():
String = "v2"'` in another terminal and the next `curl` has it; `dark fn Me.Demo.page '():
String = 3'` leaves the page on v2 and prints the diagnostic in the serve terminal.
