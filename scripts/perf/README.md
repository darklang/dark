# scripts/perf

Everything here measures the runtime. This file is the map: what each tool is, which workload it
runs, and the recipe for a round of perf work. The writing lives in `docs/perf/`: `playbook.md` is
how to do this work and the traps, `roadmap.md` is what is worth doing next, `history.md` is the
numbers round by round.

## The one rule

**Compare allocation, and only compare AOT against AOT.** Allocation for a fixed workload repeats to
the byte and does not care how loaded the box is. Wall time on a dev box drifts ~30% between passes
on the same binary, Debug and Release disagree by up to 3x, and AOT and R2R by ~5x on startup. Every
number that goes in a PR, a document or a message comes from an AOT Release binary; Debug is for
iterating.

`build-release-cli-exes.sh` writes the mode to `clis/<binary>.mode`. Read it rather than assuming.

## The number a change is compared on

A builtin moved into Dark, or any perf change, is judged on a whole everyday session, not on the
one fn it touched:

    scripts/perf/workflow --ab <main's CLI> <the branch's CLI>

It runs `workloads/workflow/flow` (start, write and fix a fn, search, eval, test, edit a
dependency, review, commit, ls, tree, the workspace's keys, a piped `run`, `fmt`, deps) under each
binary and prints CPU instructions, allocation and SQL statements per step and in total, A → B.
Report the total and any step that moved more than 2%. On the host, AOT release binaries, about a
minute per round for the pair, five rounds by default; not in CI.

    scripts/perf/workflow --for <base ref> <branch ref> --ab <base's CLI> <branch's CLI>

adds what the change touches: the package fns and builtins whose declarations differ (from the
source at the two refs), how often each step calls them (one `dark profile` pass per binary), and
A → B over just the steps that call them. A changed name no step calls gets a step from
`workloads/workflow/scenarios` when one matches, reported beside the session and not in its total,
and otherwise the commands that can reach it (`deps usedby --deep` against the command table), so
the scenario to add is a line away.

## Asking what one thing costs

Measure from outside the process: Dark code never reads the interpreter's counters, so the same
code measures the same interpreted and compiled. Put the work in a fn and read its row in
`dark profile` (below), or, for allocation and instructions per iteration, add a row to the probe
closest to it in `workloads/probes/` (or a new probe) and run

    scripts/perf/probe scripts/perf/workloads/probes/costs.dark

which runs each row at 0 and at N iterations under `dark profile` and takes the difference, so
parsing and warm-up cancel. Every reading carries the build that produced it, its mode (`debug`,
`release-r2r`, `release-aot`) and its commit, because the same workload has three different right
answers. `gate`, `suite` and `probe` print that pair for the binary they ran.

Inside a script, `Darklang.LanguageTools.Perf.measure(runs, f)` times a thunk by the monotonic
clock and reports the median run; `dark eval --stats` and `dark run --stats` print the same
reading for the whole expression or script.

## What the interpreter counts

Instructions, builtin and package calls, frame pushes, and with per-call timing on (which only
`dark profile` turns on), time and calls per builtin and per package fn. `dark profile` writes
them per slice. With `--telemetry` every VM counts too, and the exit dump in
`logs/telemetry.jsonl` (under `rundir/` for the dev CLI, `~/.darklang/` for a published one)
totals them: `vm.stats` has instructions, builtin and package calls, frame pushes, trait
dispatches and misses, register slots allocated and type-symbol-table sizes; `opcode.*` has bytes
and count per opcode; `builtinAlloc.*` allocation and calls per builtin by name; `applyStage.*`
bytes per region of the Apply path (read the fine-grained stages; the three `*.total` ones bracket
nested execution and can exceed what the process allocated); `gc.stats` the bytes the process
allocated and its collections. `view-telemetry.py` reads it.

## Where the time went: `dark profile`

`dark profile <command…>` runs any command with the interpreter's counters and per-call timing
on, prints a summary on stderr when it ends and writes the whole profile to
`rundir/profiles/<time>-<pid>.jsonl` (the summary's first line has the path). Dark code never
sees any of it: the host switches it on and reads it.

    ./scripts/run-cli profile run scripts/perf/workloads/probes/view.dark
    ./scripts/run-cli profile eval 'Stdlib.List.map([1, 2, 3], fun x -> x + 1)'
    ./scripts/run-cli profile                  the interactive CLI: one slice per key

A run is cut into slices at every wait for input, so the interactive CLI gets one per key and
a command that reads nothing is one slice. The wait itself is in no slice and no fn's time. Each
slice line in the file has `input` (the key that started it; "" for the first), `wallMs`,
`instructions`, `frames`, `builtinCalls`, `packageCalls`, `allocBytes` (the whole process), and
`fns`: per package fn by name and per builtin (`Builtin.<name>`), `calls`, `ns` (a package fn's
includes its callees), and for a builtin the `allocBytes` of its body. `_profile.py` reads it.

## The recipe

1. `scripts/dev/build` and get the thing working first.
2. `scripts/perf/gate` for a quick debug reading (it reports, it does not gate).
3. Pick a workload that is the shape you are changing, from `workloads/` below.
4. Probe with `alloc-profile` (what type is eating the heap) or `dark profile` and `fnprofile`
   (which fn the time is in). Once nothing is above ~5%, stop profiling and build a
   before-and-after instead.
5. Publish AOT: `scripts/run-local-exec export-seed rundir/seed.db` then
   `scripts/build/build-release-cli-exes.sh --mode=aot`.
6. `scripts/perf/workflow --ab <a> <b>` for the number the change is judged on (above),
   `scripts/perf/gate --published` for the budgeted number, `scripts/perf/suite --release` for the
   seven shapes, `scripts/perf/bench ab <a> <b> <scenario>` to time one command.
7. Nothing in CI checks the numbers. They are tracked over releases by `measure-release` and
   `track` (below), into [perf/](../../perf/README.md); the budget is what the gate holds to.
8. Publish, THEN run the gates. `scripts/testing/gates first-day` refuses an artifact older than
   the tree, which reads as a failure if you do it the other way round.

## The tools

- `gate` checks every reading against `budget.json`; CI does not run it. `workloads/steady.dark`, allocation against `budget.json`, warm and
  on the cold first run (with its peak memory). The warm number is net of startup
  (`workloads/startup.dark`), which has a budget of its own. Every workload in `workloads/suite/`
  has one too, on allocation per iteration as `suite` measures it. So do the interactive CLI's
  first frame and its keys, on VM instructions, allocation and SQL statements per key (`_ui.py`). Then
  CPU for `workloads/fib.dark`,
  `workloads/lists.dark` and `ls` against the newest release, paired (`_paired.py`); offline,
  against the one `budget.json` pins. `--published` is the real one; bare is debug and does not
  gate.
- `measure-release <tag | binary>` runs `gate --published --report` on one release binary, with
  this tree's workloads and CPU against the release `budget.json` pins, then the counts the gate
  does not take: binary size, the first run on an empty HOME (CPU instructions, peak memory, store
  size, package fns, types, values and tests), a warm startup's CPU instructions and peak memory,
  each suite workload's CPU instructions per iteration, `import` of `workloads/import/module.dark`,
  `workloads/compile/program.dark` through `dark compile` (size and CPU instructions; that first
  compile prepares darkc's stdlib, so its CPU instructions and peak memory too, and the size of
  darkc and its stdlib), then `workloads/compile/hello.dark` (CPU instructions, peak memory, size).
  It prints every reading as one JSON line.
  Runs on the host and needs `perf`. Because the instrument is fixed, an old release measures as
  well as a new one, so a history can be backfilled.
- `track` measures each release `perf/history.jsonl` does not have yet (through
  `measure-release`) and redraws `perf/charts/` and `perf/README.md`. After a release: run
  `scripts/perf/track`, commit `perf/`. `--fill` backfills a newly added extra over every
  release. Each platform's download size comes from the release list, for every release. A reading
  that moved more than 10% since the release before is marked worse, better or moved.
- `suite` runs the seven shapes in `workloads/suite/`, allocation and time per iteration, with
  startup differenced out. `gate --published` runs it too, and budgets each one's allocation.
- `workflow` runs the everyday session in `workloads/workflow/` under one binary, or two with
  `--ab`, each from the store it grows on an empty HOME (list spreading off, 4 workers, so a
  count does not depend on the box), copied fresh per round. Per step and in
  total: CPU instructions (`perf stat`, children included), allocation and SQL statements (from
  `--telemetry`, every process summed). A and B alternate; medians of `--rounds` (default 5), and
  the round-to-round spread of the total, which is the noise floor to read a Δ against. The
  workspace step plays `workspace.keys` on a 120x40 pty. `--for` adds the per-change report
  above (`_changed.py` finds the names). Host only. `--json` keeps every round.
- `bench` (and `_bench.py`) is repeatable CLI timing from a pinned store fixture. `bench ab`
  interleaves two binaries and reports the paired median, which is drift-proof.
- `http` is allocation and latency per request under concurrency: the only tool here that sees the
  async half of the runtime.
- `probe` is allocation and VM instructions per iteration for each row of a probe, from two
  `dark profile` runs at 0 and at N iterations.
- `keystroke` is one keypress in the interactive CLI, end to end. Needs a TTY, so it drives
  `expect`. `--profile` runs the same keys under `dark profile` and prints its per-key summary.
  `gate` budgets the headless half of it (see `workloads/ui/` below). It presses Down and Up in the
  package tree, with Darklang unfolded.
- The `perf-workloads-run` gate (`scripts/testing/gates`, in CI) runs every workload here, `suite`,
  `_ui.py` and `keystroke` once on the debug build and checks only that each completes, so a moved
  signature breaks CI rather than the next measurement.
- `alloc-profile` is allocation by type name, from GC allocation-tick events.
- `fnprofile` ranks package fns and builtins by time, from `dark profile` files (the newest one
  when none is named). Give it three: it takes the minimum per call.
- `crosslang` runs the reference workload in node and python, for scale.
- `view-telemetry.py` shows where a run's time went, from `rundir/logs/telemetry.jsonl`; with
  `--profile`, the interactive loop's work per key from the same session's `dark profile`.
- `_common` holds the shared shell helpers: where a published binary is, which mode it is, whether
  it is stale.
- `_total-alloc.py` is the one parser for "bytes this run allocated", used by `gate` and `suite`.

## The workloads

Different contracts, which is why they are in different places:

- `workloads/steady.dark`, `workloads/startup.dark` and `workloads/http-server.dark` are owned by a
  tool. `steady.dark` is the gated workload and `startup.dark` the baseline taken off it, both
  named in `budget.json`, so changing either changes what the budget means. Do not edit them to
  make a number look better.
- `workloads/suite/` is the differenced set. Each file reads `PERF_ITERS` and gets run twice, at 0
  and at N, so startup cancels and the result is per-iteration. A new file here is picked up
  automatically, and `gate` reports it without failing until `gate --published --update` records
  its budget.
- `workloads/ui/workspace.dark` is the interactive CLI with no terminal, at 120x40: at
  `PERF_ITERS=0` process start to the workspace's first frame painted to a string, at N that plus N
  keys, which `PERF_UI` picks: Down/Up in the package tree at `List.map` (`keypress`), Down
  through `List` (`keyWalk`, every row new), Down through Stdlib's modules (`moduleKey`), typing
  at the prompt (`typeKey`), opening and closing `List.map` in the side panel (`panelKey`), and
  opening and closing the review (`reviewKey`). Releases from before the workbench was removed
  ship `ui/workbench.dark` instead, and `_ui.py` runs that for them, so their numbers measure the
  workbench. `_ui.py` runs it at 0, then each at 1 and 1+N, and `gate` budgets the first
  frame and the difference per key: VM instructions, which repeat exactly, allocation, which sees
  the builtins where most of a keypress goes, and SQL statements. Wall time is printed beside them
  and gates nothing.
- `workloads/workflow/` is `workflow`'s session: `flow` lists the steps, one `dark` command each
  with the exit code it should end in, and the files they read sit beside it. Editing `flow`
  changes what the total means, so compare only runs of the same file. `scenarios` holds the
  steps `--for` adds for a changed name the session never calls, keyed by a name prefix.
- `workloads/bench/` is staged into `rundir/perf-workloads/` by `bench`. These use raw `Builtin.`
  calls rather than the Dark wrappers on purpose: an A/B runs the same source against an older
  published binary, whose store may not carry today's wrapper.
- `workloads/probes/` is hand-run. One file per question (what a view costs, what a lambda
  application costs, where routing time goes, where spreading starts to pay). Run them with
  `./scripts/run-cli run <file>` for time, `scripts/perf/probe <file>` for allocation and
  instructions per row, or `dark profile run <file>` for where the time goes; each file's header
  says what it answers and how to read it. The `perf-probes-run` gate checks every probe with fewer repetitions by
  running a copy with its `let smoke = false` line set to true. It keeps every workload row,
  list size and canvas size; the operation probes use inputs on both sides of
  their conditional examples. It also runs the profiling sections, and `probe` over one probe. Smoke output
  is labelled and must not be used as a performance measurement. Run by hand, a probe keeps
  its full repetitions. The switch is a constant rather than an environment variable because
  reading one needs `env read`, which the default instance policy prompts for. The gate
  reports elapsed seconds per probe to help identify slow checks. A probe that needs a
  permission names it in a `// allow: <rules>` line, which `probe` and the gate allow for 10 minutes first.
  `probes/bytes-large.dark` is allocation per input MB for Bytes at 1, 10 and 100 MB (file read,
  Base64 and hex encoding, stream drain, chunk and multipart joins).

## What is NOT here

Correctness checks. Golden-output comparisons for the interpreter, operator fast paths, SGR parsing,
grapheme handling and rendered views are package tests, in `packages/darklang/tests/`, asserted by
`dark test run`. If you want to check that a perf change
kept behaviour identical, run the package tests.

## Reading a number without fooling yourself

The playbook has the long version. The four that matter most:

- **A published binary older than the tree measures the previous build.** `gate` and
  `gates first-day` refuse one rather than reporting; believe them.
- **The store is half the measurement.** The same binary reads a couple of percent higher against a
  working dev store than against one the published binary grew itself. CI is in the second case.
- **A zero-second run is a lock, not a result**, and a suspiciously good number usually means the
  thing you think produced it did not run.
- **A whole run is mostly startup.** `startup.dark` (one `printLine`) is about two thirds of a
  whole `steady.dark` run, so a tolerance on the total hides a regression in the loop under test.
  So `gate` budgets the two apart: startup at 3%, and `steady.dark` minus startup (parsing the
  file and the loop) at 5%, each the median of three warm runs. It prints the
  total too. `suite` differences 0 against N iterations, so its numbers leave out parsing as well.
