# Compiling to an executable

`dark compile` turns a package fn into a native executable with the Darklang
compiler (darklang/compiler). It is experimental.

```bash
$ dark compile Me.Tools.wc -o wc
wc
341 KB, 2.1 s.
$ ./wc notes.txt
112 notes.txt
$ dark compile Me.Tools.wc
/home/me/.darklang/compiler/97241c781/builds/wc-3fa9c1d2
Already built from the same code, so not rebuilt (341 KB). Run it from there, or add -o <file> to write it somewhere else.
```

## Which fns can be executables

The same fns `dark run <fn>` runs. The fn takes `List<String>`, the command-line
arguments, or nothing, and returns `Int64`, the exit code, or `Unit`, which is 0.
`./wc a b` does what `dark run Me.Tools.wc a b` does. Any other fn is refused:

```bash
$ dark compile Stdlib.String.padStart
Stdlib.String.padStart takes (string: String, padWith: Char, goalLength: Int64); an executable's fn takes List<String> or nothing, as for `dark run`.
```

`dark compile --run <expression>` compiles an expression, runs it, and prints
what `dark eval` prints.

## What an executable can do

An executable has no store, no traces and no DB. A fn that reads the package
store, records traces or uses dark's own runtime state is refused before
anything compiles, with the calls that lead there:

```bash
$ dark compile Me.Tools.listFns
Me.Tools.listFns is not yet compiled: it needs the store, as it reads the package store.
  Me.Tools.listFns -> Darklang.LanguageTools.PackageManager.Search.search -> Builtin.pmSearch
`dark run Me.Tools.listFns` runs it here.
```

Every access is off by default, and compiled code can't limit access yet, so an
executable gets only stdin, stdout, the clock and randomness. A fn that reads
files, the environment or the network, or starts programs, is refused for now.
`dark effects <fn>` lists what a fn may do.

## What compiles

The fn and every package fn, type and value it uses are read from this instance's
main branch. Most of the stdlib compiles. `dark compile --check <fn>...` says, for
each fn, whether it compiles and if not, why; `--json` gives one object per fn. It
reads what each fn calls from its code and doesn't compile it: a fn doesn't
compile when it reaches a builtin whose effects an executable can't have, one the
pinned compiler doesn't have (as `darkc --builtins` lists them), or a fn Dark's type
checker fails. Only `dark compile <fn>`
gets the compiler's own answer.

```text
compiles      Stdlib.English.toOrdinal   no effects
needs store   Me.Tools.listFns           reads the package store, via ...
not yet       Me.Tools.cat               reads files, via Darklang.Stdlib.Cli.File.readText -> ...
```

Given a module, or nothing for every package, it counts the module's fns and ranks what holds
the rest back: each builtin in the way, by how many of the module's fns reach it. A fn counts
against everything it reaches, so the counts overlap; `--json` gives the whole report.

`scripts/compiler/compilability` counts the whole store by namespace. The `compilability`
gate fails a change that makes a Stdlib or LanguageTools fn stop compiling that compiled on
main: CI keeps main's result in a cache. `perf/README.md` charts the counts per release.

## The command

```text
dark compile <fn>                         build it, kept in dark's build cache; stdout is its path
dark compile <fn> -o <file>               and write it to <file>
dark compile <fn> --profile               each run writes a `dark profile` file to rundir/profiles
dark compile <fn> --checked               only if nothing it reaches may raise
dark compile --run <expression>           compile, run, print what it prints
dark compile --check [--json] <fn>...     does each fn compile
dark compile --check [--json] [<module>]  how many of its fns compile, and what blocks the rest
  -q                                      nothing on stderr
  -v, -vv, -vvv                           also what made the build, the compiler's passes, their times,
                                          every intermediate form
```

## Platforms

The compiler runs on Linux x86-64 and arm64, and macOS arm64. Elsewhere,
`dark compile` says so before doing anything.

## Where things live

The compiler is `~/.darklang/compiler/<commit>/darkc`, where `<commit>` is the
first 9 characters of the pinned darklang/compiler commit (`pinnedCommit` in
`packages/darklang/compiler/darkc.dark`). A release `dark` for Linux or macOS arm64 carries
a build of it, which the first compile writes there. Elsewhere, `scripts/compiler/build`
builds the pinned commit there from source, in Docker, with the OCaml toolchain the
compiler pins.

The compiler's stdlib is prepared once, by the first compile: about a minute and
60 MB, in `~/.darklang/compiler/<commit>/cache`. The first compile asks before it
prepares anything. Later compiles take a few seconds.

Each build is kept in `~/.darklang/compiler/<commit>/builds` by its key: a digest of what built
it (the darkc commit, this `dark`'s build, and the hash of the Dark code that drives darkc) and
of what it was built from. An executable is built from the entry fn's hash and the access
approved for it. An expression is built from what the package server answered to each path
darkc read for it (darkc's `--reads`); a later `--run` asks those paths again itself, without
darkc. A build's file is named for people: the fn's last name, or `run` for an expression,
then the first 8 characters of its key (`wc-3fa9c1d2`). A `.about` file beside each build
records its full key and what made it, and a build is reused only when that key matches;
An executable also carries what made it, embedded by darkc (`--note`): the darkc commit, this
`dark`'s build, the driver's hash, the entry fn and its hash, and the approved access, with no
time or host, so the same code builds the same file. On Linux it is an ELF note (`readelf -n`
shows it, owner `Darklang`); on macOS a `__TEXT,__darklang` section, which is not yet tested
on a Mac. `-v` prints what the executable carries, or else its `.about` file. `--check` keeps
its answer for each fn there too, by the fn's hash. `--checked` keeps what the type checker
says about each fn it reaches (`checked-*`), and the calls that may raise under each entry
(`raises-*`), by hash.

## Compiled against interpreted

`scripts/testing/gates compiled-parity` runs every package test that compiles
both ways, interpreted and compiled. It fails on a difference that
`scripts/compiler/parity-baseline.txt` doesn't list, and on one it lists that
is gone. CI doesn't run it, so run it locally, about once a week:

```bash
scripts/compiler/build                  # on the host: the pinned darkc
scripts/dev/build
scripts/testing/gates compiled-parity   # about ten minutes
```

`scripts/compiler/parity <module>` lists one module's differences, and
`scripts/compiler/parity --update-baseline` rewrites the baseline. CI runs the
same check in a pipeline triggered by hand with the `run-compiled-parity`
parameter.

## Internals

`Darklang.Compiler.Darkc` holds every flag `dark compile` passes to darkc:

```text
darkc --cache-dir D --package-server URL -q --json --entry <fn hash> -o <file> [--policy <file>] --note <file> [--profile <dir>]
darkc --cache-dir D --package-server URL -q --reads <file> -o <file> -e -- <expression>
```

The entry is the fn's hash. darkc passes it the command-line words and turns its
result into the exit code. Dark checks the signature first, with the rule
`dark run` uses (`Darklang.Cli.Run.entry`).

Before darkc starts, `Darklang.Compiler.Access` reads the fn's effects from the
analysis behind `dark effects` (`Builtin.pmFnEffectReasons`). `PackageRead`,
`PackageWrite`, `TraceRead`, `TraceWrite` and `Runtime` need an instance. Every
other effect except `Stdin`, `Stdout`, `Clock`, `Random` and `Raise` waits until
compiled code enforces access.

Access past stdin, stdout, the clock and randomness is approved the way `dark run`
approves it, for the fn's name and version, and saved in the same place: at a
terminal `dark compile` asks (allow this build, remember for this code version,
cancel); without one it prints the `dark permissions approve` line to run first.
The approved policy goes to `~/.darklang/compiler/<commit>/policies/<fn hash>.json`
and to darkc as `--policy FILE`. It is `LanguageTools.Permissions.Policy` as
`Stdlib.Json.serialize` writes it:

```json
{"allow":[{"Effect":[{"FileRead":[]}]}],"deny":[]}
```

darkc is to bake it into the executable and check it where compiled code reaches
the OS: opening, writing and removing files, connecting, binding, starting a
child, reading or setting an environment variable. A denial prints what
`dark run` prints for it and exits 1. Until the pinned darkc does that
(`Darkc.enforcesAccess`), such fns are refused instead.

While a compile runs, the instance serves its packages to the compiler on a random
loopback port, with a one-time token so other local processes can't read the store
through it.
