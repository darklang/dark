# Darklang

Dark is a programming language with its own code store, traces and permissions, in one
binary. You and your coding agent write functions, scripts, tests and HTTP handlers, and Dark
keeps them, versions them and records what they did.

[![Ceasefire Now](https://badge.techforpalestine.org/ceasefire-now)](https://techforpalestine.org/learn-more)

Dark is in alpha: expect rough edges, and tell us about them.

## Install

On Linux or macOS, x64 or arm64:

```bash
curl -fsSL https://wip.darklang.com/install | sh
```

That checks the download against the release's checksums and puts `dark` in
`~/.darklang/bin`. `dark update` moves to a newer release.
On Windows, use WSL.

Or download the file for your platform from the [latest release](https://github.com/darklang/dark/releases)
(the release notes say which is which), check it, decompress it, and run it.

## First minutes

```bash
$ dark eval '1 + 2'
3

$ echo 'Stdlib.printLine("hi " + Stdlib.String.join(args, " and "))' > hello.dark
$ dark run hello.dark Ana Bo
hi Ana and Bo

$ dark docs syntax     # the language on one page
$ dark help            # every command
$ dark docs for-ai     # hand this to your agent
```

A fresh install can't touch files, the network, processes or environment variables until you
allow it; the refusal names the `dark permissions allow ...` command that does.

## More

- The [Discord](https://darklang.com/discord-invite), where most of our communication happens: join and say hi
- [GitHub Issues](https://github.com/darklang/dark/issues), where work is tracked
- [Contributing](/CONTRIBUTING.md)
- Darklang-Classic, the hosted version from 2019, lives at [darklang.com](https://darklang.com/login) and in its own [repo](https://github.com/darklang/classic-dark)

Darklang is [open source](https://blog.darklang.com/darklang-goes-open-source/) under the
Apache License 2.0; see [LICENSE.md](/LICENSE.md).
