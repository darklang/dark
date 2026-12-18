# Darklang in micro

micro's `lsp` plugin talks to `dark lsp` with the plain protocol: errors in the gutter,
hover, go to definition, completion, references and formatting.

    micro -plugin install lsp
    cp editors/micro/syntax/darklang.yaml ~/.config/micro/syntax/

Then tell the plugin which server to start, in `~/.config/micro/settings.json` (merge with
`editors/micro/settings.json`). With `dark` installed:

    "lsp.server": "darklang=dark lsp"

With a dev build from a clone of this repo, give the clone's `scripts/dev/lsp`, by its full
path. It brings the clone's dev container up first (a second or so when it is built):

    "lsp.server": "darklang=/home/you/code/dark/scripts/dev/lsp"

Keys: Alt-k hover, Alt-d definition, Ctrl-space completion, Alt-r references, Alt-f format.
An error shows as `>>` in the gutter; its message is on the status line when the cursor is on
that line.

## When nothing happens

Highlighting comes from the syntax file, so it works with no server at all. If hover and errors
don't, the plugin didn't get a server. It doesn't show that itself; it logs it. Run micro with
`-debug` and read `log.txt` in the directory you started it from:

    micro -debug some.dark
    grep -E 'Starting server|ONSTDERR|ONEXIT' log.txt

`Starting server darklang` missing means the file isn't `ft:darklang` (the status line says
which; check the syntax file is in `~/.config/micro/syntax/`) or `lsp.server` doesn't name
`darklang`. `ONEXIT` means the command failed; the `ONSTDERR` lines say why. `scripts/dev/lsp`
also puts its reason on micro's status line: a container that won't start, or a build that
failed.

`lsp.formatOnSave` is off in the example: `dark format` lays out the whole file, and micro
sends the request on every save.
