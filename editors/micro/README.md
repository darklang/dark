# Darklang in micro

micro's `lsp` plugin talks to `dark lsp` with the plain protocol: diagnostics in the gutter,
hover, go to definition, completion, references and formatting.

    micro -plugin install lsp
    cp editors/micro/syntax/darklang.yaml ~/.config/micro/syntax/

Then add to `~/.config/micro/settings.json` (or merge with `editors/micro/settings.json`):

    "lsp.server": "darklang=dark lsp"

Keys: Alt-k hover, Alt-d definition, Ctrl-space completion, Alt-r references, Alt-f format.
A diagnostic shows in the gutter and on the status line when the cursor is on its line.

`lsp.formatOnSave` is off in the example: `dark format` lays a whole file out, and micro sends
the request on every save.
