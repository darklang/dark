# Editors

`dark lsp` is Dark's language server. An editor starts it and talks to it over stdin and
stdout; it stops when the editor closes stdin. It logs to stderr, which an editor shows as the
server's output, and it writes no files of its own.

The server is written in Dark, in three layers: `Darklang.JsonRpc` (messages and framing),
`Darklang.Lsp` (the protocol's types, and a server built from a record of handlers), and
`Darklang.LanguageTools.LanguageServer` (Dark's own server, one such record).

## VS Code

The extension is in `vscode-extension/`. It starts `dark lsp` (or the `dark` that the
`darklang.path` setting names) and stops it with VS Code.

```
cd vscode-extension
npm ci
npm run build      # type-checks and bundles to out/extension.js
npm run package    # darklang-<version>.vsix
```

"Run the VS Code extension" in `.vscode/launch.json` opens a development window with it.

## Other editors

Any editor with a language client can start `dark lsp`. Everything below "What it does" is
plain protocol; the views, the Test Explorer and the terminal lines are the VS Code extension's.

micro: `editors/micro/README.md` (the `lsp` plugin, and a syntax file for `.dark`).

Neovim (0.11+):

```lua
vim.filetype.add({ extension = { dark = "darklang" } })
vim.lsp.config("dark", { cmd = { "dark", "lsp" }, filetypes = { "darklang" }, root_markers = { ".git" } })
vim.lsp.enable("dark")

-- Store documents (`darkfs:`), read and saved through the server.
local function dark() return vim.lsp.get_clients({ name = "dark" })[1] end
vim.api.nvim_create_autocmd("BufReadCmd", { pattern = "darkfs:*", callback = function(ev)
  local res = dark():request_sync("dark/fs/read", { uri = ev.match }, 10000)
  local text = (res and res.result) or ""
  vim.api.nvim_buf_set_lines(ev.buf, 0, -1, false, vim.split(text, "\n", { plain = true }))
  vim.bo[ev.buf].filetype, vim.bo[ev.buf].buftype, vim.bo[ev.buf].modified = "darklang", "acwrite", false
end })
vim.api.nvim_create_autocmd("BufWriteCmd", { pattern = "darkfs:*", callback = function(ev)
  local text = table.concat(vim.api.nvim_buf_get_lines(ev.buf, 0, -1, false), "\n")
  local res = dark():request_sync("dark/fs/write", { uri = ev.match, text = text }, 60000)
  local r = (res and res.result) or {}
  if r.saved then vim.bo[ev.buf].modified = false end
  vim.notify(r.message or "not saved", r.saved and vim.log.levels.INFO or vim.log.levels.ERROR)
end })
```

With it, go to definition into the store opens the item, and `:w` applies it as `dark edit`
does. Editors with LSP 3.18 open store documents read-only without any of this
(`workspace/textDocumentContent`).

The snippets below follow each editor's documentation but are untested.

Emacs (eglot):

```elisp
(define-derived-mode darklang-mode prog-mode "Darklang" (setq-local comment-start "// "))
(add-to-list 'auto-mode-alist '("\\.dark\\'" . darklang-mode))
(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs '(darklang-mode "dark" "lsp")))
```

Kakoune (kakoune-lsp):

```
hook global BufCreate .*\.dark %{ set-option buffer filetype darklang }
hook global WinSetOption filetype=darklang %{
  set-option buffer lsp_servers %{
    [dark]
    root_globs = [".git"]
    command = "dark"
    args = ["lsp"]
  }
  lsp-enable-window
}
```

Sublime Text (LSP package, `LSP.sublime-settings`; needs a syntax with the scope `source.darklang`):

```json
{ "clients": { "dark": { "enabled": true, "command": ["dark", "lsp"], "selector": "source.darklang" } } }
```

Kate (Settings › LSP Client › User Server Settings):

```json
{ "servers": { "darklang": { "command": ["dark", "lsp"], "highlightingModeRegex": "^Darklang$" } } }
```

JetBrains IDEs with LSP4IJ: New Language Server, command `dark lsp`, mapping the file name
pattern `*.dark` to the language id `darklang`. LSP4IJ reads LSP 3.18 store documents too.

Claude Code (a plugin's `.lsp.json`), so an agent sees the same errors after each edit:

```json
{ "dark": { "command": "dark", "args": ["lsp"], "extensionToLanguage": { ".dark": "darklang" } } }
```

Helix (`languages.toml`):

```toml
[language-server.dark]
command = "dark"
args = ["lsp"]

[[language]]
name = "darklang"
scope = "source.darklang"
file-types = ["dark"]
comment-token = "//"
indent = { tab-width = 2, unit = "  " }
language-servers = ["dark"]
```

Store documents (below) need an editor that can read a custom URI scheme through the server:
VS Code, Neovim with the snippet above, and any editor with LSP 3.18's
`workspace/textDocumentContent` (read-only). In Helix, Zed and micro, go to definition into the
store lands on a `darkfs:` URI they can't open.

## Store documents

Package items open as documents read from the store: `darkfs:/Darklang/Stdlib/List/map.fn.dark`
for one item, `darkfs:/Darklang/Stdlib/List.dark` for every declaration directly in a module.
`dark/fs/read` serves their text as `dark view --raw` prints it, and "Darklang: Open the Package
Store as a Folder" mounts the tree in the explorer. Saving one applies it the way
`dark edit` (an item) or `dark module` (a module) does, with the same checks; a save they refuse
fails with their message. Renaming a file is `dark rename` (callers follow) and deleting one is
`dark delete`, refused while something still uses it; deleting a folder deletes its module
(`dark/fs/rename`, `dark/fs/delete`). The Packages view lists the tree (`dark/tree`), and the
Changes view and the status bar show the branch and what the draft changes (`dark/status`).

`darkview:/help/secrets` is what `dark help secrets` prints, read-only; only commands that read
and ask nothing are shown (`help`, `docs`, `status`, `log`, `diff`, `view`, `deps`, `effects`).

## What it does

| Feature | Where it comes from |
|---|---|
| Diagnostics | the parser, the name resolver and the at-rest type checker, once typing pauses |
| Hover | the item's signature, its doc comment and its effects (`dark effects`) |
| Definition, references, call hierarchy, implementations | the store and its dependency edges (`dark deps usedby`); locals by scope |
| Outline, folding, expand selection, highlights | the parsed document |
| Completion, signature help | module members with their signatures, locals in scope, enum cases |
| Semantic tokens, formatting | `LanguageTools.SemanticTokens`; `dark format` |
| Inlay hints | the type the checker inferred for each `let` and lambda parameter; live values: each call's value in the function's newest recorded run, replayed against the code as it is now (`docs/live.md`) |
| Code lenses | run (for a function without parameters), its runs and their timing, its effects, its tests |
| Quick fixes | qualify an unresolved name; add the case a match misses; on a store function whose access is not approved, the `dark permissions approve` line to run |
| Rename | a local in its document; a package item store-wide (`dark rename`) |
| Links | `<fn X>` and friends in doc comments |
| Workspace symbols | names, and signatures: `string -> int`, `bytes to string` (`dark search`) |
| Commands | `dark.runTests` (runs tests, answers `test run --json`), `dark.review`; `dark.approve` and `dark.setSecret` only answer the line for a person to run |
| `dark/*` requests | `dark/tests`, `dark/review`, `dark/secrets` (names and status, never a value), `dark/traces/recent`, `dark/status`, `dark/branches`, `dark/tree`, `dark/fs/read`, `dark/fs/write` |

Nothing the server does grants access or touches a secret's value. In VS Code, "approve" and
"set value" type the CLI line into the Darklang terminal and leave Enter to you; other editors
show the line.

## In VS Code

- Views: Packages, Changes, Review (`dark review` for the draft, riskiest first, with what it
  newly needs), Secrets, Recent runs (each opens as its function with every call's value).
- Tests: the Test Explorer lists every package test by module and runs them; a lens's "▶ n
  tests" runs there too.
- The status bar shows the branch and the draft.

The server follows the store. When another process lands an op, the open documents it touches are
analysed again, the editor is asked to refresh its hints, lenses and tokens, and
`dark/storeChanged` tells it which names moved, so it reloads the store documents it shows. A new
recorded run or a `dark switch` in a terminal reaches it the same way, within two seconds.

Read-only requests, and the analysis, run beside the loop that reads stdin, so a slow one holds
up neither typing nor the others: a hover answers while a long file is being analysed. `$/cancelRequest` stops one; its reply says it was cancelled.

`dark lsp --live` answers each request with the server's code as the store has it now,
staying on the last version that type-checks. Working on the server in a dev build, an edit
shows in the editor after `scripts/dev/build`, without a restart. The store's version runs under
the instance policy, like any stored code; what the policy refuses, the built-in version answers.

## Writing a language server

A server for any language is an `Lsp.Server` record: a name, its own state, an analyser that says
what a document means once typing pauses, and a plain function for each request it answers.
`Lsp.run` does the rest: the lifecycle, document sync, capabilities (one for each handler that is
set), cancellation, and answering requests beside the loop.

```fsharp
let server(): Lsp.Server<Unit, Parsed> =
  { Lsp.server("toy", ()) with
      analyser = Option.Some(Lsp.Analyser { analyse = fun(_, doc) -> parse(doc.text), diagnostics = warnings })
      handlers = { Lsp.noHandlers() with hover = Option.Some(hover) } }

let main(_args: List<String>): Int64 = Lsp.run(server())
```

`Darklang.Lsp.Examples.Toy` is a whole one; `dark run Darklang.Lsp.Examples.Toy.main` serves it.
Two more are in `Darklang.Lsp.Examples`: `Ini` (outline, folding, hover, formatting that lines
up `=`, a fix for a key set twice) and `JsonConfig`, a JSON file whose schema is a Dark type
(`Json.parse<Config>`'s refusals where they are, the type's fields on hover and in completion).
A server lists `notifications` to hear any the editor sends, and returns `Ask`s for what it
wants to know (`workspace/configuration`); the toy asks for its one setting that way.
To change Dark's own server, make a record from it:
`{ ours with handlers = { ours.handlers with hover = Option.Some(mine) } }`, as
`LanguageServer.Examples.TodoHover` does. A request the handler record has no field for is a
`Lsp.Method` in `methods`; one with the same name as a handler's takes its place. `middleware`
wraps every method (`Lsp.Middleware.timed` logs how long each took).

## Tests

`scripts/testing/gates lsp` drives the server over stdio the way an editor does
(`scripts/testing/_lsp-gate.py`), and the toy server too. Each layer has package tests:
`packages/darklang/tests/jsonRpc.dark`, `tests/lsp.dark` and `tests/languageTools/languageServer.dark`. `scripts/testing/gates vscode-extension` builds
and packs the extension.
