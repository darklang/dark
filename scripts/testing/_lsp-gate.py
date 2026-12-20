"""The lsp gate's checks: `dark lsp` driven over stdio the way an editor drives it.

    python3 scripts/testing/_lsp-gate.py <cli>

Run by `scripts/testing/gates lsp`, which gives it a throwaway home with its own store.
"""

import json
import os
import sys
import queue
import subprocess
import threading
import time


class Server:
    def __init__(self, cli, env=None, args=(), command=("lsp", "--stdio")):
        self.proc = subprocess.Popen(
            [cli, *command, *args],
            stdin=subprocess.PIPE,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            env=env or os.environ.copy(),
        )
        self.messages = queue.Queue()
        self.seen = []
        self.next_id = 1
        self.stray = bytearray()
        self.log = bytearray()
        threading.Thread(target=self._read_stdout, daemon=True).start()
        threading.Thread(target=self._read_stderr, daemon=True).start()

    def _read_stdout(self):
        out = self.proc.stdout
        while True:
            header = out.readline()
            if not header:
                return
            if not header.startswith(b"Content-Length:"):
                self.stray += header
                continue
            length = int(header.split(b":")[1])
            if out.readline() not in (b"\r\n", b"\n"):
                self.stray += b"<no blank line after the header>"
            self.messages.put(json.loads(out.read(length)))

    def _read_stderr(self):
        for line in self.proc.stderr:
            self.log += line

    def send(self, message):
        message = {"jsonrpc": "2.0", **message}
        body = json.dumps(message).encode()
        try:
            self.proc.stdin.write(b"Content-Length: %d\r\n\r\n" % len(body) + body)
            self.proc.stdin.flush()
        except BrokenPipeError:
            time.sleep(0.5)
            raise Failure(f"the server stopped; its log ends: {self.log[-3000:].decode(errors='replace')}")

    def notify(self, method, params=None):
        self.send({"method": method, "params": params or {}})

    def request(self, method, params=None, timeout=60):
        rid = self.next_id
        self.next_id += 1
        self.send({"id": rid, "method": method, "params": params or {}})
        return self.wait(lambda m: m.get("id") == rid and "method" not in m, timeout, f"a reply to {method}")

    def wait(self, pred, timeout, what):
        for m in self.seen:
            if pred(m):
                self.seen.remove(m)
                return m
        deadline = time.time() + timeout
        while time.time() < deadline:
            try:
                m = self.messages.get(timeout=max(0.01, deadline - time.time()))
            except queue.Empty:
                break
            if pred(m):
                return m
            self.seen.append(m)
        raise Failure(f"no {what} within {timeout}s")

    def diagnostics(self, uri, timeout=60, version=None):
        m = self.wait(
            lambda m: m.get("method") == "textDocument/publishDiagnostics"
            and m["params"]["uri"] == uri
            and (version is None or m["params"].get("version") == version),
            timeout,
            f"diagnostics for {uri}" + ("" if version is None else f" at version {version}"),
        )
        return m["params"]["diagnostics"]

    def quiet(self, seconds):
        """Every message that arrives in the next <seconds>."""
        time.sleep(seconds)
        got = list(self.seen)
        self.seen.clear()
        while not self.messages.empty():
            got.append(self.messages.get())
        return got

    def open(self, uri, text):
        self.notify(
            "textDocument/didOpen",
            {"textDocument": {"uri": uri, "languageId": "darklang", "version": 1, "text": text}},
        )

    def change(self, uri, version, text):
        self.notify(
            "textDocument/didChange",
            {"textDocument": {"uri": uri, "version": version}, "contentChanges": [{"text": text}]},
        )

    def close_stdin(self):
        self.proc.stdin.close()

    def exit_code(self, timeout=30):
        try:
            return self.proc.wait(timeout)
        except subprocess.TimeoutExpired:
            self.proc.kill()
            raise Failure(f"the server was still running {timeout}s after it should have stopped")

    def kill(self):
        if self.proc.poll() is None:
            self.proc.kill()


class Failure(Exception):
    pass


# --- the checks ---


def check(ok, message):
    if not ok:
        raise Failure(message)


def first(locations):
    """A definition answers with a list of locations; the first, or None."""
    return locations[0] if locations else None


def messages_of(diagnostics):
    return [d["message"] for d in diagnostics]


def run(cli):
    checked = []

    # The default policy a fresh install has: no grants, and the server must still answer.
    s = Server(cli)
    try:
        refresh = {"refreshSupport": True}
        init = s.request(
            "initialize",
            {"processId": None, "rootUri": None, "capabilities": {"workspace": {"inlayHint": refresh, "codeLens": refresh, "semanticTokens": refresh}}},
        )
        caps = init["result"]["capabilities"]
        check(caps["textDocumentSync"]["change"] == 2, f"unexpected sync kind: {caps}")
        s.notify("initialized")

        # A syntax error is an error on its line.
        uri = "file:///tmp/lsp-gate/syntax.dark"
        s.open(uri, "let f(x: Int64): Int64 =\n  x +\n")
        d = s.diagnostics(uri)
        check(any(x["severity"] == 1 for x in d), f"no error for a syntax error: {d}")
        checked.append("a syntax error is reported as an error")

        # A name that resolves to nothing is a warning at the name.
        uri = "file:///tmp/lsp-gate/names.dark"
        s.open(uri, "let f(): Int64 = LspGate.T.later()\n")
        d = s.diagnostics(uri)
        check(
            any(x["severity"] == 2 and "LspGate.T.later" in x["message"] for x in d),
            f"no warning for an unresolved name: {d}",
        )
        checked.append("an unresolved name is a warning")

        # Hot reload: another process defines the name, and the open document's warning goes,
        # with no edit to the document.
        defined = subprocess.run(
            [cli, "fn", "/LspGate.T.later", "(): Int64 = 1"], capture_output=True, text=True
        )
        check(defined.returncode == 0, f"could not define LspGate.T.later: {defined.stdout}{defined.stderr}")
        d = s.diagnostics(uri, timeout=60)
        check(
            not any("LspGate.T.later" in m for m in messages_of(d)),
            f"the warning stayed after the name was defined elsewhere: {d}",
        )
        s.wait(lambda m: m.get("method") == "dark/storeChanged", 30, "dark/storeChanged")
        checked.append("a name defined in another process clears its warning (store change)")

        # A type error comes from the at-rest checker.
        uri = "file:///tmp/lsp-gate/types.dark"
        s.open(uri, 'let f(x: Int64): String = x + 1\n')
        d = s.diagnostics(uri)
        check(any(x["severity"] == 1 and x.get("code") for x in d), f"no checker error: {d}")
        checked.append("a type error is reported with the checker's code")

        # Typing: ten keystrokes in a burst are one analysis, not ten.
        uri = "file:///tmp/lsp-gate/typing.dark"
        s.open(uri, "let double(x: Int64): Int64 = x * 2\n")
        s.diagnostics(uri)
        for v in range(2, 12):
            s.change(uri, v, "let double(x: Int64): Int64 = x * 2" + " " * v + "\n")
        after = s.quiet(5)
        publishes = [
            m
            for m in after
            if m.get("method") == "textDocument/publishDiagnostics" and m["params"]["uri"] == uri
        ]
        check(len(publishes) == 1, f"ten keystrokes gave {len(publishes)} analyses, not one")
        check(publishes[0]["params"].get("version") == 11, f"the analysis is not of the last keystroke: {publishes[0]}")
        # Hints asked for while typing came before the analysis, so the editor is asked again.
        check(any(m.get("method") == "workspace/inlayHint/refresh" for m in after), "no refresh after typing")
        checked.append("ten keystrokes, one analysis, then a refresh")

        # Non-ASCII text: Content-Length counts bytes, so the message after it must still parse.
        uri = "file:///tmp/lsp-gate/utf8.dark"
        s.open(uri, "// café -> naïve über\nlet x(): Int64 = 1\n")
        s.diagnostics(uri)
        reply = s.request("dark/noSuchMethod")
        check(reply.get("error", {}).get("code") == -32601, f"an unknown request was not refused: {reply}")
        checked.append("non-ASCII text keeps the stream in step; an unknown request gets -32601")

        # Closing clears the squiggles.
        s.notify("textDocument/didClose", {"textDocument": {"uri": uri}})
        check(s.diagnostics(uri) == [], "closing a document did not clear its diagnostics")

        # Hover: a package function's signature, its doc comment, and what it does to the world.
        uri = "file:///tmp/lsp-gate/hover.dark"
        s.open(uri, "let f(xs: List<Int64>): List<Int64> =\n  Stdlib.List.map(xs, fun x -> x + 1)\n\nlet g(): String = Stdlib.Cli.File.readText(\"a\") |> Stdlib.Result.withDefault(\"\")\nlet h(s: String): Int64 = Stdlib.String.length(s)\n")
        s.diagnostics(uri)
        pos = lambda line, ch: {"textDocument": {"uri": uri}, "position": {"line": line, "character": ch}}
        hover = s.request("textDocument/hover", pos(1, 16))["result"]
        check(hover is not None, "no hover on Stdlib.List.map")
        text = hover["contents"]["value"]
        check("Stdlib.List.map(" in text, f"the hover does not show the signature: {text}")
        check("`fn`" in text, f"the doc comment's markup was not turned into code: {text}")
        text = s.request("textDocument/hover", pos(4, 40))["result"]["contents"]["value"]
        check("effect-free" in text, f"the hover does not say String.length is effect-free: {text}")
        check(hover["range"]["start"] == {"line": 1, "character": 2}, f"hover range: {hover['range']}")
        text = s.request("textDocument/hover", pos(3, 40))["result"]["contents"]["value"]
        check("effects:" in text, f"the hover does not name readText's effects: {text}")
        check(s.request("textDocument/hover", pos(2, 0))["result"] is None, "a blank line has a hover")
        text = s.request("textDocument/hover", pos(1, 19))["result"]["contents"]["value"]
        check("(parameter) xs: List<Int64>" in text, f"hover on a parameter: {text}")
        text = s.request("textDocument/hover", pos(0, 32))["result"]["contents"]["value"]
        check("Stdlib.Int64" in text, f"hover on a built-in type: {text}")
        text = s.request("textDocument/hover", pos(1, 4))["result"]["contents"]["value"]
        check("module Darklang.Stdlib" in text and "functions" in text, f"hover on a module: {text}")
        checked.append("hover shows the signature, the docs, and the effects")

        # Definition: the item opens as a store document, and the server serves its source.
        loc = first(s.request("textDocument/definition", pos(1, 16))["result"])
        check(loc is not None and loc["uri"] == "darkfs:/Darklang/Stdlib/List/map.fn.dark", f"definition: {loc}")
        source = s.request("dark/fs/read", {"uri": loc["uri"]})["result"]
        check(source is not None and "let map(" in source, f"dark/fs/read: {source!r}"[:300])
        check(s.request("dark/fs/read", {"uri": "darkfs:/Nobody/Nothing/none.fn.dark"})["result"] is None, "a missing item read as something")

        # A store document is analysed in its own module, so its relative names resolve.
        s.open(loc["uri"], source)
        d = s.diagnostics(loc["uri"])
        check(not [x for x in d if x["severity"] == 2 and "not found" in x["message"]], f"List.map's own source has unresolved names: {d}")
        checked.append("definition opens the item as darkfs:, which serves its source and resolves its names")

        # Outline: the declarations of a document, modules nesting their members.
        uri = "file:///tmp/lsp-gate/outline.dark"
        s.open(uri, "type Point = { x: Int64 }\n\nmodule Geo =\n  let origin(): Point = Point { x = 0 }\n\nval limit = 3\n")
        s.diagnostics(uri)
        outline = s.request("textDocument/documentSymbol", {"textDocument": {"uri": uri}})["result"]
        names = [x["name"] for x in outline]
        check(names == ["Point", "Geo", "limit"], f"outline: {names}")
        geo = outline[1]
        check([c["name"] for c in geo["children"]] == ["origin"], f"module children: {geo['children']}")
        checked.append("the outline lists a document's declarations, modules nesting theirs")

        # Workspace symbols: package items by name, each opening as its store document.
        found = s.request("workspace/symbol", {"query": "padStart"})["result"]
        uris = [x["location"]["uri"] for x in found]
        check("darkfs:/Darklang/Stdlib/String/padStart.fn.dark" in uris, f"workspace/symbol padStart: {uris[:10]}")
        checked.append("workspace symbols find package items by name")

        # Locals: highlight, definition and references follow scope.
        uri = "file:///tmp/lsp-gate/locals.dark"
        s.open(uri, "let f(x: Int64): Int64 =\n  let y = x + 1\n  let g = fun x -> x * 2\n  g(y) + x\n")
        s.diagnostics(uri)
        lpos = lambda line, ch: {"textDocument": {"uri": uri}, "position": {"line": line, "character": ch}}
        marks = s.request("textDocument/documentHighlight", lpos(3, 9))["result"]
        spots = sorted((m["range"]["start"]["line"], m["range"]["start"]["character"], m["kind"]) for m in marks)
        check(spots == [(0, 6, 3), (1, 10, 2), (3, 9, 2)], f"highlights of x: {spots}")
        loc = first(s.request("textDocument/definition", lpos(3, 4))["result"])
        check(loc["uri"] == uri and loc["range"]["start"] == {"line": 1, "character": 6}, f"definition of y: {loc}")
        refs = s.request("textDocument/references", {**lpos(2, 19), "context": {"includeDeclaration": False}})["result"]
        check([r["range"]["start"] for r in refs] == [{"line": 2, "character": 19}], f"the lambda's x: {refs}")
        checked.append("locals: highlights, definition and references follow scope")

        # Folding and expand-selection come from the parsed declarations.
        uri = "file:///tmp/lsp-gate/folds.dark"
        s.open(uri, "// one\n// two\nlet f(x: Int64): String =\n  match x with\n  | 0 ->\n    \"zero\"\n  | _ -> \"other\"\n")
        s.diagnostics(uri)
        folds = s.request("textDocument/foldingRange", {"textDocument": {"uri": uri}})["result"]
        spans = {(f["startLine"], f["endLine"], f.get("kind")) for f in folds}
        check({(0, 1, "comment"), (2, 6, None), (3, 6, None), (4, 5, None)} <= spans, f"folds: {spans}")
        sel = s.request("textDocument/selectionRange", {"textDocument": {"uri": uri}, "positions": [{"line": 5, "character": 6}]})["result"][0]
        chain = []
        while sel:
            chain.append(sel["range"])
            sel = sel.get("parent")
        check(len(chain) >= 4 and chain[-1]["start"]["line"] == 2, f"selection chain: {chain}")
        check(chain[1]["start"] == {"line": 5, "character": 4}, f"the innermost range is not the string: {chain[:3]}")
        checked.append("folding covers comments, declarations and match cases; selection expands outward")

        # References, implementations and the call hierarchy come from the store.
        uri = "file:///tmp/lsp-gate/refs.dark"
        s.open(uri, "let a(s: String): Int64 = Stdlib.String.length(s)\nlet b(): Int64 = Stdlib.String.length(\"x\")\n")
        s.diagnostics(uri)
        rpos = lambda line, ch: {"textDocument": {"uri": uri}, "position": {"line": line, "character": ch}}
        refs = s.request("textDocument/references", {**rpos(0, 42), "context": {"includeDeclaration": True}})["result"]
        here = [r for r in refs if r["uri"] == uri]
        check(len(here) == 2, f"references in the document: {here}")
        check(any(r["uri"].startswith("darkfs:/Darklang/") and r["uri"].endswith(".fn.dark") for r in refs), f"no store callers: {refs[:5]}")
        check("darkfs:/Darklang/Stdlib/String/length.fn.dark" in [r["uri"] for r in refs], "the declaration is missing")
        [item] = s.request("textDocument/prepareCallHierarchy", rpos(0, 42))["result"]
        check(item["uri"] == "darkfs:/Darklang/Stdlib/String/length.fn.dark", f"call hierarchy item: {item}")
        callers = s.request("callHierarchy/incomingCalls", {"item": item})["result"]
        check(len(callers) > 0, "String.length has no callers")
        calls = s.request("callHierarchy/outgoingCalls", {"item": {**item, "uri": "darkfs:/Darklang/Stdlib/String/padStart.fn.dark"}})["result"]
        check(len(calls) > 0, "String.padStart calls nothing")
        s.open("file:///tmp/lsp-gate/impls.dark", "let x(): Int64 = 1\n// Stdlib.Add\n")
        impls = s.request("textDocument/implementation", {"textDocument": {"uri": "file:///tmp/lsp-gate/impls.dark"}, "position": {"line": 1, "character": 12}})["result"]
        check(any(i["uri"].endswith(".impl.dark") for i in impls or []), f"no impls of Stdlib.Add: {impls}")
        source = s.request("dark/fs/read", {"uri": impls[0]["uri"]})["result"]
        check(source is not None and "impl" in source, f"an impl document: {source!r}")
        checked.append("references, call hierarchy and implementations come from the store")

        # The package tree, one module at a time.
        top = s.request("dark/tree", {"path": []})["result"]
        check(any(e["name"] == "Darklang" and e["kind"] == "module" for e in top), f"tree root: {top}")
        lst = s.request("dark/tree", {"path": ["Darklang", "Stdlib", "List"]})["result"]
        mp = [e for e in lst if e["name"] == "map"]
        check(mp and mp[0]["uri"] == "darkfs:/Darklang/Stdlib/List/map.fn.dark", f"List.map in the tree: {mp}")
        check(not any(e["name"].startswith("__") for e in lst), "the tree lists internal helpers")
        whole = s.request("dark/fs/read", {"uri": "darkfs:/Darklang/Stdlib/List.dark"})["result"]
        check(whole is not None and "let map(" in whole and "let filter(" in whole, "a module document")
        checked.append("the package tree lists modules and items; a module opens as one document")

        # Incremental sync: a change sends only the edited range, in UTF-16 columns.
        uri = "file:///tmp/lsp-gate/incremental.dark"
        s.open(uri, "let s(): String = \"\U0001F600\"\nlet a(): Int64 = 1\n")
        s.diagnostics(uri)
        s.notify("textDocument/didChange", {
            "textDocument": {"uri": uri, "version": 2},
            "contentChanges": [
                {"range": {"start": {"line": 1, "character": 4}, "end": {"line": 1, "character": 5}}, "text": "abc"},
                {"range": {"start": {"line": 0, "character": 22}, "end": {"line": 0, "character": 22}}, "text": " + \"x\""},
            ],
        })
        outline = s.request("textDocument/documentSymbol", {"textDocument": {"uri": uri}})["result"]
        check([x["name"] for x in outline] == ["s", "abc"], f"after an incremental change: {outline}")
        d = s.diagnostics(uri)
        check(not [x for x in d if x["severity"] == 1], f"the edit after the emoji landed in the wrong place: {d}")
        checked.append("incremental changes land where the editor says, past non-ASCII text too")

        # Completion: a module's members, with signatures and snippets; locals; an enum's cases.
        uri = "file:///tmp/lsp-gate/complete.dark"
        s.open(uri, "let f(count: Int64): Int64 =\n  let total = count + 1\n  Stdlib.List.ma\n")
        s.diagnostics(uri)
        cpos = lambda line, ch: {"textDocument": {"uri": uri}, "position": {"line": line, "character": ch}}
        items = s.request("textDocument/completion", cpos(2, 16))["result"]["items"]
        mp = [i for i in items if i["label"] == "map"]
        check(mp and mp[0]["insertText"].startswith("map(${1:"), f"List.map completion: {mp}")
        check("labelDetails" in mp[0] and "List" in mp[0]["labelDetails"]["detail"], f"no signature beside map: {mp[0]}")
        resolved = s.request("completionItem/resolve", mp[0])["result"]
        check("Stdlib.List.map(" in resolved.get("documentation", {}).get("value", ""), f"resolve: {resolved}")
        items = s.request("textDocument/completion", cpos(2, 2))["result"]["items"]
        labels = {i["label"] for i in items}
        check({"count", "total", "Stdlib", "let"} <= labels, f"bare completions: {sorted(labels)[:40]}")
        s.change(uri, 2, "let f(count: Int64): Int64 =\n  Stdlib.Option.Option.\n")
        items = s.request("textDocument/completion", cpos(1, 23))["result"]["items"]
        check({"Some", "None"} <= {i["label"] for i in items}, f"enum cases: {[i['label'] for i in items][:20]}")
        checked.append("completion: module members with signatures, locals in scope, enum cases")

        # Signature help, with the piped argument counted.
        uri = "file:///tmp/lsp-gate/sig.dark"
        s.open(uri, "let f(s: String): String =\n  Stdlib.String.padStart(s, \n")
        help = s.request("textDocument/signatureHelp", {"textDocument": {"uri": uri}, "position": {"line": 1, "character": 28}})["result"]
        check(help and help["activeParameter"] == 1 and help["signatures"][0]["label"].startswith("padStart("), f"signature help: {help}")
        start, end = help["signatures"][0]["parameters"][1]["label"]
        check(help["signatures"][0]["label"][start:end].startswith("padWith"), f"parameter offsets: {help}")
        s.change(uri, 2, "let f(s: String): String =\n  s |> Stdlib.String.padStart(\n")
        help = s.request("textDocument/signatureHelp", {"textDocument": {"uri": uri}, "position": {"line": 1, "character": 30}})["result"]
        check(help and help["activeParameter"] == 1, f"a piped call starts at the second parameter: {help}")
        checked.append("signature help names the parameter being typed, a pipe's included")

        # Semantic tokens and formatting.
        legend = caps["semanticTokensProvider"]["legend"]["tokenTypes"]
        uri = "file:///tmp/lsp-gate/tokens.dark"
        s.open(uri, "let  f( x :Int64) : Int64 =\n    Stdlib.Int64.add(x,  1)\n")
        s.diagnostics(uri)
        data = s.request("textDocument/semanticTokens/full", {"textDocument": {"uri": uri}})["result"]["data"]
        check(data and len(data) % 5 == 0, f"semantic tokens: {data}")
        kinds = {legend[data[i + 3]] for i in range(0, len(data), 5)}
        check({"keyword", "function", "parameter", "namespace", "type"} <= kinds, f"token kinds: {kinds}")
        edits = s.request("textDocument/formatting", {"textDocument": {"uri": uri}, "options": {"tabSize": 2, "insertSpaces": True}})["result"]
        check(len(edits) == 1 and edits[0]["newText"].startswith("let f(x: Int64): Int64 ="), f"formatting: {edits}")
        checked.append("semantic tokens classify names; formatting lays a document out as dark format does")

        # Live values: a store function's document shows what each call gave in its newest run, and
        # follows a new run and an edit without being asked.
        def dark(*args):
            done = subprocess.run([cli, *args], capture_output=True, text=True)
            check(done.returncode == 0, f"dark {' '.join(args)}: {done.stdout}{done.stderr}")
            return done.stdout

        dark("config", "set", "trace.record", "on")
        dark("fn", "/LspGate.T.twice", "(x: Int64): Int64 =\n  let doubled = Stdlib.max(x, 0) * 2\n  doubled")
        dark("eval", "LspGate.T.twice(4)")
        uri = "darkfs:/LspGate/T/twice.fn.dark"
        s.open(uri, s.request("dark/fs/read", {"uri": uri})["result"])
        s.diagnostics(uri)

        def hints():
            return [h["label"].strip() for h in s.request("textDocument/inlayHint", {"textDocument": {"uri": uri}, "range": {"start": {"line": 0, "character": 0}, "end": {"line": 9, "character": 0}}})["result"] if h.get("kind") != 1]

        check(hints() == ["= 8"], f"live values: {hints()}")
        lenses = [l["command"]["title"] for l in s.request("textDocument/codeLens", {"textDocument": {"uri": uri}})["result"]]
        check(any(t.startswith("1 run · last ") for t in lenses) and "pure" in lenses, f"code lenses: {lenses}")
        [run] = s.request("dark/traces", {"uri": uri})["result"]
        shown = s.request("dark/fs/read", {"uri": f"{uri}?trace={run['id']}"})["result"]
        check(shown and "// = 8" in shown, f"a run's document: {shown!r}")
        checked.append("a store function shows its last run's values, its runs and timing, and its effects")

        s.quiet(0.5)
        dark("eval", "LspGate.T.twice(5)")
        s.wait(lambda m: m.get("method") == "workspace/inlayHint/refresh", 30, "a refresh after a new run")
        check(hints() == ["= 10"], f"after a new run: {hints()}")
        dark("fn", "/LspGate.T.twice", "(x: Int64): Int64 =\n  let doubled = Stdlib.max(x, 0) * 3\n  doubled")
        s.wait(lambda m: m.get("method") == "dark/storeChanged", 30, "dark/storeChanged after an edit")
        # What the editor does on dark/storeChanged: read the document again.
        s.change(uri, 2, s.request("dark/fs/read", {"uri": uri})["result"])
        s.diagnostics(uri, version=2)
        check(hints() == ["= 15"], f"values follow an edit to the code: {hints()}")
        checked.append("live values follow a new run and an edit, and the editor is asked to refresh")

        # Saving a store document applies it, with dark edit's checks.
        saved = s.request("dark/fs/write", {"uri": uri, "text": "let twice(x: Int64): Int64 =\n  x * 4\n"})["result"]
        check(saved["saved"], f"a good save: {saved}")
        check("x * 4" in s.request("dark/fs/read", {"uri": uri})["result"], "the save did not reach the store")
        refused = s.request("dark/fs/write", {"uri": uri, "text": "let twice(x: Int64): Int64 =\n  x +\n"})["result"]
        check(not refused["saved"] and refused["message"], f"a broken save: {refused}")
        check("x * 4" in s.request("dark/fs/read", {"uri": uri})["result"], "a refused save changed the store")
        checked.append("saving a store document applies it; a broken one is refused with the reason")

        # Rename and delete through the store, as `dark rename` and `dark delete` do them.
        moved = "darkfs:/LspGate/Moved/helper.fn.dark"
        s.request("dark/fs/write", {"uri": "darkfs:/LspGate/Doomed/helper.fn.dark", "text": "let helper(x: Int64): Int64 =\n  x + 1\n"})
        renamed = s.request("dark/fs/rename", {"uri": "darkfs:/LspGate/Doomed/helper.fn.dark", "newUri": moved})["result"]
        check(renamed["saved"] and "x + 1" in (s.request("dark/fs/read", {"uri": moved})["result"] or ""), f"rename: {renamed}")
        check(s.request("dark/fs/read", {"uri": "darkfs:/LspGate/Doomed/helper.fn.dark"})["result"] is None, "the old name still reads")
        kinds = s.request("dark/fs/rename", {"uri": moved, "newUri": "darkfs:/LspGate/Moved/helper.type.dark"})["result"]
        check(not kinds["saved"] and ".fn.dark" in kinds["message"], f"a rename that changes the kind: {kinds}")
        deleted = s.request("dark/fs/delete", {"uri": moved, "folder": False})["result"]
        listed = [e["name"] for e in s.request("dark/tree", {"path": ["LspGate", "Moved"]})["result"]]
        check(deleted["saved"] and "helper" not in listed, f"delete: {deleted} {listed}")
        whole = s.request("dark/fs/delete", {"uri": "darkfs:/LspGate/Moved.dark", "folder": False})["result"]
        check(not whole["saved"] and "folder" in whole["message"], f"a module document alone: {whole}")
        checked.append("rename moves an item and keeps its kind; delete retires it; a module goes with its folder")

        # Quick fixes: qualify an unresolved name, add the case a match misses.
        uri = "file:///tmp/lsp-gate/fixes.dark"
        s.open(uri, "let pad(s: String): String = padStart(s, ' ', 3)\nlet f(o: Stdlib.Option.Option<Int64>): Int64 =\n  match o with\n  | Some(x) -> x\n")
        d = s.diagnostics(uri)
        whole = {"start": {"line": 0, "character": 0}, "end": {"line": 3, "character": 0}}
        acts = s.request("textDocument/codeAction", {"textDocument": {"uri": uri}, "range": {"start": {"line": 2, "character": 4}, "end": {"line": 2, "character": 4}}, "context": {"diagnostics": d}})["result"]
        titles = [a["title"] for a in acts]
        check("Use String.padStart" in titles, f"qualify: {titles} from {d}")
        add = [a for a in acts if a["title"] == "Add a case for None"]
        check(add, f"add a case: {titles} from {d}")
        [edit] = add[0]["edit"]["changes"][uri]
        check(edit["newText"] == "\n  | None -> ()" and edit["range"]["start"]["line"] == 3, f"the added case: {edit}")
        checked.append("quick fixes qualify an unresolved name and add a missing match case")

        # Rename: a local in its document; a package item in the store, its callers following.
        edit = s.request("textDocument/rename", {"textDocument": {"uri": uri}, "position": {"line": 3, "character": 15}, "newName": "value"})["result"]
        check(len(edit["changes"][uri]) == 2, f"renaming a local: {edit}")
        dark("fn", "/LspGate.T.renameMe", "(): Int64 = 7")
        uri = "file:///tmp/lsp-gate/rename.dark"
        s.open(uri, "let a(): Int64 = LspGate.T.renameMe() + LspGate.T.renameMe()\n")
        s.diagnostics(uri)
        span = s.request("textDocument/prepareRename", {"textDocument": {"uri": uri}, "position": {"line": 0, "character": 30}})["result"]
        check(span == {"start": {"line": 0, "character": 27}, "end": {"line": 0, "character": 35}}, f"prepareRename: {span}")
        edit = s.request("textDocument/rename", {"textDocument": {"uri": uri}, "position": {"line": 0, "character": 30}, "newName": "renamed"})["result"]
        check(sorted(e["range"]["start"]["character"] for e in edit["changes"][uri]) == [27, 50], f"renaming an item: {edit}")
        check(s.request("dark/fs/read", {"uri": "darkfs:/LspGate/T/renamed.fn.dark"})["result"], "the store did not rename it")
        checked.append("rename: a local in its document, a package item store-wide")

        # Links in doc comments open the item they name.
        uri = "file:///tmp/lsp-gate/links.dark"
        s.open(uri, "/// like <fn Stdlib.List.map>, for <type Stdlib.Option.Option>\nlet x(): Int64 = 1\n")
        links = s.request("textDocument/documentLink", {"textDocument": {"uri": uri}})["result"]
        check([l["target"] for l in links] == ["darkfs:/Darklang/Stdlib/List/map.fn.dark", "darkfs:/Darklang/Stdlib/Option/Option.type.dark"], f"links: {links}")
        check(links[0]["range"]["start"] == {"line": 0, "character": 13}, f"link range: {links[0]}")
        checked.append("names in doc comments link to their items")

        # Tests: listed under a module, run by a command whose result is `test run --json`'s, and
        # offered as a lens over the function they test.
        dark("fn", "/LspGate.T.inc", "(x: Int64): Int64 = x + 1")
        dark("test", "add", "/LspGate.T.Tests.incGood", "LspGate.T.inc(1) |> Stdlib.Test.equal(2)")
        dark("test", "add", "/LspGate.T.Tests.incBad", "LspGate.T.inc(1) |> Stdlib.Test.equal(3)")
        listed = s.request("dark/tests", {"path": ["LspGate"]})["result"]
        names = sorted(t["name"] for t in listed)
        check(names == ["LspGate.T.Tests.incBad", "LspGate.T.Tests.incGood"], f"dark/tests: {listed}")
        check(all(t["uri"].startswith("darkfs:/LspGate/T/Tests/") for t in listed), f"test documents: {listed}")
        ran = s.request("workspace/executeCommand", {"command": "dark.runTests", "arguments": names}, timeout=120)["result"]
        status = {t["name"]: t["status"] for t in ran["tests"]}
        check(ran["passed"] == 1 and ran["failed"] == 1 and set(status.values()) == {"passed", "failed"}, f"dark.runTests: {ran}")
        shown = s.wait(lambda m: m.get("method") == "window/showMessage", 30, "the run's summary")
        check("1 failed, 1 passed" in shown["params"]["message"], f"summary: {shown}")
        check("dark.runTests" in caps.get("executeCommandProvider", {}).get("commands", []), f"commands: {caps}")
        uri = "darkfs:/LspGate/T/inc.fn.dark"
        s.open(uri, s.request("dark/fs/read", {"uri": uri})["result"])
        s.diagnostics(uri)
        lens = [l["command"] for l in s.request("textDocument/codeLens", {"textDocument": {"uri": uri}})["result"] if l["command"]["command"] == "dark.runTests"]
        check(lens and sorted(lens[0]["arguments"]) == names, f"test lens: {lens}")
        checked.append("tests: listed by module, run by a command with each result, and a lens over the function")

        # LSP 3.18 `workspace/textDocumentContent`: any 3.18 editor reads store documents.
        check(caps.get("workspace", {}).get("textDocumentContent", {}).get("schemes") == ["darkfs", "darkview"], f"textDocumentContent: {caps.get('workspace')}")
        got = s.request("workspace/textDocumentContent", {"uri": "darkfs:/LspGate/T/inc.fn.dark"})["result"]
        check("let inc(x: Int64): Int64" in got["text"], f"textDocumentContent: {got}")
        missing = s.request("workspace/textDocumentContent", {"uri": "darkfs:/LspGate/T/nope.fn.dark"})
        check("error" in missing, f"a missing document: {missing}")
        checked.append("workspace/textDocumentContent serves store documents to any 3.18 editor")

        # `darkview:` documents: what a read-only command prints; any other command is not shown.
        helped = s.request("dark/fs/read", {"uri": "darkview:/help/secrets"})["result"]
        check(isinstance(helped, str) and "secrets set" in helped and "\x1b[" not in helped, f"darkview help: {helped!r}"[:300])
        status = s.request("workspace/textDocumentContent", {"uri": "darkview:/status"})["result"]
        check("main" in status["text"], f"darkview status: {status}")
        refused = s.request("dark/fs/read", {"uri": "darkview:/eval/1%20%2B%202"})["result"]
        check(refused is None, f"darkview runs only reading commands: {refused!r}")
        checked.append("darkview: documents show what a read-only command prints, and only those")

        # A function whose access is not approved says so on its name, and the fix only shows the
        # line that approves it: nothing is granted.
        dark("fn", "/LspGate.T.readIt", "(): String = Stdlib.Cli.File.readText(\"/tmp/x\") |> Stdlib.Result.withDefault(\"\")")
        uri = "darkfs:/LspGate/T/readIt.fn.dark"
        s.open(uri, s.request("dark/fs/read", {"uri": uri})["result"])
        d = [x for x in s.diagnostics(uri) if x.get("code") == "needs-approval"]
        check(d and d[0]["severity"] == 3 and "file-read" in d[0]["message"], f"needs approval: {d}")
        acts = s.request("textDocument/codeAction", {"textDocument": {"uri": uri}, "range": d[0]["range"], "context": {"diagnostics": d}})["result"]
        [act] = [a for a in acts if a.get("command", {}).get("command") == "dark.approve"]
        before = dark("permissions", "approved")
        said = s.request("workspace/executeCommand", {"command": "dark.approve", "arguments": act["command"]["arguments"]})["result"]
        check(said["command"] == "dark permissions approve --for LspGate.T.readIt 'file-read'", f"the approve line: {said}")
        check(dark("permissions", "approved") == before, "running the approve action granted something")
        checked.append("unapproved access: a note on the function, and a fix that only shows the approve line")

        # Review, secrets and recent runs, for the editor's views.
        review = s.request("dark/review")["result"]
        check(any(i["name"] == "LspGate.T.inc" for i in review["items"]), f"review: {str(review)[:400]}")
        put = subprocess.run([cli, "secrets", "set", "LspGate.T.token", ":", "String"], input="hunter2-very-secret\n", capture_output=True, text=True)
        check(put.returncode == 0, f"dark secrets set: {put.stdout}{put.stderr}")
        secrets = s.request("dark/secrets")["result"]
        mine = [x for x in secrets if x["name"] == "LspGate.T.token"]
        check(mine and mine[0]["set"] and mine[0]["version"] == 1, f"secrets: {secrets}")
        check("hunter2" not in json.dumps(secrets) and all("peek" not in x for x in secrets), f"a secret's value reached the editor: {secrets}")
        recent = s.request("dark/traces/recent", {"limit": 5})["result"]
        check(recent and recent[0]["status"] and any(r["fn"] == "LspGate.T.twice" and "?trace=" in r["uri"] for r in recent), f"recent runs: {recent}")
        checked.append("review, secrets (names and status only) and recent runs for the views")

        # The same views as rows any editor draws (`dark/ui/tree`): Dark decides label, icon, action.
        rows = lambda view: s.request("dark/ui/tree", {"view": view})["result"]
        rev = [r for r in rows("review") if r["id"] == "LspGate.T.inc"]
        check(rev and rev[0]["action"] == {"open": "darkfs:/LspGate/T/inc.fn.dark"} and "risk" in rev[0]["description"], f"review rows: {rev}")
        sec = [r for r in rows("secrets") if r["id"] == "LspGate.T.token"]
        check(sec and sec[0]["tags"] == ["secret"] and "hunter2" not in json.dumps(rows("secrets")), f"secret rows: {sec}")
        run = [r for r in rows("runs") if r["label"] == "LspGate.T.twice"]
        check(run and run[0]["action"]["open"].startswith("darktrace:/LspGate/T/twice.run-"), f"run rows: {run}")
        checked.append("views as data: review, secrets and runs rows from dark/ui/tree")

        # Workspace symbols also answer by signature, as `dark search bytes to string` does.
        found = s.request("workspace/symbol", {"query": "string -> int"})["result"]
        check(any(f["name"] == "parse" and "Int64" in f["containerName"] for f in found), f"by signature: {found[:8]}")
        checked.append("workspace symbols answer by signature too")

        # A function declared in the document: definition jumps to it, references find its uses.
        uri = "file:///tmp/lsp-gate/declared.dark"
        s.open(uri, "let twiceIt(x: Int64): Int64 = x * 2\nlet four(): Int64 = twiceIt(2) + twiceIt(0)\n")
        s.diagnostics(uri)
        where = lambda line, ch: {"textDocument": {"uri": uri}, "position": {"line": line, "character": ch}}
        [d] = s.request("textDocument/definition", where(1, 22))["result"]
        check(d["uri"] == uri and d["range"]["start"]["line"] == 0, f"definition of a declared fn: {d}")
        refs = s.request("textDocument/references", {**where(0, 6), "context": {"includeDeclaration": True}})["result"]
        check(sorted((r["range"]["start"]["line"], r["range"]["start"]["character"]) for r in refs if r["uri"] == uri) == [(0, 4), (1, 20), (1, 33)], f"references of a declared fn: {refs}")
        checked.append("a function declared in the document: definition and references")

        # A file with a `module` line reads names from that module, as packages/ files do; a
        # builtin's hover is its signature.
        uri = "file:///tmp/lsp-gate/moduled.dark"
        s.open(uri, "module Darklang.Stdlib.Base64\n\nlet again(bytes: Bytes): String =\n  Builtin.base64Encode(bytes) + encode(bytes)\n")
        s.diagnostics(uri)
        at = lambda ch: s.request("textDocument/hover", {"textDocument": {"uri": uri}, "position": {"line": 3, "character": ch}})["result"]
        check(at(12) and "Builtin.base64Encode(bytes: Bytes)" in at(12)["contents"]["value"], f"a builtin's hover: {at(12)}")
        check(at(34) and "Darklang.Stdlib.Base64.encode(" in at(34)["contents"]["value"], f"a sibling in a module file: {at(34)}")
        checked.append("a file's `module` line sets where its names resolve; builtins hover with their signature")

        # A word in a string's text is not a name; inside `{...}` of an interpolated one it is.
        uri = "file:///tmp/lsp-gate/strings.dark"
        s.open(uri, 'let s(xs: List<Int64>): String = "List.map " + $"{Stdlib.List.length(xs)} List.map"\n')
        s.diagnostics(uri)
        hov = lambda ch: s.request("textDocument/hover", {"textDocument": {"uri": uri}, "position": {"line": 0, "character": ch}})["result"]
        check(hov(38) is None and hov(76) is None, f"a hover in a string's text: {hov(38)} {hov(76)}")
        check(hov(61) is not None, "no hover inside an interpolation")
        checked.append("a word in a string is not a name; an interpolation is code")

        # An edit inside one function's body is analysed alone, with the rest kept and moved: what
        # it reports is what a fresh analysis of the same text reports.
        text = "module LspGate.Inc\n\ntype Box = { n: Int64 }\n\nlet a(x: Int64): Int64 =\n  x + 1\n\nlet b(x: Int64): String =\n  a(x) + 1\n\nlet c(box: Box): Int64 =\n  box.n + nope\n"
        uri = "file:///tmp/lsp-gate/incremental.dark"
        s.open(uri, text)
        s.diagnostics(uri)
        edited = text.replace("  x + 1\n", "  let y = x + 1\n  y + \"two\"\n")
        s.change(uri, 2, edited)
        got = s.diagnostics(uri, version=2)
        s.open("file:///tmp/lsp-gate/incremental-fresh.dark", edited)
        want = s.diagnostics("file:///tmp/lsp-gate/incremental-fresh.dark")
        key = lambda ds: sorted((d["range"]["start"]["line"], d["range"]["start"]["character"], d["message"]) for d in ds)
        check(key(got) == key(want) and len(got) == 3, f"one function re-analysed: {key(got)} vs a fresh analysis: {key(want)}")
        check(b"analysed one function of " + uri.encode() in s.log, "the edit was not analysed alone")
        checked.append("an edit inside one function reports what a fresh analysis of the text does")

        # Requests are answered beside the loop: many at once all come back, each once, and a
        # cancelled one is answered as cancelled or with its result.
        uri = "file:///tmp/lsp-gate/hover.dark"
        ids = []
        for i in range(10):
            ids.append(s.next_id)
            s.next_id += 1
            s.send({"id": ids[-1], "method": "textDocument/hover", "params": pos(1, 16)})
        slow = s.next_id
        s.next_id += 1
        s.send({"id": slow, "method": "textDocument/references", "params": {**pos(1, 16), "context": {"includeDeclaration": True}}})
        s.notify("$/cancelRequest", {"id": slow})
        for rid in ids:
            m = s.wait(lambda m, rid=rid: m.get("id") == rid and "method" not in m, 60, f"hover {rid}")
            check(m["result"] and "Stdlib.List.map(" in m["result"]["contents"]["value"], f"hover {rid}: {m}")
        m = s.wait(lambda m: m.get("id") == slow and "method" not in m, 60, "the cancelled request's reply")
        check("result" in m or m["error"]["code"] == -32800, f"a cancelled request: {m}")
        extra = [m for m in s.quiet(1) if m.get("id") in ids + [slow] and "method" not in m]
        check(not extra, f"a request was answered twice: {extra}")
        checked.append("concurrent requests are each answered once; a cancelled one says so")

        # The branch and the draft, for the status bar and the Changes view; a switch in a
        # terminal reaches the server.
        st = s.request("dark/status")["result"]
        check(st["branch"] == "main" and any(c["name"] == "LspGate.T.twice" and c["uri"] == "darkfs:/LspGate/T/twice.fn.dark" for c in st["changed"]), f"status: {st}")
        s.quiet(0.5)
        dark("branch", "create", "lsp-gate")
        s.wait(lambda m: m.get("method") == "dark/storeChanged", 30, "dark/storeChanged after a branch switch")
        check(s.request("dark/branches")["result"]["current"] == "lsp-gate", "the server did not follow the switch")
        dark("switch", "main")
        checked.append("status and branches; a branch switch elsewhere reaches the server")

        # Type hints: what the checker inferred for each `let` and lambda parameter.
        uri = "file:///tmp/lsp-gate/types-hints.dark"
        s.open(uri, "let f(xs: List<Int64>): String =\n  let doubled = Stdlib.List.map(xs, fun x -> x * 2)\n  let (n, label) = (Stdlib.List.length(doubled), \"items\")\n  match doubled with\n  | [ first, ..._ ] -> label\n  | [] -> \"none\"\n")
        s.diagnostics(uri)
        found = s.request("textDocument/inlayHint", {"textDocument": {"uri": uri}, "range": {"start": {"line": 0, "character": 0}, "end": {"line": 9, "character": 0}}})["result"]
        shown = sorted((h["position"]["line"], h["position"]["character"], h["label"]) for h in found if h.get("kind") == 1)
        check(shown == [(1, 13, ": List<Int64>"), (1, 41, ": Int64"), (2, 8, ": Int64"), (2, 15, ": String")], f"type hints: {shown}")
        checked.append("type hints show what the checker inferred for lets and lambda parameters")

        # Type definition: a local's type, from the checker, and a function's result type.
        uri = "file:///tmp/lsp-gate/typedef.dark"
        s.open(uri, "let g(xs: List<Int64>): Int64 =\n  let first = Stdlib.List.head(xs)\n  Stdlib.Option.withDefault(first, 0)\n")
        s.diagnostics(uri)
        option = "darkfs:/Darklang/Stdlib/Option/Option.type.dark"
        local = s.request("textDocument/typeDefinition", {"textDocument": {"uri": uri}, "position": {"line": 1, "character": 7}})["result"]
        check([l["uri"] for l in local] == [option], f"type definition of a local: {local}")
        fn = s.request("textDocument/typeDefinition", {"textDocument": {"uri": uri}, "position": {"line": 1, "character": 27}})["result"]
        check([l["uri"] for l in fn] == [option], f"type definition of a call: {fn}")
        check("typeDefinitionProvider" in caps and "declarationProvider" in caps, f"capabilities: {sorted(caps)}")
        checked.append("type definition: a local's checked type, a function's result type")

        reply = s.request("shutdown")
        check("result" in reply and reply["result"] is None, f"shutdown: {reply}")
        s.notify("exit")
        check(s.exit_code() == 0, "exit after shutdown did not exit 0")
        check(not s.stray, f"stdout carried something other than the protocol: {bytes(s.stray)[:200]!r}")
        checked.append("shutdown then exit stops with 0; stdout carries only the protocol")
    finally:
        s.kill()

    # `--live` answers through the store's version of the request handler. (Following an edit
    # to it needs a dev build: the bundled `Darklang` packages cannot be edited from the CLI.)
    s = Server(cli, args=["--live"])
    try:
        s.request("initialize", {"capabilities": {}})
        uri = "file:///tmp/lsp-gate/live-server.dark"
        s.open(uri, "let h(s: String): Int64 = Stdlib.String.length(s)\n")
        s.diagnostics(uri)
        outline = [x["name"] for x in s.request("textDocument/documentSymbol", {"textDocument": {"uri": uri}})["result"]]
        check(outline == ["h"], f"--live outline: {outline}")
        hover = s.request("textDocument/hover", {"textDocument": {"uri": uri}, "position": {"line": 0, "character": 40}})["result"]
        check(hover and "length(" in hover["contents"]["value"], f"--live hover: {hover}")
        checked.append("--live answers through the store's request handler")
    finally:
        s.kill()

    # The editor going away without a word: stdin closes, and the server stops.
    s = Server(cli)
    try:
        s.request("initialize", {"capabilities": {}})
        s.close_stdin()
        check(s.exit_code() == 1, "closing stdin without shutdown did not stop the server with 1")
        checked.append("stdin closing stops the server")
    finally:
        s.kill()

    # A server someone else wrote on `Darklang.Lsp`: the toy example, started with `dark run`.
    s = Server(cli, command=("run", "Darklang.Lsp.Examples.Toy.main"))
    try:
        caps = s.request("initialize", {"capabilities": {}})["result"]["capabilities"]
        check("hoverProvider" in caps and "definitionProvider" not in caps, f"toy capabilities: {caps}")
        uri = "file:///tmp/lsp-gate/a.toy"
        s.open(uri, "a = 1\nb = a\noops\n")
        d = s.diagnostics(uri)
        check([x["range"]["start"]["line"] for x in d] == [2], f"toy diagnostics: {d}")
        hover = s.request("textDocument/hover", {"textDocument": {"uri": uri}, "position": {"line": 1, "character": 4}})
        check(hover["result"]["contents"]["value"] == "`a` is 1", f"toy hover: {hover}")
        s.request("shutdown")
        s.notify("exit")
        check(s.exit_code() == 0, "the toy server did not stop with 0")
        checked.append("a server built on Darklang.Lsp (the toy example) runs the same protocol")

        # The toy again, with an editor that answers `workspace/configuration`: the server asks for
        # its settings once `initialized` comes, and again on `didChangeConfiguration`.
        s = Server(cli, command=("run", "Darklang.Lsp.Examples.Toy.main"))
        s.request("initialize", {"capabilities": {"workspace": {"configuration": True}}})
        s.notify("initialized", {})
        ask = s.wait(lambda m: m.get("method") == "workspace/configuration", 60, "workspace/configuration from the server")
        check(ask["params"]["items"] == [{"section": "toy"}], f"the question: {ask}")
        s.send({"id": ask["id"], "result": [{"verb": "equals"}]})
        uri = "file:///tmp/lsp-gate/b.toy"
        s.open(uri, "a = 1\n")
        s.diagnostics(uri)
        hover = lambda: s.request("textDocument/hover", {"textDocument": {"uri": uri}, "position": {"line": 0, "character": 0}})["result"]["contents"]["value"]
        check(hover() == "`a` equals 1", f"after the settings came: {hover()}")
        s.notify("workspace/didChangeConfiguration", {"settings": None})
        ask = s.wait(lambda m: m.get("method") == "workspace/configuration", 60, "a second workspace/configuration")
        s.send({"id": ask["id"], "result": [{"verb": "holds"}]})
        s.quiet(1)
        check(hover() == "`a` holds 1", f"after the settings changed: {hover()}")
        s.request("shutdown")
        s.notify("exit")
        check(s.exit_code() == 0, "the toy server did not stop with 0")
        checked.append("a server hears notifications and asks the editor, acting on the answer (workspace/configuration)")

        # Another server on Darklang.Lsp: INI files.
        s = Server(cli, command=("run", "Darklang.Lsp.Examples.Ini.main"))
        s.request("initialize", {"capabilities": {}})
        s.notify("initialized", {})
        uri = "file:///tmp/lsp-gate/a.ini"
        s.open(uri, "[server]\nport = 80\nhost=example.com\nport = 81\noops\n\n[log]\nlevel = info\n")
        d = s.diagnostics(uri)
        check(sorted(x["range"]["start"]["line"] for x in d) == [3, 4], f"ini diagnostics: {d}")
        outline = s.request("textDocument/documentSymbol", {"textDocument": {"uri": uri}})["result"]
        check([(o["name"], [c["name"] for c in o["children"]]) for o in outline] == [("server", ["port", "host", "port"]), ("log", ["level"])], f"ini outline: {outline}")
        hov = s.request("textDocument/hover", {"textDocument": {"uri": uri}, "position": {"line": 2, "character": 1}})["result"]["contents"]["value"]
        check(hov == "`[server] host` = `example.com`", f"ini hover: {hov}")
        [fmt] = s.request("textDocument/formatting", {"textDocument": {"uri": uri}, "options": {"tabSize": 2, "insertSpaces": True}})["result"]
        check("port  = 80\nhost  = example.com" in fmt["newText"], f"ini formatting: {fmt}")
        acts = s.request("textDocument/codeAction", {"textDocument": {"uri": uri}, "range": d[0]["range"], "context": {"diagnostics": [x for x in d if x["range"]["start"]["line"] == 3]}})["result"]
        check([a["title"] for a in acts] == ["Drop this repeated key"], f"ini fixes: {acts}")
        s.request("shutdown")
        s.notify("exit")
        check(s.exit_code() == 0, "the ini server did not stop with 0")
        checked.append("an INI server on Darklang.Lsp: problems, outline, hover, formatting and a fix")

        # And JSON whose schema is a Dark type: Json.parse<Config>'s refusals, the type's fields.
        s = Server(cli, command=("run", "Darklang.Lsp.Examples.JsonConfig.main"))
        s.request("initialize", {"capabilities": {}})
        s.notify("initialized", {})
        uri = "file:///tmp/lsp-gate/config.json"
        s.open(uri, '{\n  "name": "api",\n  "port": "eighty",\n  "debug": true,\n  "tags": []\n}\n')
        d = s.diagnostics(uri)
        check(len(d) == 1 and d[0]["range"]["start"]["line"] == 2 and "Int64" in d[0]["message"], f"json diagnostics: {d}")
        hov = s.request("textDocument/hover", {"textDocument": {"uri": uri}, "position": {"line": 2, "character": 4}})["result"]["contents"]["value"]
        check(hov.startswith("`port: Int64`") and "Where it listens." in hov, f"json hover: {hov}")
        s.change(uri, 2, '{\n  "name": "api"\n}\n')
        d = s.diagnostics(uri, version=2)
        check(d and "is missing" in d[0]["message"], f"json missing field: {d}")
        items = s.request("textDocument/completion", {"textDocument": {"uri": uri}, "position": {"line": 1, "character": 2}})["result"]["items"]
        check(sorted(i["label"] for i in items) == ["debug", "port", "tags"], f"json completion: {items}")
        s.request("shutdown")
        s.notify("exit")
        check(s.exit_code() == 0, "the json server did not stop with 0")
        checked.append("a JSON server whose schema is a Dark type: refusals where they are, the type's fields")
    finally:
        s.kill()

    return checked


if __name__ == "__main__":
    try:
        done = run(sys.argv[1])
    except Failure as e:
        print(f"FAIL: {e}", file=sys.stderr)
        sys.exit(1)
    print(f"lsp: {len(done)} checks: " + "; ".join(done) + ".")
