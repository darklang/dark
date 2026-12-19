// The extension in a browser tab (VS Code for the Web). The Dark runtime runs in a worker in the
// tab, and the language server in it, one message at a time; above that transport this is the
// desktop extension: the same store folder, run documents, views, tests and commands. The
// terminal takes `dark` commands, one at a time, instead of a shell.
import * as vscode from "vscode";
import { LanguageClient } from "vscode-languageclient/browser";
import { nameOf, openItem, terminalLinks, testsOfActive, updateRunnable } from "./commands";
import { DarkFileSystem, showTraces, showView, TraceDocuments, ViewDocuments } from "./fs";
import { Changes, pickBranch } from "./scm";
import { Result, Tests } from "./tests";
import { PackagesTree } from "./tree";
import { DarkTree, perform } from "./ui";

type Call = (name: string, ...args: unknown[]) => Promise<unknown>;

interface Runtime {
  booted: Promise<unknown>;
  run(argv: string[]): Promise<{ output: string; code: string }>;
  lsp(body: string): Promise<string>;
  save(): Promise<unknown>;
  // A copy of the store's files, for a test worker; how many times the store was written to.
  exportStore(): Promise<Record<string, Uint8Array>>;
  generation(): number;
  wrote(): void;
  keepTestResults(json: string): Promise<unknown>;
}

// ---- the runtime ----

// VS Code starts a nested worker as a classic script, so ext-worker.js loads the module worker.
// A runtime worker, as `call(name, ...args)`.
function startWorker(siteBase: string, onStatus: (s: string) => void) {
  const worker = new Worker(new URL("ext-worker.js", siteBase).href);
  const pending = new Map<number, { resolve: (v: unknown) => void; reject: (e: Error) => void }>();
  let nextId = 0;
  worker.onmessage = ({ data }) => {
    if (data.status !== undefined) return onStatus(data.status);
    if (data.event !== undefined) return void vscode.window.showWarningMessage(String(data.detail));
    const p = pending.get(data.id);
    if (!p) return;
    pending.delete(data.id);
    if (data.error !== undefined) p.reject(new Error(data.error));
    else p.resolve(data.value);
  };
  const call: Call = (name, ...args) =>
    new Promise((resolve, reject) => {
      const id = nextId++;
      pending.set(id, { resolve, reject });
      worker.postMessage({ id, call: name, args });
    });
  return { worker, call };
}

function startRuntime(siteBase: string, onStatus: (s: string) => void): Runtime {
  const { call } = startWorker(siteBase, onStatus);
  const booted = call("boot", { base: siteBase, fresh: false, back: null });

  // One thing at a time: the runtime runs one, a save must follow the command it keeps, and a
  // command's output must not mix with the language server's.
  let queue: Promise<unknown> = Promise.resolve();
  const inTurn = <T>(f: () => Promise<T>): Promise<T> => {
    const next = queue.then(async () => {
      await booted;
      return f();
    });
    queue = next.catch(() => {});
    return next;
  };
  const run = (argv: string[]) =>
    inTurn(async () => {
      const res = (await call("RunCommand", argv)) as string;
      call("save");
      const i = res.lastIndexOf("\n[exit ");
      return { output: res.slice(0, i).replace(/\x1b\[[0-9;]*[A-Za-z]/g, ""), code: res.slice(i + 7, -1) };
    });
  const lsp = (body: string) => inTurn(async () => (await call("LspStep", body)) as string);
  let writes = 0;
  return {
    booted,
    run: (argv) => {
      writes++;
      return run(argv);
    },
    lsp,
    save: () => call("save"),
    exportStore: () => inTurn(async () => (await call("exportStore")) as Record<string, Uint8Array>),
    generation: () => writes,
    wrote: () => void writes++,
    keepTestResults: (json) => inTurn(() => call("KeepTestResults", json)),
  };
}

// ---- tests, in a worker of their own ----

// Tests run in a second runtime worker against a copy of the store, so the language server's
// worker never waits on them. A stop ends the worker; the next run starts another. What it finds
// is kept in the tab's store, so the next run reuses each pass whose test has not changed.
function testWorker(siteBase: string, runtime: Runtime) {
  let current: { call: Call; worker: Worker; copied: number } | undefined;
  const ready = async () => {
    const generation = runtime.generation();
    if (!current) {
      const files = await runtime.exportStore();
      const { worker, call } = startWorker(siteBase, () => {});
      await call("bootCopy", { base: siteBase, files });
      current = { worker, call, copied: generation };
    } else if (current.copied !== generation) {
      await current.call("putFiles", await runtime.exportStore());
      current.copied = generation;
    }
    return current;
  };
  return async (names: string[], token: vscode.CancellationToken): Promise<{ tests: Result[] }> => {
    const w = await ready();
    const stop = token.onCancellationRequested(() => {
      w.worker.terminate();
      if (current === w) current = undefined;
    });
    try {
      const out = (await Promise.race([
        w.call("RunCommand", ["test", "run", "--json", ...names]),
        new Promise((_, reject) => token.onCancellationRequested(() => reject(new Error("stopped")))),
      ])) as string;
      await runtime.keepTestResults((await w.call("TestResults")) as string);
      return JSON.parse(out.slice(out.indexOf("{"), out.lastIndexOf("}") + 1));
    } catch (e) {
      console.warn(`[dark] tests: a batch failed: ${e}`);
      throw e;
    } finally {
      stop.dispose();
    }
  };
}

// ---- the language server, one message at a time ----

// The framed messages the server printed, as objects. `Content-Length` counts bytes.
function frames(out: string): unknown[] {
  const bytes = new TextEncoder().encode(out);
  const found: unknown[] = [];
  let at = 0;
  while (at < bytes.length) {
    const head = new TextDecoder().decode(bytes.subarray(at, Math.min(bytes.length, at + 64)));
    const m = head.match(/^Content-Length: (\d+)\r\n\r\n/);
    if (!m) break;
    const start = at + new TextEncoder().encode(m[0]).length;
    const end = start + Number(m[1]);
    found.push(JSON.parse(new TextDecoder().decode(bytes.subarray(start, end))));
    at = end;
  }
  return found;
}

function startClient(runtime: Runtime, terminal: Terminal, tests: Tests, onStoreChanged: () => void, onUiChanged: () => void): LanguageClient {
  const channel = new MessageChannel();
  channel.port2.onmessage = async ({ data }) => {
    try {
      const out = await runtime.lsp(JSON.stringify(data));
      for (const message of frames(out)) channel.port2.postMessage(message);
      // the store is kept in the tab's own storage after anything that may have written to it
      if (["dark/fs/write", "dark/fs/delete", "dark/fs/rename", "workspace/executeCommand"].includes(data.method)) {
        runtime.wrote();
        await runtime.save();
        onStoreChanged();
      }
    } catch (e) {
      console.warn("[dark] the language server failed: " + e);
      // a request the server could not answer still gets an answer, or the editor waits forever
      if (data.id !== undefined && data.method !== undefined)
        channel.port2.postMessage({ jsonrpc: "2.0", id: data.id, error: { code: -32603, message: `the language server failed: ${e}` } });
    }
  };
  const client = new LanguageClient(
    "darklang",
    "Darklang",
    {
      documentSelector: [{ scheme: "darkfs", language: "darklang" }, { language: "darklang" }],
      middleware: {
        // As on the desktop: what needs a person is typed into the terminal, never run.
        executeCommand: async (command, args, next) => {
          if (command === "dark.approve") return terminal.type(`permissions approve --for ${args[0]} ${args[1]}`, false);
          if (command === "dark.setSecret") return terminal.type(`secrets set ${args[0]}`, false);
          if (command === "dark.runTests") return tests.runNames(args as string[]);
          return next(command, args);
        },
      },
    },
    channel.port1 as unknown as Worker,
  );
  client.onNotification("dark/storeChanged", onStoreChanged);
  client.onNotification("dark/ui/changed", onUiChanged);
  return client;
}

// ---- a terminal for one-shot `dark` commands ----

function splitArgv(text: string): string[] {
  const argv: string[] = [];
  let cur = "",
    quoted = false;
  for (const ch of text) {
    if (ch === '"' || ch === "'") {
      quoted = !quoted;
      continue;
    }
    if (!quoted && /\s/.test(ch)) {
      if (cur) {
        argv.push(cur);
        cur = "";
      }
      continue;
    }
    cur += ch;
  }
  if (cur) argv.push(cur);
  return argv[0] === "dark" ? argv.slice(1) : argv;
}

interface Terminal {
  // Put a command on the prompt; run it too when <enter>.
  type(line: string, enter: boolean): void;
  // Open it, with the keyboard in it.
  focus(): void;
}

function terminal(runtime: Runtime, onStoreChanged: () => void): Terminal {
  const write = new vscode.EventEmitter<string>();
  const prompt = "\x1b[36mdark>\x1b[0m ";
  let line = "",
    busy = false,
    back = 0,
    open: vscode.Terminal | undefined,
    ready: Promise<void> | undefined;
  const history: string[] = [];
  const show = (text: string) => write.fire("\r\x1b[K" + prompt + text);
  const enter = async () => {
    const argv = splitArgv(line);
    write.fire("\r\n");
    if (line.trim()) history.push(line);
    line = "";
    back = 0;
    if (argv.length > 0) {
      busy = true;
      try {
        const { output } = await runtime.run(argv);
        write.fire(output.replace(/\r?\n/g, "\r\n") + (output.endsWith("\n") ? "" : "\r\n"));
      } catch (e) {
        write.fire("failed: " + (e instanceof Error ? e.message : String(e)) + "\r\n");
      }
      busy = false;
      onStoreChanged();
    }
    write.fire(prompt);
  };
  const reveal = (focus = false) => {
    if (open && vscode.window.terminals.includes(open)) {
      open.show(!focus);
      return ready!;
    }
    let opened: () => void = () => {};
    ready = new Promise((r) => (opened = r));
    const pty: vscode.Pseudoterminal = {
      onDidWrite: write.event,
      open: () => {
        write.fire("Dark runs in this tab. Type a command, as after `dark`: ls, view Darklang.Stdlib.List.map, eval 1 + 2\r\n\r\n" + prompt);
        opened();
      },
      close: () => {
        open = undefined;
      },
      handleInput: async (data) => {
        if (busy) return;
        if (data === "\r") await enter();
        else if (data === "\x7f") {
          if (line) {
            line = line.slice(0, -1);
            write.fire("\b \b");
          }
        } else if (data === "\x1b[A" || data === "\x1b[B") {
          back = Math.max(0, Math.min(history.length, back + (data === "\x1b[A" ? 1 : -1)));
          line = back ? history[history.length - back] : "";
          show(line);
        } else if (!data.startsWith("\x1b")) {
          line += data;
          write.fire(data);
        }
      },
    };
    open = vscode.window.createTerminal({ name: "Darklang", pty });
    open.show(!focus);
    return ready;
  };
  return {
    focus: () => void reveal(true),
    type: async (text, run) => {
      await reveal();
      if (busy) return;
      line = text.replace(/^dark /, "");
      show(line);
      if (run) await enter();
    },
  };
}

// ---- activation ----

export function activate(context: vscode.ExtensionContext) {
  const siteBase = vscode.Uri.joinPath(context.extensionUri, "..").toString(true) + "/";
  const status = vscode.window.createStatusBarItem(vscode.StatusBarAlignment.Left);
  status.text = "$(loading~spin) Dark: starting";
  status.show();
  const runtime = startRuntime(siteBase, (what) => {
    status.text = "$(loading~spin) Dark: " + what;
  });
  let client: LanguageClient | undefined = undefined;
  const fs = new DarkFileSystem(() => client);
  const viewDocs = new ViewDocuments(() => client);
  const tree = new PackagesTree(() => client);
  const changes = new Changes(() => client);
  // the tab runs tests one after another, so smaller batches show progress sooner
  const tests = new Tests(() => client, testWorker(siteBase, runtime), 20);
  const views = new Map(
    [
      ["darklangReview", "review"],
      ["darklangSecrets", "secrets"],
      ["darklangTraces", "runs"],
    ].map(([id, view]) => [id, new DarkTree(view, () => client)]),
  );
  const onUiChanged = () => views.forEach((v) => v.refresh());
  const onStoreChanged = () => {
    fs.storeChanged();
    tests.controller.invalidateTestResults();
    viewDocs.storeChanged();
    tree.refresh();
    changes.refresh();
    onUiChanged();
  };
  const term = terminal(runtime, onStoreChanged);
  const run = (argv: string[]) => term.type(argv.map((a) => (/\s/.test(a) ? `"${a}"` : a)).join(" "), true);
  const setContext = (key: string, value: boolean) => vscode.commands.executeCommand("setContext", key, value);
  setContext("darklang.serverRunning", true);

  // Its messages wait for the runtime, so the folder and views can ask from the start.
  client = startClient(runtime, term, tests, onStoreChanged, onUiChanged);
  Promise.all([runtime.booted, client.start()]).then(
    () => {
      setContext("darklang.serverReady", true);
      onStoreChanged();
      updateRunnable(() => client, vscode.window.activeTextEditor);
      status.text = "$(check) Dark (in this tab)";
      status.tooltip = "The Dark runtime, its store and its language server run in this browser tab";
    },
    (e) => {
      setContext("darklang.serverRunning", false);
      status.text = "$(error) Dark failed to start";
      status.tooltip = String(e instanceof Error ? e.message : e);
    },
  );

  const unavailable = (what: string) => () => vscode.window.showInformationMessage(`${what} is in the desktop editor; in the browser, use the Darklang terminal.`);
  context.subscriptions.push(
    status,
    { dispose: () => void client?.stop() },
    vscode.workspace.registerFileSystemProvider("darkfs", fs, { isCaseSensitive: true }),
    vscode.workspace.registerTextDocumentContentProvider("darktrace", new TraceDocuments(() => client)),
    vscode.workspace.registerTextDocumentContentProvider("darkview", viewDocs),
    vscode.commands.registerCommand("darklang.showView", () => showView(viewDocs)),
    vscode.window.createTreeView("darklangPackages", { treeDataProvider: tree, showCollapseAll: true }),
    vscode.window.createTreeView("darklangChanges", { treeDataProvider: changes }),
    ...[...views].map(([id, v]) => vscode.window.createTreeView(id, { treeDataProvider: v })),
    vscode.commands.registerCommand("darklang.ui.do", (action) => perform(action, () => client, (line, enter) => term.type(line, enter))),
    vscode.commands.registerCommand("darklang.review.refresh", () => views.get("darklangReview")?.refresh()),
    vscode.commands.registerCommand("darklang.secrets.refresh", () => views.get("darklangSecrets")?.refresh()),
    vscode.commands.registerCommand("darklang.traces.refresh", () => views.get("darklangTraces")?.refresh()),
    vscode.commands.registerCommand("darklang.secrets.set", (s: { id: string }) => term.type(`secrets set ${s.id}`, false)),
    vscode.commands.registerCommand("darklang.approve", (name: string, rules: string) => term.type(`permissions approve --for ${name} ${rules}`, false)),
    vscode.commands.registerCommand("darklang.scm.refresh", () => changes.refresh()),
    vscode.commands.registerCommand("darklang.scm.actions", () => term.type("status", true)),
    vscode.commands.registerCommand("darklang.branch.switch", async () => {
      const b = await pickBranch(client);
      if (b) run(["switch", b]);
    }),
    vscode.commands.registerCommand("darklang.scm.commit", async () => {
      const message = await vscode.window.showInputBox({ prompt: "What the commit does" });
      if (message) run(["commit", message]);
    }),
    vscode.commands.registerCommand("darklang.packages.refresh", () => tree.refresh()),
    vscode.commands.registerCommand("darklang.packages.openModule", (node: { entry: { uri: string } }) =>
      vscode.window.showTextDocument(vscode.Uri.parse(node.entry.uri)),
    ),
    vscode.commands.registerCommand("darklang.openItem", () => openItem(() => client)),
    vscode.commands.registerCommand("darklang.openStore", () => addStoreFolder()),
    vscode.commands.registerCommand("darklang.run", (name: string) => run(["eval", `${name}()`])),
    vscode.commands.registerCommand("darklang.runHere", () => {
      const uri = vscode.window.activeTextEditor?.document.uri;
      if (uri?.scheme === "darkfs") run(["eval", `${nameOf(uri)}()`]);
    }),
    tests,
    vscode.commands.registerCommand("darklang.runTests", (...names: string[]) => tests.runNames(names)),
    vscode.commands.registerCommand("darklang.runTestsHere", async () => {
      const names = await testsOfActive(() => client);
      if (names.length === 0) vscode.window.showInformationMessage("No test uses this function yet.");
      else tests.runNames(names);
    }),
    vscode.commands.registerCommand("darklang.runModuleTests", (node?: { path: string[] }) => {
      if (node) tests.runNames([node.path.join(".")]);
    }),
    vscode.commands.registerCommand("darklang.copyName", async (node?: { path: string[] }) => {
      const uri = vscode.window.activeTextEditor?.document.uri;
      const name = node?.path ? node.path.join(".") : uri?.scheme === "darkfs" ? nameOf(uri) : undefined;
      if (name) {
        await vscode.env.clipboard.writeText(name);
        vscode.window.setStatusBarMessage(`Copied ${name}`, 3000);
      }
    }),
    vscode.commands.registerCommand("darklang.showTraces", (fnUri?: string) => {
      const uri = fnUri ?? vscode.window.activeTextEditor?.document.uri.toString(true);
      if (uri) return showTraces(() => client, uri);
    }),
    vscode.commands.registerCommand("darklang.openTerminal", () => term.focus()),
    vscode.commands.registerCommand("darklang.newFunction", async () => {
      const name = await vscode.window.showInputBox({ prompt: "The new function's full name", placeHolder: "Owner.Module.name" });
      if (!name || !name.includes(".")) return;
      const uri = vscode.Uri.parse(`darkfs:/${name.split(".").join("/")}.fn.dark`);
      fs.draft(uri);
      await vscode.window.showTextDocument(uri);
    }),
    vscode.commands.registerCommand("darklang.showServerLog", () => client?.outputChannel.show(true)),
    vscode.commands.registerCommand("darklang.restartServer", unavailable("Restarting the server")),
    vscode.window.registerTerminalLinkProvider(terminalLinks(() => client)),
    vscode.window.onDidChangeActiveTextEditor((e) => updateRunnable(() => client, e)),
  );

  addStoreFolder();
}

// vscode.dev opens no custom-scheme folder from its URL, so add the store when it is missing.
function addStoreFolder() {
  const folders = vscode.workspace.workspaceFolders || [];
  if (!folders.some((f) => f.uri.scheme === "darkfs"))
    vscode.workspace.updateWorkspaceFolders(folders.length, 0, { uri: vscode.Uri.parse("darkfs:/"), name: "Dark store" });
}
