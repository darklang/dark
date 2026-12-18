// The browser extension: the package store as the `darkfs:/` folder, and a terminal for `dark`
// commands, both answered by the Dark runtime running in a worker in this tab. Every store
// operation is a CLI command (`ls --json`, `view --raw`, `edit`), so this file only moves text.
const vscode = require("vscode");

// ---- the runtime ----

// VS Code starts a nested worker as a classic script, so ext-worker.js loads the module worker.
function startRuntime(siteBase, onStatus) {
  const worker = new Worker(new URL("ext-worker.js", siteBase).href);
  const pending = new Map();
  let nextId = 0;
  worker.onmessage = ({ data }) => {
    if (data.status !== undefined) return onStatus(data.status);
    if (data.event !== undefined) return vscode.window.showWarningMessage(String(data.detail));
    const p = pending.get(data.id);
    if (!p) return;
    pending.delete(data.id);
    if (data.error !== undefined) p.reject(new Error(data.error)); else p.resolve(data.value);
  };
  const call = (name, ...args) => new Promise((resolve, reject) => {
    const id = nextId++;
    pending.set(id, { resolve, reject });
    worker.postMessage({ id, call: name, args });
  });
  const booted = call("boot", { base: siteBase, fresh: false, back: null });

  // One command at a time: the runtime runs one, and a save must follow the command it keeps.
  let queue = Promise.resolve();
  const run = (argv) => {
    const next = queue.then(async () => {
      await booted;
      const res = await call("RunCommand", argv);
      call("save");
      const i = res.lastIndexOf("\n[exit ");
      return { output: res.slice(0, i).replace(/\x1b\[[0-9;]*[A-Za-z]/g, ""), code: res.slice(i + 7, -1) };
    });
    queue = next.catch(() => {});
    return next;
  };
  return { booted, run, writeFile: (path, text) => booted.then(() => call("writeFile", path, text)) };
}

// ---- the store as files ----

// `darkfs:/Darklang/Stdlib/List/head.fn.dark` is `Darklang.Stdlib.List.head`; a module is a folder.
const itemOf = (uri) => {
  const parts = uri.path.split("/").filter((p) => p !== "");
  const last = parts.pop() || "";
  const m = last.match(/^(.*)\.([a-z]+)\.dark$/);
  return m ? { name: [...parts, m[1]].join("."), kind: m[2] } : null;
};
const moduleOf = (uri) => uri.path.split("/").filter((p) => p !== "").join(".");

class DarkFileSystem {
  constructor(runtime) {
    this.runtime = runtime;
    this.emitter = new vscode.EventEmitter();
    this.onDidChangeFile = this.emitter.event;
    this.mtimes = new Map();
    // New folders and files the store does not have yet: a module exists once an item is saved in it.
    this.drafts = new Set();
  }
  storeChanged() {
    const events = vscode.workspace.textDocuments
      .filter((d) => d.uri.scheme === "darkfs" && !d.isDirty)
      .map((d) => { this.mtimes.set(d.uri.path, Date.now()); return { type: vscode.FileChangeType.Changed, uri: d.uri }; });
    if (events.length > 0) this.emitter.fire(events);
  }
  watch() { return new vscode.Disposable(() => {}); }
  stat(uri) {
    if (itemOf(uri)) return { type: vscode.FileType.File, ctime: 1, mtime: this.mtimes.get(uri.path) || 1, size: 0 };
    if ((uri.path.split("/").pop() || "").includes(".")) throw vscode.FileSystemError.FileNotFound(uri);
    return { type: vscode.FileType.Directory, ctime: 1, mtime: 1, size: 0 };
  }
  async readDirectory(uri) {
    // VS Code probes for `.vscode/`, `.git/` and the like; the store has no such names.
    if (uri.path.split("/").some((p) => p.includes("."))) throw vscode.FileSystemError.FileNotFound(uri);
    const mod = moduleOf(uri);
    const { output, code } = await this.runtime.run(mod ? ["ls", mod, "--json"] : ["ls", "--json"]);
    const json = output.slice(output.indexOf("["), output.lastIndexOf("]") + 1);
    if ((code !== "0" || !json) && !this.drafts.has(uri.path)) throw vscode.FileSystemError.FileNotFound(uri);
    const entries = (code === "0" && json ? JSON.parse(json) : []).map(({ kind, name }) => {
      const short = name.split(".").pop();
      return kind === "module" ? [short, vscode.FileType.Directory] : [`${short}.${kind}.dark`, vscode.FileType.File];
    });
    const prefix = uri.path.replace(/\/$/, "") + "/";
    for (const d of this.drafts) {
      const rest = d.startsWith(prefix) ? d.slice(prefix.length) : "";
      if (rest && !rest.includes("/") && !entries.some(([n]) => n === rest))
        entries.push([rest, itemOf(vscode.Uri.parse("darkfs:" + d)) ? vscode.FileType.File : vscode.FileType.Directory]);
    }
    return entries;
  }
  async readFile(uri) {
    const item = itemOf(uri);
    if (!item) throw vscode.FileSystemError.FileIsADirectory(uri);
    if (this.drafts.has(uri.path)) return new Uint8Array();
    const { output, code } = await this.runtime.run(["view", item.name, "--raw"]);
    if (code !== "0") throw vscode.FileSystemError.FileNotFound(uri);
    return new TextEncoder().encode(output.endsWith("\n") ? output : output + "\n");
  }
  // Saving is `dark edit <name> <file>`, or `dark import <file> <module>` for a new item: the
  // same checks, and what they say when they refuse.
  async writeFile(uri, content, options) {
    const item = itemOf(uri);
    if (!item) throw vscode.FileSystemError.NoPermissions(uri);
    const text = new TextDecoder().decode(content);
    if (!options.overwrite) {
      this.drafts.add(uri.path);
      if (!text.trim()) return this.emitter.fire([{ type: vscode.FileChangeType.Created, uri }]);
    }
    const path = "/tmp/darkfs-save.dark";
    await this.runtime.writeFile(path, text);
    const argv = this.drafts.has(uri.path)
      ? ["import", path, "/" + item.name.split(".").slice(0, -1).join(".")]
      : ["edit", item.name, path];
    const { output, code } = await this.runtime.run(argv);
    if (code !== "0") throw vscode.FileSystemError.NoPermissions(output.trim() || "the store refused it");
    for (const d of [...this.drafts]) if (uri.path === d || uri.path.startsWith(d + "/")) this.drafts.delete(d);
    vscode.window.setStatusBarMessage(output.trim().split("\n")[0], 5000);
    this.mtimes.set(uri.path, Date.now());
    this.emitter.fire([{ type: vscode.FileChangeType.Changed, uri }]);
  }
  createDirectory(uri) {
    this.drafts.add(uri.path);
    this.emitter.fire([{ type: vscode.FileChangeType.Created, uri }]);
  }
  delete(uri) { throw vscode.FileSystemError.NoPermissions(uri); }
  rename(uri) { throw vscode.FileSystemError.NoPermissions(uri); }
}

// ---- a terminal for one-shot `dark` commands ----

function splitArgv(text) {
  const argv = []; let cur = "", quoted = false;
  for (const ch of text) {
    if (ch === '"') { quoted = !quoted; continue; }
    if (!quoted && /\s/.test(ch)) { if (cur) { argv.push(cur); cur = ""; } continue; }
    cur += ch;
  }
  if (cur) argv.push(cur);
  return argv[0] === "dark" ? argv.slice(1) : argv;
}

function openTerminal(runtime, fs) {
  const write = new vscode.EventEmitter();
  const prompt = "\x1b[36mdark>\x1b[0m ";
  let line = "", busy = false;
  const history = []; let back = 0;
  const show = (text) => write.fire("\r\x1b[K" + prompt + text);
  const pty = {
    onDidWrite: write.event,
    open: () => write.fire("Dark runs in this tab. Type a command, as after `dark`: ls, view Darklang.Stdlib.List.map, eval 1 + 2\r\n\r\n" + prompt),
    close: () => {},
    handleInput: async (data) => {
      if (busy) return;
      if (data === "\r") {
        const argv = splitArgv(line);
        write.fire("\r\n");
        if (line.trim()) history.push(line);
        line = ""; back = 0;
        if (argv.length > 0) {
          busy = true;
          try {
            const { output } = await runtime.run(argv);
            write.fire(output.replace(/\r?\n/g, "\r\n") + (output.endsWith("\n") ? "" : "\r\n"));
          } catch (e) { write.fire("failed: " + e.message + "\r\n"); }
          busy = false;
          fs.storeChanged();
        }
        write.fire(prompt);
      } else if (data === "\x7f") {
        if (line) { line = line.slice(0, -1); write.fire("\b \b"); }
      } else if (data === "\x1b[A" || data === "\x1b[B") {
        back = Math.max(0, Math.min(history.length, back + (data === "\x1b[A" ? 1 : -1)));
        line = back ? history[history.length - back] : "";
        show(line);
      } else if (!data.startsWith("\x1b")) {
        line += data; write.fire(data);
      }
    },
  };
  vscode.window.createTerminal({ name: "dark", pty }).show();
}

// ---- activation ----

function activate(context) {
  const siteBase = vscode.Uri.joinPath(context.extensionUri, "..").toString(true) + "/";
  const status = vscode.window.createStatusBarItem(vscode.StatusBarAlignment.Left);
  status.text = "$(loading~spin) Dark: starting";
  status.show();
  const runtime = startRuntime(siteBase, (what) => { status.text = "$(loading~spin) Dark: " + what; });
  const fs = new DarkFileSystem(runtime);
  runtime.booted.then(
    () => {
      // The Explorer may have listed the folder before the runtime was up.
      fs.emitter.fire([{ type: vscode.FileChangeType.Changed, uri: vscode.Uri.parse("darkfs:/") }]);
      status.text = "$(check) Dark (in this tab)"; status.tooltip = "The Dark runtime and store run in this browser tab"; },
    (e) => { status.text = "$(error) Dark failed to start"; status.tooltip = String(e.message); });

  context.subscriptions.push(
    status,
    vscode.workspace.registerFileSystemProvider("darkfs", fs, { isCaseSensitive: true }),
    vscode.commands.registerCommand("darklang.terminal", () => openTerminal(runtime, fs)),
    vscode.commands.registerCommand("darklang.refresh", () => fs.storeChanged()),
    vscode.commands.registerCommand("darklang.newFunction", async () => {
      const name = await vscode.window.showInputBox({ prompt: "The new function's full name", placeHolder: "Owner.Module.name" });
      if (!name || !name.includes(".")) return;
      const parts = name.split(".");
      for (let i = 1; i < parts.length; i++) fs.drafts.add("/" + parts.slice(0, i).join("/"));
      const uri = vscode.Uri.parse(`darkfs:/${parts.join("/")}.fn.dark`);
      fs.drafts.add(uri.path);
      fs.emitter.fire([{ type: vscode.FileChangeType.Created, uri }]);
      await vscode.window.showTextDocument(uri);
    }));

  // vscode.dev opens no custom-scheme folder from its URL, so add the store when it is missing.
  const folders = vscode.workspace.workspaceFolders || [];
  if (!folders.some((f) => f.uri.scheme === "darkfs"))
    vscode.workspace.updateWorkspaceFolders(folders.length, 0, { uri: vscode.Uri.parse("darkfs:/"), name: "Dark store" });
}

module.exports = { activate };
