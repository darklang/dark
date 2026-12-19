import * as vscode from "vscode";
import type { BaseLanguageClient as LanguageClient } from "vscode-languageclient";

// Package items open as `darkfs:/Owner/Module/name.fn.dark`, and a module as
// `darkfs:/Owner/Module.dark`. The server reads them from the store, so the editor always shows
// what the store has now.
export class DarkFileSystem implements vscode.FileSystemProvider {
  private changed = new vscode.EventEmitter<vscode.FileChangeEvent[]>();
  readonly onDidChangeFile = this.changed.event;
  // New folders and items the store does not have yet: a module exists once an item is saved in it.
  readonly drafts = new Set<string>();

  constructor(private client: () => LanguageClient | undefined) {}

  // The store moved: the folder may list differently, and an open item may read differently.
  // VS Code reloads the ones that have no unsaved edits.
  async storeChanged() {
    const open = vscode.workspace.textDocuments
      .filter((d) => d.uri.scheme === "darkfs")
      .map((d) => ({ type: vscode.FileChangeType.Changed, uri: d.uri }));
    if (open.length > 0) this.changed.fire(open);
    // The Explorer lists a folder again only for what is created or deleted in it, so each folder
    // listed so far is asked again and what came or went is said.
    const events: vscode.FileChangeEvent[] = [];
    for (const [path, before] of [...this.listed]) {
      const folder = vscode.Uri.from({ scheme: "darkfs", path });
      const now = new Set((await this.readDirectory(folder).catch(() => [])).map(([n]) => n));
      const child = (n: string) => vscode.Uri.joinPath(folder, n);
      for (const n of now) if (!before.has(n)) events.push({ type: vscode.FileChangeType.Created, uri: child(n) });
      for (const n of before) if (!now.has(n)) events.push({ type: vscode.FileChangeType.Deleted, uri: child(n) });
    }
    if (events.length > 0) this.changed.fire(events);
  }
  // What each folder held when it was last listed.
  private listed = new Map<string, Set<string>>();

  // A module is a directory, and every item and module a `.dark` document, so the store can be
  // opened as a folder. What its folder does not list does not exist: a rename asks before it
  // moves anything there.
  async stat(uri: vscode.Uri): Promise<vscode.FileStat> {
    const last = uri.path.split("/").pop() ?? "";
    const file: vscode.FileStat = { type: vscode.FileType.File, ctime: 0, mtime: Date.now(), size: 0 };
    const folder: vscode.FileStat = { type: vscode.FileType.Directory, ctime: 0, mtime: 0, size: 0 };
    if (uri.path === "/" || uri.path === "") return folder;
    if (!last.endsWith(".dark") && last.includes(".")) throw vscode.FileSystemError.FileNotFound(uri);
    if (!this.drafts.has(uri.path) && this.client()) {
      const parent = this.parentOf(uri);
      const known = this.listed.get(parent.path) ?? new Set((await this.readDirectory(parent)).map(([n]) => n));
      if (!known.has(last)) throw vscode.FileSystemError.FileNotFound(uri);
    }
    return last.endsWith(".dark") ? file : folder;
  }
  private parentOf(uri: vscode.Uri): vscode.Uri {
    return uri.with({ path: uri.path.split("/").slice(0, -1).join("/") || "/" });
  }
  // Keep a folder's listing in step with what this did to it.
  private remember(uri: vscode.Uri, present: boolean) {
    const names = this.listed.get(this.parentOf(uri).path);
    const name = uri.path.split("/").pop() ?? "";
    if (names) present ? names.add(name) : names.delete(name);
  }

  async readFile(uri: vscode.Uri): Promise<Uint8Array> {
    if (this.drafts.has(uri.path)) return new Uint8Array();
    const c = this.client();
    if (!c) throw vscode.FileSystemError.Unavailable("the Darklang language server is not running");
    const text: string | null = await c.sendRequest("dark/fs/read", { uri: uri.toString(true) });
    if (text === null) throw vscode.FileSystemError.FileNotFound(uri);
    return new TextEncoder().encode(text);
  }

  watch(): vscode.Disposable {
    return new vscode.Disposable(() => {});
  }
  async readDirectory(uri: vscode.Uri): Promise<[string, vscode.FileType][]> {
    const c = this.client();
    if (!c) {
      this.listed.set(uri.path, new Set());
      return [];
    }
    const path = uri.path.split("/").filter((p) => p !== "");
    const entries: { name: string; kind: string; uri: string }[] = await c.sendRequest("dark/tree", { path });
    const found = entries.flatMap(({ name, kind, uri: item }): [string, vscode.FileType][] =>
      kind === "module"
        ? [[name, vscode.FileType.Directory], [`${name}.dark`, vscode.FileType.File]]
        : [[item.split("/").pop() ?? name, vscode.FileType.File]],
    );
    const prefix = uri.path.replace(/\/$/, "") + "/";
    for (const d of this.drafts) {
      const rest = d.startsWith(prefix) ? d.slice(prefix.length) : "";
      if (rest && !rest.includes("/") && !found.some(([n]) => n === rest))
        found.push([rest, rest.endsWith(".dark") ? vscode.FileType.File : vscode.FileType.Directory]);
    }
    this.listed.set(uri.path, new Set(found.map(([n]) => n)));
    return found;
  }
  createDirectory(uri: vscode.Uri): void {
    this.drafts.add(uri.path);
    this.changed.fire([{ type: vscode.FileChangeType.Created, uri }]);
  }
  // A new, empty item: shown until its first save puts it in the store.
  draft(uri: vscode.Uri) {
    const parts = uri.path.split("/").filter((p) => p !== "");
    for (let i = 1; i < parts.length; i++) this.drafts.add("/" + parts.slice(0, i).join("/"));
    this.drafts.add(uri.path);
    this.changed.fire([{ type: vscode.FileChangeType.Created, uri }]);
  }
  // Saving applies the document to the store, as `dark edit` does: the same checks, and what
  // they say when they refuse it.
  async writeFile(uri: vscode.Uri, content: Uint8Array, options: { overwrite: boolean }): Promise<void> {
    const c = this.client();
    if (!c) throw vscode.FileSystemError.Unavailable("the Darklang language server is not running");
    const text = new TextDecoder().decode(content);
    if (!options.overwrite && !text.trim()) return this.draft(uri);
    const result: { saved: boolean; message: string } = await c.sendRequest("dark/fs/write", { uri: uri.toString(true), text });
    if (!result.saved) throw vscode.FileSystemError.NoPermissions(result.message || "the store refused it");
    for (const d of [...this.drafts]) if (uri.path === d || uri.path.startsWith(d + "/")) this.drafts.delete(d);
    vscode.window.setStatusBarMessage(result.message.split("\n")[0], 5000);
    this.remember(uri, true);
    this.changed.fire([{ type: vscode.FileChangeType.Changed, uri }]);
  }
  // Deleting is `dark delete`, a folder's the whole module: refused while something still uses it.
  async delete(uri: vscode.Uri): Promise<void> {
    if (this.drafts.has(uri.path)) {
      for (const d of [...this.drafts]) if (d === uri.path || d.startsWith(uri.path + "/")) this.drafts.delete(d);
      return this.changed.fire([{ type: vscode.FileChangeType.Deleted, uri }]);
    }
    const folder = (await this.stat(uri)).type === vscode.FileType.Directory;
    const target = folder ? uri.with({ path: uri.path + ".dark" }) : uri;
    await this.ask("dark/fs/delete", { uri: target.toString(true), folder });
    this.remember(uri, false);
    if (folder) this.remember(target, false);
    this.changed.fire([{ type: vscode.FileChangeType.Deleted, uri }]);
  }
  // Renaming is `dark rename`: another name, or another module too; callers follow.
  async rename(from: vscode.Uri, to: vscode.Uri): Promise<void> {
    await this.ask("dark/fs/rename", { uri: from.toString(true), newUri: to.toString(true) });
    this.remember(from, false);
    this.remember(to, true);
    this.changed.fire([
      { type: vscode.FileChangeType.Deleted, uri: from },
      { type: vscode.FileChangeType.Created, uri: to },
    ]);
  }
  private async ask(method: string, params: object) {
    const c = this.client();
    if (!c) throw vscode.FileSystemError.Unavailable("the Darklang language server is not running");
    const result: { saved: boolean; message: string } = await c.sendRequest(method, params);
    if (!result.saved) throw vscode.FileSystemError.NoPermissions(result.message || "the store refused it");
    vscode.window.setStatusBarMessage(result.message.split("\n")[0], 5000);
  }
}

// One recorded run of a function: the function with the value each call gave in that run beside
// it. Read-only, and not analysed.
export class TraceDocuments implements vscode.TextDocumentContentProvider {
  constructor(private client: () => LanguageClient | undefined) {}

  // `darktrace:/Owner/Module/name.run-1a2b3c4d.dark?run=<id>`, as the server's views write it.
  static uri(fnUri: string, runId: string): vscode.Uri {
    const fn = vscode.Uri.parse(fnUri);
    const path = fn.path.replace(/\.[a-z]+\.dark$/, `.run-${runId.slice(0, 8)}.dark`);
    return vscode.Uri.from({ scheme: "darktrace", path, query: `run=${runId}` });
  }

  async provideTextDocumentContent(uri: vscode.Uri): Promise<string> {
    const c = this.client();
    if (!c) return "";
    const run = new URLSearchParams(uri.query).get("run");
    const fn = `darkfs:${uri.path.replace(/\.run-[0-9a-f]+\.dark$/, ".fn.dark")}`;
    const text: string | null = await c.sendRequest("dark/fs/read", { uri: `${fn}?trace=${run}` });
    return text ?? "// this run is gone";
  }
}

// What a read-only `dark` command prints, as a document: `darkview:/help/secrets` is
// `dark help secrets`. The server decides which commands may show.
export class ViewDocuments implements vscode.TextDocumentContentProvider {
  private changed = new vscode.EventEmitter<vscode.Uri>();
  readonly onDidChange = this.changed.event;

  constructor(private client: () => LanguageClient | undefined) {}

  static uri(line: string): vscode.Uri {
    const words = line.trim().replace(/^dark\s+/, "").split(/\s+/).filter((w) => w !== "");
    return vscode.Uri.from({ scheme: "darkview", path: "/" + words.map(encodeURIComponent).join("/") });
  }

  storeChanged() {
    for (const d of vscode.workspace.textDocuments) if (d.uri.scheme === "darkview") this.changed.fire(d.uri);
  }

  async provideTextDocumentContent(uri: vscode.Uri): Promise<string> {
    const c = this.client();
    if (!c) return "";
    const text: string | null = await c.sendRequest("dark/fs/read", { uri: uri.toString(true) });
    return text ?? `// \`dark ${uri.path.split("/").filter((w) => w).map(decodeURIComponent).join(" ")}\` is not a command this view shows`;
  }
}

// Show a read-only command's output as a document beside the editor.
export async function showView(views: ViewDocuments) {
  const line = await vscode.window.showInputBox({
    prompt: "A dark command that only reads",
    placeHolder: "help secrets · status · diff Darklang.Stdlib.List.head · docs",
  });
  if (!line?.trim()) return;
  const doc = await vscode.workspace.openTextDocument(ViewDocuments.uri(line));
  await vscode.window.showTextDocument(doc, { preview: true, viewColumn: vscode.ViewColumn.Beside });
}

interface Run {
  id: string;
  entry: string;
  created: string;
  inFunction: string;
  totalMs: number;
}

// Pick one of a function's recorded runs and open it beside the function.
export async function showTraces(client: () => LanguageClient | undefined, fnUri: string) {
  const c = client();
  if (!c) return;
  const runs: Run[] = await c.sendRequest("dark/traces", { uri: fnUri });
  if (runs.length === 0) {
    vscode.window.showInformationMessage("Nothing recorded has run this function yet.");
    return;
  }
  const picked = await vscode.window.showQuickPick(
    runs.map((r) => ({
      label: r.inFunction ? `${r.inFunction} in this function` : r.id.slice(0, 8),
      description: r.entry,
      detail: `${r.created} · ${r.totalMs} ms in all · ${r.id.slice(0, 8)}`,
      run: r,
    })),
    { placeHolder: "Open a run: the function with the value each call gave" },
  );
  if (!picked) return;
  const doc = await vscode.workspace.openTextDocument(TraceDocuments.uri(fnUri, picked.run.id));
  await vscode.languages.setTextDocumentLanguage(doc, "darklang");
  await vscode.window.showTextDocument(doc, { preview: true, viewColumn: vscode.ViewColumn.Beside });
}
