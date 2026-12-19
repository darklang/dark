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
  storeChanged() {
    const open = vscode.workspace.textDocuments
      .filter((d) => d.uri.scheme === "darkfs")
      .map((d) => ({ type: vscode.FileChangeType.Changed, uri: d.uri }));
    if (open.length > 0) this.changed.fire(open);
    // A change event does not make the Explorer list a folder again, and new items need it to.
    vscode.commands.executeCommand("workbench.files.action.refreshFilesExplorer");
  }

  // A module is a directory, and every item and module a `.dark` document, so the store can be
  // opened as a folder.
  stat(uri: vscode.Uri): vscode.FileStat {
    const last = uri.path.split("/").pop() ?? "";
    if (last.endsWith(".dark")) return { type: vscode.FileType.File, ctime: 0, mtime: Date.now(), size: 0 };
    if (last.includes(".")) throw vscode.FileSystemError.FileNotFound(uri);
    return { type: vscode.FileType.Directory, ctime: 0, mtime: 0, size: 0 };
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
    if (!c) return [];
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
    this.changed.fire([{ type: vscode.FileChangeType.Changed, uri }]);
  }
  delete(uri: vscode.Uri): void {
    throw vscode.FileSystemError.NoPermissions(uri);
  }
  rename(uri: vscode.Uri): void {
    throw vscode.FileSystemError.NoPermissions(uri);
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
