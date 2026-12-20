import * as vscode from "vscode";
import type { BaseLanguageClient as LanguageClient } from "vscode-languageclient";

// Dark's package tests in VS Code's Test Explorer: owners first, each owner's tests found with
// `dark/tests` when it is opened, run in batches with what `dark test run --json` answers, so
// results come in as they finish and a run can be stopped between batches. A pass is cached by
// the test's hash, which covers what it calls, so a run again only runs what changed.

interface Listed {
  path: string[];
  name: string;
  uri: string;
}

export interface Result {
  name: string;
  status: string;
  messages: string[];
  cached: boolean;
}

// Runs the tests <param names> select and answers what `dark test run --json` does.
export type RunTests = (names: string[], token: vscode.CancellationToken) => Promise<{ tests: Result[] }>;

// `test run` names a test in a group `Module › group › name`, and a table's row `... › (args)`.
const dotted = (name: string) => name.split(" › ").join(".");

export class Tests implements vscode.Disposable {
  readonly controller = vscode.tests.createTestController("darklang", "Darklang");
  // Every item made so far, tests and modules, by id (`Owner.Module` or `Module.group.name`).
  private items = new Map<string, vscode.TestItem>();
  private tests = new Set<string>();

  constructor(
    private client: () => LanguageClient | undefined,
    // the language server's `dark.runTests`, unless a host runs tests elsewhere
    private runTests: RunTests = async (names, token) =>
      (await client()!.sendRequest("workspace/executeCommand", { command: "dark.runTests", arguments: ["--quiet", ...names] }, token)) as { tests: Result[] },
    // tests per batch: results come in a batch at a time
    private batchSize = 250,
  ) {
    this.controller.resolveHandler = async (item) => {
      // a run from a lens may have loaded the owners already; replacing them would orphan
      // what is loaded under them
      if (!item) {
        if (this.controller.items.size === 0) await this.loadOwners();
      } else await this.load(item);
    };
    this.controller.refreshHandler = async () => {
      this.items.clear();
      this.tests.clear();
      await this.loadOwners();
    };
    this.controller.createRunProfile("Run", vscode.TestRunProfileKind.Run, (request, token) => this.run(request, token), true);
  }

  private async loadOwners() {
    const c = this.client();
    if (!c) return;
    const entries: { name: string; kind: string }[] = await c.sendRequest("dark/tree", { path: [] });
    const owners = entries
      .filter((e) => e.kind === "module")
      .map((e) => {
        const owner = this.controller.createTestItem(e.name, e.name);
        owner.canResolveChildren = true;
        this.items.set(e.name, owner);
        return owner;
      });
    this.controller.items.replace(owners);
  }

  // An owner's tests, all at once: one request, then the tree under it.
  private async load(owner: vscode.TestItem) {
    const c = this.client();
    if (!c || !owner.canResolveChildren) return;
    owner.busy = true;
    const listed: Listed[] = await c.sendRequest("dark/tests", { path: [owner.id] });
    const moduleOf = (path: string[]): vscode.TestItem => {
      const id = path.join(".");
      const known = this.items.get(id);
      if (known) return known;
      const m = this.controller.createTestItem(id, path[path.length - 1]);
      this.items.set(id, m);
      moduleOf(path.slice(0, -1)).children.add(m);
      return m;
    };
    for (const t of listed) {
      const item = this.controller.createTestItem(t.name, t.path[t.path.length - 1], vscode.Uri.parse(t.uri));
      item.range = new vscode.Range(0, 0, 0, 0);
      this.items.set(t.name, item);
      this.tests.add(t.name);
      moduleOf(t.path.slice(0, -1)).children.add(item);
    }
    owner.canResolveChildren = false;
    owner.busy = false;
    if (listed.length === 0) owner.description = "no tests";
  }

  private async loaded(id: string): Promise<vscode.TestItem | undefined> {
    if (!this.items.has(id)) {
      if (this.controller.items.size === 0) await this.loadOwners();
      const owner = this.items.get(id.split(".")[0]);
      if (owner) await this.load(owner);
    }
    return this.items.get(id);
  }

  // Run what the names select (tests or modules), from a lens or a command: the same as the
  // Test Explorer's run.
  async runNames(names: string[]) {
    const include = (await Promise.all(names.map((n) => this.loaded(n)))).filter((x): x is vscode.TestItem => !!x);
    if (include.length === 0) return;
    await this.run(new vscode.TestRunRequest(include), new vscode.CancellationTokenSource().token);
  }

  private async run(request: vscode.TestRunRequest, token: vscode.CancellationToken) {
    if (!this.client()) return;
    const roots: vscode.TestItem[] = [];
    if (request.include) roots.push(...request.include);
    else this.controller.items.forEach((i) => roots.push(i));
    for (const r of roots) if (r.canResolveChildren) await this.load(r);

    const leaves: vscode.TestItem[] = [];
    const collect = (item: vscode.TestItem) => {
      if (request.exclude?.includes(item)) return;
      if (this.tests.has(item.id)) leaves.push(item);
      item.children.forEach(collect);
    };
    roots.forEach(collect);
    if (leaves.length === 0) return;

    const run = this.controller.createTestRun(request);
    leaves.forEach((t) => run.enqueued(t));
    let done = 0;
    try {
      for (let at = 0; at < leaves.length; at += this.batchSize) {
        const batch = leaves.slice(at, at + this.batchSize);
        if (token.isCancellationRequested) {
          leaves.slice(at).forEach((t) => run.skipped(t));
          break;
        }
        batch.forEach((t) => run.started(t));
        try {
          const result = await this.runTests(batch.map((t) => t.id), token);
          for (const t of batch) this.report(run, t, result.tests);
        } catch (e) {
          if (token.isCancellationRequested) {
            leaves.slice(at).forEach((t) => run.skipped(t));
            break;
          }
          const message = new vscode.TestMessage(e instanceof Error ? e.message : String(e));
          batch.forEach((t) => run.errored(t, message));
        }
        done += batch.length;
        run.appendOutput(`${done}/${leaves.length}\r\n`);
      }
    } finally {
      run.end();
    }
  }

  private report(run: vscode.TestRun, t: vscode.TestItem, results: Result[]) {
    // A table's rows come back one by one: the test fails when any row did.
    const mine = results.filter((r) => dotted(r.name) === t.id || dotted(r.name).startsWith(t.id + "."));
    if (mine.length === 0) run.skipped(t);
    else if (mine.every((r) => r.status === "passed")) run.passed(t);
    else {
      const messages = mine.filter((r) => r.status !== "passed").flatMap((r) => (r.messages.length ? r.messages : [r.status]));
      const failed = new vscode.TestMessage(messages.join("\n"));
      if (t.uri) failed.location = new vscode.Location(t.uri, new vscode.Position(0, 0));
      if (mine.some((r) => r.status === "error")) run.errored(t, failed);
      else run.failed(t, failed);
    }
  }

  dispose() {
    this.controller.dispose();
  }
}
