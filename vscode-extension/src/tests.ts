import * as vscode from "vscode";
import { LanguageClient } from "vscode-languageclient/node";

// Dark's package tests in VS Code's Test Explorer: found with `dark/tests`, run with the
// `dark.runTests` command, which answers what `dark test run --json` does.

interface Listed {
  path: string[];
  name: string;
  uri: string;
}

interface Result {
  name: string;
  status: string;
  messages: string[];
  cached: boolean;
}

// `test run` names a test in a group `Module › group › name`, and a table's row `... › (args)`.
const dotted = (name: string) => name.split(" › ").join(".");

export class Tests implements vscode.Disposable {
  readonly controller = vscode.tests.createTestController("darklang", "Darklang");
  // Each test by the filter that runs it (`Module.group.name`).
  private byName = new Map<string, vscode.TestItem>();

  constructor(private client: () => LanguageClient | undefined) {
    this.controller.resolveHandler = async (item) => {
      if (!item) await this.load();
    };
    this.controller.refreshHandler = () => this.load();
    this.controller.createRunProfile("Run", vscode.TestRunProfileKind.Run, (request, token) => this.run(request, token), true);
  }

  async load() {
    const c = this.client();
    if (!c) return;
    const listed: Listed[] = await c.sendRequest("dark/tests", { path: [] });
    const top: vscode.TestItem[] = [];
    const modules = new Map<string, vscode.TestItem>();
    this.byName.clear();
    const moduleOf = (path: string[]): vscode.TestItem | undefined => {
      if (path.length === 0) return undefined;
      const id = path.join(".");
      let m = modules.get(id);
      if (!m) {
        m = this.controller.createTestItem(id, path[path.length - 1]);
        modules.set(id, m);
        const parent = moduleOf(path.slice(0, -1));
        if (parent) parent.children.add(m);
        else top.push(m);
      }
      return m;
    };
    for (const t of listed) {
      const item = this.controller.createTestItem(t.name, t.path[t.path.length - 1], vscode.Uri.parse(t.uri));
      item.range = new vscode.Range(0, 0, 0, 0);
      this.byName.set(t.name, item);
      moduleOf(t.path.slice(0, -1))?.children.add(item);
    }
    this.controller.items.replace(top);
  }

  // Run what the names select, from a lens or a command: the same as the Test Explorer's run.
  async runNames(names: string[]) {
    if (this.byName.size === 0) await this.load();
    const include = names.map((n) => this.byName.get(n)).filter((x): x is vscode.TestItem => !!x);
    if (include.length === 0) return;
    await this.run(new vscode.TestRunRequest(include), new vscode.CancellationTokenSource().token);
  }

  private async run(request: vscode.TestRunRequest, token: vscode.CancellationToken) {
    const c = this.client();
    if (!c) return;
    const leaves: vscode.TestItem[] = [];
    const collect = (item: vscode.TestItem) => {
      if (request.exclude?.includes(item)) return;
      if (this.byName.get(item.id) === item) leaves.push(item);
      item.children.forEach(collect);
    };
    if (request.include) request.include.forEach(collect);
    else this.controller.items.forEach(collect);
    if (leaves.length === 0) return;

    const run = this.controller.createTestRun(request);
    leaves.forEach((t) => run.started(t));
    try {
      const filters = request.include ? request.include.map((i) => i.id) : [];
      const result: { tests: Result[] } = await c.sendRequest(
        "workspace/executeCommand",
        { command: "dark.runTests", arguments: filters },
        token,
      );
      for (const t of leaves) {
        // A table's rows come back one by one: the test fails when any row did.
        const mine = result.tests.filter((r) => dotted(r.name) === t.id || dotted(r.name).startsWith(t.id + "."));
        if (mine.length === 0) run.skipped(t);
        else if (mine.every((r) => r.status === "passed")) run.passed(t);
        else {
          const messages = mine.filter((r) => r.status !== "passed").flatMap((r) => r.messages.length ? r.messages : [r.status]);
          const failed = new vscode.TestMessage(messages.join("\n"));
          if (t.uri) failed.location = new vscode.Location(t.uri, new vscode.Position(0, 0));
          if (mine.some((r) => r.status === "error")) run.errored(t, failed);
          else run.failed(t, failed);
        }
      }
    } catch (e) {
      const message = new vscode.TestMessage(e instanceof Error ? e.message : String(e));
      leaves.forEach((t) => run.errored(t, message));
    } finally {
      run.end();
    }
  }

  dispose() {
    this.controller.dispose();
  }
}
