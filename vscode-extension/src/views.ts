import * as vscode from "vscode";
import { LanguageClient } from "vscode-languageclient/node";
import { TraceDocuments } from "./fs";

type Client = () => LanguageClient | undefined;

// A tree that asks the server once per refresh and shows what it said.
abstract class ServerView<T> implements vscode.TreeDataProvider<T> {
  private changed = new vscode.EventEmitter<undefined>();
  readonly onDidChangeTreeData = this.changed.event;
  protected rows: T[] = [];
  protected failure: string | undefined;

  constructor(protected client: Client) {}

  protected abstract load(c: LanguageClient): Promise<T[]>;
  abstract getTreeItem(row: T): vscode.TreeItem;

  async refresh() {
    const c = this.client();
    if (!c) return;
    try {
      this.rows = await this.load(c);
      this.failure = undefined;
    } catch (e) {
      this.failure = e instanceof Error ? e.message : String(e);
    }
    this.changed.fire(undefined);
  }

  getChildren(row?: T): T[] {
    return row ? this.childrenOf(row) : this.rows;
  }

  protected childrenOf(_row: T): T[] {
    return [];
  }
}

const open = (uri: string) => ({ command: "vscode.open", title: "Open", arguments: [vscode.Uri.parse(uri)] });

// An item's store document: `Owner.Module.name` of kind `fn` is `darkfs:/Owner/Module/name.fn.dark`.
export const itemUri = (name: string, kind: string) => `darkfs:/${name.split(".").join("/")}.${kind}.dark`;

// --- Review: `dark review` for the draft, item by item ---

interface ReviewItem {
  name: string;
  kind: string;
  change: string;
  risk: string;
  reasons: string[];
  typeCheck: string;
  newEffects: string[];
  tests: { name: string; status: string }[];
  testNames: string[];
}

interface Reach {
  effect: string;
  items: string[];
  grant: string;
}

type ReviewRow =
  | { kind: "item"; item: ReviewItem }
  | { kind: "line"; text: string; icon: string; detail?: string; command?: vscode.Command };

const riskIcon: Record<string, vscode.ThemeIcon> = {
  high: new vscode.ThemeIcon("error", new vscode.ThemeColor("errorForeground")),
  medium: new vscode.ThemeIcon("warning", new vscode.ThemeColor("editorWarning.foreground")),
  low: new vscode.ThemeIcon("pass", new vscode.ThemeColor("testing.iconPassed")),
};

export class ReviewView extends ServerView<ReviewRow> {
  protected async load(c: LanguageClient): Promise<ReviewRow[]> {
    const r: { items: ReviewItem[]; reach: Reach[]; conflicts: string[]; typeCheck: string } =
      await c.sendRequest("dark/review", {});
    const missing = r.reach.filter((x) => x.grant === "missing");
    const head: ReviewRow[] = [];
    if (r.items.length === 0) head.push({ kind: "line", text: "Nothing in your draft", icon: "check" });
    for (const m of missing) {
      head.push({
        kind: "line",
        text: `needs ${m.effect}`,
        icon: "shield",
        detail: m.items.join(", "),
        command: { command: "darklang.approve", title: "Approve in a terminal", arguments: [m.items[0], m.effect] },
      });
    }
    for (const name of r.conflicts) head.push({ kind: "line", text: name, icon: "git-merge", detail: "a merge would pick one" });
    return [...head, ...r.items.map((item): ReviewRow => ({ kind: "item", item }))];
  }

  getTreeItem(row: ReviewRow): vscode.TreeItem {
    if (row.kind === "line") {
      const t = new vscode.TreeItem(row.text);
      t.iconPath = new vscode.ThemeIcon(row.icon);
      t.description = row.detail;
      t.command = row.command;
      return t;
    }
    const { item } = row;
    const t = new vscode.TreeItem(item.name, vscode.TreeItemCollapsibleState.Collapsed);
    const failed = item.tests.filter((x) => x.status !== "passed").length;
    t.description = [item.kind, item.change, `${item.risk} risk`, item.typeCheck !== "checked" ? `types ${item.typeCheck}` : "", failed ? `${failed} failing` : ""]
      .filter((x) => x)
      .join(" · ");
    t.iconPath = riskIcon[item.risk] ?? new vscode.ThemeIcon("circle-outline");
    t.tooltip = item.reasons.join("\n");
    t.command = item.change === "removed" ? undefined : open(itemUri(item.name, item.kind));
    return t;
  }

  protected childrenOf(row: ReviewRow): ReviewRow[] {
    if (row.kind !== "item") return [];
    const { item } = row;
    const line = (text: string, icon: string): ReviewRow => ({ kind: "line", text, icon });
    return [
      ...item.reasons.map((r) => line(r, "info")),
      ...item.newEffects.map((e) => line(`may now ${e}`, "shield")),
      ...item.tests.map((x) => line(x.name, x.status === "passed" ? "pass" : "error")),
      ...item.testNames.filter((n) => !item.tests.some((x) => x.name === n)).map((n) => line(n, "beaker")),
    ];
  }
}

// --- Secrets: names and whether each has a value here; never a value ---

interface Secret {
  name: string;
  kind: string;
  set: boolean;
  version?: number;
  setAgo?: string;
  usedBy: string[];
  grants: string[];
  uri: string;
}

export class SecretsView extends ServerView<Secret> {
  protected load(c: LanguageClient): Promise<Secret[]> {
    return c.sendRequest("dark/secrets");
  }

  getTreeItem(s: Secret): vscode.TreeItem {
    const t = new vscode.TreeItem(s.name);
    t.description = s.set ? `v${s.version} · set ${s.setAgo}` : "not set here";
    t.iconPath = new vscode.ThemeIcon(s.set ? "key" : "warning");
    t.contextValue = "secret";
    t.tooltip = [
      `${s.kind} secret`,
      s.usedBy.length ? `used by ${s.usedBy.join(", ")}` : "used by no code",
      s.grants.length ? `allowed by: ${s.grants.join("; ")}` : "no rule lets code use it yet",
    ].join("\n");
    t.command = open(s.uri);
    return t;
  }
}

// --- Recent runs: each opens as its function with the value each call gave ---

interface Run {
  id: string;
  entry: string;
  fn: string;
  status: string;
  created: string;
  totalMs: number;
  uri: string;
}

const statusIcon: Record<string, string> = {
  done: "pass",
  failed: "error",
  running: "loading~spin",
  suspended: "debug-pause",
  lost: "question",
};

export class TracesView extends ServerView<Run> {
  protected load(c: LanguageClient): Promise<Run[]> {
    return c.sendRequest("dark/traces/recent", { limit: 30 });
  }

  getTreeItem(r: Run): vscode.TreeItem {
    const t = new vscode.TreeItem(r.fn || r.entry);
    t.description = `${r.status} · ${r.totalMs} ms · ${r.created.replace("T", " ").slice(0, 19)}`;
    t.tooltip = `${r.entry}\n${r.id}`;
    t.iconPath = new vscode.ThemeIcon(statusIcon[r.status] ?? "circle-outline");
    if (r.uri) {
      const [fnUri, run] = r.uri.split("?trace=");
      t.command = { command: "vscode.open", title: "Open run", arguments: [TraceDocuments.uri(fnUri, run)] };
    }
    return t;
  }
}
