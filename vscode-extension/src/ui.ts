import * as vscode from "vscode";
import type { BaseLanguageClient as LanguageClient } from "vscode-languageclient";

// One tree for every view the server describes (`dark/ui/tree`): what a row shows and does is
// decided in Dark, so a new view needs no TypeScript.

interface Action {
  open?: string;
  run?: string;
  args?: unknown[];
  terminal?: string;
  enter?: boolean;
}

export interface Node {
  id: string;
  label: string;
  description: string;
  tooltip: string;
  tags: string[];
  icon?: { codicon: string; color?: string };
  action?: Action;
  children?: Node[];
  lazy?: boolean;
}

export class DarkTree implements vscode.TreeDataProvider<Node> {
  private changed = new vscode.EventEmitter<undefined>();
  readonly onDidChangeTreeData = this.changed.event;

  constructor(
    readonly view: string,
    private client: () => LanguageClient | undefined,
  ) {}

  refresh() {
    this.changed.fire(undefined);
  }

  getTreeItem(n: Node): vscode.TreeItem {
    const open = n.children?.length || n.lazy;
    const t = new vscode.TreeItem(n.label, open ? vscode.TreeItemCollapsibleState.Collapsed : vscode.TreeItemCollapsibleState.None);
    t.id = `${this.view}:${n.id}`;
    t.description = n.description;
    if (n.tooltip) t.tooltip = new vscode.MarkdownString(n.tooltip);
    if (n.icon) t.iconPath = new vscode.ThemeIcon(n.icon.codicon, n.icon.color ? new vscode.ThemeColor(n.icon.color) : undefined);
    t.contextValue = n.tags.join(" ");
    if (n.action) t.command = { command: "darklang.ui.do", title: n.label, arguments: [n.action] };
    return t;
  }

  async getChildren(n?: Node): Promise<Node[]> {
    if (n) return n.children ?? [];
    const c = this.client();
    if (!c) return [];
    try {
      return await c.sendRequest<Node[]>("dark/ui/tree", { view: this.view });
    } catch {
      return [];
    }
  }
}

// What a row's action does.
export async function perform(
  action: Action,
  client: () => LanguageClient | undefined,
  terminal: (line: string, enter: boolean) => void,
) {
  if (action.open) {
    const doc = await vscode.workspace.openTextDocument(vscode.Uri.parse(action.open));
    if (doc.uri.scheme === "darktrace") await vscode.languages.setTextDocumentLanguage(doc, "darklang");
    await vscode.window.showTextDocument(doc, { preview: true });
  } else if (action.run) {
    await client()?.sendRequest("workspace/executeCommand", { command: action.run, arguments: action.args ?? [] });
  } else if (action.terminal) {
    terminal(action.terminal, action.enter === true);
  }
}
