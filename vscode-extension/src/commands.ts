import * as vscode from "vscode";
import type { BaseLanguageClient as LanguageClient } from "vscode-languageclient";

type Client = () => LanguageClient | undefined;

// `darkfs:/Owner/Module/name.fn.dark` → `Owner.Module.name`; a module's `Owner/Module.dark` too.
export function nameOf(uri: vscode.Uri): string {
  return uri.path.replace(/^\//, "").replace(/(\.[a-z]+)?\.dark$/, "").split("/").join(".");
}

interface Symbol {
  name: string;
  containerName?: string;
  location: { uri: string };
}

// Open Item…: names and signatures from `workspace/symbol`, as you type.
export async function openItem(client: Client) {
  const c = client();
  if (!c) return;
  const pick = vscode.window.createQuickPick<vscode.QuickPickItem & { uri: string }>();
  pick.placeholder = "A name, or a signature such as `string -> int`";
  pick.matchOnDescription = true;
  let asked = 0;
  pick.onDidChangeValue(async (query) => {
    const mine = ++asked;
    if (query.trim() === "") return;
    pick.busy = true;
    const found: Symbol[] = (await c.sendRequest("workspace/symbol", { query })) ?? [];
    if (mine !== asked) return;
    // the server has matched them already, signatures included, so the pick must not filter again
    pick.items = found.map((s) => ({ label: s.name, description: s.containerName, uri: s.location.uri, alwaysShow: true }));
    pick.busy = false;
  });
  pick.onDidAccept(() => {
    const chosen = pick.selectedItems[0];
    pick.hide();
    if (chosen) vscode.window.showTextDocument(vscode.Uri.parse(chosen.uri));
  });
  pick.show();
}

interface Lens {
  command?: { command: string; arguments?: unknown[] };
}

// What the server's lenses offer above a store function: whether it runs as is, and its tests.
async function lensesOf(client: Client, uri: vscode.Uri): Promise<Lens[]> {
  const c = client();
  if (!c || uri.scheme !== "darkfs") return [];
  return (await c.sendRequest("textDocument/codeLens", { textDocument: { uri: uri.toString(true) } })) ?? [];
}

// `darklang.runnable` (the ▶ in the editor title) follows the active store function.
export async function updateRunnable(client: Client, editor: vscode.TextEditor | undefined) {
  const lenses = editor ? await lensesOf(client, editor.document.uri) : [];
  const runnable = lenses.some((l) => l.command?.command === "darklang.run");
  vscode.commands.executeCommand("setContext", "darklang.runnable", runnable);
}

export async function testsOfActive(client: Client): Promise<string[]> {
  const editor = vscode.window.activeTextEditor;
  if (!editor) return [];
  const lens = (await lensesOf(client, editor.document.uri)).find((l) => l.command?.command === "dark.runTests");
  return (lens?.command?.arguments as string[]) ?? [];
}

// `Owner.Module.name` in terminal output opens the item, whichever kind it turns out to be.
export function terminalLinks(client: Client): vscode.TerminalLinkProvider<vscode.TerminalLink & { name: string }> {
  const pattern = /\b[A-Z][A-Za-z0-9_]*(?:\.[A-Za-z_][A-Za-z0-9_']*){2,}\b/g;
  return {
    provideTerminalLinks(context) {
      return [...context.line.matchAll(pattern)].map((m) => ({
        startIndex: m.index ?? 0,
        length: m[0].length,
        tooltip: "Open in the store",
        name: m[0],
      }));
    },
    async handleTerminalLink(link): Promise<void> {
      const c = client();
      if (!c) return;
      const path = link.name.split(".").join("/");
      for (const kind of ["fn", "type", "value", "test", "secret"]) {
        const uri = `darkfs:/${path}.${kind}.dark`;
        if ((await c.sendRequest("dark/fs/read", { uri })) !== null) {
          await vscode.window.showTextDocument(vscode.Uri.parse(uri));
          return;
        }
      }
      vscode.window.showInformationMessage(`${link.name} isn't in the store.`);
    },
  };
}

// The "Darklang" terminal profile: `dark` itself, its workspace.
export function terminalProfile(darkPath: () => string): vscode.TerminalProfileProvider {
  return {
    provideTerminalProfile() {
      return new vscode.TerminalProfile({ name: "Darklang", shellPath: darkPath(), iconPath: new vscode.ThemeIcon("terminal") });
    },
  };
}
