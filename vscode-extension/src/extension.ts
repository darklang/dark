import * as vscode from "vscode";
import { LanguageClient, LanguageClientOptions, ServerOptions, State, TransportKind } from "vscode-languageclient/node";
import { nameOf, openItem, terminalLinks, terminalProfile, testsOfActive, updateRunnable } from "./commands";
import { DarkFileSystem, showTraces, showView, TraceDocuments, ViewDocuments } from "./fs";
import { Changes, pickBranch } from "./scm";
import { Tests } from "./tests";
import { PackagesTree } from "./tree";
import { DarkTree, perform } from "./ui";

let client: LanguageClient | undefined;
let tests: Tests | undefined;

function darkPath(): string {
  return vscode.workspace.getConfiguration("darklang").get<string>("path") || "dark";
}

function startClient(onStoreChanged: () => void, onUiChanged: () => void): LanguageClient {
  const run = { command: darkPath(), args: ["lsp"], transport: TransportKind.stdio };
  const serverOptions: ServerOptions = { run, debug: run };
  const clientOptions: LanguageClientOptions = {
    documentSelector: [
      { scheme: "file", language: "darklang" },
      { scheme: "untitled", language: "darklang" },
      { scheme: "darkfs", language: "darklang" },
    ],
  };
  clientOptions.middleware = {
    // The server's commands that need a person: granting access and setting a secret's value are
    // typed into the Darklang terminal for you to read and run. Nothing is run for you.
    executeCommand: async (command, args, next) => {
      if (command === "dark.approve") return typeInTerminal(["permissions", "approve", "--for", args[0], args[1]]);
      if (command === "dark.setSecret") return typeInTerminal(["secrets", "set", args[0]]);
      // Tests from a lens run in the Test Explorer, so their results show there.
      if (command === "dark.runTests" && tests) return tests.runNames(args as string[]);
      return next(command, args);
    },
  };
  const c = new LanguageClient("darklang", "Darklang", serverOptions, clientOptions);
  c.onNotification("dark/storeChanged", onStoreChanged);
  c.onNotification("dark/ui/changed", onUiChanged);
  c.start();
  return c;
}

function terminalLine(args: string[]): [vscode.Terminal, string] {
  const terminal = vscode.window.terminals.find((t) => t.name === "Darklang") ?? vscode.window.createTerminal("Darklang");
  terminal.show(true);
  const quote = (a: string) => (/^[\w./:@-]+$/.test(a) ? a : `'${a.replace(/'/g, `'\\''`)}'`);
  return [terminal, [darkPath(), ...args].map(quote).join(" ")];
}

// Runs a `dark` command in the Darklang terminal, where its output and any permission question
// show.
function inTerminal(args: string[]) {
  const [terminal, line] = terminalLine(args);
  terminal.sendText(line);
}

// A line the server wrote (`dark …`), with this machine's `dark`.
function typeLine(line: string, enter: boolean) {
  const [terminal] = terminalLine([]);
  terminal.sendText(line.replace(/^dark /, `${darkPath()} `), enter);
}

// Types a `dark` command into the Darklang terminal without running it: for what only a person
// should decide to do, such as approving access.
function typeInTerminal(args: string[]) {
  const [terminal, line] = terminalLine(args);
  terminal.sendText(line, false);
}

export function activate(context: vscode.ExtensionContext) {
  const fs = new DarkFileSystem(() => client);
  const viewDocs = new ViewDocuments(() => client);
  const tree = new PackagesTree(() => client);
  const changes = new Changes(() => client);
  // Review, Secrets and Recent runs are drawn from the server's description of them.
  const views = new Map(
    [
      ["darklangReview", "review"],
      ["darklangSecrets", "secrets"],
      ["darklangTraces", "runs"],
    ].map(([id, view]) => [id, new DarkTree(view, () => client)]),
  );
  const refreshViews = () => views.forEach((v) => v.refresh());
  tests = new Tests(() => client);
  const onStoreChanged = () => {
    fs.storeChanged();
    viewDocs.storeChanged();
    tests?.controller.invalidateTestResults();
    tree.refresh();
    changes.refresh();
    refreshViews();
  };
  const setContext = (key: string, value: boolean) => vscode.commands.executeCommand("setContext", key, value);
  const start = () => {
    client = startClient(onStoreChanged, refreshViews);
    setContext("darklang.serverRunning", true);
    setContext("darklang.serverReady", false);
    client.onDidChangeState((e) => {
      setContext("darklang.serverRunning", e.newState !== State.Stopped);
      setContext("darklang.serverReady", e.newState === State.Running);
      if (e.newState === State.Running) {
        tree.refresh();
        updateRunnable(() => client, vscode.window.activeTextEditor);
        changes.refresh();
        refreshViews();
      }
    });
  };
  const scmActions: [string, () => unknown][] = [
    ["Switch branch…", async () => {
      const b = await pickBranch(client);
      if (b) inTerminal(["switch", b]);
    }],
    ["New branch…", async () => {
      const name = await vscode.window.showInputBox({ prompt: "A name for the new branch, made from this one" });
      if (name) inTerminal(["branch", "create", name]);
    }],
    ["Commit…", async () => {
      const message = await vscode.window.showInputBox({ prompt: "What the commit does" });
      if (message) inTerminal(["commit", message]);
    }],
    ["Rebase on its parent", () => inTerminal(["rebase"])],
    ["Merge into its parent", () => inTerminal(["merge"])],
    ["Rename a branch…", async () => {
      const b = await pickBranch(client);
      const name = b && (await vscode.window.showInputBox({ prompt: `A new name for ${b}` }));
      if (b && name) inTerminal(["branch", "rename", b, name]);
    }],
    ["Status", () => inTerminal(["status"])],
    ["Log", () => inTerminal(["log"])],
    ["Discard the draft…", () => inTerminal(["discard"])],
  ];
  context.subscriptions.push(
    vscode.workspace.registerFileSystemProvider("darkfs", fs, { isCaseSensitive: true }),
    vscode.workspace.registerTextDocumentContentProvider("darktrace", new TraceDocuments(() => client)),
    vscode.workspace.registerTextDocumentContentProvider("darkview", viewDocs),
    vscode.commands.registerCommand("darklang.showView", () => showView(viewDocs)),
    vscode.window.createTreeView("darklangPackages", { treeDataProvider: tree, showCollapseAll: true }),
    vscode.window.createTreeView("darklangChanges", { treeDataProvider: changes }),
    ...[...views].map(([id, tree]) => vscode.window.createTreeView(id, { treeDataProvider: tree })),
    vscode.commands.registerCommand("darklang.ui.do", (action) => perform(action, () => client, typeLine)),
    changes,
    tests,
    vscode.commands.registerCommand("darklang.review.refresh", () => views.get("darklangReview")?.refresh()),
    vscode.commands.registerCommand("darklang.secrets.refresh", () => views.get("darklangSecrets")?.refresh()),
    vscode.commands.registerCommand("darklang.traces.refresh", () => views.get("darklangTraces")?.refresh()),
    vscode.commands.registerCommand("darklang.secrets.set", (s: { id: string }) => typeInTerminal(["secrets", "set", s.id])),
    vscode.commands.registerCommand("darklang.approve", (name: string, rules: string) =>
      typeInTerminal(["permissions", "approve", "--for", name, rules]),
    ),
    vscode.workspace.onDidSaveTextDocument((d) => {
      if (d.uri.scheme === "darkfs") changes.refresh();
    }),
    vscode.commands.registerCommand("darklang.scm.refresh", () => changes.refresh()),
    vscode.commands.registerCommand("darklang.openStore", () => {
      const folders = vscode.workspace.workspaceFolders ?? [];
      if (folders.some((f) => f.uri.scheme === "darkfs")) return;
      vscode.workspace.updateWorkspaceFolders(folders.length, 0, { uri: vscode.Uri.parse("darkfs:/"), name: "Dark packages" });
    }),
    vscode.commands.registerCommand("darklang.scm.actions", async () => {
      const picked = await vscode.window.showQuickPick(scmActions.map(([label]) => label), { placeHolder: "Darklang" });
      scmActions.find(([label]) => label === picked)?.[1]();
    }),
    vscode.commands.registerCommand("darklang.branch.switch", () => scmActions[0][1]()),
    vscode.commands.registerCommand("darklang.scm.commit", () => scmActions[2][1]()),
    vscode.commands.registerCommand("darklang.restartServer", async () => {
      await client?.stop();
      start();
      tree.refresh();
    }),
    vscode.commands.registerCommand("darklang.packages.refresh", () => tree.refresh()),
    vscode.commands.registerCommand("darklang.packages.openModule", (node: { entry: { uri: string } }) =>
      vscode.window.showTextDocument(vscode.Uri.parse(node.entry.uri)),
    ),
    vscode.commands.registerCommand("darklang.run", (name: string) => inTerminal(["eval", `${name}()`])),
    vscode.commands.registerCommand("darklang.runTests", (...names: string[]) => tests?.runNames(names)),
    vscode.commands.registerCommand("darklang.openItem", () => openItem(() => client)),
    vscode.commands.registerCommand("darklang.newFunction", async () => {
      const name = await vscode.window.showInputBox({ prompt: "The new function's full name", placeHolder: "Owner.Module.name" });
      if (!name || !name.includes(".")) return;
      const uri = vscode.Uri.parse(`darkfs:/${name.split(".").join("/")}.fn.dark`);
      fs.draft(uri);
      await vscode.window.showTextDocument(uri);
    }),
    vscode.commands.registerCommand("darklang.runHere", () => {
      const uri = vscode.window.activeTextEditor?.document.uri;
      if (uri?.scheme === "darkfs") inTerminal(["eval", `${nameOf(uri)}()`]);
    }),
    vscode.commands.registerCommand("darklang.runTestsHere", async () => {
      const names = await testsOfActive(() => client);
      if (names.length === 0) vscode.window.showInformationMessage("No test uses this function yet.");
      else tests?.runNames(names);
    }),
    vscode.commands.registerCommand("darklang.runModuleTests", (node?: { path: string[] }) => {
      if (node) tests?.runNames([node.path.join(".")]);
    }),
    vscode.commands.registerCommand("darklang.copyName", async (node?: { path: string[] }) => {
      const uri = vscode.window.activeTextEditor?.document.uri;
      const name = node?.path ? node.path.join(".") : uri?.scheme === "darkfs" ? nameOf(uri) : undefined;
      if (name) {
        await vscode.env.clipboard.writeText(name);
        vscode.window.setStatusBarMessage(`Copied ${name}`, 3000);
      }
    }),
    vscode.commands.registerCommand("darklang.openTerminal", () => {
      const terminal = vscode.window.createTerminal({ name: "Darklang" });
      terminal.show();
    }),
    vscode.commands.registerCommand("darklang.showServerLog", () => client?.outputChannel.show(true)),
    vscode.window.registerTerminalProfileProvider("darklang.terminal", terminalProfile(darkPath)),
    vscode.window.registerTerminalLinkProvider(terminalLinks(() => client)),
    vscode.window.onDidChangeActiveTextEditor((e) => updateRunnable(() => client, e)),
    vscode.commands.registerCommand("darklang.showTraces", (fnUri?: string) => {
      const uri = fnUri ?? vscode.window.activeTextEditor?.document.uri.toString(true);
      if (uri) return showTraces(() => client, uri);
    }),
  );
  start();
}

export function deactivate(): Thenable<void> | undefined {
  return client?.stop();
}
