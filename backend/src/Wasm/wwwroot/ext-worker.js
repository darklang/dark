// The runtime's worker as the VS Code extension starts it (vscode-extension/src/browser.ts). VS Code
// starts an extension's workers as classic scripts, and worker.js is a module, so this imports
// it and hands it whatever arrived while it loaded.
const early = [];
self.onmessage = (e) => early.push(e);
import("./worker.js").then(() => { for (const e of early) self.onmessage(e); });
