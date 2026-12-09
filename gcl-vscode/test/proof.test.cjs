const assert = require("node:assert/strict");
const path = require("node:path");
const test = require("node:test");
const vm = require("node:vm");
const { buildSync } = require("esbuild");

const source = buildSync({
  entryPoints: [path.join(__dirname, "../src/extension.ts")],
  bundle: true,
  platform: "node",
  format: "cjs",
  write: false,
  external: ["vscode", "./client"],
}).outputFiles[0].text;

function state(proofExists = false) {
  return {
    errors: [],
    holes: [],
    specs: [],
    warnings: [],
    globalProps: [],
    pos: [
      {
        pred: "x = 0",
        reducedPred: "x = 0",
        strippedPred: "x = 0",
        proofExists,
        smtResult: "Timeout",
        footPrints: [],
      },
    ],
  };
}

async function harness() {
  let update, receive, changeTabs, closeDocument;
  let html = "";
  const dom = { disabled: false, replacements: 0 };
  const errors = [];
  const disposable = { dispose() {} };
  const document = {
    uri: { fsPath: "test.gcl", scheme: "file" },
    fileName: "test.gcl",
    languageId: "gcl",
    version: 1,
    lineCount: 1,
    lineAt: () => ({ range: { end: {} } }),
  };
  let editResult = true,
    editCount = 0,
    focusError = false,
    editWait;
  // [file, predicate] of every inserted proof block.
  const writes = [];
  const recordInsert = (doc) => ({
    insert: (_, text) => writes.push([doc.uri.fsPath, text.split("\n")[2]]),
  });
  const editor = {
    document,
    viewColumn: 1,
    async edit(build) {
      editCount++;
      if (editResult instanceof Error) throw editResult;
      if (!editResult) return false;
      build(recordInsert(document));
      document.version++;
      await editWait;
      return true;
    },
  };
  const textDocuments = [document];
  const editors = [editor];
  const shown = [];
  const requests = [];
  // scheme "git" makes a read-only copy, like the old side of a diff; first
  // puts it ahead of the other documents and editors.
  function addEditor(fsPath, viewColumn, { scheme = "file", first } = {}) {
    const doc = { ...document, uri: { fsPath, scheme }, version: 1 };
    const added = {
      document: doc,
      viewColumn,
      async edit(build) {
        if (scheme !== "file") return false;
        build(recordInsert(doc));
        doc.version++;
        return true;
      },
    };
    const add = first ? "unshift" : "push";
    textDocuments[add](doc);
    editors[add](added);
    window.visibleTextEditors[add](added);
    return added;
  }
  const webview = {
    cspSource: "vscode-webview:",
    asWebviewUri: (uri) => uri,
    onDidReceiveMessage: (handler) => {
      receive = handler;
      return disposable;
    },
    get html() {
      return html;
    },
    set html(value) {
      // Match VS Code's HTML string comparison before replacing the DOM.
      if (value === html) return;
      html = value;
      dom.replacements++;
      dom.disabled = /<button class="proof"[^>]*\bdisabled/.test(value);
    },
  };
  const window = {
    activeTextEditor: editor,
    visibleTextEditors: [editor],
    createWebviewPanel: () => ({ webview }),
    tabGroups: {
      onDidChangeTabs: (handler) => {
        changeTabs = handler;
        return disposable;
      },
    },
    onDidChangeActiveTextEditor: () => disposable,
    createOutputChannel: () => ({ ...disposable, appendLine() {} }),
    async showTextDocument(doc, options) {
      if (focusError) throw new Error("focus failed");
      shown.push([doc.uri.fsPath, options.viewColumn, options.preserveFocus]);
      const shownEditor = editors.find((e) => e.document === doc);
      if (!window.visibleTextEditors.includes(shownEditor))
        window.visibleTextEditors.push(shownEditor);
      return shownEditor;
    },
    showErrorMessage: (message) => errors.push(message),
  };
  const vscode = {
    window,
    workspace: {
      textDocuments,
      onDidCloseTextDocument: (handler) => {
        closeDocument = handler;
        return disposable;
      },
    },
    languages: { registerInlayHintsProvider: () => disposable },
    commands: { executeCommand() {}, registerCommand: () => disposable },
    EventEmitter: class {
      event() {}
      fire() {}
    },
    ViewColumn: { One: 1, Two: 2 },
    Uri: { joinPath: (...parts) => parts.join("/") },
  };
  const client = {
    async start() {},
    async stop() {},
    async restart() {},
    async sendRequest(method, params) {
      requests.push([method, params]);
    },
    onFileStateNotification: (handler) => {
      update = handler;
      return disposable;
    },
  };
  const module = { exports: {} };
  vm.runInNewContext(source, {
    module,
    exports: module.exports,
    console: { log() {} },
    require: (name) =>
      name === "vscode" ? vscode : name === "./client" ? client : require(name),
  });
  await module.exports.activate({
    extensionUri: "extension",
    extensionPath: "extension",
    subscriptions: [],
  });

  // The file the current page names, as media/main.js reads it: the browser
  // decodes the attribute.
  const pageFile = () =>
    /<body data-file-path="([^"]*)"/
      .exec(html)?.[1]
      .replace(/&quot;/g, '"')
      .replace(/&lt;/g, "<")
      .replace(/&gt;/g, ">")
      .replace(/&amp;/g, "&");

  return {
    dom,
    document,
    errors,
    window,
    textDocuments,
    writes,
    shown,
    requests,
    addEditor,
    get html() {
      return html;
    },
    get pageFile() {
      return pageFile();
    },
    get editCount() {
      return editCount;
    },
    set editResult(value) {
      editResult = value;
    },
    set focusError(value) {
      focusError = value;
    },
    set editWait(value) {
      editWait = value;
    },
    update: (
      isLoad,
      fileState = state(),
      version = document.version,
      filePath = "test.gcl",
    ) =>
      update({
        ...fileState,
        filePath,
        loadDocumentVersion: isLoad ? version : null,
      }),
    // A Proof click on the current page.
    proof: (pred = "x = 0") =>
      receive({ action: "proof", filePath: pageFile(), pred }),
    // A message from any page, e.g. one already replaced.
    send: (message) => receive(message),
    tab: (filePath) =>
      changeTabs({ changed: [{ input: { uri: { fsPath: filePath } } }] }),
    close: (doc = document) => closeDocument(doc),
  };
}

test("identical load results keep the correct button state without replacing the panel", async () => {
  const h = await harness();
  await h.update(true);
  const html = h.html;
  const replacements = h.dom.replacements;
  await h.update(false);
  assert.equal(h.html, html);
  assert.equal(h.dom.replacements, replacements);
  assert.equal(h.dom.disabled, false);
  await h.update(true);
  assert.equal(h.html, html);
  assert.equal(h.dom.replacements, replacements);
  assert.equal(h.dom.disabled, false);
});

test("deleting an insertion before the first reload restores the original enabled HTML", async () => {
  const h = await harness();
  await h.update(true);
  const original = h.html;
  await h.proof();
  assert.equal(h.dom.disabled, true);
  h.document.version++; // Undo or delete the block before loading it.
  await h.update(false);
  assert.equal(h.dom.disabled, true);
  await h.update(true);
  assert.equal(h.html, original);
  assert.equal(h.dom.disabled, false);
});

test("inserted proofs stay disabled across changed didChange HTML until deletion is loaded", async () => {
  const h = await harness();
  await h.update(true);
  await h.proof();
  assert.equal(h.dom.disabled, true);
  const moved = state();
  moved.pos[0].origin = {
    start: { line: 1, character: 0 },
    end: { line: 1, character: 1 },
  };
  await h.update(false, moved);
  assert.equal(h.dom.disabled, true);
  await h.proof();
  assert.equal(h.editCount, 1);
  h.document.version++; // Delete the inserted block.
  await h.update(true);
  assert.equal(h.dom.disabled, false);
});

test("loading an existing block keeps its Proof button disabled", async () => {
  const h = await harness();
  await h.update(true);
  await h.proof();
  await h.update(true, state(true));
  assert.equal(h.dom.disabled, true);
  h.document.version++;
  await h.update(true, state(false));
  assert.equal(h.dom.disabled, false);
});

test("an older load cannot acknowledge a newer insertion", async () => {
  const h = await harness();
  await h.update(true);
  await h.proof();
  await h.update(true, state(), 1);
  assert.equal(h.dom.disabled, true);
  await h.update(true, state(), h.document.version);
  assert.equal(h.dom.disabled, false);
});

test("an in-flight edit stays disabled and rejects duplicate requests", async () => {
  const h = await harness();
  await h.update(true);
  let finishEdit;
  h.editWait = new Promise((resolve) => {
    finishEdit = resolve;
  });
  const insertion = h.proof();
  assert.equal(h.dom.disabled, true);
  await h.proof();
  assert.equal(h.editCount, 1);
  await h.update(true, state(), 1);
  assert.equal(h.dom.disabled, true);
  finishEdit();
  await insertion;
  await h.update(false);
  assert.equal(h.dom.disabled, true);
  await h.update(true);
  assert.equal(h.dom.disabled, false);
});

test("a failed load does not discard an unconfirmed insertion", async () => {
  const h = await harness();
  await h.update(true);
  await h.proof();
  const failed = state();
  failed.pos = [];
  failed.errors = [{ tag: "Others", title: "Load", message: "bad source" }];
  await h.update(true, failed);
  assert.match(h.html, /bad source/);
  await h.proof(); // A queued request from the previous page must still be rejected.
  assert.equal(h.editCount, 1);
  h.document.version++;
  await h.update(true);
  assert.equal(h.dom.disabled, false);
});

for (const failure of [false, new Error("edit failed")]) {
  test(`an unsuccessful edit restores the button (${String(failure)})`, async () => {
    const h = await harness();
    await h.update(true);
    h.editResult = failure;
    await h.proof();
    assert.equal(h.dom.disabled, false);
    h.editResult = true;
    await h.proof();
    assert.equal(h.editCount, 2);
    assert.equal(h.dom.disabled, true);
  });
}

test("a focus failure does not discard a successfully inserted proof", async () => {
  const h = await harness();
  await h.update(true);
  h.focusError = true;
  await h.proof();
  assert.equal(h.errors.length, 1);
  assert.equal(h.dom.disabled, true);
  await h.proof();
  assert.equal(h.editCount, 1);
});

test("pending predicates are isolated by file and survive tab changes", async () => {
  const h = await harness();
  h.addEditor("other.gcl", 2);
  await h.update(true);
  await h.proof();
  await h.update(true, state(), 1, "other.gcl");
  h.tab("other.gcl");
  assert.equal(h.dom.disabled, false);
  h.tab("test.gcl");
  assert.equal(h.dom.disabled, true);
  h.close();
  await h.update(true, state(), 1);
  assert.equal(h.dom.disabled, false);
});

test("a load that finishes after its file has closed is ignored", async () => {
  const h = await harness();
  h.document.version = 30;
  await h.update(true);
  h.textDocuments.length = 0;
  h.close();
  await h.update(true); // A reload of version 30 that was under way.
  // Its file changed while it was closed, so the reopened document counts
  // its versions from 1 again.
  h.document.version = 1;
  h.textDocuments.push(h.document);
  await h.update(true);
  await h.proof();
  await h.proof();
  assert.equal(h.editCount, 1);
  assert.equal(h.dom.disabled, true);
});

test("a load from before a close that arrives after a reopen is ignored", async () => {
  const h = await harness();
  h.document.version = 30;
  await h.update(true);
  h.close();
  // Changed on disk while closed, and reopened before the reload under way
  // finished.
  h.document.version = 1;
  await h.update(true, state(), 30);
  await h.update(true);
  await h.proof();
  await h.proof();
  assert.equal(h.editCount, 1);
  assert.equal(h.dom.disabled, true);
});

test("a closed document leaves the enabled button and panel unchanged", async () => {
  const h = await harness();
  await h.update(true);
  const replacements = h.dom.replacements;
  h.textDocuments.length = 0;
  await h.proof();
  assert.equal(h.editCount, 0);
  assert.equal(h.dom.disabled, false);
  assert.equal(h.dom.replacements, replacements);
});

function otherState() {
  const s = state();
  s.pos[0] = {
    ...s.pos[0],
    pred: "y = 1",
    reducedPred: "y = 1",
    strippedPred: "y = 1",
  };
  return s;
}

test("Proof writes to the shown file, not to the GCL editor focused last", async () => {
  const h = await harness();
  const left = h.window.activeTextEditor;
  const right = h.addEditor("right.gcl", 3);
  await h.update(true);
  h.window.activeTextEditor = right;
  await h.update(true, otherState(), 1, "right.gcl");
  // Focusing test.gcl's editor leaves the page on right.gcl. The first click
  // on the panel still finds that editor active.
  h.window.activeTextEditor = left;
  await h.proof("y = 1");
  assert.deepEqual(h.writes, [["right.gcl", "y = 1"]]);
});

test("Proof writes to the shown file even when another GCL editor comes first", async () => {
  const h = await harness();
  const right = h.addEditor("right.gcl", 3);
  await h.update(true);
  h.window.activeTextEditor = right;
  await h.update(true, otherState(), 1, "right.gcl");
  // An earlier click has focused the panel, so no text editor is active.
  // VS Code lists visible editors in the order they were created.
  h.window.activeTextEditor = undefined;
  await h.proof("y = 1");
  assert.deepEqual(h.writes, [["right.gcl", "y = 1"]]);
});

test("a click from a replaced page acts on its own file and keeps the panel", async () => {
  const h = await harness();
  h.addEditor("right.gcl", 3);
  await h.update(true);
  await h.update(true, otherState(), 1, "right.gcl");
  h.tab("right.gcl");
  assert.equal(h.pageFile, "right.gcl");
  await h.send({ action: "proof", filePath: "test.gcl", pred: "x = 0" });
  assert.deepEqual(h.writes, [["test.gcl", "x = 0"]]);
  assert.equal(h.pageFile, "right.gcl");
  assert.equal(h.dom.disabled, false);
});

test("a hidden document is shown in the first group before inserting", async () => {
  const h = await harness();
  await h.update(true);
  h.window.activeTextEditor = undefined;
  h.window.visibleTextEditors = [];
  await h.proof();
  assert.deepEqual(h.shown[0], ["test.gcl", 1, true]);
  assert.deepEqual(h.writes, [["test.gcl", "x = 0"]]);
  assert.equal(h.dom.disabled, true);
});

test("reduce requests name the page's file, not the current editor's", async () => {
  const h = await harness();
  h.addEditor("right.gcl", 3);
  // test.gcl's editor, focused last, is still active at the first click.
  const message = { action: "reduce", filePath: "right.gcl", po: 0, redex: [] };
  await h.send(message);
  assert.deepEqual(h.requests, [["gcl/reduce", message]]);
});

test("reduce requests go out even when no editor shows the page's file", async () => {
  const h = await harness();
  h.window.activeTextEditor = undefined;
  h.window.visibleTextEditors = []; // e.g. test.gcl is behind another tab
  const message = { action: "reduce", filePath: "test.gcl", po: 0, redex: [] };
  await h.send(message);
  assert.deepEqual(h.requests, [["gcl/reduce", message]]);
});

test("a delayed reduce for a closed file is ignored", async () => {
  const h = await harness();
  await h.update(true);
  const message = { action: "reduce", filePath: h.pageFile, po: 0, redex: [] };
  h.textDocuments.length = 0;
  h.close();
  await h.send(message);
  assert.deepEqual(h.requests, []);
});

test("a message without a file is ignored", async () => {
  const h = await harness();
  h.addEditor("test.gcl", 2, { scheme: "git" }); // Not a file on disk.
  await h.update(true);
  await h.send({ action: "reduce", po: 0, redex: [] });
  await h.send({ action: "proof", pred: "x = 0" });
  assert.deepEqual(h.requests, []);
  assert.equal(h.editCount, 0);
});

test("a click for a file switched to another language is ignored", async () => {
  const h = await harness();
  await h.update(true);
  const filePath = h.pageFile;
  h.close(); // Switching the language closes the file for the server.
  h.document.languageId = "plaintext";
  await h.proof();
  await h.send({ action: "reduce", filePath, po: 0, redex: [] });
  assert.equal(h.editCount, 0);
  assert.deepEqual(h.requests, []);
});

test("Proof writes to the file, not to a git: copy with the same path", async () => {
  const h = await harness();
  h.addEditor("test.gcl", 2, { scheme: "git", first: true }); // A diff.
  await h.update(true);
  await h.proof();
  assert.deepEqual(h.writes, [["test.gcl", "x = 0"]]);
  assert.equal(h.dom.disabled, true);
});

test("closing a git: copy keeps the file's state and pending proofs", async () => {
  const h = await harness();
  h.addEditor("right.gcl", 3);
  const copy = h.addEditor("test.gcl", 2, { scheme: "git" });
  await h.update(true);
  await h.proof();
  await h.update(true, otherState(), 1, "right.gcl");
  h.tab("right.gcl"); // The panel moves on.
  h.close(copy.document); // e.g. the diff is closed.
  h.tab("test.gcl");
  assert.equal(h.pageFile, "test.gcl");
  assert.equal(h.dom.disabled, true);
});

test("results that arrive after a switch to another language are ignored", async () => {
  const h = await harness();
  await h.update(true);
  const html = h.html;
  h.close(); // Switching the language closes the file for the server.
  h.document.languageId = "plaintext";
  await h.update(true, otherState()); // A reload that was under way.
  assert.equal(h.html, html);
  h.tab("test.gcl");
  assert.equal(h.html, html);
});

test("a page names a file whose path needs escaping", async () => {
  const h = await harness();
  const odd = 'R&D/"a"<b>.gcl';
  h.addEditor(odd, 2);
  await h.update(true, otherState(), 1, odd);
  h.tab(odd);
  assert.equal(h.pageFile, odd);
  await h.proof("y = 1");
  assert.deepEqual(h.writes, [[odd, "y = 1"]]);
});

test("a late update for another file does not replace the panel", async () => {
  const h = await harness();
  h.addEditor("background.gcl", 2);
  await h.update(true);
  const html = h.html;
  await h.update(true, otherState(), 1, "background.gcl");
  assert.equal(h.html, html);
  h.tab("background.gcl"); // Its state is shown on its tab.
  assert.equal(h.pageFile, "background.gcl");
});

test("an update for the shown file renders while the panel has focus", async () => {
  const h = await harness();
  await h.update(true);
  h.window.activeTextEditor = undefined; // e.g. after a reduce click.
  await h.update(false, otherState());
  assert.match(h.html, /y = 1/);
});
