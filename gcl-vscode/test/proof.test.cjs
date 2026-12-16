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

// settings: configuration values by full key. workspaceState: pass the same
// Map to model later sessions in one workspace. openError: gcl.view.open
// fails with it from activation on.
async function harness({
  settings = {},
  workspaceState = new Map(),
  openError,
} = {}) {
  let update, closeDocument, changeActiveEditor, changeVisibleEditors;
  let viewProvider, openWait;
  const dom = { disabled: false, replacements: 0 };
  const views = [];
  const executed = [];
  const commandHandlers = new Map();
  const errors = [];
  // What the extension wrote with console.error.
  const logged = [];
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
  function addEditor(
    fsPath,
    viewColumn,
    { scheme = "file", first, languageId = "gcl" } = {},
  ) {
    const doc = {
      ...document,
      uri: { fsPath, scheme },
      languageId,
      version: 1,
    };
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
  // Like VS Code, resolve a webview view through the registered provider.
  function resolveView() {
    let html = "";
    let disposed = false;
    let receive, onDispose;
    // Like VS Code, a disposed view throws when it is used.
    const live = () => {
      if (disposed) throw new Error("Webview is disposed");
    };
    const webview = {
      cspSource: "vscode-webview:",
      options: {},
      asWebviewUri: (uri) => uri,
      onDidReceiveMessage: (handler) => {
        receive = handler;
        return { dispose: () => (receive = undefined) };
      },
      get html() {
        live();
        return html;
      },
      set html(value) {
        live();
        // Match VS Code's HTML string comparison before replacing the DOM.
        if (value === html) return;
        html = value;
        dom.replacements++;
        dom.disabled = /<button class="proof"[^>]*\bdisabled/.test(value);
      },
    };
    const view = {
      webview,
      visible: true,
      onDidDispose: (handler) => {
        onDispose = handler;
        return disposable;
      },
      // Test-only helpers.
      get html() {
        return html;
      },
      get disposed() {
        return disposed;
      },
      receive: (message) => receive(message),
      dispose() {
        disposed = true;
        view.visible = false;
        onDispose?.();
      },
    };
    views.push(view);
    viewProvider.resolveWebviewView(view);
    return view;
  }
  const currentView = () => views[views.length - 1];
  const window = {
    activeTextEditor: editor,
    visibleTextEditors: [editor],
    registerWebviewViewProvider: (viewId, provider) => {
      assert.equal(viewId, "gcl.view");
      viewProvider = provider;
      return disposable;
    },
    onDidChangeActiveTextEditor: (handler) => {
      changeActiveEditor = handler;
      return disposable;
    },
    onDidChangeVisibleTextEditors: (handler) => {
      changeVisibleEditors = handler;
      return disposable;
    },
    createOutputChannel: () => ({ ...disposable, appendLine() {} }),
    async showTextDocument(doc, options) {
      if (focusError) throw new Error("focus failed");
      shown.push([doc.uri.fsPath, options.viewColumn, options.preserveFocus]);
      const shownEditor = editors.find((e) => e.document === doc);
      if (!window.visibleTextEditors.includes(shownEditor))
        window.visibleTextEditors.push(shownEditor);
      // Like VS Code, the editor becomes active when it takes focus, or when
      // it opens in the active group.
      const active = window.activeTextEditor;
      if (
        shownEditor !== active &&
        (!options.preserveFocus || active?.viewColumn === options.viewColumn)
      ) {
        window.activeTextEditor = shownEditor;
        changeActiveEditor(shownEditor);
      }
      return shownEditor;
    },
    showErrorMessage: (message) => errors.push(message),
    // Tests add groups as { viewColumn, tabs: [{ input }] }.
    tabGroups: { all: [] },
  };
  class TabInputText {
    constructor(uri) {
      this.uri = uri;
    }
  }
  const vscode = {
    window,
    workspace: {
      textDocuments,
      onDidCloseTextDocument: (handler) => {
        closeDocument = handler;
        return disposable;
      },
      getConfiguration: (section) => ({
        get: (key, fallback) => settings[`${section}.${key}`] ?? fallback,
      }),
    },
    languages: { registerInlayHintsProvider: () => disposable },
    commands: {
      async executeCommand(id, ...args) {
        // Copy out of the vm realm so that deepEqual compares plain values.
        executed.push(JSON.parse(JSON.stringify([id, ...args])));
        if (id === "gcl.view.open") {
          if (openError) throw openError;
          if (openWait) await openWait;
          // VS Code shows the existing view, or resolves a new one.
          const view = views.find((v) => !v.disposed);
          if (view) view.visible = true;
          else resolveView();
        }
      },
      registerCommand: (id, handler) => {
        commandHandlers.set(id, handler);
        return disposable;
      },
    },
    EventEmitter: class {
      event() {}
      fire() {}
    },
    ViewColumn: { One: 1, Two: 2 },
    Uri: { joinPath: (...parts) => parts.join("/") },
    TabInputText,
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
    console: { log() {}, error: (...args) => logged.push(args.join(" ")) },
    require: (name) =>
      name === "vscode" ? vscode : name === "./client" ? client : require(name),
  });
  await module.exports.activate({
    extensionUri: "extension",
    extensionPath: "extension",
    subscriptions: [],
    workspaceState: {
      get: (key) => workspaceState.get(key),
      update: async (key, value) => {
        workspaceState.set(key, value);
      },
    },
  });
  await new Promise((resolve) => setImmediate(resolve)); // Let auto-show run.

  const html = () => currentView()?.html ?? "";
  // The file the current page names, as media/main.js reads it: the browser
  // decodes the attribute.
  const pageFile = () =>
    /<body data-file-path="([^"]*)"/
      .exec(html())?.[1]
      .replace(/&quot;/g, '"')
      .replace(/&lt;/g, "<")
      .replace(/&gt;/g, ">")
      .replace(/&amp;/g, "&");

  return {
    dom,
    document,
    editor,
    errors,
    logged,
    window,
    textDocuments,
    writes,
    shown,
    requests,
    addEditor,
    views,
    resolveView,
    TabInputText,
    // How often the panel was asked to show, and with which arguments.
    get opens() {
      return executed.filter(([id]) => id === "gcl.view.open");
    },
    runCommand: (id) => commandHandlers.get(id)(),
    // Like VS Code, make an editor active, by its tab or its group, then
    // fire the event. A path names the editor of that file.
    activate(target) {
      window.activeTextEditor =
        typeof target !== "string"
          ? target
          : (editors.find(
              (e) =>
                e.document.uri.fsPath === target &&
                e.document.uri.scheme === "file",
            ) ?? addEditor(target, 1));
      changeActiveEditor(window.activeTextEditor);
    },
    // Like VS Code, change which editors are visible, e.g. when the tab in
    // front of one closes, then fire the event. The active editor stays.
    setVisibleEditors(...visible) {
      window.visibleTextEditors = visible;
      changeVisibleEditors(visible);
    },
    get html() {
      return html();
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
    // Makes gcl.view.open fail.
    set openError(value) {
      openError = value;
    },
    // Holds gcl.view.open back until it resolves.
    set openWait(value) {
      openWait = value;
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
      currentView().receive({ action: "proof", filePath: pageFile(), pred }),
    // A message from any page, e.g. one already replaced.
    send: (message) => currentView().receive(message),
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

test("pending predicates are isolated by file and survive editor switches", async () => {
  const h = await harness();
  h.addEditor("other.gcl", 2);
  await h.update(true);
  await h.proof();
  await h.update(true, state(), 1, "other.gcl");
  h.activate("other.gcl");
  assert.equal(h.dom.disabled, false);
  h.activate("test.gcl");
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
  // test.gcl's editor is active again, but the click comes from right.gcl's
  // page, e.g. one sent before the page was replaced.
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
  // No text editor is active, e.g. an image is. VS Code lists visible
  // editors in the order they were created.
  h.window.activeTextEditor = undefined;
  await h.proof("y = 1");
  assert.deepEqual(h.writes, [["right.gcl", "y = 1"]]);
});

test("a click from a replaced page acts on its own file, then shows it", async () => {
  const h = await harness();
  h.addEditor("right.gcl", 3);
  await h.update(true);
  await h.update(true, otherState(), 1, "right.gcl");
  h.activate("right.gcl");
  assert.equal(h.pageFile, "right.gcl");
  await h.send({ action: "proof", filePath: "test.gcl", pred: "x = 0" });
  assert.deepEqual(h.writes, [["test.gcl", "x = 0"]]);
  // Proof moves the cursor to the inserted block, and the panel follows.
  assert.equal(h.window.activeTextEditor, h.editor);
  assert.equal(h.pageFile, "test.gcl");
  assert.equal(h.dom.disabled, true);
});

test("a failed click from a replaced page keeps the panel", async () => {
  const h = await harness();
  h.addEditor("right.gcl", 3);
  await h.update(true);
  await h.update(true, otherState(), 1, "right.gcl");
  h.activate("right.gcl");
  const html = h.html;
  h.editResult = false;
  await h.send({ action: "proof", filePath: "test.gcl", pred: "x = 0" });
  assert.equal(h.editCount, 1);
  assert.equal(h.html, html);
});

test("a Proof in flight returns to its file when done", async () => {
  const h = await harness();
  h.addEditor("right.gcl", 3);
  await h.update(true);
  await h.update(true, otherState(), 1, "right.gcl");
  let finish;
  h.editWait = new Promise((resolve) => (finish = resolve));
  const proof = h.proof();
  h.activate("right.gcl"); // The user moves on while the edit runs.
  assert.equal(h.pageFile, "right.gcl");
  finish();
  await proof;
  assert.deepEqual(h.writes, [["test.gcl", "x = 0"]]);
  assert.equal(h.pageFile, "test.gcl");
});

test("a GCL file without results yet shows a placeholder, not the last file", async () => {
  const h = await harness();
  await h.update(true);
  h.activate("fresh.gcl");
  assert.equal(h.pageFile, undefined); // No page actions to click.
  assert.match(h.html, /Waiting for the results of fresh\.gcl/);
  await h.update(false); // A late update for test.gcl does not come back.
  assert.match(h.html, /Waiting for the results of fresh\.gcl/);
  h.resolveView(); // A new view waits for it too.
  assert.match(h.html, /Waiting for the results of fresh\.gcl/);
  await h.update(true, state(), 1, "fresh.gcl");
  assert.equal(h.pageFile, "fresh.gcl");
  h.activate("a<b>.gcl");
  assert.match(h.html, /results of a&lt;b&gt;\.gcl/);
});

test("a non-GCL editor keeps the last GCL file in the panel", async () => {
  const h = await harness();
  await h.update(true);
  const notes = h.addEditor("notes.txt", 1, { languageId: "plaintext" });
  h.activate(notes);
  assert.equal(h.pageFile, "test.gcl");
});

test("a new view keeps waiting for the file it waited for", async () => {
  const h = await harness();
  await h.update(true);
  h.activate("fresh.gcl");
  const notes = h.addEditor("notes.txt", 1, { languageId: "plaintext" });
  h.activate(notes);
  h.resolveView();
  assert.match(h.html, /Waiting for the results of fresh\.gcl/);
});

test("closing the shown file clears the panel", async () => {
  const h = await harness();
  await h.update(true);
  // Its tab was the last editor.
  h.window.activeTextEditor = undefined;
  h.window.visibleTextEditors = [];
  h.close();
  assert.equal(h.pageFile, undefined); // The server no longer has its state.
  assert.match(h.html, /Open or switch to a GCL file/);
  h.resolveView(); // A new view does not wait for it either.
  assert.match(h.html, /Open or switch to a GCL file/);
});

test("closing the shown file shows another visible GCL file", async () => {
  const h = await harness();
  const right = h.addEditor("right.gcl", 2);
  const notes = h.addEditor("notes.txt", 3, { languageId: "plaintext" });
  await h.update(true);
  await h.update(true, otherState(), 1, "right.gcl"); // Stored only.
  // test.gcl's tab closes and notes.txt becomes active; right.gcl stays.
  h.window.visibleTextEditors = [right, notes];
  h.activate(notes);
  h.close();
  assert.equal(h.pageFile, "right.gcl");
});

test("closing the shown file prefers the editor that becomes active", async () => {
  const h = await harness();
  const left = h.addEditor("left.gcl", 2);
  const next = h.addEditor("next.gcl", 1);
  await h.update(true);
  await h.update(true, otherState(), 1, "left.gcl"); // Stored only.
  await h.update(true, state(), 1, "next.gcl"); // Stored only.
  // test.gcl's tab closes and next.gcl, behind it, becomes active. VS Code
  // reports the close first, with the new active editor already in place.
  h.window.visibleTextEditors = [left, next];
  h.window.activeTextEditor = next;
  h.close();
  assert.equal(h.pageFile, "next.gcl");
});

test("a file whose language changes away is not waited for", async () => {
  const h = await harness();
  await h.update(true);
  // VS Code closes a document whose language changes; its editor stays.
  h.close();
  assert.equal(h.pageFile, undefined);
  assert.match(h.html, /Open or switch to a GCL file/);
});

test("a new view with nothing to show shows a visible GCL file", async () => {
  const h = await harness({
    settings: { "gcl-vscode.panel.autoShow": "never" },
  });
  // At startup notes.txt is active and test.gcl is visible in another group.
  h.window.activeTextEditor = h.addEditor("notes.txt", 2, {
    languageId: "plaintext",
  });
  h.resolveView(); // VS Code restores the view before any results arrive.
  assert.match(h.html, /Waiting for the results of test\.gcl/);
  await h.update(true);
  assert.equal(h.pageFile, "test.gcl");
});

test("an empty panel shows an update only for a visible GCL file", async () => {
  const h = await harness({
    settings: { "gcl-vscode.panel.autoShow": "never" },
  });
  const notes = h.addEditor("notes.txt", 2, { languageId: "plaintext" });
  h.window.activeTextEditor = notes;
  h.window.visibleTextEditors = [notes]; // test.gcl is a background tab.
  h.resolveView();
  await h.update(true);
  assert.equal(h.pageFile, undefined);
  h.window.visibleTextEditors.push(h.editor); // Its group shows it now.
  await h.update(true);
  assert.equal(h.pageFile, "test.gcl");
});

test("an empty panel shows a GCL file that comes into view, even while hidden", async () => {
  const h = await harness();
  const notes = h.addEditor("notes.txt", 1, { languageId: "plaintext" });
  const right = h.addEditor("right.gcl", 2);
  await h.update(true);
  await h.update(true, otherState(), 1, "right.gcl"); // Stored only.
  // test.gcl closes while right.gcl is behind another tab in its group.
  h.activate(notes);
  h.setVisibleEditors(notes);
  h.close();
  assert.match(h.html, /Open or switch to a GCL file/);
  h.views[0].visible = false; // e.g. the Secondary Side Bar is closed.
  // The tab in front of right.gcl closes; no editor becomes active.
  h.setVisibleEditors(notes, right);
  assert.equal(h.pageFile, "right.gcl");
});

test("a GCL file that comes into view does not replace the shown file", async () => {
  const h = await harness();
  const notes = h.addEditor("notes.txt", 1, { languageId: "plaintext" });
  const right = h.addEditor("right.gcl", 2);
  await h.update(true);
  await h.update(true, otherState(), 1, "right.gcl"); // Stored only.
  // notes.txt hides test.gcl in its group; the panel keeps test.gcl.
  h.activate(notes);
  h.setVisibleEditors(notes);
  h.setVisibleEditors(notes, right);
  assert.equal(h.pageFile, "test.gcl");
});

test("closing a file the panel does not show keeps the panel", async () => {
  const h = await harness();
  h.addEditor("right.gcl", 3);
  await h.update(true);
  await h.update(true, otherState(), 1, "right.gcl");
  h.activate("right.gcl");
  h.close(); // test.gcl
  assert.equal(h.pageFile, "right.gcl");
});

test("making another group's editor active shows its file", async () => {
  const h = await harness();
  h.addEditor("right.gcl", 2);
  await h.update(true);
  await h.update(true, otherState(), 1, "right.gcl"); // Stored only.
  // Its tab is already its group's active tab: no tab changes, only the
  // active editor changes.
  h.activate("right.gcl");
  assert.equal(h.pageFile, "right.gcl");
  await h.proof("y = 1");
  assert.deepEqual(h.writes, [["right.gcl", "y = 1"]]);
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

test("a document behind another tab is shown in its own group", async () => {
  const h = await harness();
  await h.update(true);
  h.window.activeTextEditor = undefined;
  h.window.visibleTextEditors = [];
  const tab = (uri) => ({ input: new h.TabInputText(uri) });
  h.window.tabGroups.all.push(
    { viewColumn: 1, tabs: [tab({ fsPath: "test.gcl", scheme: "git" })] },
    { viewColumn: 2, tabs: [tab(h.document.uri)] },
  );
  await h.proof();
  assert.deepEqual(h.shown[0], ["test.gcl", 2, true]);
  assert.deepEqual(h.writes, [["test.gcl", "x = 0"]]);
});

test("reduce requests name the page's file, not the current editor's", async () => {
  const h = await harness();
  h.addEditor("right.gcl", 3);
  // test.gcl's editor is active: the click comes from a page replaced since.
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
  // The panel is cleared, but clicks sent from the page before can arrive.
  await h.send({ action: "proof", filePath, pred: "x = 0" });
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
  h.activate("right.gcl"); // The panel moves on.
  h.close(copy.document); // e.g. the diff is closed.
  h.activate("test.gcl");
  assert.equal(h.pageFile, "test.gcl");
  assert.equal(h.dom.disabled, true);
});

test("a git: copy of a file is not an active GCL file", async () => {
  const h = await harness({
    settings: { "gcl-vscode.panel.autoShow": "always" },
  });
  const copy = h.addEditor("test.gcl", 2, { scheme: "git" }); // A diff.
  h.addEditor("right.gcl", 3);
  await h.update(true, otherState(), 1, "right.gcl");
  h.activate("right.gcl");
  const opens = h.opens.length;
  h.views[0].visible = false;
  h.activate(copy);
  await h.update(true); // test.gcl: stored, not shown.
  assert.equal(h.opens.length, opens);
  assert.equal(h.pageFile, "right.gcl");
  h.resolveView(); // A new view keeps the file shown before.
  assert.equal(h.pageFile, "right.gcl");
});

test("results that arrive after a switch to another language are ignored", async () => {
  const h = await harness();
  await h.update(true);
  h.close(); // Switching the language closes the file for the server.
  h.document.languageId = "plaintext";
  const html = h.html;
  await h.update(true, otherState()); // A reload that was under way.
  assert.equal(h.html, html);
  h.activate("test.gcl");
  assert.equal(h.html, html);
  h.document.languageId = "gcl"; // Switching back opens it again.
  h.activate("test.gcl");
  assert.match(h.html, /Waiting for the results of test\.gcl/);
});

test("a page names a file whose path needs escaping", async () => {
  const h = await harness();
  const odd = 'R&D/"a"<b>.gcl';
  h.addEditor(odd, 2);
  await h.update(true, otherState(), 1, odd);
  h.activate(odd);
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
  h.activate("background.gcl"); // Its state is shown with its editor.
  assert.equal(h.pageFile, "background.gcl");
});

test("an update for the shown file renders while no GCL editor is active", async () => {
  const h = await harness();
  await h.update(true);
  h.window.activeTextEditor = undefined; // e.g. a non-text editor is active.
  await h.update(false, otherState());
  assert.match(h.html, /y = 1/);
});

const quietly = [["gcl.view.open", { preserveFocus: true }]];

test("the panel is shown once per workspace without taking focus", async () => {
  const workspaceState = new Map();
  const h = await harness({ workspaceState });
  assert.deepEqual(h.opens, quietly);
  h.views[0].visible = false; // The user hides it, or switches to Chat.
  await h.update(true);
  h.activate("test.gcl");
  assert.deepEqual(h.opens, quietly);
  const later = await harness({ workspaceState }); // A later session.
  assert.deepEqual(later.opens, []);
});

test('with autoShow "always", the active file shows a hidden panel', async () => {
  const h = await harness({
    settings: { "gcl-vscode.panel.autoShow": "always" },
  });
  h.views[0].visible = false;
  await h.update(true, otherState(), 1, "background.gcl");
  assert.equal(h.opens.length, 1);
  await h.update(true);
  assert.equal(h.opens.length, 2);
  assert.equal(h.views[0].visible, true);
  assert.equal(h.views.length, 1);
});

test('with autoShow "never", GCL: Show Panel shows the state loaded meanwhile', async () => {
  const h = await harness({
    settings: { "gcl-vscode.panel.autoShow": "never" },
  });
  await h.update(true); // No view yet: nothing to render into.
  h.activate("test.gcl");
  assert.deepEqual(h.opens, []);
  await h.runCommand("gcl.showPanel");
  assert.deepEqual(h.opens, quietly);
  assert.equal(h.pageFile, "test.gcl");
  await h.proof();
  assert.equal(h.editCount, 1);
});

test("a failure to show the panel automatically is logged and tried again", async () => {
  const workspaceState = new Map();
  const h = await harness({ workspaceState, openError: new Error("no view") });
  assert.equal(h.opens.length, 1);
  assert.match(h.logged.join("\n"), /Failed to show the GCL panel: .*no view/);
  h.openError = undefined;
  h.activate("right.gcl"); // The next GCL file the user goes to.
  await new Promise((resolve) => setImmediate(resolve));
  assert.equal(h.opens.length, 2);
  assert.equal(h.views.length, 1);
  const later = await harness({ workspaceState }); // A later session.
  assert.deepEqual(later.opens, []);
});

test("the panel is not opened again while an automatic show is under way", async () => {
  const h = await harness({
    settings: { "gcl-vscode.panel.autoShow": "always" },
  });
  h.views[0].visible = false; // The user hides it.
  let finish;
  h.openWait = new Promise((resolve) => (finish = resolve));
  h.activate("right.gcl");
  h.activate("test.gcl"); // Before VS Code has shown the panel.
  assert.equal(h.opens.length, 2); // At activation, then for right.gcl.
  finish();
  await new Promise((resolve) => setImmediate(resolve));
  assert.equal(h.views[0].visible, true);
  h.views[0].visible = false;
  h.activate("right.gcl"); // That show is done: the next one runs.
  assert.equal(h.opens.length, 3);
});

test("a view resolved again shows the file it showed and handles clicks", async () => {
  const h = await harness();
  await h.update(true);
  h.views[0].dispose(); // e.g. the user removes the view.
  h.window.activeTextEditor = undefined; // Focus is elsewhere.
  await h.update(false); // An update for the shown file, with no view.
  h.resolveView();
  assert.equal(h.pageFile, "test.gcl");
  await h.proof();
  assert.equal(h.editCount, 1);
  assert.equal(h.dom.disabled, true);
});

test("a new view gets its page in one write", async () => {
  const h = await harness();
  await h.update(true);
  h.views[0].dispose(); // e.g. the user removes the view.
  const replacements = h.dom.replacements;
  h.resolveView();
  assert.equal(h.pageFile, "test.gcl");
  assert.equal(h.dom.replacements, replacements + 1); // No placeholder first.
});

test("a new view prefers the active editor's file", async () => {
  const h = await harness({
    settings: { "gcl-vscode.panel.autoShow": "never" },
  });
  const right = h.addEditor("right.gcl", 3);
  await h.update(true);
  await h.update(true, otherState(), 1, "right.gcl"); // Stored only.
  h.window.activeTextEditor = right;
  h.resolveView();
  assert.equal(h.pageFile, "right.gcl");
});

test("disposing an old view after a new one is resolved keeps the new one", async () => {
  const h = await harness();
  await h.update(true);
  const old = h.views[0];
  h.resolveView();
  old.dispose();
  await h.update(true, otherState());
  assert.match(h.html, /y = 1/);
  await h.proof("y = 1");
  assert.deepEqual(h.writes, [["test.gcl", "y = 1"]]);
});
