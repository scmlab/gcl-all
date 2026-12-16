// The module 'vscode' contains the VS Code extensibility API
// Import the module and reference it with the alias vscode in your code below
import * as vscode from "vscode";
import { executeOnGclEditor } from "./utils";
import {
  start,
  stop,
  restart,
  sendRequest,
  onFileStateNotification,
} from "./client";
import { GclView } from "./gclView";
import { IHole, ISpecification, ClientFileState } from "./data/FileState";
import path from "path";
import { WebviewMessage } from "./data/Webview";
import { ProofState } from "./proofState";

// workspaceState key: the panel has been shown automatically in this workspace.
const panelAutoShownKey = "gcl.panelAutoShown";

export async function activate(context: vscode.ExtensionContext) {
  console.log("activating gcl-vscode");

  // Persists for the extension lifetime (activate is called once per session).
  // Keyed by filePath; entries are added/updated on gcl/update notifications.
  const fileStateMap = new Map<string, ClientFileState>();
  const proofState = new ProofState();

  // Displays pre- and post- conditions as inline hints around specs
  // TODO: Fully display long inlay hints.
  // ^^^^^ P.S. This doesn't seem to be solvable with the current VSCode version. We have to wait.
  const inlayHintsEmitter = new vscode.EventEmitter<void>();
  const inlayHintsDisposable = vscode.languages.registerInlayHintsProvider(
    { scheme: "file", language: "gcl" },
    {
      onDidChangeInlayHints: inlayHintsEmitter.event,
      provideInlayHints(document, visableRange, token): vscode.InlayHint[] {
        let filePath: string = document.uri.fsPath;
        const clientState: ClientFileState | undefined =
          fileStateMap.get(filePath);

        if (clientState === undefined) return [];

        const inlayHints = clientState.specs.flatMap((spec: ISpecification) => {
          const start = new vscode.Position(
            spec.specRange.start.line,
            spec.specRange.start.character,
          );
          const end = new vscode.Position(
            spec.specRange.end.line,
            spec.specRange.end.character,
          );
          if (visableRange.contains(start) || visableRange.contains(end)) {
            const preConditionHint = new vscode.InlayHint(
              start.translate(0, 2),
              `${spec.preCondition}`,
            );
            preConditionHint.paddingLeft = true;
            const postConditionHint = new vscode.InlayHint(
              end,
              `${spec.postCondition}`,
            );
            postConditionHint.paddingLeft = true;
            return [preConditionHint, postConditionHint];
          }
          return [];
        });

        inlayHints.push(
          ...clientState.holes.flatMap((hole: IHole) => {
            const holeRange = hole.holeRange;
            const start = new vscode.Position(
              holeRange.start.line,
              holeRange.start.character,
            );
            const end = new vscode.Position(
              holeRange.end.line,
              holeRange.end.character,
            );
            if (visableRange.contains(start) || visableRange.contains(end)) {
              const preConditionHint = new vscode.InlayHint(
                end.translate(0, -2),
                `${hole.holeID}`,
              );
              preConditionHint.paddingLeft = true;
              return [preConditionHint];
            }

            return [];
          }),
        );

        return inlayHints;
      },
    },
  );
  context.subscriptions.push(inlayHintsDisposable);

  const gclView = new GclView(context, handleWebviewMessage, () => {
    // A new view shows the active GCL file, else what it showed before, else
    // another visible GCL file, else that there is none.
    const filePath =
      gclFileOf(vscode.window.activeTextEditor) ??
      gclView.shownFile ??
      visibleGclFile();
    if (filePath) showFile(filePath);
    else gclView.clear();
  });
  // Registered before any await, so that a view VS Code restores at startup
  // finds its provider.
  context.subscriptions.push(
    vscode.window.registerWebviewViewProvider(GclView.viewType, gclView),
  );
  function renderFileState(filePath: string) {
    const state = fileStateMap.get(filePath);
    if (state)
      gclView.rerender(filePath, proofState.forDisplay(filePath, state));
  }
  // Show a file's results, or that they are on their way.
  function showFile(filePath: string) {
    if (fileStateMap.has(filePath)) renderFileState(filePath);
    else gclView.showPending(filePath);
  }
  // Refresh the panel only if it still shows this file.
  function renderShownFile(filePath: string) {
    if (gclView.shownFile === filePath) renderFileState(filePath);
  }

  // Show the panel without taking focus.
  function showPanel() {
    return vscode.commands.executeCommand(`${GclView.viewType}.open`, {
      preserveFocus: true,
    });
  }
  // Show the panel as gcl-vscode.panel.autoShow says. With "once" it is shown
  // the first time a GCL file is active in a workspace; afterwards VS Code
  // restores the user's layout, so hiding the panel sticks. No caller waits
  // for it, so it logs its own failure, and a call made while another one
  // runs returns at once.
  let autoShowing = false;
  async function autoShowPanel() {
    if (autoShowing) return;
    autoShowing = true;
    try {
      const mode = vscode.workspace
        .getConfiguration("gcl-vscode")
        .get<string>("panel.autoShow", "once");
      if (mode === "never") return;
      if (mode === "once" && context.workspaceState.get(panelAutoShownKey))
        return;
      if (!gclView.visible) await showPanel();
      // Marked only once the panel is shown: after a failure, the next GCL
      // file tries again.
      if (mode === "once")
        await context.workspaceState.update(panelAutoShownKey, true);
    } catch (error) {
      console.error("Failed to show the GCL panel:", error);
    } finally {
      autoShowing = false;
    }
  }
  if (gclFileOf(vscode.window.activeTextEditor)) autoShowPanel();

  // Show the file of the active editor, whether a tab or another editor group
  // made it active. Tab events miss the latter, and also report changes to
  // tabs in the background.
  const activeEditorDisposable = vscode.window.onDidChangeActiveTextEditor(
    (editor) => {
      const filePath = gclFileOf(editor);
      if (!filePath) return;
      showFile(filePath);
      autoShowPanel();
    },
  );
  context.subscriptions.push(activeEditorDisposable);

  // Fill an empty panel when a GCL file comes into view without becoming
  // active, e.g. when the tab in front of it in another group closes. A
  // hidden view is filled too: VS Code does not resolve it again when shown.
  const visibleEditorsDisposable = vscode.window.onDidChangeVisibleTextEditors(
    () => {
      if (gclView.shownFile !== undefined) return;
      const filePath = visibleGclFile();
      if (filePath) showFile(filePath);
    },
  );
  context.subscriptions.push(visibleEditorsDisposable);

  const showPanelDisposable = vscode.commands.registerCommand(
    "gcl.showPanel",
    showPanel,
  );
  context.subscriptions.push(showPanelDisposable);

  const closeDocDisposable = vscode.workspace.onDidCloseTextDocument(
    (document) => {
      // Closing a git: copy of a file, such as the old side of a diff, leaves
      // the file open.
      if (!isGclFile(document)) return;
      const filePath = document.uri.fsPath;
      fileStateMap.delete(filePath);
      proofState.forget(filePath);
      // The server forgets it too: its page's actions would fail. Show
      // another visible GCL file instead, if there is one. Skip the closed
      // file itself: VS Code closes a document whose language changes while
      // its editor stays open.
      if (gclView.shownFile === filePath) {
        const next = visibleGclFile(filePath);
        if (next) showFile(next);
        else gclView.clear();
      }
    },
  );
  context.subscriptions.push(closeDocDisposable);

  // request gcl/reload
  const reloadDisposable = vscode.commands.registerCommand(
    "gcl.reload",
    () =>
      executeOnGclEditor(async (editor) => {
        const filePath = editor.document.uri.fsPath;
        await sendRequest("gcl/reload", { filePath: filePath });
      }),
  );
  context.subscriptions.push(reloadDisposable);

  // refine gcl/refine
  const refineDisposable = vscode.commands.registerCommand(
    "gcl.refine",
    () =>
      executeOnGclEditor(async (editor) => {
        const filePath = editor.document.uri.fsPath;
        await sendRequest("gcl/refine", {
          filePath: filePath,
          line: editor.selection.start.line, // 0-based
          character: editor.selection.start.character, // 0-based
        });
      }),
  );
  context.subscriptions.push(refineDisposable);

  await start(context);

  // restart server command
  const restartDisposable = vscode.commands.registerCommand(
    "gcl.restartServer",
    async () => {
      try {
        // No success popup here: the server itself announces
        // "GCL Server Initialized." once it is back up.
        await restart();
      } catch (e: any) {
        vscode.window.showErrorMessage(
          "Failed to restart GCL server: " + e.message,
        );
      }
    },
  );
  context.subscriptions.push(restartDisposable);

  // request gcl/debug
  const debugDisposable = vscode.commands.registerCommand(
    "gcl.debug",
    () =>
      executeOnGclEditor(async (editor) => {
        const filePath = editor.document.uri.fsPath;
        await sendRequest("gcl/debug", { filePath: filePath });
      }),
  );
  context.subscriptions.push(debugDisposable);

  const outputChannel = vscode.window.createOutputChannel("GCL");
  context.subscriptions.push(outputChannel);

  // notification gcl/update
  const updateNotificationHandlerDisposable = onFileStateNotification(
    async ({
      filePath,
      loadDocumentVersion,
      errors,
      holes,
      specs,
      pos,
      warnings,
      globalProps,
    }) => {
      const timestamp = new Date().toLocaleString();
      outputChannel.appendLine(
        `[${timestamp}] Received update for ${filePath}:`,
      );
      outputChannel.appendLine(JSON.stringify({ specs }, null, 2));

      // Closing a file, or switching it to another language, does not stop a
      // load of it that is under way: its results can arrive afterwards, even
      // after a reopen. They describe text that is gone. Kept, they would
      // outlive the file, and their version would hide later insertions from
      // ProofState.
      const document = findGclDocument(filePath);
      if (!document) return;
      // A reopened document can count its versions from 1 again, e.g. when
      // its file changed while it was closed: a load of a later version than
      // it has came from before the close.
      if (
        loadDocumentVersion !== null &&
        loadDocumentVersion > document.version
      )
        return;

      let newClientFileState: ClientFileState = {
        errors,
        holes,
        specs,
        pos,
        warnings,
        globalProps,
      };

      fileStateMap.set(filePath, newClientFileState);
      if (errors.length === 0 && loadDocumentVersion !== null) {
        proofState.loaded(filePath, loadDocumentVersion);
      }
      // Show the active editor's file, or refresh the file already shown
      // (e.g. after a reduce while a non-GCL editor is active), or fill an
      // empty panel with a visible file. A late update for any other file is
      // kept in fileStateMap, and shown once its editor is active.
      const active = vscode.window.activeTextEditor?.document === document;
      const visible = vscode.window.visibleTextEditors.some(
        (editor) => editor.document === document,
      );
      const shown = gclView.shownFile;
      if (active || shown === filePath || (shown === undefined && visible)) {
        renderFileState(filePath);
      }
      if (active) autoShowPanel();
      await updateInlayHints(newClientFileState);

      async function updateInlayHints(newClientFileState: ClientFileState) {
        inlayHintsEmitter.fire();
      }
    },
  );
  context.subscriptions.push(updateNotificationHandlerDisposable);

  async function handleWebviewMessage(message: WebviewMessage) {
    // Act on the file of the page the message came from, not on whichever
    // GCL editor looks current: the page can be one already replaced, or
    // stay on its file while another editor is active. Drop a click for a
    // file that is no longer open as GCL: the server no longer has it.
    const filePath = message.filePath;
    const document = findGclDocument(filePath);
    if (!document) return;

    switch (message.action) {
      case "reduce":
        await sendRequest("gcl/reduce", message);
        return;
      case "proof": {
        if (!proofState.begin(filePath, message.pred)) return;
        renderShownFile(filePath);
        let applied = false;
        try {
          const editor = await editorFor(document);
          applied = await insertProofBlock(editor, message.pred);
          if (applied) {
            proofState.inserted(
              filePath,
              message.pred,
              editor.document.version,
            );
            await vscode.window.showTextDocument(editor.document, {
              viewColumn: editor.viewColumn,
              preserveFocus: false,
            });
          } else {
            proofState.cancel(filePath, message.pred);
          }
        } catch (error) {
          if (!applied) proofState.cancel(filePath, message.pred);
          vscode.window.showErrorMessage(`Proof action failed: ${error}`);
        } finally {
          renderShownFile(filePath);
        }
        return;
      }
    }
  }
}

// Whether the server checks this document: GCL in a file on disk. A git:
// copy, such as the old side of a diff, has the same fsPath but is not the
// file. Switching a file to another language closes it for the server.
function isGclFile(document: vscode.TextDocument): boolean {
  return document.uri.scheme === "file" && document.languageId === "gcl";
}

// The open document of the GCL file at this path, if any.
function findGclDocument(filePath: string): vscode.TextDocument | undefined {
  return vscode.workspace.textDocuments.find(
    (doc) => isGclFile(doc) && doc.uri.fsPath === filePath,
  );
}

// The path of the editor's document if it is a GCL file on disk.
function gclFileOf(editor: vscode.TextEditor | undefined): string | undefined {
  return editor && isGclFile(editor.document)
    ? editor.document.uri.fsPath
    : undefined;
}

// The GCL file of a visible editor, the active one first, other than except.
function visibleGclFile(except?: string): string | undefined {
  return [vscode.window.activeTextEditor, ...vscode.window.visibleTextEditors]
    .map(gclFileOf)
    .find((filePath) => filePath !== undefined && filePath !== except);
}

// A visible editor of the document. A hidden document (e.g. behind another
// tab) is shown in the group of its tab, else in the first editor group.
async function editorFor(
  document: vscode.TextDocument,
): Promise<vscode.TextEditor> {
  const visible = vscode.window.visibleTextEditors.find(
    (editor) => editor.document === document,
  );
  if (visible) return visible;
  const { scheme, fsPath } = document.uri;
  const group = vscode.window.tabGroups.all.find((candidate) =>
    candidate.tabs.some(
      (tab) =>
        tab.input instanceof vscode.TabInputText &&
        tab.input.uri.scheme === scheme &&
        tab.input.uri.fsPath === fsPath,
    ),
  );
  return vscode.window.showTextDocument(document, {
    viewColumn: group?.viewColumn ?? vscode.ViewColumn.One,
    preserveFocus: true,
  });
}

async function insertProofBlock(
  editor: vscode.TextEditor,
  pred: string,
): Promise<boolean> {
  const document = editor.document;
  const lastLine = document.lineAt(document.lineCount - 1);

  const proofBlock = `\n{-#\n${pred}\n---\n\n#-}\n`;

  return editor.edit((builder) => {
    builder.insert(lastLine.range.end, proofBlock);
  });
}

export async function deactivate() {
  console.log("deactivating gcl-vscode");
  try {
    await stop();
  } catch (e: any) {
    console.error("Error stopping client", e);
  }
}
