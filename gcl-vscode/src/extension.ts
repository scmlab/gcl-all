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
import { GclPanel } from "./gclPanel";
import { IHole, ISpecification, ClientFileState } from "./data/FileState";
import path from "path";
import { WebviewMessage } from "./data/Webview";
import { ProofState } from "./proofState";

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

  const gclPanel = new GclPanel(context);
  function renderFileState(filePath: string) {
    const state = fileStateMap.get(filePath);
    if (state)
      gclPanel.rerender(filePath, proofState.forDisplay(filePath, state));
  }
  // Refresh the panel only if it still shows this file.
  function renderShownFile(filePath: string) {
    if (gclPanel.shownFile === filePath) renderFileState(filePath);
  }

  gclPanel.showLoading(context.extensionPath);
  // We prevent focusing on the panel instead of the text editor.
  vscode.commands.executeCommand("workbench.action.focusFirstEditorGroup");

  // When switching tabs to a .gcl file, display the corresponding state in gclPanel
  const changeTabDisposable = vscode.window.tabGroups.onDidChangeTabs(
    (event: vscode.TabChangeEvent) => {
      if (event.changed.length < 1) return;
      const changedTab: vscode.Tab = event.changed[0];
      const isFileTab: boolean = "uri" in (changedTab.input as any);
      if (isFileTab) {
        const filePath = (changedTab.input as { uri: vscode.Uri }).uri.fsPath;
        renderFileState(filePath);
      }
    },
  );
  context.subscriptions.push(changeTabDisposable);

  // Keep the GCL panel's editor group clear of text editors.
  // The panel is a webview that shares an editor group with text editors
  // (created in ViewColumn.Two). If focus is on the panel and the user
  // double-clicks a file in the explorer, VS Code opens that file in the
  // active group, i.e. right next to the panel, instead of in the left
  // editor group. When we detect a text editor landing in the panel's group,
  // move it back to the first group. Moving it changes its viewColumn so this
  // handler won't fire again for it (no infinite loop).
  const keepPanelGroupClearDisposable =
    vscode.window.onDidChangeActiveTextEditor((editor) => {
      if (!editor) return;
      const panelColumn = gclPanel.panel.viewColumn;
      if (panelColumn !== undefined && editor.viewColumn === panelColumn) {
        vscode.commands.executeCommand(
          "workbench.action.moveEditorToFirstGroup",
        );
      }
    });
  context.subscriptions.push(keepPanelGroupClearDisposable);

  const closeDocDisposable = vscode.workspace.onDidCloseTextDocument(
    (document) => {
      // Closing a git: copy of a file, such as the old side of a diff, leaves
      // the file open.
      if (!isGclFile(document)) return;
      fileStateMap.delete(document.uri.fsPath);
      proofState.forget(document.uri.fsPath);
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
      // (e.g. after a reduce while the panel has focus). A late update for
      // any other file is kept in fileStateMap and shown on its tab.
      if (
        vscode.window.activeTextEditor?.document === document ||
        gclPanel.shownFile === filePath
      ) {
        renderFileState(filePath);
      }
      await updateInlayHints(newClientFileState);

      async function updateInlayHints(newClientFileState: ClientFileState) {
        inlayHintsEmitter.fire();
      }
    },
  );
  context.subscriptions.push(updateNotificationHandlerDisposable);

  gclPanel.panel.webview.onDidReceiveMessage(
    async (message: WebviewMessage) => {
      // Act on the file of the page the message came from, not on whichever
      // GCL editor looks current: that guess can be another file, such as
      // the editor focused last or, once the panel has focus, the first
      // visible one. Drop a click for a file that is no longer open as GCL:
      // the server no longer has it.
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
    },
    undefined,
    context.subscriptions,
  );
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

// A visible editor of the document. A hidden document (e.g. behind another
// tab) is shown in the first editor group, which is usually not the panel's.
async function editorFor(
  document: vscode.TextDocument,
): Promise<vscode.TextEditor> {
  const visible = vscode.window.visibleTextEditors.find(
    (editor) => editor.document === document,
  );
  return (
    visible ??
    vscode.window.showTextDocument(document, {
      viewColumn: vscode.ViewColumn.One,
      preserveFocus: true,
    })
  );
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
