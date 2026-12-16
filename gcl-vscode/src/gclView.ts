import * as path from "path";
import * as vscode from "vscode";
import { ClientFileState } from "./data/FileState";
import renderError from "./components/FileState/ErrorSection";
import renderProofObligation from "./components/FileState/ProofObligation";
import renderWarning from "./components/FileState/WarningSection";
import renderSpecification from "./components/FileState/Specification";
import renderHole from "./components/FileState/Hole";
import renderGlobalProps from "./components/FileState/GlobalProp";
import { WebviewMessage } from "./data/Webview";

// The GCL panel: a webview view in the Secondary Side Bar. VS Code owns its
// lifecycle. It resolves the view when the view is first shown, disposes it
// when the user removes it, and resolves a new one when it is shown again.
// We remember what the panel shows and render it into whichever view exists.
export class GclView implements vscode.WebviewViewProvider {
  static readonly viewType = "gcl.view";
  static readonly titleLabel = "GCL";
  private view: vscode.WebviewView | undefined;
  private readonly cssPath: vscode.Uri;
  private readonly jsPath: vscode.Uri;
  // The file whose state the panel shows, or will show once VS Code
  // resolves the view.
  shownFile: string | undefined;

  constructor(
    context: vscode.ExtensionContext,
    private readonly onMessage: (message: WebviewMessage) => unknown,
    // Asked to fill a newly resolved view; it should call rerender.
    private readonly onResolve: () => void,
  ) {
    this.cssPath = vscode.Uri.joinPath(
      context.extensionUri,
      "media",
      "styles.css",
    );
    this.jsPath = vscode.Uri.joinPath(context.extensionUri, "media", "main.js");
  }

  resolveWebviewView(view: vscode.WebviewView): void {
    this.view = view;
    view.webview.options = { enableScripts: true };
    const messageListener = view.webview.onDidReceiveMessage(this.onMessage);
    view.onDidDispose(() => {
      messageListener.dispose();
      // A new view may already have been resolved in its place.
      if (this.view === view) this.view = undefined;
    });
    view.webview.html = renderPlaceholder(noFile);
    this.onResolve();
  }

  // Whether the view is on screen.
  get visible(): boolean {
    return this.view?.visible ?? false;
  }

  // Show no file, e.g. after the shown one is closed and the server has
  // forgotten it, so that its actions are no longer offered.
  clear(): void {
    this.shownFile = undefined;
    if (this.view) this.view.webview.html = renderPlaceholder(noFile);
  }

  // Name a file whose first results are on their way, rather than keep
  // showing another file's obligations as if they were this file's.
  showPending(filePath: string): void {
    this.shownFile = filePath;
    if (!this.view) return; // Rendered by onResolve when VS Code resolves it.
    this.view.webview.html = renderPlaceholder(
      `Waiting for the results of ${path.basename(filePath)}…`,
    );
  }

  rerender(filePath: string, clientState: ClientFileState): void {
    this.shownFile = filePath;
    if (!this.view) return; // Rendered by onResolve when VS Code resolves it.
    const webview = this.view.webview;
    webview.html = renderClientFileState(
      filePath,
      clientState,
      webview.cspSource,
      webview.asWebviewUri(this.cssPath),
      webview.asWebviewUri(this.jsPath),
    );
  }
}

const noFile = "Open or switch to a GCL file to see its results.";

function renderPlaceholder(message: string): string {
  return /* html */ `
    <!DOCTYPE html>
    <html lang="en">
      <head>
        <title>${GclView.titleLabel}</title>
        <meta charset="UTF-8">
        <meta name="viewport" content="width=device-width, initial-scale=1.0">
        <meta
          http-equiv="Content-Security-Policy"
          content="default-src 'none'; style-src 'unsafe-inline'"
        />
      </head>
      <body>
        <p style="color: var(--vscode-descriptionForeground)">
          ${escapeHtml(message)}
        </p>
      </body>
    </html>
  `;
}

function escapeHtml(value: string): string {
  return value
    .replace(/&/g, "&amp;")
    .replace(/"/g, "&quot;")
    .replace(/</g, "&lt;")
    .replace(/>/g, "&gt;");
}

function renderClientFileState(
  filePath: string,
  clientState: ClientFileState,
  cspSource: string,
  cssUri: vscode.Uri,
  jsUri: vscode.Uri,
): string {
  return /* html */ `
    <!DOCTYPE html>
    <html lang="en">
      <head>
        <title>${GclView.titleLabel}</title>
        <meta charset="UTF-8">
        <meta name="viewport" content="width=device-width, initial-scale=1.0">
        <meta
          http-equiv="Content-Security-Policy"
          content="default-src 'none'; img-src ${cspSource} https:; script-src ${cspSource}; style-src 'unsafe-inline' ${cspSource};"
        />

        <link href="${cssUri}" rel="stylesheet">
      </head>
      <body data-file-path="${escapeHtml(filePath)}">
        ${clientState.errors.map(renderError).join("")}
        ${clientState.warnings.map(renderWarning).join("")}
        ${clientState.holes.map(renderHole).join("")}
        ${renderGlobalProps(clientState.globalProps)}
        ${clientState.specs.map(renderSpecification).join("")}
        ${clientState.pos.map(renderProofObligation).join("")}

        <script src="${jsUri}"></script>
      </body>
    </html>
  `;
}
