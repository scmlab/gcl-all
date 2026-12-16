import * as vscode from "vscode";
import { ClientFileState } from "./data/FileState";
import renderError from "./components/FileState/ErrorSection";
import renderProofObligation from "./components/FileState/ProofObligation";
import renderWarning from "./components/FileState/WarningSection";
import renderSpecification from "./components/FileState/Specification";
import renderHole from "./components/FileState/Hole";
import renderGlobalProps from "./components/FileState/GlobalProp";

export class Welcome {
  constructor() {}
}

export class GclPanel {
  static readonly titleLabel = "GCL";
  panel: vscode.WebviewPanel;
  cssUri: vscode.Uri;
  jsUri: vscode.Uri;
  // The file whose state the panel shows, if any.
  shownFile: string | undefined;

  constructor(context: vscode.ExtensionContext) {
    this.panel = vscode.window.createWebviewPanel(
      "gcl",
      GclPanel.titleLabel,
      { preserveFocus: true, viewColumn: vscode.ViewColumn.Two },
      { enableScripts: true },
    );

    this.cssUri = this.panel.webview.asWebviewUri(
      vscode.Uri.joinPath(context.extensionUri, "media", "styles.css"),
    );
    this.jsUri = this.panel.webview.asWebviewUri(
      vscode.Uri.joinPath(context.extensionUri, "media", "main.js"),
    );
  }
  show(html: string): void {
    this.panel.webview.html = html;
  }
  rerender(filePath: string, clientState: ClientFileState): void {
    this.shownFile = filePath;
    this.panel.webview.html = renderClientFileState(
      filePath,
      clientState,
      this.panel.webview.cspSource,
      this.cssUri,
      this.jsUri,
    );
  }
  // Show either the welcome page or sections (likely from the LSP server).
  showLoading(extPath: string): void {
    this.panel.webview.html = renderLoading(extPath);
  }
}

function renderLoading(extPath: string): string {
  return /* html */ `
    <!DOCTYPE html>
    <html lang="en">
      <head>
        <title>${GclPanel.titleLabel}</title>
        <meta charset="UTF-8">
        <meta name="viewport" content="width=device-width, initial-scale=1.0">
        <meta
          http-equiv="Content-Security-Policy"
          content="default-src 'none'; style-src 'unsafe-inline'"
        />
      </head>
      <body>
        <h2 style="
          color: var(--vscode-foreground);
          background-color: var(--vscode-sideBar-background)
        ">Loading</h2>
      </body>
    </html>
  `;
}

function escapeAttribute(value: string): string {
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
        <title>${GclPanel.titleLabel}</title>
        <meta charset="UTF-8">
        <meta name="viewport" content="width=device-width, initial-scale=1.0">
        <meta
          http-equiv="Content-Security-Policy"
          content="default-src 'none'; img-src ${cspSource} https:; script-src ${cspSource}; style-src 'unsafe-inline' ${cspSource};"
        />

        <link href="${cssUri}" rel="stylesheet">
      </head>
      <body data-file-path="${escapeAttribute(filePath)}">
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
