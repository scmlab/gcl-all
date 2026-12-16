const assert = require("node:assert/strict");
const test = require("node:test");
const manifest = require("../package.json");

test("the GCL panel is a webview view in the Secondary Side Bar", () => {
  const { viewsContainers, views, commands, configuration } =
    manifest.contributes;
  assert.deepEqual(
    viewsContainers.secondarySidebar.map((c) => c.id),
    ["gcl"],
  );
  // src/gclView.ts registers its provider under this id.
  assert.deepEqual(views.gcl, [
    { type: "webview", id: "gcl.view", name: "GCL" },
  ]);
  assert.ok(commands.some((c) => c.command === "gcl.showPanel"));
  const autoShow = configuration[0].properties["gcl-vscode.panel.autoShow"];
  assert.deepEqual(autoShow.enum, ["once", "always", "never"]);
  assert.equal(autoShow.default, "once");
  // VS Code 1.104 and 1.105 reject secondarySidebar view containers outside
  // the contribSecondarySidebar API proposal; 1.106 accepts them.
  const minor = /^\^1\.(\d+)\./.exec(manifest.engines.vscode)?.[1];
  assert.ok(Number(minor) >= 106, manifest.engines.vscode);
});
