const vscode = acquireVsCodeApi();

// The file this page shows. Every action names it, so a click is applied to
// this file even if the panel has moved on to another file meanwhile.
const filePath = document.body.dataset.filePath;

/**
 * @type {EventListener}
 */
function handleReduce(event) {
  event.stopPropagation();

  const el = event.currentTarget;

  const redex =
    el.dataset.redex === "" ? [] : el.dataset.redex.split(",").map(Number);
  const expression = el.closest(".gcl-expr");
  const target = expression.dataset.target;

  vscode.postMessage({
    action: "reduce",
    filePath,
    ...(target
      ? { target: JSON.parse(target) }
      : { po: Number(expression.dataset.po) }),
    redex,
  });
}

const redexes = document.querySelectorAll(".gcl-redex");

for (const redex of redexes) {
  redex.addEventListener("click", handleReduce);
}

/**
 * @type {EventListener}
 */
function handleProof(event) {
  event.stopPropagation();

  const el = event.currentTarget;

  const pred = el.dataset.pred;

  vscode.postMessage({
    action: "proof",
    filePath,
    pred,
  });
}

const proofes = document.querySelectorAll(".proof");

for (const proof of proofes) {
  proof.addEventListener("click", handleProof);
}
