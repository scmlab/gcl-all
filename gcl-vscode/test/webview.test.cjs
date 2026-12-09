const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");
const test = require("node:test");
const vm = require("node:vm");

const source = fs.readFileSync(
  path.join(__dirname, "../media/main.js"),
  "utf8",
);

function clickRedex(expressionData, redexPath, nested = false) {
  const messages = [];
  let onClick;
  let stopped = false;
  const redex = {
    dataset: { redex: redexPath },
    closest: () => ({ dataset: expressionData }),
    addEventListener: (event, listener) => {
      if (event === "click") onClick = listener;
    },
  };
  vm.runInNewContext(source, {
    acquireVsCodeApi: () => ({
      postMessage: (message) =>
        messages.push(JSON.parse(JSON.stringify(message))),
    }),
    document: {
      body: { dataset: { filePath: "test.gcl" } },
      querySelectorAll: (selector) =>
        selector === ".gcl-redex" ? [redex] : [],
    },
  });
  onClick({
    currentTarget: redex,
    target: nested ? { dataset: {} } : redex,
    stopPropagation: () => {
      stopped = true;
    },
  });
  assert.equal(stopped, true);
  assert.equal(messages.length, 1);
  return messages[0];
}

test("a root PO redex keeps the empty path and legacy PO request", () => {
  assert.deepEqual(clickRedex({ po: "0" }, ""), {
    action: "reduce",
    filePath: "test.gcl",
    po: 0,
    redex: [],
  });
});

test("a nested PO click uses the bound redex rather than its inner location span", () => {
  assert.deepEqual(clickRedex({ po: "2" }, "1,0", true), {
    action: "reduce",
    filePath: "test.gcl",
    po: 2,
    redex: [1, 0],
  });
});

for (const tag of ["SpecificationPrecondition", "SpecificationPostcondition"]) {
  test(`a ${tag} click carries its stable specification ID`, () => {
    const target = { tag, contents: 41 };
    assert.deepEqual(clickRedex({ target: JSON.stringify(target) }, "", true), {
      action: "reduce",
      filePath: "test.gcl",
      target,
      redex: [],
    });
  });
}

test("Proof sends the bound predicate without changing the button DOM", () => {
  const messages = [];
  let onClick;
  const button = {
    dataset: { pred: "x = 0" },
    disabled: false,
    addEventListener: (_, listener) => {
      onClick = listener;
    },
  };
  vm.runInNewContext(source, {
    acquireVsCodeApi: () => ({
      postMessage: (message) => messages.push(message),
    }),
    document: {
      body: { dataset: { filePath: "test.gcl" } },
      querySelectorAll: (selector) => (selector === ".proof" ? [button] : []),
    },
  });
  onClick({
    currentTarget: button,
    target: { dataset: {} },
    stopPropagation() {},
  });
  assert.equal(button.disabled, false);
  assert.equal(messages.length, 1);
  assert.equal(messages[0].action, "proof");
  assert.equal(messages[0].filePath, "test.gcl");
  assert.equal(messages[0].pred, "x = 0");
});
