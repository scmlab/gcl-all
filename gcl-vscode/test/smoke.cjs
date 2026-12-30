// Starts the packaged gcl with the packaged z3, the way the extension does, and
// checks one proof that holds and one that does not.
//   node test/smoke.cjs bin/gcl bin/z3
// Not part of test:node, because it needs both executables.
const { spawn } = require("node:child_process");
const path = require("node:path");
const { pathToFileURL } = require("node:url");

const [gcl, z3] = process.argv.slice(2).map((p) => path.resolve(p));
const uri = pathToFileURL(path.resolve("smoke.gcl")).href;
const text = `var x : Int
{ x > 0 }
x := x + 1
{ x > 1 }
x := x + 1
{ x > 5 }
`;
// More time than the default, so that a slow CI machine does not time out.
const settings = { SMTTimeoutMs: 10000 };

const server = spawn(gcl, [], { env: { ...process.env, SBV_Z3: z3 } });
let log = "";
server.stderr.on("data", (data) => (log += data));

function finish(error) {
  if (error) console.error(`${error}\n${log.slice(-3000)}`);
  else console.log("The packaged gcl and z3 work.");
  server.kill();
  process.exit(error ? 1 : 0);
}
server.on("error", (error) => finish(`Cannot start gcl: ${error.message}`));
server.on("exit", (code) => finish(`gcl exited with ${code}`));
// Writing to a gcl that has exited. The exit handler reports it.
server.stdin.on("error", () => {});
setTimeout(() => finish("No proof results after 60 seconds"), 60000);

function send(message) {
  const body = JSON.stringify({ jsonrpc: "2.0", ...message });
  server.stdin.write(
    `Content-Length: ${Buffer.byteLength(body)}\r\n\r\n${body}`,
  );
}

function receive(message) {
  if (message.id === 1 && !message.method) {
    send({ method: "initialized", params: {} });
    const textDocument = { uri, languageId: "gcl", version: 1, text };
    send({ method: "textDocument/didOpen", params: { textDocument } });
  } else if (message.method === "gcl/update") {
    const results = message.params.pos.map((po) => po.smtResult);
    console.log(results);
    const ok =
      results.length === 2 &&
      results[0] === "Q.E.D." &&
      /^Falsifiable/.test(results[1]);
    finish(ok ? null : "Unexpected proof results");
  } else if (message.method && message.id !== undefined) {
    // The server asks for the settings again with workspace/configuration.
    const items = message.params?.items;
    send({ id: message.id, result: items ? items.map(() => settings) : null });
  }
}

let buffer = Buffer.alloc(0);
server.stdout.on("data", (data) => {
  buffer = Buffer.concat([buffer, data]);
  for (;;) {
    const start = buffer.indexOf("\r\n\r\n") + 4;
    if (start < 4) return;
    const end =
      start +
      Number(
        /Content-Length: (\d+)/i.exec(buffer.toString("latin1", 0, start))[1],
      );
    if (buffer.length < end) return;
    const message = JSON.parse(buffer.toString("utf8", start, end));
    buffer = buffer.subarray(end);
    receive(message);
  }
});
send({
  id: 1,
  method: "initialize",
  params: {
    processId: process.pid,
    rootUri: null,
    capabilities: { workspace: { configuration: true } },
    initializationOptions: settings,
  },
});
