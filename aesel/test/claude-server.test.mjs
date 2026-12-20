import assert from "node:assert/strict";
import { mkdtempSync, readFileSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import path from "node:path";
import test from "node:test";
import { fileURLToPath } from "node:url";
import { ClaudeServer, DEFAULT_CLAUDE_MODEL } from "../src/claude-server.mjs";

const directory = path.dirname(fileURLToPath(import.meta.url));
const fake = path.join(directory, "fake-claude-cli.mjs");

// A flag's value, or undefined when the flag is not there. Reaching for
// `argv.indexOf(name) + 1` instead reads argv[0] on a missing flag and
// compares against "--print", which fails in a way that names the wrong cause.
function flagIn(argv, name) {
  const index = argv.indexOf(name);
  return index < 0 ? undefined : argv[index + 1];
}

// Every spawn that recorded itself, oldest first.
function launches(argvFile) {
  const raw = readFileSync(argvFile, "utf8");
  const lines = raw.split("\n").filter(Boolean).map((line) => JSON.parse(line));
  return { raw, lines, argvs: lines.map((line) => line.argv) };
}

function scratch() {
  const root = mkdtempSync(path.join(tmpdir(), "aesthetic-claude-"));
  return { root, cleanup: () => rmSync(root, { recursive: true, force: true }) };
}

function bridge(t, options = {}) {
  const engine = new ClaudeServer({
    cwd: directory,
    command: process.execPath,
    args: [fake],
    ...options,
  });
  t.after(() => engine.close());
  return engine;
}

test("drives a turn, streams text, and routes the approval to the interface", async (t) => {
  const { root, cleanup } = scratch();
  const decisionFile = path.join(root, "decision.json");
  const engine = bridge(t, { environment: { FAKE_CLAUDE_DECISION: decisionFile } });

  const deltas = [];
  const codeDeltas = [];
  const items = [];
  const completed = new Promise((resolve) => {
    engine.on("notification", ({ method, params }) => {
      if (method === "item/agentMessage/delta") deltas.push(params.delta);
      if (method === "item/modelCode/delta") codeDeltas.push(params.delta);
      if (method === "item/started") items.push(params.item);
      if (method === "item/completed") items.push(params.item);
      if (method === "turn/completed") resolve(params.turn.status);
    });
  });
  engine.on("request", (request) => engine.respond(request.id, { decision: "accept" }));

  const connection = await engine.connect();
  // The bridge is ready on the handshake, before the CLI has opened a turn,
  // so the thread is named by the id the launch minted.
  assert.match(connection.thread.id, /^[0-9a-f-]{36}$/);
  assert.equal(connection.thread.id, engine.threadId);
  assert.equal(connection.model, DEFAULT_CLAUDE_MODEL);

  const turn = await engine.startTurn("make a piece");
  assert.equal(turn.turn.status, "inProgress");
  assert.equal(await completed, "completed");
  assert.equal(deltas.join(""), "Writing the piece.");
  assert.deepEqual(codeDeltas,['{"content":"// hi"}']);

  // The interface follows the piece through fileChange items.
  const started = items.find((item) => item.type === "fileChange");
  assert.deepEqual(started.changes, [{ path: "/tmp/piece.mjs" }]);
  assert.equal(items.at(-1).status, "completed");

  assert.deepEqual(JSON.parse(readFileSync(decisionFile, "utf8")).behavior, "allow");
  cleanup();
});

test("a declined approval fails the item rather than the turn", async (t) => {
  const engine = bridge(t);
  const items = [];
  const completed = new Promise((resolve) => {
    engine.on("notification", ({ method, params }) => {
      if (method === "item/completed") items.push(params.item);
      if (method === "turn/completed") resolve(params.turn.status);
    });
  });
  engine.on("request", (request) => engine.respond(request.id, { decision: "decline" }));

  await engine.connect();
  await engine.startTurn("make a piece");
  assert.equal(await completed, "completed");
  assert.equal(items.at(-1).status, "failed");
});

test("accept-for-session pins the suggested rules to the session, never to disk", async (t) => {
  const { root, cleanup } = scratch();
  const decisionFile = path.join(root, "decision.json");
  const engine = bridge(t, { environment: { FAKE_CLAUDE_DECISION: decisionFile } });
  const completed = new Promise((resolve) => {
    engine.on("notification", ({ method, params }) => {
      if (method === "turn/completed") resolve(params.turn.status);
    });
  });
  engine.on("request", (request) => engine.respond(request.id, { decision: "acceptForSession" }));

  await engine.connect();
  await engine.startTurn("make a piece");
  await completed;

  const decision = JSON.parse(readFileSync(decisionFile, "utf8"));
  assert.equal(decision.behavior, "allow");
  assert.equal(decision.updatedPermissions.length, 1);
  assert.equal(decision.updatedPermissions[0].destination, "session");
  cleanup();
});

test("the launch carries the approval contract and the workspace", async (t) => {
  const { root, cleanup } = scratch();
  const argvFile = path.join(root, "argv.json");
  const engine = bridge(t, {
    developerInstructions: "piece rules",
    environment: { FAKE_CLAUDE_ARGV: argvFile },
  });
  await engine.connect();
  const record = launches(argvFile);
  assert.equal(record.lines.length, 1, `expected one spawn, got:\n${record.raw}`);
  const argv = record.argvs[0];
  const flag = (name) => flagIn(argv, name);

  assert.equal(flag("--model"), DEFAULT_CLAUDE_MODEL);
  // Without this the CLI has nobody to ask and denies every prompt itself.
  assert.equal(flag("--permission-prompt-tool"), "stdio");
  assert.equal(flag("--permission-prompts"), "host");
  assert.equal(flag("--permission-mode"), "manual");
  // The user's own allow-lists, hooks and MCP servers stay out of a session.
  assert.equal(flag("--setting-sources"), "");
  assert.ok(argv.includes("--strict-mcp-config"));
  for (const tool of ["WebFetch", "WebSearch", "Task"]) assert.ok(argv.includes(tool));
  // aesel's own read-only tools are the one MCP server let through, pre-allowed.
  const mcp = JSON.parse(flag("--mcp-config"));
  assert.equal(mcp.mcpServers.ac.command, process.execPath);
  assert.ok(mcp.mcpServers.ac.args[0].endsWith("tools.mjs"));
  assert.deepEqual(mcp.mcpServers.ac.args.slice(1), ["--cwd", directory]);
  assert.equal(flag("--allowedTools"), "mcp__ac");
  assert.equal(flag("--add-dir"), directory);
  assert.equal(flag("--append-system-prompt"), "piece rules");
  assert.ok(argv.includes("--session-id"));
  assert.ok(!argv.includes("--resume"));
  cleanup();
});

test("resuming names the thread instead of minting one", async (t) => {
  const { root, cleanup } = scratch();
  const argvFile = path.join(root, "argv.json");
  const threadId = "00000000-0000-0000-0000-000000000001";
  const engine = bridge(t, { resumeThreadId: threadId, environment: { FAKE_CLAUDE_ARGV: argvFile } });
  const completed = new Promise((resolve) => {
    engine.on("notification", ({ method, params }) => {
      if (method === "turn/completed") resolve(params.turn.status);
    });
  });
  engine.on("request", (request) => engine.respond(request.id, { decision: "accept" }));

  await engine.connect();
  const record = launches(argvFile);
  assert.equal(record.lines.length, 1, `expected one spawn, got:\n${record.raw}`);
  const argv = record.argvs[0];
  assert.equal(flagIn(argv, "--resume"), threadId, `argv was:\n${record.raw}`);
  assert.ok(!argv.includes("--session-id"));

  // Take a turn before reading the id back. `system/init` arrives with the
  // turn, and it is what revises the thread id — asserting straight after
  // connect() races that message and can pass without ever seeing it.
  await engine.startTurn("carry on");
  assert.equal(await completed, "completed");
  assert.equal(engine.threadId, threadId, "a resumed thread keeps its id");
  cleanup();
});

test("an interrupted turn reads as interrupted, not as a failure", async (t) => {
  const engine = bridge(t);
  const completed = new Promise((resolve) => {
    engine.on("notification", ({ method, params }) => {
      if (method === "turn/completed") resolve(params.turn);
    });
  });
  await engine.connect();
  await engine.startTurn("count to a thousand");
  await engine.interrupt();
  const turn = await completed;
  assert.equal(turn.status, "interrupted");
  assert.equal(turn.error, undefined);
});

// A turn that the API refuses reports `interrupted`, and an interrupted turn
// carries no error — so if the refusal itself is dropped, the session simply
// stops for no stated reason. That is what two parallel sessions looked like.
test("a refused turn says why, instead of stopping in silence", async (t) => {
  const engine = bridge(t, {
    environment: { FAKE_CLAUDE_API_ERROR: "Usage limit reached. Try again at 6pm." },
  });

  const errors = [];
  const finished = new Promise((resolve) => {
    engine.on("notification", ({ method, params }) => {
      if (method === "error") errors.push(params.error?.message);
      if (method === "turn/completed") resolve(params.turn);
    });
  });

  await engine.connect();
  await engine.startTurn("make a piece");
  const turn = await finished;

  assert.equal(turn.status, "interrupted", "the turn still reports how it ended");
  assert.deepEqual(errors, ["Usage limit reached. Try again at 6pm."],
    "and the reason reaches the interface");
});

test('passes chosen effort to the Claude CLI',async t=>{
 const {root,cleanup}=scratch();t.after(cleanup);
 const argvFile=path.join(root,'args.json');
 const engine=bridge(t,{effort:'high',model:'sonnet',environment:{FAKE_CLAUDE_ARGV:argvFile}});
 await engine.connect();
 assert.equal(flagIn(launches(argvFile).argvs[0],'--effort'),'high');
 assert.equal(flagIn(launches(argvFile).argvs[0],'--model'),'sonnet');
});

test('missing unsaved Claude session recovers only with explicit aesel handoff',async t=>{
 const {root,cleanup}=scratch();t.after(cleanup);const argvFile=path.join(root,'args.json');
 const engine=bridge(t,{resumeThreadId:'missing',recoveryInstructions:'Retained aesel conversation',environment:{FAKE_CLAUDE_ARGV:argvFile,FAKE_CLAUDE_MISSING:'1'}});
 let fatals=0;engine.on('fatal',()=>fatals++);
 // The CLI's empty error result for the missing session is not a turn, and
 // must not reach the interface as "turn failed" before anything was typed.
 const completed=[];engine.on('notification',n=>{if(n.method==='turn/completed')completed.push(n.params.turn);});
 const c=await engine.connect();assert.notEqual(c.thread.id,'missing');assert.equal(fatals,0);assert.deepEqual(completed,[]);
 const args=launches(argvFile).argvs;assert.equal(args.length,2);assert.match(flagIn(args[1],'--append-system-prompt'),/Retained aesel conversation/);
});
// Energy is estimated from token counts, so the counts have to arrive — and
// under the name of the model that actually ran. The fake CLI reports Fable
// while the bridge asked for the default, which is the case a readout keyed to
// the requested model would describe wrongly.
test("a finished turn reports what it spent, keyed to the model that ran", async (t) => {
  const engine = bridge(t);
  const spent = [], receipts = [];
  const completed = new Promise((resolve) => {
    engine.on("notification", ({ method, params }) => {
      if (method === "inference/receipt") receipts.push(params);
      if (method === "turn/usage") spent.push(params);
      if (method === "turn/completed") resolve(params.turn.status);
    });
  });
  engine.on("request", (request) => engine.respond(request.id, { decision: "accept" }));

  await engine.connect();
  await engine.startTurn("make a piece");
  assert.equal(await completed, "completed");

  assert.equal(spent.length, 1);
  assert.equal(receipts.length, 1);
  assert.deepEqual([receipts[0].scope,receipts[0].totalTokens,receipts[0].model],["turn-model",19500,"claude-fable-5-1"]);
  assert.equal(spent[0].model, "claude-fable-5-1");
  assert.equal(spent[0].usage.outputTokens, 300);

  const { joulesFor, readUsage } = await import("../src/energy.mjs");
  assert.ok(joulesFor(readUsage(spent[0].usage), spent[0].model) > 0);
});

// Pro is the user's own harness: their settings, skills, hooks and MCP servers
// are the point, so the isolation flags go — and only those. The approval
// contract is what keeps every prompt coming back to this terminal.
test("passthrough keeps the approval contract and drops the isolation", async (t) => {
  const { root, cleanup } = scratch();
  const argvFile = path.join(root, "argv.json");
  const engine = bridge(t, { passthrough: true, environment: { FAKE_CLAUDE_ARGV: argvFile } });
  await engine.connect();
  const argv = launches(argvFile).argvs[0];
  const flag = (name) => flagIn(argv, name);

  assert.equal(flag("--permission-prompt-tool"), "stdio");
  assert.equal(flag("--permission-prompts"), "host");
  assert.equal(flag("--permission-mode"), "manual");
  assert.equal(flag("--add-dir"), directory);
  assert.ok(!argv.includes("--setting-sources"));
  assert.ok(!argv.includes("--strict-mcp-config"));
  assert.ok(!argv.includes("--disallowed-tools"));
  for (const tool of ["WebFetch", "WebSearch", "Task"]) assert.ok(!argv.includes(tool));
  cleanup();
});

test("AskUserQuestion is asked as a question and answered through the tool input", async (t) => {
  const { root, cleanup } = scratch();
  const answerFile = path.join(root, "answer.json");
  const engine = bridge(t, { environment: { FAKE_CLAUDE_ASK: answerFile } });
  const requests = [];
  const completed = new Promise((resolve) => {
    engine.on("notification", ({ method, params }) => { if (method === "turn/completed") resolve(params.turn.status); });
  });
  engine.on("request", (request) => {
    requests.push(request);
    engine.respond(request.id, { decision: "answer", answers: { "Which color?": "Blue" } });
  });
  await engine.connect();
  await engine.startTurn("ask me");
  assert.equal(await completed, "completed");
  assert.equal(requests[0].method, "item/tool/askUserQuestion");
  assert.equal(requests[0].params.questions[0].question, "Which color?");
  const response = JSON.parse(readFileSync(answerFile, "utf8"));
  assert.equal(response.behavior, "allow");
  assert.deepEqual(response.updatedInput.answers, { "Which color?": "Blue" });
  assert.equal(response.updatedInput.questions[0].header, "Color");
  cleanup();
});

test("a message steered after the turn closed opens a turn of its own", async (t) => {
  const engine = bridge(t, { environment: { FAKE_CLAUDE_ECHO: "1" } });
  const started = [], completed = [], text = [];
  const second = new Promise((resolve) => {
    engine.on("notification", ({ method, params }) => {
      if (method === "turn/started") started.push(params.turn.id);
      if (method === "item/agentMessage/delta") text.push(params.delta);
      if (method === "turn/completed") { completed.push(params.turn.id); if (completed.length === 2) resolve(); }
    });
  });
  await engine.connect();
  await engine.startTurn("one");
  // Steering only works while a turn is open; the first reply may race it.
  assert.equal(typeof engine.steer, "function");
  const steered = await engine.steer("two");
  if (!steered) await engine.startTurn("two");
  await second;
  assert.equal(started.length, 2);
  assert.deepEqual(completed, started);
  assert.deepEqual(text, ["re:one", "re:two"]);
});

test("the bridge emits one receipt per response and resets running readings on a new CLI", async t=>{
  const engine=bridge(t,{environment:{FAKE_CLAUDE_METER:"stream"}});
  const events=[];
  engine.on("notification",e=>events.push(e));
  await engine.connect();
  for (let i=0;i<3;i++) {
    if(i===2) await engine.resumeThread(engine.threadId);
    const done=new Promise(resolve=>{
      function hear(e) {if(e.method==="turn/completed"){engine.off("notification",hear);resolve(e.params.turn);}}
      engine.on("notification",hear);
    });
    await engine.startTurn("next");
    const turn=await done;
    assert.equal(turn.costUSD,.25);
    assert.equal(turn.costScope,"turn");
  }
  const receipts=events.filter(e=>e.method==="inference/receipt");
  assert.deepEqual(receipts.map(e=>e.params.totalTokens),[60,60,60]);
  const usage=events.filter(e=>e.method==="turn/usage");
  assert.deepEqual(usage.map(e=>[e.params.lastInput,e.params.usage.costUSD]),[[52,.25],[52,.25],[52,.25]]);
  assert.ok(events.indexOf(receipts[0])<events.indexOf(usage[0]));
});

test("a lost Claude process checkpoints its incomplete response", async t=>{
  const engine=bridge(t,{environment:{FAKE_CLAUDE_METER:"crash"}});
  const events=[];
  engine.on("notification",e=>events.push(e));
  await engine.connect();
  const done=new Promise(resolve=>engine.once("exit",resolve));
  await engine.startTurn("go");
  await done;
  const receipts=events.filter(e=>e.method==="inference/receipt").map(e=>e.params);
  assert.deepEqual(receipts.map(r=>[r.complete,r.totalTokens,r.costUSD]),[[false,52,null]]);
});
