// Run with --experimental-test-module-mocks; no database or paid provider calls.
import test, { mock } from "node:test";
import assert from "node:assert/strict";

const cache = new Map(), stored = [], saves = [], logged = [];
let generations = 0, feedUpdates = 0, finish;
const sketches = {
  createIndex: async () => {}, findOne: async ({ word }) => cache.get(word),
  updateOne: async ({ word }, { $set }) => cache.set(word, $set),
};
mock.module("../backend/database.mjs", { exports: { connect: async () => ({
  db: { collection: name => name === "sketches" ? sketches : { updateOne: async () => {},
    findOne: async ({ code }) => code === "6q8" ? { source: "; dot\n(wipe red)" } : null } }, disconnect: async () => {},
}) } });
mock.module("../netlify/functions/store-kidlisp.mjs", { exports: { handler: async event => {
  const { source, handled } = JSON.parse(event.body);
  saves.push({ handled, authorization: event.headers.authorization });
  if (handled && event.headers.authorization !== "Bearer maker")
    return { statusCode: 403, body: JSON.stringify({ error: "Claim a handle" }) };
  stored.push(source);
  return { statusCode: handled ? 201 : 200, body: JSON.stringify({ code: `code${stored.length}` }) };
} } });
mock.module("../netlify/functions/prompt-log.mjs", { exports: { logPrompt: async (_, entry) => logged.push(entry) } });
mock.module("../backend/mime-feed-engine.mjs", { exports: { freshenFeed: () => feedUpdates++ } });
mock.module("../backend/aesel-sketch.mjs", { exports: { drawSketch: async (word, onText) => {
  generations++;
  onText("(wipe blue)");
  if (word === "otter cloud") await new Promise(resolve => { finish = resolve; });
  return { program: "(wipe blue)" };
}, remixSketch: async (source, request, onText) => {
  remixes.push({ source, request });
  onText("(wipe pink)");
  return { program: "(wipe pink)" };
} } });
const remixes = [];
const real = await import("../backend/aesel-prompt-agent.mjs");
const asked = [];
mock.module("../backend/aesel-prompt-agent.mjs", { exports: { ...real, decide: async (entry, pieces, { draw = true } = {}) => {
  asked.push({ entry, draw });
  if (entry === "make $6q8 brighter" || entry === "make $zzz brighter") return { remix: "brighter", model: "m", usage: {} };
  if (entry === "log me out") return { offer: "logout", model: "m", usage: {} };
  if (entry === "go to laklok") return { go: "laklok", model: "m", usage: {} };
  if (entry === "draw me an otter moon") return { draw: "otter moon", model: "m", usage: {} };
  if (entry === "robot") return { draw: "robot", model: "m", usage: {} };
  if (entry === "nopan") return { go: "nopaint", model: "m", usage: {} };
  if (entry === "shark") return { skip: true, model: "m", usage: {} };
  if (entry === "world") throw new Error("no inference key");
  return { say: "Try 'list'.", model: "m", usage: {} };
} } });
const { handler } = await import("../netlify/functions/aesel-sketch.mjs");
const { handler: legacy } = await import("../netlify/functions/sketch.mjs");
mock.module("@netlify/functions", { exports: { stream: fn => fn } });
const { handler: authenticatedInference } = await import("../netlify/functions/aesel-inference.mjs");
const event = (word, source = "test", stream = "1") => ({ httpMethod: "GET",
  headers: { "client-ip": source }, queryStringParameters: { word, stream } });

test("old and new URLs share generation, disconnected streams, cache, tune and feed", async () => {
  assert.equal(legacy, handler);
  const first = await handler(event("otter cloud"));
  await first.body.cancel();
  const second = await legacy(event("otter cloud"));
  assert.equal(generations, 1);
  const reading = new Response(second.body).text();
  finish();
  const text = await reading;
  assert.ok(text.startsWith("(wipe blue)"));
  const result = JSON.parse(text.split("\u0000")[1]);
  assert.equal(result.code, "code1");
  assert.match(result.source, /\(melody /);
  assert.equal(feedUpdates, 1);
  assert.equal(logged.length, 1);
  const cached = await handler(event("otter cloud"));
  assert.deepEqual(JSON.parse(cached.body), result);
  assert.equal(generations, 1);
});

test("aliases cannot bypass the per-source generation limit", async () => {
  const before = generations;
  for (const [i, word] of ["red otter", "blue otter", "green otter", "yellow otter", "pink otter", "black otter", "white otter"].entries()) {
    const reply = await (i % 2 ? legacy : handler)(event(word, "limited-source", ""));
    assert.equal(Boolean(JSON.parse(reply.body).code), i < 6);
  }
  assert.equal(generations - before, 6);
});

test("invalid input and methods never reach generation", async () => {
  const before = generations;
  assert.equal((await handler({ httpMethod: "POST" })).statusCode, 405);
  assert.deepEqual(JSON.parse((await handler(event("https://example.com"))).body), { skip: true });
  assert.equal(generations, before);
});

test("public sketch access does not open authenticated Aesel inference", async () => {
  const previous = process.env.OPENROUTER_API_KEY;
  process.env.OPENROUTER_API_KEY = "test-only";
  try {
    const response = await authenticatedInference({ httpMethod: "POST", headers: {},
      body: JSON.stringify({ messages: [{ role: "user", content: "otter" }] }) });
    assert.equal(response.statusCode, 401);
    assert.match(JSON.parse(response.body).error.message, /handle/);
  } finally {
    if (previous === undefined) delete process.env.OPENROUTER_API_KEY;
    else process.env.OPENROUTER_API_KEY = previous;
  }
});

test("signed-in Aesel sends Sonnet to OpenRouter even with a direct key configured", async t => {
  t.mock.module("../backend/authorization.mjs", { exports: {
    authorize: async () => ({sub:"fixture"}), getHandleOrEmail: async () => "@fixture",
  } });
  t.mock.module("../backend/ai-budget.mjs", { exports: { checkBudget: async () => ({remaining:5, budget:5}) } });
  t.mock.module("../backend/aesel-paid-credits.mjs", { exports: { INFERENCE_DEADLINE_MS: 2000 } });
  t.mock.module("../backend/aesel-curation.mjs", { exports: { readCuration: async () => null, curatedModel: (_menu, model) => model } });
  const previous = {OPENROUTER_API_KEY:process.env.OPENROUTER_API_KEY, ANTHROPIC_CREDITS_KEY:process.env.ANTHROPIC_CREDITS_KEY};
  t.after(() => {
    for (const [key,value] of Object.entries(previous)) {
      if (value === undefined) delete process.env[key];
      else process.env[key] = value;
    }
  });
  process.env.OPENROUTER_API_KEY = "test-router";
  process.env.ANTHROPIC_CREDITS_KEY = "test-direct";
  const transport = t.mock.method(globalThis, "fetch", async () => new Response("", {status:503}));
  const model = "anthropic/claude-sonnet-5.5";
  const reply = await authenticatedInference({httpMethod:"POST", headers:{authorization:"Bearer fixture"},
    body:JSON.stringify({model, messages:[{role:"user",content:"hi"}]})});
  assert.equal(reply.statusCode, 503);
  assert.equal(transport.mock.callCount(), 1);
  const [url, options] = transport.mock.calls[0].arguments;
  assert.equal(url, "https://openrouter.ai/api/v1/messages");
  assert.equal(options.headers.Authorization, "Bearer test-router");
  assert.equal(options.headers["x-api-key"], undefined);
  assert.equal(JSON.parse(options.body).model, model);
});

test("a word drawn the older way is drawn again once, and a word drawn this way is not", async () => {
  cache.set("old otter", { word: "old otter", code: "oldcode", source: '; old otter\n(wipe red)\n(melody "c")' });
  const before = generations;
  const redrawn = JSON.parse((await handler(event("old otter", "redraw-source", ""))).body);
  assert.notEqual(redrawn.code, "oldcode");
  assert.equal(cache.get("old otter").v, 2);
  await handler(event("old otter", "redraw-source", ""));
  assert.equal(generations - before, 1);
});

test("a signed-in maker owns a fresh drawing, so the prompt's handled save adds no twin", async () => {
  saves.length = 0;
  const own = await handler({ ...event("owned otter", "maker-source", ""),
    headers: { "client-ip": "maker-source", authorization: "Bearer maker" } });
  assert.ok(JSON.parse(own.body).code);
  assert.deepEqual(saves, [{ handled: true, authorization: "Bearer maker" }]);

  saves.length = 0; // no handle yet: the drawing is still stored, anonymously
  const fallback = await handler({ ...event("handleless otter", "maker-source", ""),
    headers: { "client-ip": "maker-source", authorization: "Bearer nohandle" } });
  assert.ok(JSON.parse(fallback.body).code);
  assert.deepEqual(saves.map(save => save.handled), [true, false]);
});

test("the agent runs a line, answers, or names the thing to draw, once per entry", async () => {
  const agent = (word, source) => handler({ httpMethod: "GET", headers: { "client-ip": source },
    queryStringParameters: { word, stream: "1", agent: "1" } });
  const before = generations, calls = asked.length;
  assert.deepEqual(JSON.parse((await agent("Go to  laklok", "a1")).body), { go: "laklok" });
  assert.deepEqual(JSON.parse((await agent("go to laklok", "a1")).body), { go: "laklok" });
  assert.equal(asked.length, calls + 1); // the second answer came from the cache
  assert.deepEqual(JSON.parse((await agent("how do i make music?", "a1")).body), { say: "Try 'list'." });
  assert.equal(generations, before);
  // Without ?agent=1 the same lines are refused as before, and nothing is asked.
  assert.deepEqual(JSON.parse((await handler(event("how do i make music?", "a2"))).body), { skip: true });
  // A drawing asked for in a sentence is drawn under the thing's own word.
  const drawn = await agent("draw me an otter moon", "a3");
  assert.equal(drawn.headers["X-Sketch-Word"], "otter moon");
  const result = JSON.parse((await new Response(drawn.body).text()).split("\u0000")[1]);
  assert.ok(result.code);
  assert.equal(generations, before + 1);
  assert.deepEqual(JSON.parse((await agent("draw me an otter moon", "a3")).body), result);
  assert.equal(generations, before + 1);
});

test("a line the agent calls is checked before the prompt may run it", () => {
  const pieces = ["laklok", "notepat"];
  assert.deepEqual(real.checked("go", { line: "Laklok  gpu" }, pieces), { go: "laklok gpu" });
  assert.deepEqual(real.checked("go", { line: "line:5 hotpink" }, pieces), { go: "line:5 hotpink" });
  for (const line of ["made-up-piece", "wipe", "logout", "delete sack", "nuke #abc", "", "@someone/thing"])
    assert.equal(real.checked("go", { line }, pieces), null, line);
  assert.deepEqual(real.checked("draw", { word: "Red  Bumblebee" }, pieces), { draw: "red bumblebee" });
  assert.equal(real.checked("draw", { word: "a very long list of words" }, pieces), null);
  assert.equal(real.checked("draw", { word: "snake" }, pieces, { draw: false }), null);
  assert.equal(real.checked("say", { text: "x".repeat(400) }, pieces).say.length, 280);
});

test("a sure slip of a name goes there, and an older prompt is still asked", async () => {
  const agent = (word, source = "n1") => handler({ httpMethod: "GET", headers: { "client-ip": source },
    queryStringParameters: { word, stream: "1", agent: "1" } });
  const before = generations, calls = asked.length;
  logged.length = 0;
  for (const [word, go] of [["notepad", "notepat"], ["otepat", "notepat"], ["laer klokken", "laer-klokken"],
    ["L\u00e6r Klokken", "laer-klokken"], ["laklok.com", "laklok"], ["laer", "laer-klokken"]])
    assert.deepEqual(JSON.parse((await agent(word)).body), { go }, word);
  assert.ok(logged.every(row => row.kind === "go" && row.resolved));
  // Without ?agent=1 the answer is "did you mean", and several words are not looked at.
  assert.deepEqual(JSON.parse((await handler(event("notepad", "n2"))).body), { near: "notepat" });
  assert.deepEqual(JSON.parse((await handler(event("shark", "n2"))).body), { near: "share" });
  assert.equal(asked.length, calls); // none of it reached the agent
  assert.equal(generations, before);
});

test("a word close to a name is the agent's before it is drawn; a word close to nothing is drawn at once", async () => {
  const agent = (word, source = "c1") => handler({ httpMethod: "GET", headers: { "client-ip": source },
    queryStringParameters: { word, stream: "", agent: "1" } });
  let before = generations, calls = asked.length;
  // robot is one letter from robo: the agent says draw it, and it is drawn under its own word.
  const robot = JSON.parse((await agent("robot")).body);
  assert.ok(robot.code);
  assert.deepEqual(asked.at(-1), { entry: "robot", draw: true });
  assert.deepEqual(JSON.parse((await agent("robot")).body), robot);
  assert.deepEqual([generations - before, asked.length - calls], [1, 1]);
  // nopan is no word: the agent runs nopaint, and is asked once.
  assert.deepEqual(JSON.parse((await agent("nopan")).body), { go: "nopaint" });
  assert.deepEqual(JSON.parse((await agent("nopan")).body), { go: "nopaint" });
  assert.equal(asked.length, calls + 2);
  // The agent has nothing: "did you mean" is what is left.
  assert.deepEqual(JSON.parse((await agent("shark")).body), { near: "share" });
  // The agent cannot be reached: the word is still drawn.
  assert.ok(JSON.parse((await agent("world", "c2")).body).code);
  // dragon is close to nothing, so nobody is asked.
  calls = asked.length;
  assert.ok(JSON.parse((await agent("dragon", "c2")).body).code);
  assert.equal(asked.length, calls);
});

test("go mends a broken name and keeps the rest of the line", () => {
  const pieces = ["laklok", "notepat", "pruttivox", "laer-klokken", "robo", "handle"];
  assert.deepEqual(real.checked("go", { line: "pryttivox hej Rasmus" }, pieces), { go: "pruttivox hej Rasmus" });
  assert.deepEqual(real.checked("go", { line: "Ruttivox sjov sjov" }, pieces), { go: "pruttivox sjov sjov" });
  assert.deepEqual(real.checked("go", { line: "notepad:wide" }, pieces), { go: "notepat:wide" });
  assert.deepEqual(real.checked("go", { line: "laerklokken" }, pieces), { go: "laer-klokken" });
  for (const line of ["robot dance", "handl", "handles", "logou", "wipes", "ect red"])
    assert.equal(real.checked("go", { line }, pieces), null, line);
});

test("a held line is offered, never run, and an account's end is not offered", () => {
  const pieces = ["laklok"];
  assert.deepEqual(real.checked("offer", { line: "Logout" }, pieces), { offer: "logout" });
  assert.deepEqual(real.checked("offer", { line: "aesel rax a lighthouse on the ice" }, pieces), { offer: "aesel rax a lighthouse on the ice" });
  for (const line of ["aesel", "delete-erase-and-forget-me", "patch it", "made-up"])
    assert.equal(real.checked("offer", { line }, pieces), null, line);
  assert.equal(real.checked("go", { line: "logout" }, pieces), null);
  assert.equal(real.checked("remix", { request: "brighter" }, pieces), null); // no $code in the entry
  assert.deepEqual(real.checked("remix", { request: "brighter" }, pieces, { code: true }), { remix: "brighter" });
  assert.equal(real.CODE.exec("make $6Q8 more detailed")[1], "6Q8");
  assert.equal(real.CODE.exec("costs $5"), null);
});

test("a stored drawing is drawn again to a request, once, and a held line is offered", async () => {
  const agent = (word) => handler({ httpMethod: "GET", headers: { "client-ip": "remix" },
    queryStringParameters: { word, stream: "1", agent: "1" } });
  const first = await agent("make $6q8 brighter");
  const result = JSON.parse((await new Response(first.body).text()).split("\u0000")[1]);
  assert.ok(result.code);
  assert.match(result.source, /^; make 6q8 brighter\n\(wipe pink\)/);
  assert.deepEqual(remixes, [{ source: "; dot\n(wipe red)", request: "brighter" }]);
  assert.deepEqual(JSON.parse((await agent("make $6q8 brighter")).body), result);
  assert.equal(remixes.length, 1);
  assert.deepEqual(JSON.parse((await agent("make $zzz brighter")).body), { say: "There is no $zzz to change." });
  assert.deepEqual(JSON.parse((await agent("log me out")).body), { offer: "logout" });
});
