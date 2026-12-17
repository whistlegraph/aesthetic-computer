import assert from "node:assert/strict";
import test from "node:test";
import say from "../netlify/functions/say.js";

const line = { format: "room", provider: "eleven", voice: "neutral:1", withTimestamps: true, from: "hello" };
const request = (body, httpMethod = "PUT") => say.handler({ httpMethod, headers: {}, body: JSON.stringify(body) });

test("temporary room speech accepts only a short stock line with timings", async t => {
  const fetch = t.mock.method(globalThis, "fetch", async () => { throw Error("unexpected render"); });
  for (const change of [
    { format: undefined }, { provider: "jeffrey" }, { provider: "prutti" }, { provider: undefined }, { withTimestamps: false },
    { voice: "female:3" }, { voice: "constructor:0" }, { voice: {} }, { voice: undefined },
    { from: "" }, { from: " " }, { from: 1 }, { from: "x".repeat(141) },
  ]) assert.equal((await request({ ...line, ...change })).statusCode, 400);
  assert.equal((await request(line, "POST")).statusCode, 400);
  assert.equal(fetch.mock.calls.length, 0);
});

test("stock audio returns directly with no permanent link or logged text", async t => {
  const logs = t.mock.method(console, "log", () => {});
  const alignment = { characters: [...line.from] };
  const fetch = t.mock.method(globalThis, "fetch", async () => Response.json({ audio_base64: "YWJj", alignment }));
  const result = await request(line);
  assert.equal(result.statusCode, 200);
  assert.equal(result.headers["Cache-Control"], "no-store");
  assert.deepEqual(JSON.parse(result.body), { audio: "YWJj", alignment });
  assert.equal(fetch.mock.calls.length, 1);
  const [url, options] = fetch.mock.calls[0].arguments;
  assert.match(url, /\/with-timestamps$/);
  assert.equal(JSON.parse(options.body).text, line.from);
  assert.equal(logs.mock.calls.length, 0);
});

test("a failed room render does not echo provider details or retry", async t => {
  const fetch = t.mock.method(globalThis, "fetch", async () => new Response(line.from, { status: 429 }));
  const result = await request(line);
  assert.equal(result.statusCode, 502);
  assert.ok(!result.body.includes(line.from));
  assert.equal(fetch.mock.calls.length, 1);
});
