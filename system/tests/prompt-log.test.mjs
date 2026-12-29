// Run with --experimental-test-module-mocks; no database is reached.
import test, { mock } from "node:test";
import assert from "node:assert/strict";

const rows = [];
const codes = new Set(["a7l"]);
mock.module("../backend/database.mjs", { exports: { connect: async () => ({
  db: { collection: name => name === "kidlisp"
    ? { findOne: async ({ code }) => codes.has(code) ? { _id: 1 } : null }
    : { createIndex: async () => {}, insertOne: async doc => rows.push(doc) } },
  disconnect: async () => {},
}) } });
mock.module("../backend/authorization.mjs", { exports: { authorize: async () => null, hasAdmin: async () => false } });
const { handler, logPrompt, scrub, row } = await import("../netlify/functions/prompt-log.mjs");

let source = 0; // a new address each time, to stay under the rate limit
async function post(body) {
  const reply = await handler({ httpMethod: "POST", headers: { "client-ip": `t${source++}` }, body: JSON.stringify(body) });
  assert.equal(reply.statusCode, 200);
  const { text, kind, resolved } = rows.at(-1);
  return { text, kind, resolved };
}
const word = { kind: "word", resolved: false }, command = { kind: "command", resolved: true };

test("an email line is stored as the bare command", async () => {
  for (const text of ["email someone@example.com", "Email  someone@example.com now", "email~someone@example.com", "email [redacted]"])
    assert.deepEqual(await post({ text, handled: true }), { text: "email", ...command });
  assert.deepEqual(await post({ text: "email someone@example.com" }), { text: "email", ...command });
});

test("addresses, phone numbers, account ids and keys are masked anywhere", () => {
  assert.equal(scrub("handle jo@example.co.uk"), "handle [email]");
  assert.equal(scrub("write to a.b+c@mail.example.com please"), "write to [email] please");
  assert.equal(scrub("(write \"me@example.com\" 10 10)"), "(write \"[email]\" 10 10)");
  for (const phone of ["+1 213 555 0142", "(213) 555-0142", "213-555-0142", "1-213-555-0142", "213.555.0142", "2135550142"])
    assert.equal(scrub(`call ${phone} now`), "call [phone] now", phone);
  assert.equal(scrub("mute auth0|64a1b2c3d4e5f60718293a4b"), "mute [sub]");
  assert.equal(scrub("sk-ant-api03-AbCdEf0123456789xyz"), "[secret]");
  assert.equal(scrub("token eyJhbGciOiJIUzI1NiJ9.eyJzdWIiOiIxIn0.abc-def_1"), "token [secret]");
  for (const once of ["email", "handle [email]", "call [phone] now", "[secret]", "mute [sub]"]) assert.equal(scrub(once), once);
});

test("a typed password is masked", async () => {
  for (const text of ["s3s4y5g8ityv!4dhej", "aesthetic_computer58*"])
    assert.deepEqual(await post({ text, handled: false }), { text: "[secret]", ...word });
});

test("ordinary lines, pieces, codes and handles are kept as typed", () => {
  for (const text of ["handle jeffrey", "login", "signup", "i love trent", "word:10:10 i love trent", "tape 8 $a7l",
    "resize .5x", "resize 1920 1080", "line 100 200 3000", "painting~2023.8.24.16.21.09.123", "$a7l", "#k3d", "'gni'",
    "@jeffrey/soge2!", "channel jeffrey/soge", "notepat:wave~440", "yes!", "r8dio:web", "what is 2+2?",
    "https://example.com/a1?b=2", "example.com/a1?b=2", "(line 100 200 300 400)\n(ink 1 2 3)", "password123", "aesel"])
    assert.equal(scrub(text), text, text);
});

test("a line the prompt handled is a command, a drawn one a sketch", async () => {
  assert.deepEqual(await post({ text: "blorp the frog", handled: true }), { text: "blorp the frog", ...command });
  assert.deepEqual(await post({ text: "otter moon", handled: true, sketched: true }), { text: "otter moon", kind: "sketch", resolved: true });
});

test("a known command is a command with no flag, or a false one", async () => {
  for (const text of ["done", "signup", "login", "new", "logout", "me", "yes", "no", "right", "upload",
    "channel jeffrey/soge", "resize .5x", "source bubble"]) {
    assert.deepEqual(await post({ text }), { text, ...command }, text);
    assert.deepEqual(await post({ text, handled: false }), { text, ...command }, text);
  }
});

test("the server's own rows get the same treatment", async () => {
  await logPrompt({ collection: () => ({ createIndex: async () => {}, insertOne: async doc => rows.push(doc) }) },
    { text: "done", kind: "word", resolved: false });
  assert.deepEqual([rows.at(-1).kind, rows.at(-1).resolved], ["command", true]);
  assert.deepEqual(row({ text: "go to laklok", kind: "go", resolved: true }), { text: "go to laklok", kind: "go", resolved: true });
  assert.deepEqual(row({ text: "tell jo@example.com hi", kind: "word", resolved: false }), { text: "tell [email] hi", ...word });
});

test("pieces and codes keep their kinds", async () => {
  assert.deepEqual(await post({ text: "word:10:10 i love trent", handled: true }), { text: "word:10:10 i love trent", kind: "piece", resolved: true });
  assert.deepEqual(await post({ text: "tape 8 $a7l", handled: true }), { text: "tape 8 $a7l", ...command });
  assert.deepEqual(await post({ text: "tape 8 $a7l" }), { text: "tape 8 $a7l", ...command });
  assert.deepEqual(await post({ text: "$a7l" }), { text: "$a7l", kind: "kidlisp-code", resolved: true });
  assert.deepEqual(await post({ text: "$nope1", handled: false }), { text: "$nope1", kind: "kidlisp-code", resolved: false });
  assert.deepEqual(await post({ text: "@jeffrey/soge" }), { text: "@jeffrey/soge", kind: "user-piece", resolved: null });
});

test("an unknown word, and a sentence that opens with a command word, are misses", async () => {
  for (const text of ["blorp", "blorp the frog", "no way that is cool", "new york skyline", "me and my dog"]) {
    assert.deepEqual(await post({ text }), { text, ...word }, text);
    assert.deepEqual(await post({ text, handled: false }), { text, ...word }, text);
  }
});

test("a private aesel line is never stored", async () => {
  const before = rows.length;
  for (const text of ["aesel make me a piece", "Aesel~draw~a~cat"])
    await handler({ httpMethod: "POST", headers: { "client-ip": `t${source++}` }, body: JSON.stringify({ text, handled: true }) });
  assert.equal(rows.length, before);
  assert.deepEqual(await post({ text: "aesel", handled: true }), { text: "aesel", kind: "piece", resolved: true });
});
