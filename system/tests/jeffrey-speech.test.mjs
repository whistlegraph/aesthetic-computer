import assert from "node:assert/strict";
import test from "node:test";
import { KidLisp } from "../public/aesthetic.computer/lib/kidlisp.mjs";
import { sampleRequest } from "../backend/voice-sample.mjs";
import { glyphAction, safe } from "../netlify/functions/sketch-lib.mjs";

test("a mood changes the render; a usage tag shares the same sample", () => {
  const req = { text: "Z", glyph: true, mood: "whisper", tag: "letter" };
  const { id, body } = sampleRequest(req);
  assert.equal(body.text, "[whispers] zee");
  assert.equal(body.model_id, "eleven_v4");
  assert.equal(sampleRequest({ ...req, text: "z", tag: "kidlisp" }).id, id);
  assert.notEqual(sampleRequest({ ...req, mood: "scream" }).id, id);
  assert.throws(() => sampleRequest({ ...req, mood: "constructor" }));
  assert.throws(() => sampleRequest({ ...req, text: "abc" }));
  assert.throws(() => sampleRequest({ ...req, tag: "not a tag" }));
});

test("the sketch publisher only attaches literal voiced glyph taps", () => {
  assert.equal(glyphAction("curious number 8"), '\n(tap (speak "8" "curious" "number"))');
  assert.equal(glyphAction("curious number x"), "");
  assert.equal(glyphAction("plain letter cat"), "");
  assert.equal(safe('(speak "hi")'), false);
});

test("KidLisp evaluates a spoken letter once across consecutive paints", () => {
  const kl = new KidLisp();
  const calls = [];
  const api = { speak: (...args) => calls.push(args), sound: { enabled: () => true } };
  const expression = kl.parse('(speak "A" "whisper" "letter")');
  kl.evaluate(expression, api);
  kl.frameCount++;
  kl.evaluate(expression, api);
  assert.deepEqual(calls, [["A", "neutral:0", "cloud", { provider: "jeffrey", mood: "whisper", tag: "letter", glyph: true }]]);
});
