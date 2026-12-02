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

test("both sung forms pass the same note and leave provider identity intact", () => {
  const kl = new KidLisp(), calls = [];
  const api = { speak: (...args) => calls.push(args), sound: { enabled: () => true } };
  for (const form of ['(sing "8" "Gb3" (/ 3 4) "curious" "number")',
    '(speak "8" "curious" "number" "F#3" 0.75)']) {
    kl.frameCount += 2;
    kl.lastSpeechTime = -Infinity;
    kl.evaluate(kl.parse(form), api);
    kl.frameCount++;
    kl.evaluate(kl.parse(form), api);
  }
  assert.equal(calls.length, 2);
  assert.deepEqual(calls[0], calls[1]);
  assert.deepEqual(calls[0][3], { provider: "jeffrey", mood: "curious", tag: "number", glyph: true, singMidi: 54, singMilliseconds: 750 });
  for (const form of ['(sing "8" "H7")', '(sing "8")', '(sing "8" "C4" 100)']) {
    kl.frameCount += 2;
    kl.lastSpeechTime = -Infinity;
    kl.evaluate(kl.parse(form), api);
  }
  assert.equal(calls.length, 2);
  assert.equal(safe('(sing "8" "C4")'), false);
});

test("a held note fires once per pitch across skipped simulation frames", () => {
  const kl = new KidLisp(), notes = [];
  const api = { paintCount: 0, sound: { enabled: () => true }, speak: (...args) => notes.push(args[3].singMidi) };
  const score = kl.parse('(sing "8" (2s... "C4" "E4" "G4" "C5") 1.25 "curious")');
  for (let t = 0; t < 16000; t += 250) {
    kl.getSimulationTime = () => t;
    kl.lastSpeechTime = -Infinity;
    kl.frameCount += 4;
    api.paintCount++;
    kl.evaluate(score, api);
  }
  assert.deepEqual(notes, [60, 64, 67, 72, 60, 64, 67, 72]);
});
