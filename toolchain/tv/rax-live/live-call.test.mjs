import assert from "node:assert/strict";
import test from "node:test";
import { runInNewContext } from "node:vm";
import { readFileSync } from "node:fs";
import { installCall, callVoice } from "./live-call.mjs";
import { playComment } from "./live-voice.mjs";

// A page with the game's sound: a context that decodes and plays, and counts.
function fakePage(extra = {}) {
  const played = [], decoded = [];
  const context = () => ({
    decodeAudioData: async (bytes) => { decoded.push(bytes.byteLength); return { bytes }; },
    createBuffer: (channels, length) => ({ getChannelData: () => new Float32Array(length) }),
    createBufferSource: () => ({
      connect(node) { this.to = node; return node; }, disconnect() {},
      start() { played.push(this); }, stop() { this.stopped = true; this.onended?.(); },
    }),
    createGain: () => ({ gain: { value: 1 }, connect(node) { this.to = node; return node; }, disconnect() {} }),
  });
  const game = { ready: true, audio: context(), output: { name: "game output" } };
  const page = { raxSfx: game, atob, Uint8Array, ...extra };
  page.globalThis = page;
  return { page, game, played, decoded, context };
}

test("the call is a sound the browser can decode: Ogg Opus, small enough to ship as code", () => {
  const bytes = Buffer.from(callVoice, "base64");
  assert.equal(bytes.subarray(0, 4).toString(), "OggS");
  assert.ok(bytes.includes(Buffer.from("OpusHead")));
  assert.ok(bytes.length > 8000 && bytes.length < 60000, `${bytes.length} bytes`);
});

test("the call plays on the game's protected output, decoded once, one at a time", async () => {
  const { page, game, played, decoded } = fakePage();
  runInNewContext(`(${installCall})(clip)`, { ...page, clip: callVoice, globalThis: page });
  // (installCall wrote liveCall on the context's own global.)
  const run = runInNewContext(`(${installCall})(clip); globalThis`, Object.assign(page, { clip: callVoice }));
  assert.equal(await run.liveCall(), true);
  assert.equal(played.length, 1);
  assert.equal(played[0].to.gain.value, 0.6);
  assert.equal(played[0].to.to, game.output);
  assert.equal(decoded[0], Buffer.from(callVoice, "base64").length);
  // Still singing: a second call is not started.
  assert.equal(await run.liveCall(), false);
  played[0].onended();
  assert.equal(run.liveCalling, null);
  assert.equal(await run.liveCall(), true);
  assert.equal(decoded.length, 1, "decoded once for the sound context");
});

test("the call keeps quiet under a comment, a speaking player, or a game with no sound yet", async () => {
  for (const extra of [{ liveNarration: {} }, { liveSpeaking: () => true }]) {
    const { page, played } = fakePage(extra);
    const run = runInNewContext(`(${installCall})(clip); globalThis`, Object.assign(page, { clip: callVoice }));
    assert.equal(await run.liveCall(), false);
    assert.equal(played.length, 0);
  }
  const { page, game, played } = fakePage();
  game.ready = false;
  const run = runInNewContext(`(${installCall})(clip); globalThis`, Object.assign(page, { clip: callVoice }));
  assert.equal(await run.liveCall(), false);
  assert.equal(played.length, 0);
});

test("a new sound context gets its own decode, and a clip that will not decode is only silence", async () => {
  const { page, game, played, decoded, context } = fakePage();
  const run = runInNewContext(`(${installCall})(clip); globalThis`, Object.assign(page, { clip: callVoice }));
  await run.liveCall();
  played[0].onended();
  game.audio = context();
  assert.equal(await run.liveCall(), true);
  assert.equal(decoded.length, 2);
  played[1].onended();
  game.audio = { decodeAudioData: async () => { throw Error("no codec"); } };
  assert.equal(await run.liveCall(), false);
});

test("a viewer's comment read aloud stops the call", async () => {
  const { page, played } = fakePage({ DataView });
  const run = runInNewContext(`(${installCall})(clip); globalThis`, Object.assign(page, { clip: callVoice }));
  await run.liveCall();
  runInNewContext(`(${playComment})(pcm)`, Object.assign(page, { pcm: Buffer.alloc(960).toString("base64") }));
  assert.equal(played[0].stopped, true);
  assert.equal(played.length, 2, "and the comment plays");
});

test("the camera ships the call to the rented GPU and installs it beside the sign", () => {
  const read = (file) => readFileSync(new URL(file, import.meta.url), "utf8");
  assert.match(read("./gpu.mjs"), /"call","chant"/);
  const client = read("./full-client.mjs");
  assert.ok(client.includes("await page.addInitScript(installCall, callVoice);"));
  assert.match(client, /call: \{ every: 120000, show: 15000, first: 40000 \}/);
});
