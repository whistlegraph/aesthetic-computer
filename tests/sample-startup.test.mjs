// The first tap on Flower Eater both unlocks AC and plays a sample.
// Exercise the actual BIOS queue with controlled worklet and decode timing.
import { readFileSync } from "node:fs";
import { setImmediate } from "node:timers/promises";
import { test } from "node:test";
import assert from "node:assert/strict";
import vm from "node:vm";

const bios = readFileSync(
  new URL("../system/public/aesthetic.computer/bios.mjs", import.meta.url),
  "utf8",
);
const extract = (name) => {
  const start = bios.indexOf("  " + name + "(");
  assert.ok(start > 0);
  return bios.slice(start, bios.indexOf("\n  }", start) + 4);
};

function player() {
  const sent = [];
  const decoded = {
    numberOfChannels: 1,
    sampleRate: 24000,
    length: 64,
    getChannelData: () => new Float32Array(64).fill(0.3),
  };
  const host = vm.createContext({
    ArrayBuffer,
    setTimeout,
    debug: false,
    sfx: { reel: new ArrayBuffer(80) },
    startingSfx: new Set(),
    decodingInProgress: new Set(),
    audioContext: null,
    triggerSound: undefined,
    pendingSfxQueue: [],
    sfxPlaying: {},
    sfxLoaded: {},
    sfxCompletionCallbacks: {},
  });
  for (const fn of [
    "async function playSfx",
    "async function decodeSfx",
    "function processPendingSfx",
  ])
    vm.runInContext(extract(fn), host);
  const play = (id = "a") => host.playSfx(id, "reel", { from: 0.12, to: 0.19 });
  function context() {
    host.audioContext = { decodeAudioData: async () => decoded };
    host.processPendingSfx();
  }
  function speaker() {
    host.triggerSound = (data) => sent.push(data);
    host.processPendingSfx();
  }
  return { host, play, context, speaker, sent };
}

test("a sample decoded during speaker startup is delivered once the worklet connects", async () => {
  const { play, context, speaker, sent, host } = player();
  context();
  await play();
  assert.equal(sent.length, 0);
  assert.equal(host.pendingSfxQueue.length, 1);
  speaker();
  await setImmediate();
  host.processPendingSfx();
  await setImmediate();
  assert.equal(sent.length, 1);
  assert.equal(sent[0].options.from, 0.12);
  assert.equal(sent[0].options.to, 0.19);
  assert.equal(host.pendingSfxQueue.length, 0);
});

test("a request before audio unlock can start from undecoded bytes", async () => {
  const { play, context, speaker, sent, host } = player();
  await play();
  context();
  speaker();
  await setImmediate();
  assert.equal(sent.length, 1);
  assert.equal(sent[0].options.buffer.length, 64);
  assert.equal(host.pendingSfxQueue.length, 0);
  await play("b");
  assert.equal(sent.length, 2);
  assert.equal(sent[1].options.buffer, "reel");
});

test("a cancelled decode cannot start playing on a later piece", async () => {
  const { play, context, speaker, sent, host } = player();
  context();
  const pending = play();
  host.startingSfx.clear();
  await pending;
  speaker();
  await setImmediate();
  assert.equal(sent.length, 0);
  assert.equal(host.pendingSfxQueue.length, 0);
});
