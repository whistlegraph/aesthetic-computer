// A merry's tune (lib/merry-tune.mjs): the live tune covers until the band,
// the rendered arrangement, is in; the band starts on a beat at the right
// place in its 32 s, comes round again from the clock, steps back under the
// announcer, and stops with the merry.
import assert from "node:assert/strict";
import { mock, test } from "node:test";
import { hush, playTune } from "../public/aesthetic.computer/lib/merry-tune.mjs";

const loopMs = 32000, seconds = 33.5;

// A speaker and a loader that only write down what they were asked.
function room({ decoded = true } = {}) {
  const log = { synths: [], plays: [], loads: 0 };
  const sound = {
    synth: (note) => log.synths.push({ ...note, asked: Date.now() }),
    duration: () => (decoded ? seconds : undefined),
    play: (id, options) => {
      const voice = { id, options, updates: [], killed: null, update: (p) => voice.updates.push(p), kill: (fade) => (voice.killed = fade) };
      log.plays.push(voice);
      return voice;
    },
  };
  const net = { preload: async (file) => (log.loads++, file) };
  return { log, sound, net };
}

const settle = async () => { for (let i = 0; i < 5; i++) await Promise.resolve(); };
async function run(ms) {
  for (let t = 0; t < ms; t += 90) { mock.timers.tick(90); await settle(); }
}

test("the band starts on a beat, at its place in the loop, and the live tune gives way to it", async () => {
  mock.timers.enable({ apis: ["setInterval", "setTimeout", "Date"], now: 10 * loopMs + 7300 });
  const { log, sound, net } = room();
  const stop = playTune(sound, () => Date.now(), "sea", net);
  await run(4000);
  assert.equal(log.plays.length, 1);
  const [{ id, options }] = log.plays, into = options.at % loopMs;
  assert.match(id, /onebut\/tune-sea\.mp3$/);
  assert.equal(options.at % 500, 0, "on a beat");
  assert.ok(into >= 7500 && into <= 8000, `soon after it was asked for, not ${into}`);
  assert.ok(Math.abs(options.from - into / 1000 / seconds) < 1e-9, "from its place in the file");
  assert.equal(options.keep, true, "through a piece change");
  assert.ok(log.synths.some((n) => n.at < options.at), "the live tune plays until then");
  assert.ok(!log.synths.some((n) => n.at >= options.at), "and not over the band");
  stop();
  assert.equal(log.plays[0].killed, 0.3, "the band stops with the merry");
  mock.timers.reset();
});

test("the band comes round every 32 s of the clock, from its top", async () => {
  mock.timers.enable({ apis: ["setInterval", "setTimeout", "Date"], now: 10 * loopMs + 20000 });
  const { log, sound, net } = room();
  const stop = playTune(sound, () => Date.now(), "meadow", net);
  await run(50000);
  assert.deepEqual(log.plays.map((v) => v.options.at).slice(1), [11 * loopMs, 12 * loopMs]);
  assert.deepEqual(log.plays.slice(1).map((v) => v.options.from), [0, 0]);
  assert.equal(log.loads, 3, "each copy loads the file again, for a piece change drops it");
  stop();
  mock.timers.reset();
});

test("the band steps back while the announcer speaks", async () => {
  mock.timers.enable({ apis: ["setInterval", "setTimeout", "Date"], now: 10 * loopMs + 1000 });
  const { log, sound, net } = room();
  const stop = playTune(sound, () => Date.now(), "space", net);
  await run(2000);
  const [voice] = log.plays, full = voice.options.volume;
  hush(1);
  await run(300);
  assert.ok(voice.updates.at(-1).volume < full * 0.6, "softer under the words");
  await run(1200);
  assert.equal(voice.updates.at(-1).volume, full, "and back after them");
  stop();
  mock.timers.reset();
});

test("with no band to load, or none decoded yet, the live tune plays on", async () => {
  mock.timers.enable({ apis: ["setInterval", "setTimeout", "Date"], now: 10 * loopMs });
  const plain = room();
  const stopPlain = playTune(plain.sound, () => Date.now(), "spooky"); // No loader: the tune as it was.
  const cold = room({ decoded: false });
  const stopCold = playTune(cold.sound, () => Date.now(), "spooky", cold.net);
  await run(3000);
  for (const { log } of [plain, cold]) {
    assert.equal(log.plays.length, 0);
    assert.ok(log.synths.filter((n) => n.at > 10 * loopMs + 2000).length > 4, "still playing live");
  }
  assert.ok(cold.log.loads > 1, "a file that came in undecoded is asked for again");
  stopPlain();
  stopCold();
  mock.timers.reset();
});
