// 🪞 One bowl on several boxes (replica.mjs): a bowl put back and stepped
// again is the same bowl, and two boxes that hear each other's players late
// end at the bowl one box with every input on time would have made.
import test from 'node:test';
import assert from 'node:assert/strict';
// The generic test world is the full stage. This needs the shipped bare roof.
const runner = process.env.NODE_TEST_CONTEXT;
delete process.env.NODE_TEST_CONTEXT;
const { Match } = await import('../match.mjs');
const { STAGE, STAGE_HALF, roofBoxes, HZ } = await import('../world.mjs');
const { Replica, saveBowl, restoreBowl, seedChance } = await import('../replica.mjs');
if (runner !== undefined) process.env.NODE_TEST_CONTEXT = runner;

const rng = (a) => () => { a |= 0; a = (a + 0x6d2b79f5) | 0; let t = Math.imul(a ^ (a >>> 15), 1 | a); t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t; return ((t ^ (t >>> 14)) >>> 0) / 4294967296; };
const TICKS = 600, SEATS = 4, REST = 60;
const roof = roofBoxes(STAGE_HALF, STAGE), t0 = Date.UTC(2026, 11, 24, 18, 0, 0);
// A bowl whose chance and clock are its own: by a seed and by the tick.
function bowl() {
  const m = new Match();
  seedChance(m, 1);
  m.now = () => t0 + (m.tick * 1000) / HZ;
  m.half = STAGE_HALF; m.setStageScheme('practice'); m.setWalls(roof);
  for (let i = 0; i < SEATS; i++) m.join();
  m.phase = 'playing';
  return m;
}
// What each hand does on each tick, whatever the bowl does: walking, turning, jumping, firing.
const hand = rng(2), held = Array.from({ length: SEATS }, () => ({ yaw: 0, fwd: 0, right: 0, buttons: 0 }));
const script = [null];
for (let tick = 1; tick <= TICKS; tick++) script.push(held.map((s) => {
  if (hand() < .04) s.fwd = Math.round((hand() * 2 - 1) * 10) / 10;
  if (hand() < .04) s.right = Math.round((hand() * 2 - 1) * 10) / 10;
  if (hand() < .03) s.buttons = [0, 0, 1, 1, 2, 4, 8, 16, 3][Math.floor(hand() * 9)];
  s.yaw = (s.yaw + (hand() - .5) * 6 + 360) % 360;
  return { seq: tick, yaw: Math.round(s.yaw * 10) / 10, pitch: 0, fwd: s.fwd, right: s.right, buttons: s.buttons };
}));
const shot = (m) => JSON.stringify(m.snapshot());
const where = (m) => m.seats.slice(0, SEATS).map((s) => [s.player.x, s.player.y, s.player.z]);
const feed = (m, tick) => { script[tick].forEach((c, seat) => m.input(seat, [c])); m.step(); };
// The bowl with every input on its own tick: what it would send on each tick, and where everyone was.
const truth = bowl(), shots = [null], places = [null];
for (let tick = 1; tick <= TICKS; tick++) { feed(truth, tick); shots.push(shot(truth)); places.push(where(truth)); }
// …and the same bowl left alone a second after, asked only then what it would send. (Asking is not
// free of effect: a snapshot carries what is new, the stains made since the last one, and then it is
// no longer new. So a bowl asked every tick and one asked at the end are compared with their like.)
const quiet = bowl();
for (let tick = 1; tick <= TICKS; tick++) feed(quiet, tick);
for (let k = 0; k < REST; k++) quiet.step();
const settled = shot(quiet);

test('a bowl put back and stepped again is the same bowl', () => {
  const m = bowl();
  for (let tick = 1; tick <= TICKS; ) {
    const kept = saveBowl(m, [roof]), span = Math.min(1 + (tick * 7) % 23, TICKS - tick + 1);
    for (let k = 0; k < span; k++) feed(m, tick + k);
    restoreBowl(m, kept);
    for (let k = 0; k < span; k++) { feed(m, tick + k); assert.equal(shot(m), shots[tick + k], `tick ${tick + k}`); }
    tick += span;
  }
});

test('a different future, put back, leaves no mark', () => {
  const m = bowl();
  for (let tick = 1; tick <= TICKS; tick++) {
    const kept = saveBowl(m, [roof]);
    // (The far hands doing what they did the tick before: a guess.)
    script[tick].forEach((c, seat) => m.input(seat, [seat >= 2 ? { ...script[Math.max(1, tick - 1)][seat], seq: c.seq } : c]));
    m.step();
    restoreBowl(m, kept);
    feed(m, tick);
    assert.equal(shot(m), shots[tick], `tick ${tick}`);
  }
});

// Two boxes, two players on each, and a link that takes `delay` ticks and up to `jitter` more.
function pair(delay, jitter, guess) {
  const boxes = [0, 1].map(() => new Replica(bowl(), { same: [roof], keep: 40, guess }));
  const home = (seat) => (seat < 2 ? 0 : 1), wire = rng(7), inbox = [[], []], far = [];
  for (let tick = 1; tick <= TICKS + REST; tick++) {
    boxes.forEach((box, b) => {
      inbox[b] = inbox[b].filter((w) => w.at > tick || (box.remote(w.word), false));
      // A box says something for each of its seats on every tick, even that nothing came: silence is part of the truth.
      for (let seat = 0; seat < SEATS; seat++) if (home(seat) === b)
        inbox[1 - b].push({ at: tick + delay + Math.floor(wire() * (jitter + 1)), word: box.local(seat, tick <= TICKS ? [script[tick][seat]] : []) });
      box.step();
    });
    if (tick <= TICKS) boxes.forEach((box, b) => where(box.match).forEach((p, seat) => {
      const q = places[tick][seat];
      if (home(seat) !== b) far.push(Math.hypot(p[0] - q[0], p[1] - q[1], p[2] - q[2]));
    }));
  }
  // The last words are still on the wire: let them land, so what is compared is what both boxes know.
  boxes.forEach((box, b) => { for (const w of inbox[b]) box.remote(w.word); box.settle(); });
  far.sort((a, b) => a - b);
  return { boxes, mid: far[far.length >> 1], most: far[Math.floor(far.length * .95)] };
}

for (const [name, delay, jitter] of [['a near box (15 ms)', 1, 0], ['across the ocean (42 ms, uneven)', 3, 1], ['a bad link (150 ms, uneven)', 9, 4]])
  test(`two boxes over ${name} end at the bowl one box would have made`, () => {
    for (const guess of [false, true]) {
      const { boxes } = pair(delay, jitter, guess);
      for (const box of boxes) { assert.equal(box.lost, 0); assert.equal(shot(box.match), settled); }
      assert.ok(boxes[0].again > 0); // (it did go back)
    }
  });

test('a far player guessed to go on as they were is shown nearer the truth than one waited for', () => {
  const waited = pair(3, 1, false), guessed = pair(3, 1, true);
  assert.ok(waited.mid > .1, `waited ${waited.mid}`); // (a body moving is tens of centimetres on in 50 ms)
  assert.ok(guessed.mid < waited.mid / 4 && guessed.most < waited.most / 2, `${guessed.mid} ${guessed.most} against ${waited.mid} ${waited.most}`);
});

test('a word older than a box can go back for is counted lost', () => {
  const box = new Replica(bowl(), { same: [roof], keep: 5 });
  for (let tick = 1; tick <= 20; tick++) box.step();
  assert.equal(box.remote({ tick: 3, seat: 2, commands: [script[3][2]] }), false);
  assert.equal(box.lost, 1);
  assert.equal(box.remote({ tick: 18, seat: 2, commands: [script[18][2]] }), true);
});
