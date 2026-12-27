// ✂️ The cut of a taped game (film/game-cut.mjs), read off made-up tapes.
import test from 'node:test';
import assert from 'node:assert/strict';
import { ownBody, evened, topSpeed, cutOf, titlePNG, cardPNG } from '../film/game-cut.mjs';

// A tape: `at(i)` gives frame i's player and what else the frame holds.
const tape = (n, at) => Array.from({ length: n }, (_, i) => { const { survival, events = [], mid, ...p } = at(i); return { type: 'snapshot', tick: 100 + i * 2, players: [{ x: 0, y: 1.7, z: 0, yaw: 0, pitch: 0, life: 1, alive: true, deaths: 0, ...p }], survival, events, ...(mid && { mid: [mid] }) }; });
const gib = (id, tick) => ({ id, tick, type: 'gib', zombie: true, attacker: 0 });

test('the body is there on every tick: halfway on an old tape, the taped tick on a new one', () => {
  const old = ownBody(tape(4, i => ({ x: i * 2 * .2, yaw: 350 + i * 8 })), 0);
  assert.equal(old.length, 7);
  assert.ok(Math.abs(old[1].x - .2) < 1e-9 && !old[1].real && old[2].real);
  assert.deepEqual(old.map(p => Math.round(p.yaw)), [350, 354, 358, 362, 366, 370, 374], 'the yaw runs on past north');
  const now = ownBody(tape(3, i => ({ x: i, mid: [i - .9, 1.7, 0, 5, 0] })), 0);
  assert.ok(Math.abs(now[1].x - .1) < 1e-9 && now[1].real && now[1].yaw === 5);
});

test('a clump of inputs is evened out, and a door or a new life is left a cut', () => {
  // Runs at 10 m/s, stands 8 ticks, then covers them all at once; later it is put 30 m away.
  const x = i => i < 20 ? i / 3 : i < 24 ? 20 / 3 : i < 40 ? i / 3 : i / 3 + 30;
  const own = ownBody(tape(60, i => ({ x: x(i) })), 0), even = evened(own);
  assert.ok(topSpeed(own) > 40, 'the lurch is on the tape: ' + topSpeed(own));
  assert.ok(topSpeed(even) < 20, 'and evened in the video: ' + topSpeed(even));
  assert.equal(own.filter(p => p.cut).length, 1);
  const at = own.findIndex(p => p.cut);
  assert.ok(even[at].x - even[at - 1].x > 29, 'the door is still one step');
  assert.ok(Math.abs(even[10].x - own[10].x) < .01, 'a steady run is where it was');
  assert.deepEqual(even.map(p => [p.y, p.yaw]), own.map(p => [p.y, p.yaw]), 'height and look are untouched');
});

test('the cut: a late start, each room named, a double kill from behind, the last kill slowed, a card', () => {
  const total = 5, t = tape(1500, i => {
    const space = i < 600 ? 1 : i < 700 ? 2 : i < 1100 ? 3 : i < 1200 ? 4 : 5;
    return { x: i < 150 ? 0 : (i - 150) * .1, survival: { phase: i >= 1450 ? 'won' : 'fight', wave: Math.ceil(space / 2), total, space, kills: i >= 1400 ? 4 : 0 },
      events: [...(i === 400 || i === 401 ? [gib(1, 900), gib(2, 902)] : []), ...(i === 900 ? [gib(3, 1900)] : []), ...(i === 1400 ? [gib(4, 2900)] : [])] };
  });
  const cut = cutOf(t, 0, { handle: 'moss', room: 'foundry-zombies' });
  assert.ok(cut.start > 180 && cut.start < 300, 'a second and a half before the first step, tick ' + cut.start);
  assert.deepEqual(cut.titles.map(x => [x.title, x.sub]), [['FOUNDRY', '@moss'], ['FORGE', 'wave 2 of 5'], ['DEPOT', 'wave 3 of 5']]);
  assert.equal(cut.kills, 4, 'a kill said on two frames is one kill');
  assert.equal(cut.shots.length, 3, 'the two rooms and the double kill');
  assert.ok(cut.shots[0][0] < 800 && cut.shots[0][1] > 802 && cut.shots[0][2] === 5);
  assert.deepEqual(cut.slow.map(Math.round), [2800 - 27, 2800 + 42]);
  assert.deepEqual(cut.card, { title: 'FOUNDRY CLEARED', lines: ['@moss', '4 kills   0 deaths   0:43'] });
  const lost = cutOf(t.slice(0, 800), 0, { handle: 'moss', room: 'foundry-zombies' });
  assert.equal(lost.card.title, 'FOUNDRY WAVE 2');
});

test('the words are PNGs with a clear ground', () => {
  for (const png of [titlePNG(320, 180, { title: 'FORGE', sub: 'wave 2 of 5' }), cardPNG(320, 180, { title: 'FOUNDRY CLEARED', lines: ['@moss', '4 kills'] })]) {
    assert.deepEqual([...png.subarray(0, 8)], [137, 80, 78, 71, 13, 10, 26, 10]);
    assert.equal(png.readUInt32BE(16), 320); assert.equal(png[25], 6, 'with an alpha');
  }
});
