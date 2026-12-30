// ❄️ The holiday bowl: its one game, its held tide and its weather.
import test from 'node:test';
import assert from 'node:assert/strict';
import { Match } from '../match.mjs';
import { SNOW, HAND, SNOW_SCHEME, readBall, snowLaunch, snowAt } from '../snowball.mjs';
import { command, bowlMovement } from '../net.mjs';
import { voyage, bowlSurface, SEA_PERIOD } from '../bowl-ship.mjs';
import { holidayWeather, CLEAR } from '../weather.mjs';
import { slabOf, STAGE, STAGE_HALF, HZ, HOLIDAY_BOWL, FOCUSED_BOWL, bowlFocused, placeFor, HOME_ROOM } from '../world.mjs';
import { MAYPOLE } from '../maypole.mjs';
import { RIBBONS } from '../ribbons.mjs';
import { RAXBOWLPOLE } from '../raxbowlpole.mjs';
import { windowAllowed } from '../bowl-windows.mjs';

const epoch = Date.UTC(2026, 11, 24);
function bowl() {
  const m = new Match();
  m.stageScheme = 'practice';
  m.half = STAGE_HALF;
  m.setWalls([{ ...slabOf(STAGE_HALF), round: STAGE_HALF, ship: true }]);
  m.now = () => epoch + m.tick * 1000 / HZ;
  m.phase = 'playing';
  m.setFocusedBowl('holiday');
  return m;
}
const RING = 2.1; // (m out from the pole, where the ribbons hang to the hand)
function seated(m, x, z, yaw) {
  const seat = m.join(), p = m.seats[seat].player;
  delete p.skyEntry;
  Object.assign(p, { x, z, y: 1.7, vx: 0, vy: 0, vz: 0, yaw, pitch: 0, onGround: true, alive: true });
  delete m.seats[seat].entryUntil;
  return seat;
}
const press = (m, seat, fields) => m.input(seat, [{ seq: (m.seats[seat].queue.at(-1)?.seq ?? m.seats[seat].ack) + 1, fwd: 0, right: 0, yaw: m.seats[seat].player.yaw, pitch: 0, buttons: 0, ...fields }]);

const run = (m, seat, ticks, fields, each) => { for (let i = 0; i < ticks; i++) { press(m, seat, typeof fields === 'function' ? fields(i) : fields); m.step(); each?.(m.seats[seat].player, i); } };
// Make a ball, draw it back for `pull` ticks and let it go.
function pitch(m, seat, pull = SNOW.pull) {
  run(m, seat, 1, { snow: true });
  run(m, seat, SNOW.pack + 1, {});
  run(m, seat, pull, { snow: true });
  run(m, seat, SNOW.whip + 1, {}); // (the arm comes over before the ball is away)
}

test('a throw survives both transports and focus, and nothing else of a hand does', () => {
  const c = command({ seq: 1, fwd: 0, right: 0, yaw: 0, pitch: 0, snow: true, use: true, fire: true });
  assert.equal(c.snow, true);
  assert.deepEqual([bowlMovement(c).snow, bowlMovement(c).use, bowlMovement(c).fire], [true, undefined, undefined]);
  assert.equal(command({ seq: 1, fwd: 0, right: 0, yaw: 0, pitch: 0, snow: 1 }).snow, undefined);
});

test('a snowball hits, scores, shoves and does not hurt; ten points take the round, which starts over', () => {
  const m = bowl(), a = seated(m, 0, 2, 0), b = seated(m, 0, 7, 180);
  const health = m.seats[b].player.health;
  pitch(m, a);
  assert.equal(m.snapshot().snow.balls.length, 1);
  const told = readBall(m.snapshot().snow.balls[0]);
  assert.ok(snowAt(told, .1).z > told.z + 1, 'it flies the way the thrower looks');
  let shoved = 0;
  for (let i = 0; i < 40; i++) { m.step(); shoved = Math.max(shoved, m.seats[b].player.z - 7); }
  const first = m.snapshot().snow.scores[a];
  assert.ok(first >= 1 && first <= 2, `one hit: ${first}`);
  assert.ok(shoved > .1, `shoved ${shoved}`);
  assert.equal(m.seats[b].player.health, health);
  assert.equal(m.snapshot().snow.balls.length, 0);
  m.seats[a].snow = SNOW.goal - 1;
  Object.assign(m.seats[a].player, { x: 0, z: 2, y: 1.7, vx: 0, vz: 0, vy: 0 });
  Object.assign(m.seats[b].player, { x: 0, z: 6, y: 1.7, vx: 0, vz: 0, vy: 0 });
  pitch(m, a);
  for (let i = 0; i < 40; i++) m.step();
  assert.equal(m.snapshot().snow.winner, a);
  assert.ok(m.events.some(e => e.type === 'snowwin' && e.seat === a));
  for (let i = 0; i < SNOW.cheer; i++) m.step();
  assert.equal(m.snapshot().snow.winner, undefined);
  assert.deepEqual(m.snapshot().snow.scores.filter(Boolean), []);
});

test('a snowball is made on the snow, held, drawn back and thrown harder the further it was drawn', () => {
  const m = bowl(), a = seated(m, 0, 4, 0), hand = () => m.snapshot().snow.hands[a];
  run(m, a, 1, { snow: true });
  assert.equal(hand()[0], HAND.pack);
  // Holding on through the making draws nothing back: it takes a fresh press.
  run(m, a, SNOW.pack + 20, { snow: true });
  assert.equal(hand()[0], HAND.hold);
  run(m, a, 60, {});
  assert.equal(hand()[0], HAND.hold);
  run(m, a, 5, { snow: true });
  assert.equal(hand()[0], HAND.pull);
  assert.equal(m.snowFight.balls.length, 0);
  run(m, a, 1, {});
  assert.equal(hand()[0], HAND.whip);
  assert.equal(m.snowFight.balls.length, 0);
  run(m, a, SNOW.whip, {});
  assert.equal(hand(), 0);
  const speed = () => { const b = m.snowFight.balls.at(-1); return Math.hypot(b.vx, b.vz); };
  const soft = speed();
  pitch(m, a);
  assert.ok(speed() > soft + 8, `${soft} then ${speed()}`);
  // Off the snow there is nothing to make one of.
  Object.assign(m.seats[a].player, { y: 6, onGround: false, vy: 0 });
  run(m, a, 1, { snow: true });
  assert.equal(hand(), 0);
});

test('the holiday closes every other game, and ending it reopens them', () => {
  const m = bowl();
  assert.equal(m.snapshot().bowlMode, HOLIDAY_BOWL);
  assert.ok(!m.rc);
  assert.equal(m.bowlScheme, SNOW_SCHEME);
  assert.equal(m.snapshot().trampBowl, undefined);
  for (const stone of ['soccer', 'saber', 'rocket', 'flower', 'flying-heads', 'obby']) assert.equal(m.canPlay(stone), false, stone);
  for (const part of [undefined, 'x']) assert.equal(windowAllowed({ part }, 'holiday'), false);
  assert.equal(windowAllowed({ part: 'x' }, true), true);
  m.setFocusedBowl(true);
  assert.equal(m.snapshot().bowlMode, FOCUSED_BOWL);
  assert.equal(m.snapshot().snow, undefined);
  m.setFocusedBowl(false);
  assert.equal(m.snapshot().bowlMode, undefined);
  assert.equal(m.canPlay('soccer'), true);
  assert.equal(m.bowlScheme, null);
  assert.equal(m.snapshot().trampBowl,undefined);
  assert.equal(m.snapshot().rc,undefined);
  assert.deepEqual(['open', undefined, FOCUSED_BOWL, HOLIDAY_BOWL].map(bowlFocused), [false, false, true, 'holiday']);
  assert.equal(placeFor(HOLIDAY_BOWL), HOME_ROOM);
});

test('no wave crosses the snow in a whole tide, and focus keeps its own sea', () => {
  let wet = 0, tipped = 0;
  for (let t = 0; t < SEA_PERIOD * 2; t += .5) {
    const c = voyage(epoch / 1000 + t, 'holiday');
    assert.equal(bowlSurface(c.wash, 3, 4), -Infinity);
    assert.ok(c.up[1] > .97, 'the deck stays near level');
    assert.equal(c.surge, undefined);
    const f = voyage(epoch / 1000 + t, true);
    if (bowlSurface(f.wash, 3, 4) > 0) wet++;
    if (f.up[1] < .9) tipped++;
  }
  assert.ok(wet && tipped);
});

test('it snows whatever Los Angeles does, under its own sun', () => {
  for (let s = 0; s < 400; s += 7) {
    const w = holidayWeather({ ...CLEAR, rain: 1, rise: .29, set: .7 }, s);
    assert.ok(w.snow >= .6 && w.snow <= 1 && w.rain === 0 && w.gust >= w.wind);
    assert.deepEqual([w.rise, w.set], [.29, .7]);
  }
  assert.ok(holidayWeather(null, 5).snow > 0);
});

test('a guest on a trial seat throws without being asked for a handle', () => {
  const m = bowl(), a = seated(m, 0, 0, 0);
  let asked = 0;
  m.handleNeeded = () => asked++;
  m.seats[a].trial = true;
  press(m, a, { snow: true, use: true });
  m.step();
  assert.ok(m.seats[a].snowball);
  assert.equal(asked, 0);
  m.setFocusedBowl(false);
  press(m, a, { use: true });
  assert.equal(asked, 1);
});

test('a ribbon is caught with a jump, lifts a runner, stays its length and lets go with the speed', () => {
  const m = bowl(), a = seated(m, 0, RING, 90);
  m.step();
  run(m, a, 1, { buttons: 1, jumpPressed: true });
  assert.equal(m.seats[a].player.ribbon.i, 0);
  let high = 0, fast = 0, round = 0, last = 0;
  run(m, a, 360, { fwd: 1 }, p => {
    high = Math.max(high, p.y); fast = Math.max(fast, Math.hypot(p.vx, p.vz));
    const now = Math.atan2(p.x, p.z), turn = now - last; last = now;
    round += Math.atan2(Math.sin(turn), Math.cos(turn));
    const r = p.ribbon;
    assert.ok(r && p.y >= 1.69);
    assert.ok(Math.hypot(p.x - r.x, p.y + MAYPOLE.hand - r.y, p.z - r.z) <= r.free + .4, JSON.stringify(r));
  });
  assert.ok(high > 3, `off the ground: ${high}`);
  assert.ok(fast > 9 && fast <= MAYPOLE.top + .2, `fast: ${fast}`);
  assert.ok(Math.abs(round) > 2 * Math.PI, `round the pole: ${round}`);
  const speed = Math.hypot(m.seats[a].player.vx, m.seats[a].player.vz);
  run(m, a, 1, { buttons: 1, jumpPressed: true });
  const p = m.seats[a].player;
  assert.equal(p.ribbon, undefined);
  assert.ok(Math.hypot(p.vx, p.vz) > speed * .9 && p.vy > 5);
  const health = p.health;
  run(m, a, 180, {});
  assert.equal(m.seats[a].player.onGround, true);
  assert.equal(m.seats[a].player.health, health);
});

test('a ribbon hangs free, so one is caught anywhere under them and none out on the court', () => {
  for (let k = 0; k < 16; k++) {
    const a = k * Math.PI / 8 + .01, m = bowl(), s = seated(m, Math.sin(a) * RING, Math.cos(a) * RING, 90);
    m.step();
    run(m, s, 1, { buttons: 1, jumpPressed: true });
    assert.equal(m.seats[s].player.ribbon?.i, Math.round(a / (Math.PI / 4)) % 8);
  }
  const m = bowl(), s = seated(m, 0, 4.2, 90);
  m.step();
  run(m, s, 1, { buttons: 1, jumpPressed: true });
  assert.equal(m.seats[s].player.ribbon, undefined);
});

test('the maypole is climbed to a handstand, flipped off both ways, and lands on its feet unhurt', () => {
  for (const fwd of [0, -1]) {
    const m = bowl(), a = seated(m, 0, .8, 180), health = m.seats[a].player.health;
    run(m, a, 1, { buttons: 1, jumpPressed: true });
    assert.ok(m.seats[a].player.pole);
    run(m, a, 400, { fwd: 1 });
    const top = m.seats[a].player;
    assert.equal(top.pole.top, RAXBOWLPOLE.rise);
    assert.ok(top.y > 19.8 && Math.hypot(top.x, top.z) < .01, JSON.stringify([top.x, top.y, top.z]));
    run(m, a, 1, { fwd, buttons: 1, jumpPressed: true });
    assert.equal(m.seats[a].player.footTrick, fwd ? 'backflip' : 'frontflip');
    run(m, a, 200, {});
    const p = m.seats[a].player;
    assert.ok(p.onGround && !p.pole && p.health === health, JSON.stringify([p.onGround, p.health]));
  }
  // Back comes down off the hands and onto the shaft again.
  const m = bowl(), a = seated(m, 0, .8, 180);
  run(m, a, 1, { buttons: 1, jumpPressed: true });
  run(m, a, 400, { fwd: 1 });
  run(m, a, RAXBOWLPOLE.rise + 2, { fwd: -1 });
  assert.ok(m.seats[a].player.pole && !m.seats[a].player.pole.top);
});

test('the ribbons are the holiday bowl\'s alone, and ending it lets everyone go', () => {
  const m = bowl(), a = seated(m, 0, RING, 90);
  m.step();
  run(m, a, 1, { buttons: 1, jumpPressed: true });
  m.setFocusedBowl(false);
  assert.equal(m.seats[a].player.ribbon, undefined);
  assert.equal(voyage(epoch / 1000, true).wash.maypole, undefined);
});

test('a ribbon winds on to the pole, stays wound for the next hand, and is undone the other way', () => {
  const m = bowl(), a = seated(m, 0, RING, 90);
  m.step();
  run(m, a, 1, { buttons: 1, jumpPressed: true });
  run(m, a, 900, { fwd: 1 });
  const { i, wound } = m.seats[a].player.ribbon;
  assert.ok(Math.abs(wound) > 2 * Math.PI, `wound: ${wound}`);
  run(m, a, 1, { buttons: 1, jumpPressed: true });
  run(m, a, 1000, {});
  assert.ok(m.ribbons.asleep);
  Object.assign(m.seats[a].player, { x: 9, z: 9 });
  const o = (i * (RIBBONS.links + 1) + RIBBONS.links) * 3, [x, , z] = m.ribbons.at.subarray(o, o + 3);
  const left = m.ribbons.bears(i, RIBBONS.links).wound;
  assert.ok(Math.abs(left) > Math.abs(wound) * .6, `it stays as it was left: ${left}`);
  // (Out of the pole's own reach, which comes first.)
  const out = Math.max(1.3, Math.hypot(x, z)) / Math.hypot(x, z), b = seated(m, x * out, z * out, 0), way = Math.atan2(-z * Math.sign(left), x * Math.sign(left)) * 180 / Math.PI;
  m.step();
  // (The others hang there too: this one.)
  m.seats[b].player.ribbonNear = { i, node: RIBBONS.links, ...m.ribbons.bears(i, RIBBONS.links) };
  run(m, b, 1, { buttons: 1, jumpPressed: true, yaw: way });
  assert.equal(m.seats[b].player.ribbon?.i, i);
  let least = Infinity;
  run(m, b, 900, { fwd: 1, yaw: way }, p => { if (p.ribbon) least = Math.min(least, Math.abs(p.ribbon.wound)); });
  assert.ok(least < 2.5, `undone: ${least}`);
});

test('a throw leaves from over the shoulder when the arm gets there, and goes through the middle of the look', () => {
  for (const pull of [0, .5, 1]) for (const pitch of [-10, 0, 12]) {
    const p = { x: 0, y: 1.7, z: 0, vx: 0, vy: 0, vz: 0, yaw: 0, pitch }, b = snowLaunch(p, pull);
    assert.ok(b.y > p.y - .1 && b.x < 0, 'high and on the right');
    let near = Infinity;
    for (let t = 0; t < 2; t += .002) { const q = snowAt(b, t), a = pitch * Math.PI / 180; near = Math.min(near, Math.hypot(q.x, (q.y - 1.7) * Math.cos(a) - q.z * Math.sin(a))+(q.z<3?9:0)); }
    assert.ok(near < .05, `by ${near} at ${pull} ${pitch}`);
  }
});

test('beside Raxbear a press strokes her and makes no ball, and a ball that meets her is a hit on her', () => {
  const m = bowl(), a = seated(m, 0, 5, 0);
  run(m, a, 2, {});
  assert.ok(m.cat);
  const still = () => Object.assign(m.cat, { a: 0, r: 6, h: 0, arc: 0, pounce: null, mood: 1, pose: 1, until: 9999, energy: .2, patience: 1 });
  still();
  run(m, a, 2, { snow: true });
  assert.equal(m.seats[a].snowball, undefined);
  assert.ok(m.events.some(e => e.type === 'pet' && e.took === 'purr'));
  still(); m.cat.r = 9;
  run(m, a, 1, {}); run(m, a, 2, { snow: true });
  assert.ok(m.seats[a].snowball, 'out of her reach it is a snowball');
  still(); m.cat.r = 9; m.events = [];
  m.snowFight.balls.push({ id: 991, owner: a, born: m.tick, x: 0, y: .6, z: 7, vx: 0, vy: 0, vz: 20 });
  run(m, a, 12, {});
  assert.ok(m.events.some(e => e.type === 'snowsplat' && e.cat) && m.events.some(e => e.type === 'cat' && e.say === 'mrow'), JSON.stringify(m.events));
  assert.equal(m.snapshot().snow.scores[a], 0);
  // Thrown from the hand with her under the crosshair, it goes to her.
  run(m, a, 60, {}); assert.equal(m.seats[a].snowball?.phase, 2);
  Object.assign(m.seats[a].player, { x: 0, z: 4, vx: 0, vz: 0 });
  const aim = { pitch: -Math.atan2(m.seats[a].player.y - .26, 5) * 180 / Math.PI };
  m.events = [];
  for (let k = 0; k < 90; k++) { still(); m.cat.r = 9; run(m, a, 1, { ...aim, ...(k < 30 && { snow: true }) }); }
  assert.ok(m.events.some(e => e.type === 'snowsplat' && e.cat), JSON.stringify(m.events));
});
