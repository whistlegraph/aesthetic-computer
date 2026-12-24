// ❄️ The holiday bowl: its one game, its held tide and its weather.
import test from 'node:test';
import assert from 'node:assert/strict';
import { Match } from '../match.mjs';
import { SNOW, readBall, snowAt } from '../snowball.mjs';
import { command, bowlMovement } from '../net.mjs';
import { voyage, bowlSurface, SEA_PERIOD } from '../bowl-ship.mjs';
import { holidayWeather, CLEAR } from '../weather.mjs';
import { slabOf, STAGE, STAGE_HALF, HZ, HOLIDAY_BOWL, FOCUSED_BOWL, bowlFocused, placeFor, HOME_ROOM } from '../world.mjs';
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
function seated(m, x, z, yaw) {
  const seat = m.join(), p = m.seats[seat].player;
  delete p.skyEntry;
  Object.assign(p, { x, z, y: 1.7, vx: 0, vy: 0, vz: 0, yaw, pitch: 0, onGround: true, alive: true });
  delete m.seats[seat].entryUntil;
  return seat;
}
const press = (m, seat, fields) => m.input(seat, [{ seq: (m.seats[seat].queue.at(-1)?.seq ?? m.seats[seat].ack) + 1, fwd: 0, right: 0, yaw: m.seats[seat].player.yaw, pitch: 0, buttons: 0, ...fields }]);

test('a throw survives both transports and focus, and nothing else of a hand does', () => {
  const c = command({ seq: 1, fwd: 0, right: 0, yaw: 0, pitch: 0, snow: true, use: true, fire: true });
  assert.equal(c.snow, true);
  assert.deepEqual([bowlMovement(c).snow, bowlMovement(c).use, bowlMovement(c).fire], [true, undefined, undefined]);
  assert.equal(command({ seq: 1, fwd: 0, right: 0, yaw: 0, pitch: 0, snow: 1 }).snow, undefined);
});

test('a snowball hits, scores, shoves and does not hurt; ten points take the round, which starts over', () => {
  const m = bowl(), a = seated(m, 0, 2, 0), b = seated(m, 0, 7, 180);
  const health = m.seats[b].player.health;
  press(m, a, { snow: true });
  m.step();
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
  Object.assign(m.seats[b].player, { x: 0, z: 6, y: 1.7, vx: 0, vz: 0, vy: 0 });
  press(m, a, { snow: true });
  for (let i = 0; i < 40; i++) m.step();
  assert.equal(m.snapshot().snow.winner, a);
  assert.ok(m.events.some(e => e.type === 'snowwin' && e.seat === a));
  for (let i = 0; i < SNOW.cheer; i++) m.step();
  assert.equal(m.snapshot().snow.winner, undefined);
  assert.deepEqual(m.snapshot().snow.scores.filter(Boolean), []);
});

test('a held throw is paced by the room', () => {
  const m = bowl(), a = seated(m, 0, 0, 0);
  let thrown = 0;
  for (let i = 0; i < HZ; i++) { press(m, a, { snow: true }); m.step(); thrown = Math.max(thrown, m.events.filter(e => e.type === 'snowtoss').length); }
  assert.ok(thrown >= 3 && thrown <= 4, `${thrown} in a second`);
});

test('the holiday closes every other game, and ending it reopens them', () => {
  const m = bowl();
  assert.equal(m.snapshot().bowlMode, HOLIDAY_BOWL);
  assert.ok(!m.rc);
  for (const stone of ['soccer', 'saber', 'rocket', 'flower', 'flying-heads', 'obby']) assert.equal(m.canPlay(stone), false, stone);
  for (const part of [undefined, 'x']) assert.equal(windowAllowed({ part }, 'holiday'), false);
  assert.equal(windowAllowed({ part: 'x' }, true), true);
  m.setFocusedBowl(true);
  assert.equal(m.snapshot().bowlMode, FOCUSED_BOWL);
  assert.equal(m.snapshot().snow, undefined);
  m.setFocusedBowl(false);
  assert.equal(m.snapshot().bowlMode, undefined);
  assert.equal(m.canPlay('soccer'), true);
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
  assert.equal(m.snowFight.balls.length, 1);
  assert.equal(asked, 0);
  m.setFocusedBowl(false);
  press(m, a, { use: true });
  assert.equal(asked, 1);
});
