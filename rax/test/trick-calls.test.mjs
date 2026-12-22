// 🎙️ The announcer's trick calls: counting, the words and notes of each key,
// the voice bank, the player and the ranked result (trick-calls.mjs).
import test from 'node:test';
import assert from 'node:assert/strict';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawn, move } from '../world.mjs';
import { ScoreStore } from '../scores.mjs';
import { raxballVoice } from '../raxball-voice.mjs';
import { trickVoice } from '../trick-voice.mjs';
import { BOWL_TRAMPOLINE } from '../trampoline.mjs';
import { trickEndLines } from '../trick-hud.mjs';
import { bounceCounter, LEVELS } from '../trampoline-combo.mjs';
import { awardParts, callHeat, callLine, callMelody, COUNT_MAX, countKey, endKey, flipsDone, lessonKey, numberWords, seatWatch,
  trickKey, trickWatch, TRICK_GAMES } from '../trick-calls.mjs';

test('numbers are said as words and every key reads back to a line of the game only', () => {
  assert.deepEqual([1, 12, 20, 21, 99, 100, 342].map(numberWords),
    ['one', 'twelve', 'twenty', 'twenty one', 'ninety nine', 'one hundred', 'three hundred forty two']);
  assert.equal(callLine(countKey(1)).text, 'One!');
  assert.equal(callLine(countKey(6)).text, 'Six!!');
  assert.equal(callLine(countKey(21)).text, 'TWENTY ONE!!!');
  assert.equal(callLine(endKey('bounce', 7)).text, 'Seven bounces!!');
  assert.equal(callLine(trickKey('triple backflip layout')).text, 'Triple backflip layout!');
  assert.equal(callLine(trickKey('5× flip')).text, 'Five flips!!');
  assert.equal(callLine(trickKey('2x kickflip')).text, 'Double kickflip!');
  assert.equal(callLine(trickKey('360 shove-it')).text, 'Three sixty shove it!');
  assert.equal(callLine(trickKey('Side Dash')).text, 'Side dash!');
  assert.equal(callLine(trickKey('double jump')).text, 'Double jump!');
  assert.equal(callLine('record').text, 'NEW RECORD!!!');
  assert.equal(trickKey('double slide'), null);
  assert.equal(trickKey('say anything'), null);
  for (const key of ['n-0', 'n-1000', 'n-01', 'n-3x', 'e-kills-3', 'e-bounce-0', 't-', 't-1x-backflip', 't-2x-slide',
    't-hello', 'constructor', '__proto__', 'other', '', null, 3, 'n-' + '9'.repeat(60)])
    assert.equal(callLine(key), null, String(key));
  assert.deepEqual(awardParts('4× gainer full twist'), { count: 4, base: 'gainer full twist' });
});

test('the announcer warms up with the count, and a count climbs the scale', () => {
  assert.deepEqual([1, 2, 3, 4, 5, 7, 8, 30].map(callHeat), [0, 0, 1, 1, 2, 2, 3, 3]);
  const said = [1, 3, 5, 8].map(n => callLine(countKey(n)).delivery);
  for (let i = 1; i < said.length; i++) {
    assert.ok(said[i].style > said[i - 1].style && said[i].stability < said[i - 1].stability && said[i].speed > said[i - 1].speed);
  }
  const notes = Array.from({ length: 11 }, (_, i) => callMelody(countKey(i + 1))[0]);
  for (let i = 1; i < notes.length; i++) assert.ok(notes[i] > notes[i - 1], 'each count is a step up');
  assert.deepEqual(notes.slice(0, 3), [57, 59, 61]);
  assert.notEqual(callMelody(countKey(12))[0], callMelody(countKey(13))[0]); // (past the top it keeps moving)
  assert.equal(callMelody(countKey(21)).length, 2);
  // One note a word, and a run's name resolves above its count.
  for (const key of [endKey('bounce', 4), endKey('bounce', 23), trickKey('gainer full twist'), trickKey('360 shove-it'), 'best', 'record'])
    assert.equal(callMelody(key).length, callLine(key).words.split(' ').length, key);
  const [count, name] = callMelody(endKey('bounce', 4));
  assert.ok(name > count);
  assert.ok(callMelody(trickKey('triple backflip')).at(-1) > callMelody(trickKey('backflip')).at(-1));
  assert.equal(callMelody('has-nofo'), null);
});

const body = overrides => ({ ...spawn(0), x: 0, z: 0, yaw: 0, ...overrides });
const walk = (p, cmd = {}) => move(p, { yaw: 0, fwd: 1, right: 0, buttons: 0, ...cmd }, [], 0, [], false, null, 128);

test('a held tuck is counted in the air from the second flip, named as it lands and ended as a run', () => {
  const watch = seatWatch();
  let p = body({ y: 2.45, vy: 25, onGround: false });
  assert.deepEqual(watch(p), []);
  const calls = [];
  for (let seq = 1; seq <= 180 && !p.onGround; seq++) {
    p = walk(p, { fwd: 1, buttons: 2, seq });
    for (const call of watch(p)) calls.push({ ...call, air: !p.onGround });
  }
  assert.equal(p.footAward.name, 'triple frontflip');
  assert.deepEqual(calls, [
    { kind: 'count', game: 'flip', count: 2, air: true },
    { kind: 'count', game: 'flip', count: 3, air: true },
    { kind: 'trick', name: 'triple frontflip', count: 3, air: false },
    { kind: 'end', game: 'flip', count: 3, air: false },
  ]);
  assert.equal(flipsDone(p), 0);
  for (let i = 0; i < 30; i++) assert.deepEqual(watch(p = walk(p, { fwd: 0 })), [], 'an award is called once');
});

test('one flip is named, not counted, and the same plain trick rests before it is named again', () => {
  const watch = seatWatch();
  const p = body();
  watch(p);
  const award = (name, seq) => watch({ ...p, footAward: { name, seq } });
  assert.deepEqual(award('backflip', 1), [{ kind: 'trick', name: 'backflip', count: 1 }]);
  assert.deepEqual(award('backflip', 2), []);
  assert.deepEqual(award('slide', 3), [{ kind: 'trick', name: 'slide', count: 1 }]);
  assert.deepEqual(award('some new move', 4), []);
  // A double is news every time, and is a run.
  assert.deepEqual(award('double backflip', 5).map(c => c.kind), ['trick', 'end']);
  assert.deepEqual(award('double backflip', 6).map(c => c.kind), ['trick', 'end']);
  for (let i = 0; i < 8 * 60; i++) watch({ ...p, footAward: { name: 'double backflip', seq: 6 } });
  assert.deepEqual(award('backflip', 7), [{ kind: 'trick', name: 'backflip', count: 1 }]);
  // The board's own award is read the same way and is not a body flip.
  assert.deepEqual(watch({ ...p, footAward: { name: 'backflip', seq: 7 }, bikeAward: { name: '2x kickflip', seq: 9 } }),
    [{ kind: 'trick', name: '2x kickflip', count: 2 }]);
});

test('clean bounces are counted from the first and the run ends when the streak breaks, the bed is left or the body dies', () => {
  const watch = seatWatch();
  const p = body();
  const beat = (streak, phase = 'rise') => watch({ ...p, trampolineBeat: { phase, streak } });
  assert.deepEqual(watch(p), []);
  assert.deepEqual(beat(1), [{ kind: 'count', game: 'bounce', count: 1 }]);
  assert.deepEqual(beat(1, 'fall'), []);
  assert.deepEqual(beat(1, 'compress'), []);
  assert.deepEqual(beat(2), [{ kind: 'count', game: 'bounce', count: 2 }]);
  assert.deepEqual(beat(3), [{ kind: 'count', game: 'bounce', count: 3 }]);
  assert.deepEqual(beat(0), [{ kind: 'end', game: 'bounce', count: 3 }]);
  assert.deepEqual(beat(0), []);
  assert.deepEqual(beat(1), [{ kind: 'count', game: 'bounce', count: 1 }]);
  assert.deepEqual(watch(p), [], 'one bounce is not a run');
  beat(1); beat(2);
  assert.deepEqual(watch(p), [{ kind: 'end', game: 'bounce', count: 2 }]);
  beat(1); beat(2); beat(3); beat(4);
  assert.deepEqual(watch({ ...p, alive: false }), [{ kind: 'end', game: 'bounce', count: 4 }]);
  assert.deepEqual(watch({ ...p, alive: false }), []);
  // The next life starts clean and never replays the award it died with.
  assert.deepEqual(watch({ ...p, life: (p.life || 0) + 1, footAward: { name: 'backflip', seq: 50 } }), []);
});

test('a room gives each call its seat and keys, ranks a finished run and starts over when the seat changes hands', () => {
  const placed = [];
  const watch = trickWatch((seat, game, count) => {
    placed.push([seat, game, count]);
    return seat === 1 ? { rank: count >= 3 ? 1 : 4, best: true, record: count >= 3 } : null;
  });
  const p = body(), seats = [null, { player: { ...p } }, { player: { ...p } }];
  assert.deepEqual(watch(seats), []);
  const bounce = (seat, streak) => { seats[seat].player = { ...p, trampolineBeat: { phase: 'rise', streak } }; return watch(seats); };
  assert.deepEqual(bounce(1, 1), [{ kind: 'count', game: 'bounce', count: 1, seat: 1, keys: ['n-1'] }]);
  bounce(1, 2); bounce(1, 3);
  assert.deepEqual(bounce(1, 0), [{ kind: 'end', game: 'bounce', count: 3, seat: 1, keys: ['e-bounce-3', 'record'], rank: 1, best: true, record: true }]);
  bounce(2, 1); bounce(2, 2);
  assert.deepEqual(bounce(2, 0), [{ kind: 'end', game: 'bounce', count: 2, seat: 2, keys: ['e-bounce-2'] }], 'a guest is not ranked');
  seats[1].player = { ...p, footAward: { name: 'double sideflip', seq: 3 } };
  assert.deepEqual(watch(seats), [
    { kind: 'trick', name: 'double sideflip', count: 2, seat: 1, keys: ['t-2x-sideflip'] },
    { kind: 'end', game: 'flip', count: 2, seat: 1, keys: ['best'], rank: 4, best: true, record: false },
  ]);
  assert.deepEqual(placed, [[1, 'bounce', 3], [2, 'bounce', 2], [1, 'flip', 2]]);
  // Someone new sits in a seat mid-streak: their count is their own.
  bounce(2, 1); bounce(2, 2);
  seats[2] = { player: { ...p, trampolineBeat: { phase: 'rise', streak: 5 } } };
  assert.deepEqual(watch(seats).map(c => [c.kind, c.count]), [['count', 5]]);
});

test('the voice bank renders trick lines once, with their own delivery, and nothing else', async () => {
  const asked = [];
  const bank = raxballVoice(async (text, delivery) => { asked.push([text, delivery?.style]); return { mp3: text }; });
  assert.equal(bank.trick('t-hello'), undefined);
  assert.equal(bank.get('n-0'), undefined);
  const clips = await Promise.all([bank.get('n-3'), bank.trick('n-3'), bank.get('n-9'), bank.get('e-bounce-2'), bank.get('goal')]);
  assert.equal(clips[0], clips[1]);
  assert.deepEqual(asked, [['Three!', .35], ['NINE!!!', .85], ['Two bounces!', .1], ['Goal!', undefined]]);
});

test('the teacher speaks only the fixed lessons for the notation on the mat', async () => {
  const styles = new Set(), keys = new Set();
  for (let n = 1; n <= COUNT_MAX; n++) {
    const { sides } = bounceCounter(n, 640, 360, 4);
    assert.equal(sides.length, 2, 'both expressions at ' + n);
    for (const { style, line } of sides) {
      const key = lessonKey(style, line);
      styles.add(style);
      keys.add(key);
      assert.equal(callLine(key)?.kind, 'lesson', line);
      assert.equal(callMelody(key), null, 'lessons use the speaking voice');
    }
  }
  assert.deepEqual(styles, new Set(Object.keys(LEVELS)));
  assert.ok(keys.size < 64, 'a bounded set of recordings serves the whole count');
  const asked = [];
  const bank = raxballVoice(async text => { asked.push(text); return { mp3: text }; });
  for (const key of ['math-', 'math-constructor', 'math-__proto__', 'math-square-10', 'math-say-anything'])
    assert.equal(bank.get(key), undefined, key);
  const square = lessonKey('square', '=2²');
  await Promise.all([bank.get(square), bank.get(lessonKey('square', '2²=')), bank.get(lessonKey('sigma', 'Σ2'))]);
  assert.deepEqual(asked, ['Two squared means two times two.', 'Sigma says add one and two.']);
  assert.notEqual(lessonKey('root', '∛512'), lessonKey('root', '√676'));
});

test('ranked runs keep a handle\'s longest of each game across a restart', async (t) => {
  const dir = await mkdtemp(join(tmpdir(), 'rax-tricks-'));
  t.after(() => rm(dir, { recursive: true, force: true }));
  const scores = new ScoreStore(dir, { saveMs: 1e9 });
  await scores.load();
  assert.deepEqual(scores.recordTrick('Ada', 'bounce', 5), { rank: 1, best: true, record: true });
  assert.deepEqual(scores.recordTrick('bo', 'bounce', 9), { rank: 1, best: true, record: true });
  assert.deepEqual(scores.recordTrick('ada', 'bounce', 4), { rank: 2, best: false, record: false }, 'a shorter run keeps their place');
  assert.deepEqual(scores.recordTrick('ada', 'bounce', 9), { rank: 1, best: true, record: false }, 'a tie shares the place and is no record');
  assert.deepEqual(scores.recordTrick('cy', 'bounce', 3), { rank: 3, best: true, record: false });
  assert.deepEqual(scores.recordTrick('cy', 'flip', 2), { rank: 1, best: true, record: true });
  for (const [handle, game, count] of [[null, 'bounce', 5], ['a b', 'bounce', 5], ['ada', 'kills', 5], ['ada', 'bounce', 1],
    ['ada', 'bounce', 1000], ['ada', 'bounce', 2.5]]) assert.equal(scores.recordTrick(handle, game, count), null);
  assert.deepEqual(scores.trickLeaders('bounce'), [['@Ada', 9], ['@bo', 9], ['@cy', 3]]);
  assert.deepEqual(scores.trickLeaders('flip'), [['@cy', 2]]);
  assert.deepEqual(scores.trickLeaders('kills'), []);
  await scores.close();
  const again = new ScoreStore(dir, { saveMs: 1e9 });
  await again.load();
  assert.deepEqual(again.trickLeaders('bounce', 2), [['@Ada', 9], ['@bo', 9]]);
  assert.deepEqual(again.recordTrick('cy', 'bounce', 3), { rank: 3, best: false, record: false });
  assert.deepEqual(again.rows().map(r => r[0]).sort(), ['@Ada', '@bo', '@cy']);
  await again.close();
});

function speaker() {
  const heard = [];
  const sfx = { audio: { currentTime: 0 }, ready: true, limiter: {}, masterVolume: { gain: { value: 1 } },
    speech(buffer, at, options) {
      const voice = { key: buffer.key, at, volume: options.volume, began: sfx.audio.currentTime, stopped: false, moved: 0 };
      heard.push(voice);
      assert.equal(options.spatial, true);
      return { time: () => (voice.stopped || sfx.audio.currentTime > voice.began + buffer.duration ? -1 : sfx.audio.currentTime - voice.began),
        at: () => { voice.moved++; }, stop: () => { voice.stopped = true; } };
    } };
  return { sfx, heard };
}

function matSpeaker(clips = {}) {
  const { sfx, heard } = speaker();
  const prepare = key => clips[key] ??= { buffer: { key, duration: key.startsWith('math-') ? 1.3 : .4 } };
  const voice = trickVoice(sfx, { prepare, localSeat: () => 1 });
  function draw(ms, n, { life = 1, phase = 'rise', progress = 0, launch = 42, math = true, width = 640, rate = 1 } = {}) {
    sfx.audio.currentTime = ms / 1000;
    const side = n && math ? bounceCounter(n, width, 360, 4).sides[1] : null;
    const player = { alive: true, life, trampolineBeat: { phase, progress, launch, streak: n } };
    voice.bounce(ms, player, side, rate, undefined, BOWL_TRAMPOLINE.release);
  }
  const echo = (ms, count, seat = 1, game = 'bounce') => {
    sfx.audio.currentTime = ms / 1000;
    voice.hear({ kind: 'count', game, count, seat, keys: [countKey(count)] }, ms, () => null);
  };
  return { clips, sfx, heard, draw, echo, voice, keys: () => heard.map(v => v.key) };
}

test('the displayed streak owns the count across slow takes, room echoes, flips and prediction rollback', () => {
  const { draw, echo, keys, clips, heard } = matSpeaker({ 'n-1': {} });
  draw(0, 0, { phase: 'ready' });
  assert.ok(clips['n-2'], 'warm the count as soon as the rider steps on the bed');
  draw(15, 0, { phase: 'compress' });
  echo(30, 1);
  draw(50, 1);
  assert.deepEqual(keys(), []);
  draw(250, 2);
  clips['n-1'].buffer = { key: 'n-1', duration: .4 };
  echo(260, 1);
  echo(270, 3, 0);
  echo(280, 3, 1, 'flip');
  draw(350, 2);
  assert.deepEqual(keys(), ['n-2']);
  draw(400, 1, { phase: 'compress' });
  assert.ok(heard[0].stopped);
  draw(450, 2);
  draw(500, 2, { phase: 'fall' });
  draw(550, 3);
  assert.deepEqual(keys(), ['n-2', 'n-3']);
  draw(600, 0);
  echo(610, 3);
  echo(620, 7, 0);
  assert.equal(keys().at(-1), 'n-7', 'the nearby jumper is audible off the mat');
  draw(650, 1);
  assert.ok(heard.at(-2).stopped, 'no competing number over the new run');
  draw(700, 1, { life: 2 });
  assert.deepEqual(keys(), ['n-2', 'n-3', 'n-7', 'n-1', 'n-1']);
});

test('a correction into the initial compression cannot repeat one, but a miss starts a fresh count', () => {
  const { draw, keys, heard } = matSpeaker();
  draw(0, 1);
  draw(50, 0, { phase: 'compress' });
  assert.ok(heard[0].stopped);
  draw(100, 1);
  draw(200, 1);
  assert.deepEqual(keys(), ['n-1']);
  draw(1500, 0, { phase: 'rise' });
  draw(2300, 0, { phase: 'compress' });
  draw(2600, 1);
  assert.deepEqual(keys(), ['n-1', 'n-1']);
});

test('teach after the number, only while the equation is visible and the explanation can finish', () => {
  const { draw, keys, heard, sfx, voice } = matSpeaker();
  draw(0, 4);
  draw(300, 4);
  assert.deepEqual(keys(), ['n-4']);
  draw(500, 4, { progress: .33 });
  assert.deepEqual(keys(), ['n-4', 'math-square-2']);
  draw(600, 4, { math: false });
  assert.ok(heard[1].stopped);
  draw(700, 5, { launch: 12 });
  draw(1150, 5, { launch: 12, progress: .9 });
  draw(1350, 6, { math: false });
  draw(1800, 6, { math: false });
  draw(1900, 7, { rate: 3 });
  draw(2350, 7, { rate: 3 });
  assert.deepEqual(keys(), ['n-4', 'math-square-2', 'n-5', 'n-6', 'n-7']);
  draw(2500, 9);
  draw(3000, 9, { progress: .3 });
  assert.equal(keys().at(-1), 'math-square-3');
  draw(3050, 10);
  assert.ok(heard.at(-2).stopped, 'a new count always wins');
  assert.equal(keys().at(-1), 'n-10');
  sfx.masterVolume.gain.value = 0;
  draw(3100, 10);
  assert.ok(heard.at(-1).stopped);
  sfx.masterVolume.gain.value = 1;
  draw(3700, 10);
  assert.equal(keys().at(-1), 'n-10', 'unmuting cannot revive the explanation');
  voice.clear();
});

test('a short reading can use the quiet tail of the count and finish before the next takeoff', () => {
  // Durations of the production three and sigma recordings. The number
  // has 200 ms of quiet at the end, the last harmony ends at 680 ms.
  const pcm = new Float32Array(880);
  pcm.fill(.1, 40, 680);
  const { draw, keys } = matSpeaker({
    'n-3': { buffer: { key: 'three', duration: .88, sampleRate: 1000, getChannelData: () => pcm } },
    'math-sigma-2': { buffer: { key: 'full', duration: 2.48 }, brief: { key: 'brief', duration: 1.94 } },
  });
  draw(0, 3, { launch: 36 });
  draw(640, 3, { launch: 36, progress: .5 });
  assert.deepEqual(keys(), ['three']);
  draw(780, 3, { launch: 36, progress: .61 });
  assert.deepEqual(keys(), ['three', 'brief']);
  draw(2870, 4);
  assert.deepEqual(keys(), ['three', 'brief', 'n-4']);
});

test('the lesson follows the equation that fits, even when a different one was prefetched', () => {
  const { draw, keys, clips, heard } = matSpeaker();
  draw(0, 9);
  assert.ok(clips['math-stairs'], 'the wide display expects 1+2+3+4');
  draw(3000, 10, { width: 90 });
  draw(3500, 10, { width: 90 });
  assert.deepEqual(keys(), ['n-9', 'n-10', 'math-sum'], 'the narrower display shows 5+5');
  draw(3600, 10);
  assert.ok(heard.at(-1).stopped, 'the expression changed mid-flight');
});

test('a missed number cannot leave a lesson behind, and a new run supersedes old totals', () => {
  const { draw, keys, voice, heard } = matSpeaker({ 'n-4': {}, 'n-5': { failed: true } });
  draw(0, 4);
  draw(950, 4);
  draw(1100, 5);
  draw(1600, 5);
  assert.deepEqual(keys(), []);
  voice.hear({ seat: 1, kind: 'end', game: 'bounce', count: 5, keys: ['e-bounce-5', 'record'] }, 1700, () => null);
  assert.deepEqual(keys(), [], 'wait until the displayed flight ends');
  draw(1800, 0);
  draw(1900, 1);
  draw(2500, 1);
  assert.deepEqual(keys(), ['e-bounce-5', 'n-1']);
  assert.ok(heard[0].stopped);
});

test('each body has one voice: a newer count replaces a waiting one, a run is summed up in order and stale lines are dropped', () => {
  const { sfx, heard } = speaker();
  const wanted = [];
  let open = true;
  const clips = {};
  const prepare = key => { wanted.push(key); return clips[key] ??= { buffer: { key, duration: .5 } }; };
  const voice = trickVoice(sfx, { prepare, available: () => open });
  const at = { x: 1, y: 2, z: 3 };
  const say = (call, ms) => { sfx.audio.currentTime = ms / 1000; voice.hear(call, ms, () => at); };
  say({ seat: 0, kind: 'count', game: 'bounce', count: 1, keys: ['n-1'] }, 0);
  assert.deepEqual(heard.map(v => v.key), ['n-1']);
  assert.equal(heard[0].at, at);
  assert.deepEqual(wanted, ['n-1', 'n-2', 'n-3', 'n-2', 'n-1'], 'the first numbers and the next one are made ready');
  // Two more counts arrive while the first is still being said: only the newest is said after it.
  say({ seat: 0, kind: 'count', game: 'bounce', count: 2, keys: ['n-2'] }, 100);
  say({ seat: 0, kind: 'count', game: 'bounce', count: 3, keys: ['n-3'] }, 200);
  // Another body is not held up by this one.
  say({ seat: 3, kind: 'trick', name: 'backflip', count: 1, keys: ['t-backflip'] }, 250);
  assert.deepEqual(heard.map(v => v.key), ['n-1', 't-backflip']);
  sfx.audio.currentTime = .6; voice.frame(600);
  assert.deepEqual(heard.map(v => v.key), ['n-1', 't-backflip', 'n-3']);
  assert.ok(heard[2].volume > heard[0].volume, 'a higher count is louder');
  // The end of a run and its place are said one after the other.
  say({ seat: 0, kind: 'end', game: 'bounce', count: 3, keys: ['e-bounce-3', 'record'], rank: 1, best: true }, 1200);
  sfx.audio.currentTime = 1.5; voice.frame(1500);
  assert.deepEqual(heard.map(v => v.key).slice(3), ['e-bounce-3']);
  sfx.audio.currentTime = 1.8; voice.frame(1800);
  assert.deepEqual(heard.map(v => v.key).slice(3), ['e-bounce-3', 'record']);
  // A count that cannot be said in time is never said late; keys that are no line of the game are ignored.
  say({ seat: 0, kind: 'count', game: 'bounce', count: 1, keys: ['n-1'] }, 2000);
  assert.equal(heard.at(-1).key, 'record');
  sfx.audio.currentTime = 3.2; voice.frame(3200);
  assert.equal(heard.at(-1).key, 'record');
  say({ seat: 0, kind: 'trick', keys: ['has-nofo', 'goal'] }, 4000);
  assert.equal(heard.at(-1).key, 'record');
  // A chat line or a replay silences what waits.
  open = false;
  say({ seat: 0, kind: 'trick', name: 'slide', count: 1, keys: ['t-slide'] }, 5000);
  open = true; sfx.audio.currentTime = 5.1; voice.frame(5100);
  assert.equal(heard.at(-1).key, 'record');
});

test('a take still being sung is said plain after a short wait, and the sung one is used once it is ready', async () => {
  const { sfx, heard } = speaker();
  let sung;
  const clip = { decoded: { key: 'plain', duration: .4 }, ready: new Promise(resolve => { sung = resolve; }) };
  const voice = trickVoice(sfx, { prepare: key => (key === 'n-4' ? clip : { buffer: { key, duration: .4 } }) });
  voice.hear({ seat: 0, kind: 'count', game: 'bounce', count: 4, keys: ['n-4'] }, 0, () => null);
  assert.equal(heard.length, 0);
  voice.frame(60);
  assert.equal(heard.length, 0);
  voice.frame(130);
  assert.deepEqual(heard.map(v => v.key), ['plain']);
  const next = { decoded: { key: 'plain', duration: .4 }, ready: new Promise(resolve => { sung = resolve; }) };
  const second = trickVoice(sfx, { prepare: () => next });
  second.hear({ seat: 0, kind: 'end', game: 'bounce', count: 4, keys: ['e-bounce-4'] }, 0, () => null);
  second.frame(50);
  next.buffer = { key: 'sung', duration: .4 };
  sung();
  await next.ready;
  await null;
  assert.equal(heard.at(-1).key, 'sung');
});

test('a finished run reads as its count, its place and the leaders, with your own row marked', () => {
  const lines = trickEndLines({ game: 'bounce', count: 7, rank: 2, best: true, record: false, top: [['@bo', 9], ['@Ada', 7], ['@cy', 3], 'bad'] }, TRICK_GAMES, '@ada');
  assert.deepEqual(lines, { summary: 'x7 bounces  new best #2', record: false,
    rows: [{ text: '1 @bo 9', own: false }, { text: '2 @Ada 7', own: true }, { text: '3 @cy 3', own: false }] });
  assert.equal(trickEndLines({ game: 'flip', count: 3, rank: 1, best: true, record: true, top: [] }, TRICK_GAMES).summary, 'x3 flips  new record');
  assert.equal(trickEndLines({ game: 'flip', count: 3, rank: 1, best: true, top: [] }, TRICK_GAMES).summary, 'x3 flips  new best #1', 'a tied first is a best');
  assert.equal(trickEndLines({ game: 'flip', count: 2, rank: 5, best: false }, TRICK_GAMES).summary, 'x2 flips  #5');
  assert.equal(trickEndLines({ game: 'flip', count: 2, rank: null }, TRICK_GAMES).summary, 'x2 flips', 'a guest has no place');
  assert.equal(trickEndLines({ game: 'kills', count: 2 }, TRICK_GAMES), null);
  assert.equal(trickEndLines(null, TRICK_GAMES), null);
});

test('a room tells its screens about a landed double, ranks it for the handle and serves the takes', async (t) => {
  const { once, on } = await import('node:events');
  const { WebSocket } = await import('ws');
  const { createRaxServer } = await import('../server.mjs');
  const { PROTOCOL } = await import('../world.mjs');
  const dir = await mkdtemp(join(tmpdir(), 'rax-trick-room-'));
  t.after(() => rm(dir, { recursive: true, force: true }));
  const rendered = [];
  const ballVoice = raxballVoice(async text => { rendered.push(text); return { mp3: 'AAAA', starts: text.split(' ').map((_, i) => i * .2) }; });
  const app = createRaxServer({ stateDir: dir, guests: true, listHandles: async () => ['ada'], ballVoice,
    verifyIdentity: async () => ({ handle: 'ada', sub: 'test:ada' }), resolveHandleColors: async () => null });
  await app.ready;
  app.server.listen(0, '127.0.0.1'); await once(app.server, 'listening');
  const port = app.server.address().port;
  const ws = new WebSocket(`ws://127.0.0.1:${port}/play?room=lobby&protocol=${PROTOCOL}&account=1&stay=1`);
  const messages = on(ws, 'message', { signal: AbortSignal.timeout(8000) });
  const calls = async (want) => {
    const seen = new Map();
    while (seen.size < want) {
      const { value: [raw] } = await messages.next();
      let m; try { m = JSON.parse(raw); } catch { continue; }
      for (const event of m.events || []) if (event.type === 'trickcall') seen.set(event.id, event);
    }
    return [...seen.values()];
  };
  try {
    await once(ws, 'open');
    ws.send(JSON.stringify({ type: 'identity' }));
    ws.send(JSON.stringify({ type: 'account', accessToken: 'test-ada' }));
    let room, seat = -1;
    for (let i = 0; i < 200 && seat < 0; i++) {
      await new Promise(r => setTimeout(r, 25));
      room = app.rooms.get('lobby');
      seat = room?.match.seats.findIndex((s, i) => s?.player?.alive && room.members[i]?.handle === 'ada') ?? -1;
    }
    assert.ok(seat >= 0, 'seated');
    // Let the watcher see this rider standing before awarding the trick.
    const tick = room.match.tick;
    for (let i = 0; i < 100 && room.match.tick === tick; i++) await new Promise(r => setTimeout(r, 10));
    assert.notEqual(room.match.tick, tick);
    const player = room.match.seats[seat].player;
    player.footAward = { name: 'double backflip', seq: (player.footAward?.seq ?? 0) + 1e6 };
    const [named, ended] = await calls(2);
    assert.deepEqual([named.kind, named.name, named.keys, named.seat], ['trick', undefined, ['t-2x-backflip'], seat]);
    assert.deepEqual({ ...ended, id: 0, tick: 0 }, { id: 0, tick: 0, type: 'trickcall', kind: 'end', game: 'flip', count: 2, seat,
      keys: ['record'], rank: 1, best: true, record: true, top: [['@ada', 2]] });
    assert.deepEqual(rendered.sort(), ['Double backflip!', 'NEW RECORD!!!']);
    const take = await (await fetch(`http://127.0.0.1:${port}/raxball-voice/t-2x-backflip`)).json();
    assert.deepEqual(take.starts, [0, .2]);
    assert.equal((await fetch(`http://127.0.0.1:${port}/raxball-voice/t-anything`)).status, 404);
  } finally { await messages.return(); ws.terminate(); await app.close(); }
});
