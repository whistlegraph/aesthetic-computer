// 🎙️ Trick calls. The announcer counts each trampoline rebound and
// the flips in one air, names a landed trick, and gets louder about it as the
// count climbs (2026-12-19, @jeffrey: "when a user does trick can they be
// aesthetivoxed announced … it should count them … announcer gets more
// excited … keep those as ranked schemes / mini games once the combo ends").
//
// Pure: the room watches its seats with `trickWatch` (server.mjs), the
// Pruttivox bank reads `callLine` (raxball-voice.mjs) and the page sings the
// counts on `callMelody` and speaks the math in between (ball-calls.mjs,
// trick-voice.mjs). Only the fixed lines here can reach the voice bank.
import { FOOTWORK } from './footwork.mjs';
import { letterFor } from './tramp-alphabet.mjs';

// The two counted games. `least` is the shortest run worth a place.
export const TRICK_GAMES = Object.freeze({
  bounce: { title: 'BOUNCES', one: 'bounce', many: 'bounces', least: 2 },
  flip: { title: 'FLIPS', one: 'flip', many: 'flips', least: 2 },
});
export const COUNT_MAX = 999;

const ONES = ['zero', 'one', 'two', 'three', 'four', 'five', 'six', 'seven', 'eight', 'nine', 'ten', 'eleven', 'twelve',
  'thirteen', 'fourteen', 'fifteen', 'sixteen', 'seventeen', 'eighteen', 'nineteen'];
const TENS = ['', '', 'twenty', 'thirty', 'forty', 'fifty', 'sixty', 'seventy', 'eighty', 'ninety'];
export function numberWords(n) {
  if (!Number.isInteger(n) || n < 0 || n > COUNT_MAX) return null;
  if (n < 20) return ONES[n];
  if (n < 100) return TENS[Math.floor(n / 10)] + (n % 10 ? ' ' + ONES[n % 10] : '');
  return ONES[Math.floor(n / 100)] + ' hundred' + (n % 100 ? ' ' + numberWords(n % 100) : '');
}

// Short spoken explanations for the notation on the mat. Only these fixed
// keys reach the voice bank, even when a different equation fits a small HUD.
const lessons = new Map(Object.entries({
  sum: 'Add the parts to find the whole.',
  times: 'Multiplication counts equal groups.',
  minus: 'To subtract, count back.',
  div: 'Divide into equal groups.',
  frac: 'The bar means divide.',
  place: 'Split the number by place value.',
  run: 'Each step adds one more.',
  fib: 'Fibonacci adds the last two.',
  square: 'A square uses two equal factors.',
  squares: 'Square both, then subtract.',
  cube: 'Three equal factors make a cube.',
  power: 'The exponent counts the factors.',
  root: 'A square root undoes squaring.',
  'cube-root': 'A cube root undoes cubing.',
  fact: 'Factorial means multiply down to one.',
  work: 'Multiply down to one.',
  sigma: 'Sigma says add from bottom to top.',
}));
const examples = new Map();
function example(key, expression, text) {
  examples.set(expression, key);
  lessons.set(key, text);
}
example('fact-2', '2!', 'Multiply down to one.');
example('sigma-2', 'Σ2', 'Sigma says add one and two.');
example('groups', '35÷5', 'Five groups of seven make thirty-five.');
example('fib-8', '3+5', 'This time, add three and five.');
example('stairs', '1+2+3+4', 'Each term grows by one.');
example('square-plus', '3²+2', 'Square three, then add two.');
example('thirds', '36/3', 'The bar means divide by three.');
example('fib-13', '5+8', 'Five plus eight keeps the pattern.');
example('share', '56÷4', 'Share fifty-six four ways.');
example('double', '2⁵', 'Start at one. Double five times.');
for (let i = 2; i <= 9; i++) {
  const word = numberWords(i), name = word[0].toUpperCase() + word.slice(1);
  if (i > 2) example('sigma-' + i, 'Σ' + i, 'Sigma says add one through ' + word + '.');
  example('square-' + i, i + '²', name + ' squared means ' + word + ' times ' + word + '.');
  example('cube-' + i, i + '³', name + ' layers of ' + word + ' by ' + word + '.');
}
export function lessonKey(style, expression) {
  const line = expression.replace('=', '');
  const key = examples.get(line) || (line.startsWith('∛') ? 'cube-root' : style);
  return lessons.has(key) ? 'math-' + key : null;
}

// 🔥 How worked up the announcer is at a count: 0 (level) … 3 (beside himself).
export const callHeat = n => (n >= 8 ? 3 : n >= 5 ? 2 : n >= 3 ? 1 : 0);
// The delivery for each heat. The first is Raxball's own level call.
const DELIVERY = [
  { stability: .5, style: .1, speed: 1 },
  { stability: .4, style: .35, speed: 1.03 },
  { stability: .3, style: .6, speed: 1.06 },
  { stability: .2, style: .85, speed: 1.1 },
];
const shout = (words, heat) => {
  const line = words[0].toUpperCase() + words.slice(1);
  return heat === 3 ? line.toUpperCase() + '!!!' : line + (heat === 2 ? '!!' : '!');
};

// Tricks the game awards (footwork.mjs, bike.mjs, skateboard.mjs), as said.
const SAID = {
  'self bop': 'self bop',
  'slide': 'slide', 'wall run': 'wall run', 'wall jump': 'wall jump',
  'double jump': 'double jump', 'triple jump': 'triple jump',
  '180': 'one eighty', '360': 'three sixty', 'side dash': 'side dash',
  'kickflip': 'kickflip', 'heelflip': 'heelflip', '360 shove-it': 'three sixty shove it', '360 flip': 'three sixty flip',
};
for (const flip of ['backflip', 'frontflip', 'sideflip', 'gainer', 'flip'])
  for (const open of ['', ' full twist', ' layout']) SAID[flip + open] = flip + open;
const REPEATS = new Set(['kickflip', 'heelflip', '360 shove-it', '360 flip',
  ...Object.keys(SAID).filter(name => /flip|gainer/.test(name) && !/^(kick|heel|360)/.test(name))]);
const slug = name => name.replace(/[^a-z0-9]+/g, '-');
const BASES = new Map(Object.keys(SAID).map(name => [slug(name), name]));

// An award's name → how many it was and of what: "triple backflip layout",
// "5× flip" and the board's "2x kickflip" all read the same way.
export function awardParts(name) {
  const text = String(name ?? '').toLowerCase().replace('×', 'x').trim();
  const many = /^(?:(double|triple) |(\d{1,3})x )(.+)$/.exec(text);
  if (SAID[text]) return { count: 1, base: text }; // ("double jump" is its own trick)
  if (!many || !REPEATS.has(many[3])) return null;
  const count = many[1] ? (many[1] === 'double' ? 2 : 3) : Number(many[2]);
  return count >= 2 && count <= COUNT_MAX ? { count, base: many[3] } : null;
}

export const countKey = n => (Number.isInteger(n) && n >= 1 && n <= COUNT_MAX ? 'n-' + n : null);
export const endKey = (game, n) => (TRICK_GAMES[game] && countKey(n) ? 'e-' + game + '-' + n : null);
export function trickKey(name) {
  const parts = awardParts(name);
  return parts && 't-' + (parts.count > 1 ? parts.count + 'x-' : '') + slug(parts.base);
}

// A key, read back. → { kind, count, heat, words } or null for anything this file did not write.
function readKey(key) {
  if (typeof key !== 'string' || key.length > 48) return null;
  if (key.startsWith('math-')) {
    const words = lessons.get(key.slice(5));
    return words ? { kind: 'lesson', heat: 0, words } : null;
  }
  if (key === 'best') return { kind: 'best', count: 0, heat: 2, words: 'new best' };
  if (key === 'record') return { kind: 'record', count: 0, heat: 3, words: 'new record' };
  let m = /^n-([1-9]\d{0,2})$/.exec(key);
  if (m) return { kind: 'count', count: +m[1], heat: callHeat(+m[1]), words: numberWords(+m[1]) };
  m = /^e-([a-z]+)-([1-9]\d{0,2})$/.exec(key);
  if (m && TRICK_GAMES[m[1]]) {
    const n = +m[2], game = TRICK_GAMES[m[1]];
    return { kind: 'end', game: m[1], count: n, heat: callHeat(n), words: numberWords(n) + ' ' + (n === 1 ? game.one : game.many) };
  }
  m = /^t-(?:([1-9]\d{0,2})x-)?([a-z0-9-]+)$/.exec(key);
  const base = m && BASES.get(m[2]), n = m?.[1] ? +m[1] : 1;
  if (!base || (n > 1 && !REPEATS.has(base)) || n === 1 && m[1]) return null;
  const said = SAID[base];
  const words = n === 1 ? said : n === 2 ? 'double ' + said : n === 3 ? 'triple ' + said : numberWords(n) + ' ' + said + 's';
  // A named trick is a level call; it warms up only when it was done over and over.
  return { kind: 'trick', count: n, heat: callHeat(n + 1) * Number(n > 1), words };
}

// 🗣️ What the voice is sent for a key, and how it should be said. null: not a line of the game's.
export function callLine(key) {
  const call = readKey(key);
  if (call?.kind === 'lesson') return { ...call, text: call.words, delivery: DELIVERY[0] };
  return call && { ...call, text: shout(call.words, call.heat), delivery: DELIVERY[call.heat] };
}

// 🎶 The notes. A count climbs A major pentatonic a step a time, so a run of
// bounces is a rising scale; past the top it rocks between the last two.
const SCALE = [57, 59, 61, 64, 66, 69, 71, 73, 76, 78, 81];
const ARPEGGIO = [57, 61, 64, 69, 73, 76, 81];
const step = n => (n <= SCALE.length ? n - 1 : SCALE.length - 1 - (n - SCALE.length) % 2);
const countNotes = (n, words) => Array.from({ length: words }, (_, i) => SCALE[Math.max(0, step(n) - (words - 1 - i))]);
const above = note => ARPEGGIO.find(a => a > note) ?? ARPEGGIO.at(-1);
export function callMelody(key) {
  const call = readKey(key);
  if (!call || call.kind === 'lesson') return null;
  const words = call.words.split(' ').length;
  if (call.kind === 'best') return [69, 73];
  if (call.kind === 'record') return [69, 76];
  if (call.kind === 'count') return countNotes(call.count, words);
  if (call.kind === 'end') {
    const count = countNotes(call.count, words - 1);
    return [...count, above(count.at(-1))]; // (the game's name resolves upward off the count)
  }
  // A named trick walks up the arpeggio to A; done twice or more, it ends a step higher each time.
  const top = Math.min(ARPEGGIO.length - 1, 3 + Math.min(call.count - 1, 3));
  return Array.from({ length: words }, (_, i) => ARPEGGIO[Math.max(0, top - (words - 1 - i))]);
}

// 🤸 Whole turns finished in this air (footwork.mjs: a linked flip adds one to the series as the next begins).
const isFlip = name => name === 'backflip' || name === 'frontflip' || name === 'sideflip';
export function flipsDone(p) {
  if (!p?.alive || !isFlip(p.footTrick)) return 0;
  return (p.flipSeries?.count || 0) + Number(p.footFrames >= (p.flipTicks || FOOTWORK.backflipTicks));
}
// The HUD and voice count every release. The leaderboard keeps clean runs.
export const bounceStreak = p => (p?.alive && p.trampolineBeat?.phase !== 'ready' && p.trampolineBeat?.streak) || 0;
export function bounceCount(p) {
  const beat = p?.trampolineBeat;
  return p?.alive && beat?.phase !== 'ready' ? beat?.rebounds ?? bounceStreak(p) : 0;
}

// 👀 One seat, watched a tick at a time. → the calls that tick gave rise to:
//   { kind: 'count', game, count }        one more bounce, or one more flip in this air
//   { kind: 'end', game, count }          the run is over and was long enough to place
//   { kind: 'trick', name, count }        a landed trick the announcer can name
// A count is said from 1 on the trampoline and from 2 in the air: a single
// flip is named when it lands, and one bounce is the start of a run.
const NAME_REST = 8 * 60; // (ticks before the same plain trick is named again: a slide every stride is not news)
export function seatWatch() {
  let life, rebounds = 0, bounce = 0, letters = 0, flips = 0, awards = -1, named = new Map(), tick = 0;
  return p => {
    const calls = [];
    function finishBounce(continuing = false) {
      if (bounce < TRICK_GAMES.bounce.least) return;
      // A partial landing ends a ranked streak while the visible count continues.
      const cleanOnly = continuing || rebounds !== bounce;
      calls.push({ kind: 'end', game: 'bounce', count: bounce, ...(cleanOnly && { cleanOnly }) });
    }
    tick++;
    const seqs = [p?.footAward, p?.bikeAward].map(a => a?.seq ?? -1), seq = Math.max(...seqs);
    if (!p?.alive || p.life !== life) {
      // A death ends the run where it stood. A new life starts clean and never replays an old award.
      finishBounce();
      life = p?.alive ? p.life : undefined;
      rebounds = bounce = letters = flips = 0;
      awards = seq;
      if (!p?.alive) return calls;
    }
    // Other riders hear the letter, too. Alphabet practice has no numeric
    // total at dismount and never submits a score to the main trampoline.
    const alphabet = p.trampolineBeat?.letters ?? 0;
    if (alphabet > letters) calls.push({ kind:'count', game:'alphabet', count:alphabet });
    letters = alphabet;
    const count = letters ? 0 : bounceCount(p), streak = letters ? 0 : bounceStreak(p);
    if (count > rebounds) calls.push({ kind: 'count', game: 'bounce', count });
    if (streak < bounce) finishBounce(count > 0);
    rebounds = count;
    bounce = streak;

    const turned = flipsDone(p);
    if (turned > flips && turned >= 2) calls.push({ kind: 'count', game: 'flip', count: turned });
    flips = turned;

    if (seq > awards) {
      const award = seqs[1] === seq ? p.bikeAward : p.footAward, parts = awardParts(award.name);
      awards = seq;
      if (parts) {
        const flipped = award === p.footAward && /flip|gainer/.test(parts.base);
        const rested = parts.base === 'self bop' || parts.count > 1 || tick - (named.get(parts.base) ?? -Infinity) >= NAME_REST;
        if (rested) calls.push({ kind: 'trick', name: award.name, count: parts.count });
        named.set(parts.base, tick);
        if (flipped && parts.count >= TRICK_GAMES.flip.least) calls.push({ kind: 'end', game: 'flip', count: parts.count });
      }
    } else if (seq < awards) awards = seq; // (a cleared award: the next one counts)
    return calls;
  };
}

// 🏟️ A room's seats. → each call with its seat and the keys to sing, in order.
// `place(seat, game, count)` records a finished run and says where it stands:
// { rank, best, record } (scores.mjs recordTrick), or null for a guest.
export function trickWatch(place = () => null) {
  const watching = new Map();
  return seats => {
    const out = [];
    for (const [seat, s] of seats.entries()) {
      if (!s?.player) { watching.delete(seat); continue; }
      let watch = watching.get(seat);
      if (!watch || watch.owner !== s) watching.set(seat, watch = { owner: s, step: seatWatch() });
      for (const call of watch.step(s.player)) {
        if (call.kind === 'count') out.push({ ...call, seat, keys: [
          call.game === 'alphabet' ? letterFor(call.count).key : countKey(call.count)] });
        else if (call.kind === 'trick') out.push({ ...call, seat, keys: [trickKey(call.name)] });
        else {
          const placed = place(seat, call.game, call.count);
          // A flip's landing was just named ("triple backflip"); a bounce run is summed up here.
          const keys = call.game === 'bounce' && !call.cleanOnly ? [endKey(call.game, call.count)] : [];
          if (placed?.best) keys.push(placed.record ? 'record' : 'best');
          out.push({ ...call, seat, keys, ...(placed && { rank: placed.rank, best: !!placed.best, record: !!placed.record }) });
        }
      }
    }
    return out;
  };
}
