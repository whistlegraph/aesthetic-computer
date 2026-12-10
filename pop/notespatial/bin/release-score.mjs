#!/usr/bin/env node
// release-score.mjs — the release layer's edit list. Reads the live
// CultureHub score, which stays as it was played on September 24, and
// writes the copy the release print renders.
//
// @jeffrey 2026-12-07: "and maybe better musical transitions"
//
// The suite is cut like a cartoon score, on the downbeat, and most cuts are
// the joke: the Climb's break into the Lift's blast, the general pause after
// the tutti, the Fanfare's stinger. Those stay, and the room (--room) now
// carries each tail across the gap. Four doors cut from near-silence into a
// full new chapter, or from a crash into a tempo less than half as fast; each
// gets one gesture taken from the music on either side of it:
//
//   III→IV  3:15  Am → F    the Waltz's last A, C and A ring on into the Chase:
//                           the A-minor chord becomes the top of F major
//   IV→V    4:03  200 → 84  after the crash the taps slow from the Chase's
//                           tempo to the Sneak's, landing on its downbeat
//   V→VI    5:01  Cm → F    the hands' low C keeps sounding (the fifth of F),
//                           and the Lullaby's pad dawns under it 2.2 s early
//   VI→VII  6:15  F → C     the Lullaby's last F lasts until the downbeat, and
//                           the Climb's pad swells in under it 2.4 s early
//
//   node pop/notespatial/bin/release-score.mjs [out.nsscore]
//     → pop/notespatial/out/notespatial-release.nsscore, and the table
import { readFileSync, writeFileSync, mkdirSync } from 'node:fs';
import { dirname, join } from 'node:path';
import { fileURLToPath } from 'node:url';

const HERE = dirname(fileURLToPath(import.meta.url)), ROOT = join(HERE, '../../..');
const out = process.argv[2] || join(HERE, '../out/notespatial-release.nsscore');
const score = JSON.parse(readFileSync(join(ROOT, 'fedac/native/scores/notespatial-native.nsscore'), 'utf8'));
const door = n => score.movements[n - 1].t0; // where chapter n begins
const lane = name => { const l = score.lanes.find(x => x.name === name); if (!l) throw Error(`no lane ${name}`); return l; };
const r4 = x => +x.toFixed(4);
// one written event, found by lane, time and pitch; the score must still be the one this list was made for
function the(name, t, note) {
  const e = lane(name).events.find(x => Math.abs(x.t - t) < .01 && x.note === note);
  if (!e) throw Error(`${name}: no ${note} at ${t.toFixed(3)} (has the live score changed?)`);
  return e;
}
const tap = (name, t, low, g) => lane(name).events.push( // compose-notespatial-native.mjs tap()
  { t: r4(t), dur: .27, hz: low ? 130 : 330, g: r4(g), wave: 'sine', attack: .012, decay: .22 },
  { t: r4(t + .02), dur: .31, hz: low ? 90 : 220, g: r4(g * .5), wave: 'sine', attack: .02, decay: .26 },
  { t: r4(t), dur: .03, hz: 1000, g: r4(g * .35), wave: 'noise', attack: .001, decay: .02 });
const table = [];

{ // III → IV: the A-minor chord's A3, C4 and A4 are F major's third and fifth
  const T = door(4), at = T - 2.2101;
  for (const [name, note] of [['walk 2', 'A3'], ['walk 3', 'C4'], ['walk 5', 'A4']]) {
    const e = the(name, at, note);
    e.dur = r4(T + 1.6 - e.t); e.decay = r4(e.dur - .6); // ring through the Chase's first bar and a half
  }
  table.push([T, 'III→IV', 'A3 C4 A4 of the last chord ring 1.6 s into the Chase']);
}

{ // IV → V: a ritardando in the post-crash gap, 200 BPM down to the Sneak's 84
  const T = door(5), from = T - 2.7, beats = [60 / 200, 60 / 84];
  const taps = ['tap front', 'tap back left', 'tap back right'];
  for (const name of taps) lane(name).events = lane(name).events.filter(e => !(e.t > from + .05 && e.t < T - .01));
  // five intervals, geometric, the last one exactly the Sneak's beat
  let r = 1.2;
  const sum = r => beats[1] / r ** 4 * (r ** 5 - 1) / (r - 1);
  for (let lo = 1.01, hi = 2, i = 0; i < 60; i++) { r = (lo + hi) / 2; sum(r) > T - from ? lo = r : hi = r; }
  let t = from;
  for (let k = 0; k < 4; k++) {
    t += beats[1] / r ** (4 - k);
    tap(k % 2 ? 'tap back left' : 'tap front', t, k % 2 === 0, .18 - .01 * k);
  }
  table.push([T, 'IV→V', `taps slow 200 → 84 BPM after the crash (ratio ${r.toFixed(3)} per beat), landing on the Sneak`]);
}

{ // V → VI: the low C stays; the cradle's pad (F A C) dawns under it
  const T = door(6), c = the('voice (held)', T - 4.0571, 'C4');
  c.dur = r4(T + 1.5 - c.t); c.decay = r4(c.dur * .8);
  for (const [name, note] of [['pad a', 'F4'], ['pad b', 'A4'], ['pad c', 'C5']]) {
    const p = the(name, T, note);
    p.t = r4(T - 2.2); p.dur = r4(p.dur + 2.2); p.attack = 2.6; // the decay keeps its length, so the end is where it was
  }
  table.push([T, 'V→VI', 'the hands\' low C rings 1.5 s into the Lullaby; its F-A-C pad starts 2.2 s early, 2.6 s attack']);
}

{ // VI → VII: the Lullaby's last F lasts to the downbeat; the Climb's pad (C E G) swells in under it
  const T = door(7), f = the('voice (held)', T - 7.6667, 'F4');
  f.dur = r4(T - f.t); f.decay = r4(f.dur * .8);
  for (const [name, note] of [['pad a', 'C4'], ['pad b', 'E4'], ['pad c', 'G4']]) {
    const p = the(name, T, note);
    p.t = r4(T - 2.4); p.dur = r4(p.dur + 2.4); p.attack = 2.4;
  }
  table.push([T, 'VI→VII', 'the last F4 bell is held 1 s longer, to the downbeat; the Climb\'s C-E-G pad swells in from 2.4 s before']);
}

for (const l of score.lanes) l.events.sort((a, b) => a.t - b.t);
score.name += ' · release';
mkdirSync(dirname(out), { recursive: true });
writeFileSync(out, JSON.stringify(score) + '\n');
const mmss = s => `${Math.floor(s / 60)}:${(s % 60).toFixed(1).padStart(4, '0')}`;
for (const [T, door, what] of table) console.log(`${door.padEnd(7)} ${mmss(T).padStart(6)}  ${what}`);
console.log(out);
