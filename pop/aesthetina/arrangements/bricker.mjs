// arrangements/bricker.mjs — "not a bricker" (68 bars, 2:00, 136 bpm). pop/not-a-bricker/README.md
//
// The lyric is four lines — pill for a licker / not a bricker / butter thicker / quicker! — and the
// last one is the form: each section says the same words in half the time of the one before.
//
// boot 0–8     a music box plays the tune; two lines, quiet
// verse 8–16   kick, bass, chords: a line every two bars
// verse 16–24  backbeat and muted guitar: a line every bar
// gap 24–26    the band stops; a typing ladder, a rising scream, "QUICKER!"
// drop 26–42   everything: the whole chant in two bars, A minor asking and A major answering
// bells 42–50  drums and bass out: the lines slow again, piano and bells
// build 50–52  toms and a war cry
// drop2 52–64  double time: the whole chant in one bar, "QUICKER!" screamed in the next
// outro 64–68  one chord ringing, the last word, one spacebar
//
// The sung notes are in bricker.json ("tune": [16th step, midi] per line), read here and by voices/bricker.py.
import { readFileSync } from "node:fs";
const { tune: T } = JSON.parse(readFileSync(new URL("./bricker.json", import.meta.url), "utf8"));
const flat = (k) => Object.values(T[k]).flat(); // a phrase's notes, in order

const SECTIONS = [["boot", 8], ["verse", 16], ["verse2", 24], ["gap", 26], ["drop", 42], ["bells", 50], ["build", 52], ["drop2", 64], ["outro", 68]];
const section = (bar) => SECTIONS.find(([, end]) => bar < end)[0];
const FOUR = ["ace", "fad", "big", "tea"]; // Am Dm G A
const PLAN = [[8, ["tea", "taw", "tea", "daw"], 2], [16, ["tea", "taw", "tea", "daw", "tea", "taw", "tea", "daw"], 1], [24, ["rib"], 2],
  [26, [...FOUR, ...FOUR, ...FOUR, ...FOUR], 1], [42, ["tea", "taw", "tea", "daw"], 2], [50, ["rib"], 2], [52, [...FOUR, ...FOUR, ...FOUR], 1]];
export function chordAt(bar) {
  for (const [start, words, per] of PLAN) {
    const i = Math.floor((bar - start) / per);
    if (bar >= start && i < words.length) return words[i];
  }
  return bar < 8 ? "ace" : "tea";
}

export const LEVELS = [[0, -4], [8, -2.5], [16, -1.5], [24, -3], [26, 0], [42, -2.5], [50, -1], [52, 0.5], [64, -2]];

export const IMPACTS = [
  { bar: 24, kind: "gravity", duration: 3.4, strength: 0.8, hz: 0.5, damping: 0.4, glitch: 0.1, attack: 0.3, release: 0.5, keepTime: 0.4 },
  { bar: 26, kind: "blast", duration: 4.6, strength: 1.5, hz: 0.95, damping: 0.6, glitch: 0.4, attack: 0.03, release: 0.6, dispersion: 0.28 },
  { bar: 34, kind: "recoil", duration: 3.4, strength: 0.95, hz: 1.2, damping: 0.75, glitch: 0.2, attack: 0.06, release: 0.7 },
  { bar: 42, kind: "exhale", duration: 5, strength: 0.5, hz: 0.5, damping: 0.5, glitch: 0.05, attack: 0.25, release: 1.2 },
  { bar: 52, kind: "burst", duration: 4.8, strength: 1.55, hz: 1.3, damping: 0.8, glitch: 0.45, attack: 0.02, release: 0.6, dispersion: 0.3 },
  { bar: 58, kind: "shatter", duration: 2.4, strength: 1.15, hz: 2.1, damping: 1.2, glitch: 0.42, attack: 0.03, release: 0.4 },
  { bar: 63, kind: "blast", duration: 2.6, strength: 1.3, hz: 1.6, damping: 0.9, glitch: 0.4, attack: 0.02, release: 0.5, dispersion: 0.25 },
  { bar: 64, kind: "exhale", duration: 5, strength: 0.45, hz: 0.55, damping: 0.55, glitch: 0.05, attack: 0.2, release: 1.1 },
];

export function play({ BAR, S16, BEAT, at, KEY_MIDI, hz, B, keyDown, keyUp, spacebar, ocarina, typeLine, kick, clap, snare, crash, tom, tomFill, guitar, synthPad, pluck, piano, roll, strum, ladder, hatsBar, subBar, air, bell, dtmf, ROOT, E7_16, E9_16, E5_8 }) {
  const handbells = (bar, ch, amp = 0.07) => {
    const tn = [...ch].map((c) => KEY_MIDI[c] + 12).sort((x, y) => x - y);
    [2, 6, 10, 14].forEach((s16, j) => bell(at(bar, s16), tn[j % tn.length], "handbell", "brass", amp, [-0.5, 0.5][j % 2], 2));
  };
  // a phrase of the sung tune from a bar: fn(time, midi, seconds until the next note, index)
  const tune = (bar, notes, fn, until = 32) => notes.forEach(([st, m], i, a) => fn(at(bar, st), m, at(bar, a[i + 1]?.[0] ?? until) - at(bar, st), i));
  // "butter", typed: b u t t e r is B F♯ C♯ C♯ E G♯ on notepat's keys, the colour over an A chord
  const butter = (bar, o = {}) => typeLine("butter", at(bar), [20, 22, 24, 26, 28, 30], { until: 32, amp: 0.1, pan: 0.35, keyVel: 0.4, ...o });

  for (let bar = 0; bar < 68; bar++) {
    const sec = section(bar), even = bar % 2 === 0, ch = chordAt(bar), r = ROOT[ch];
    const big = sec === "drop" || sec === "drop2", fast = sec === "drop2", shout = fast && !even; // the bars where "QUICKER!" is screamed
    const stop = bar === 63; // the last bar of drop II: one hit, then the scream alone

    if (!["gap", "build"].includes(sec) && bar < 67) for (let b4 = 0; b4 < 4; b4++)
      keyDown(B.keys, at(bar, b4 * 4 + 2), "cursor", ["boot", "bells"].includes(sec) ? 0.3 : 0.1, { pan: -0.35 });

    // ── drums ──
    if (sec === "verse" || sec === "verse2") {
      for (let s = 0; s < 16; s += 4) kick(at(bar, s), sec === "verse" ? 0.8 : 1);
      hatsBar(bar, sec === "verse" ? E7_16 : E9_16, sec === "verse2", sec === "verse" ? 0.6 : 0.85);
      if (sec === "verse2") { clap(at(bar, 4), 0.6); clap(at(bar, 12), 0.6); snare(at(bar, 4), 0.6); snare(at(bar, 12), 0.6); }
    }
    if (sec === "drop") {
      for (let s = 0; s < 16; s += 4) kick(at(bar, s), 1);
      hatsBar(bar, E9_16, true, 1);
      clap(at(bar, 4), 0.7); clap(at(bar, 12), 0.7);
      snare(at(bar, 4), 1); snare(at(bar, 12), 1); snare(at(bar, 11), 0.3); if (bar % 2) snare(at(bar, 15), 0.4);
      if (bar % 4 === 1) clap(at(bar, 14));
    }
    if (fast && !stop) { // double time: the kick in 8ths, a snare on every beat of the shouted bars
      for (let s = 0; s < 16; s += 2) kick(at(bar, s), s % 4 ? 0.7 : 1);
      hatsBar(bar, E9_16, true, 1);
      for (const s of shout ? [0, 4, 8, 12] : [4, 12]) { snare(at(bar, s), 1); clap(at(bar, s), 0.6); }
      if (shout) { snare(at(bar, 14), 0.5); snare(at(bar, 15), 0.6); }
    }
    if (stop) { kick(at(bar), 1); snare(at(bar), 1); crash(at(bar)); }
    if (sec === "boot" && bar >= 6) hatsBar(bar, E7_16, false, 0.35 + 0.08 * (bar - 6));
    if (sec === "build") { for (let s = 0; s < 16; s += bar === 50 ? 2 : 1) { kick(at(bar, s), 0.5 + 0.03 * s); if (bar === 51) snare(at(bar, s), 0.25 + 0.04 * s); } tomFill(bar, 8); }
    if ([8, 16, 26, 34, 52, 58].includes(bar)) crash(at(bar));
    if ([15, 33, 41, 57].includes(bar)) tomFill(bar, 4);
    if (bar === 23) tomFill(bar, 8);

    // ── electric guitar ──
    if (sec === "verse2") for (let e8 = 0; e8 < 8; e8++) guitar(at(bar, e8 * 2), r, S16 * 1.5, { amp: 0.045 + (e8 % 4 === 0) * 0.015, mute: true, pan: [-0.4, 0.4][bar % 2] });
    if (sec === "drop") for (const [side, det] of [[-0.75, -0.05], [0.75, 0.05]])
      [[0, "ring"], [6, "mute"], [8, "mute"], [11, "ring"], [14, "up"]].forEach(([s16, how], j, a) =>
        guitar(at(bar, s16), r + det, (at(bar, a[j + 1]?.[0] ?? 16) - at(bar, s16)) * (how === "mute" ? 0.6 : 0.97),
          { power: true, drive: 5.5, amp: how === "ring" ? 0.085 : 0.06, mute: how === "mute", up: how === "up", pan: side }));
    if (fast && !stop) for (const [side, det] of [[-0.75, -0.05], [0.75, 0.05]]) { // sixteenths under the fast chant, ringing chords under the scream
      if (shout) [0, 8].forEach((s16) => guitar(at(bar, s16), r + det, BEAT * 1.9, { power: true, drive: 6, amp: 0.09, pan: side }));
      else for (let s = 0; s < 16; s++) guitar(at(bar, s), r + det, S16 * 0.8, { power: true, drive: 5.5, amp: s % 4 ? 0.05 : 0.075, mute: s % 4 !== 0, pan: side });
    }
    if (stop) guitar(at(bar), r, BAR, { power: true, drive: 6, amp: 0.1, pan: 0 });
    if (sec === "build") for (let e8 = 0; e8 < 8; e8++) guitar(at(bar, e8 * 2), r, S16 * 1.6, { amp: 0.05 + 0.005 * (e8 + 8 * (bar - 50)), mute: true, pan: 0.3 });
    if (bar === 64) guitar(at(bar), 45, BAR * 4, { amp: 0.1, pan: 0.3 });

    // ── bass ──
    if ((big && !stop) || sec === "verse" || sec === "verse2") subBar(bar);

    // ── the typed word and the lead ──
    if (bar === 24) { spacebar(B.keys, at(bar), 0.95); keyUp(B.keys, at(bar) + 0.14, "space", 0.7); } // Enter: the band stops
    if (sec === "verse" && ch === "tea" && even) butter(bar); // after the line, never under it
    // drop II: the lead plays the chant's notes an octave up in the bars where the voice screams
    if (shout && !stop) tune(bar, flat(ch === "fad" ? "fastQ" : "fastA"), (t, m, d) => ocarina(B.lead, t + 0.008, hz(m + 12), d * 0.9, 0.12, { send: 0.4, decay: 0.3, scoop: -0.8, pan: 0.25 }), 16);
    if (bar === 66) { spacebar(B.keys, at(bar, 8), 0.8); keyUp(B.keys, at(bar, 8) + 0.12, "space", 0.6); }

    // ── harmony ──
    if (sec === "verse" && even) strum(ch, at(bar), BAR * 2 - 0.05, { amp: 0.045 });
    if (sec === "verse2" || (big && !stop)) strum(ch, at(bar), BAR - 0.05, { amp: 0.045 });
    if (sec === "bells" && even) strum(ch, at(bar), BAR * 2 - 0.05, { amp: 0.05, attack: 0.2 });

    // ── grand piano: the music box in the opening, arpeggios where the drums leave ──
    if (bar === 0) { piano(at(0), 81, BEAT, 0.3, -0.2); piano(at(0, 4), 88, BEAT * 2, 0.26, 0.2); }
    if (sec === "boot" && bar >= 2 && even) {
      tune(bar, flat(bar === 4 ? "A" : "Q"), (t, m, d, i) => {
        piano(t, m + 24, 0.3, Math.min(0.42, 0.28 + 0.02 * bar), [-0.3, 0.3][i % 2]);
        if (bar >= 4) bell(t, m + 24, "glass", "glass", 0.04 + 0.004 * (bar - 4), [0.4, -0.4][i % 2], 2);
      });
      [45, 52, 57].forEach((m, j) => piano(at(bar) + j * 0.03, m - (bar >= 6 ? 12 : 0), BAR * 1.9, 0.26, -0.3));
    }
    if (sec === "bells") {
      const tn = [...ch].map((c) => KEY_MIDI[c]).sort((x, y) => x - y), up = [tn[0] - 12, ...tn, tn[0] + 12, tn[1] + 12, tn[2] + 12, tn[1] + 12];
      for (let e8 = 0; e8 < 8; e8++) piano(at(bar, e8 * 2), up[e8 % up.length], BEAT * 1.5, 0.36 + 0.03 * (e8 % 4 === 0), (e8 - 3.5) * 0.1);
      piano(at(bar), r - 12, BAR * 0.95, 0.5, -0.3);
    }
    if (bar === 64) [33, 45, 52, 57, 61, 64, 69].forEach((m, j) => piano(at(bar) + j * 0.03, m, BAR * 4, 0.75 - j * 0.03, (j - 3) * 0.12));

    // ── synths ──
    if (bar === 0) synthPad(at(0), [45, 52, 57, 64], 8 * BAR, { amp: 0.024, from: 300, to: 2600, attack: 5 });
    if (sec === "boot" && bar >= 4) {
      const tn = [57, 60, 64, 69, 72, 76, 72, 69, 64, 60], step = bar >= 6 ? 1 : 2;
      for (let s16 = 0; s16 < 16; s16 += step) { const j = (bar * 16 + s16) / step;
        pluck(at(bar, s16), tn[j % tn.length], S16 * step * 0.9, { amp: Math.min(0.022, 0.008 + 0.003 * (bar - 4)), pan: [-0.6, 0.6, -0.25, 0.25][j % 4], send: 0.4 }); }
    }
    if (big && !stop && even) { // sixteenth plucks on the chord, quiet, out at the sides
      const tn = [...ch].map((c) => KEY_MIDI[c]).sort((x, y) => x - y);
      for (let s16 = 0; s16 < 16; s16 += fast ? 1 : 2) pluck(at(bar, s16), tn[(s16 >> (fast ? 0 : 1)) % 3] + (s16 % 8 >= 4 ? 12 : 0), S16 * 0.9, { amp: 0.016, pan: [-0.7, 0.7][(s16 >> 1) % 2], send: 0.35 });
    }
    if (bar === 42) synthPad(at(bar), [45, 52, 57, 61], 8 * BAR, { amp: 0.03, from: 400, to: 1800, attack: 2 });
    if (bar === 64) synthPad(at(bar), [45, 52, 57, 61], 4 * BAR, { amp: 0.04, from: 1800, to: 200, attack: 0.5 });

    // ── the ladders into the drops ──
    if (bar === 24 || bar === 50) ladder(at(bar));
    if ([15, 33, 41, 57].includes(bar)) roll(at(bar, 12), 4, 0.45);

    // ── air and bells ──
    if (bar === 0) air(at(0), 8 * BAR, [57, 64], 0.06);
    if (bar === 42) air(at(bar), 8 * BAR, [57, 61, 64, 69], 0.08);
    if (bar === 64) air(at(bar), 4 * BAR, [57, 61, 64], 0.05);
    if ([0, 26, 42, 52, 64].includes(bar)) bell(at(bar), 45, "church", "bronze", 0.35, 0, 6);
    if ((sec === "verse" && even) || sec === "verse2" || (big && !stop)) handbells(bar, ch, sec === "verse" ? 0.05 : 0.07);
    if (sec === "bells") handbells(bar, ch, 0.09);
    if (big && !stop) {
      const semis = r + 24 - 79;
      for (let s16 = 0; s16 < 16; s16++) if (E5_8[s16 % 8] && s16 % 4) dtmf(at(bar, s16), semis + (s16 >= 8 ? 7 : 0), 0.09, 0.06, 0.35);
    }
  }
}
