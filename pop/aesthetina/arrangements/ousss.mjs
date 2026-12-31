// arrangements/ousss.mjs — "ousss": an ambient song, no drums (119 bars at 84, 5:40). A lydian over a pedal A.
// The air and the vessels hold each chord, a bowl opens each section, glass answers the first note of a line,
// and the piano the last. The score is in ousss.json; voices/ousss.py sings it.
//
// opening 0 · the As 4 · koo 10 · the ousss process 15 · mysterious 30 · do the gravity 43 · lives and works 51
// · sugar cubes 63 · Malmö 73 · odorama 83 · sans titre 89 · the As again 104, the scapes behind them · out 115
import { readFileSync } from "node:fs";
const SONG = JSON.parse(readFileSync(new URL("./ousss.json", import.meta.url), "utf8"));
export const chordAt = (bar) => SONG.chords[bar] ?? "tea";
export const LEVELS = [[0, -2], [15, -1.5], [30, -1], [43, 0], [51, -1], [63, 0], [73, -1], [104, -1.5], [115, -3]];
const ROOT = { tea: 45, tear: 45, bsw: 47, taw: 42, reb: 40, ver: 49 };
const SECTIONS = [["open", 15], ["process", 30], ["verse", 43], ["chorus", 51], ["verse", 63], ["chorus", 73], ["bridge", 83], ["odorama", 89], ["verse", 104], ["reprise", 115], ["out", 119]];
const section = (bar) => SECTIONS.find(([, end]) => bar < end)[0];

export function play({ BAR, S16, BEAT, BARS, at, KEY_MIDI, hz, B, keyDown, ocarina, synthPad, pluck, piano, air, bell }) {
  for (let bar = 0; bar < BARS; ) {
    const ch = chordAt(bar), sec = section(bar), r = ROOT[ch], tn = [...ch].map((c) => KEY_MIDI[c]).sort((x, y) => x - y);
    let len = 1; while (bar + len < BARS && len < 4 && chordAt(bar + len) === ch && section(bar + len) === sec) len++;
    const t = at(bar), dur = BAR * len, big = sec === "chorus", thin = sec === "open" || sec === "out";
    // the air on the chord, the vessels holding it, the low A under everything once the process begins
    air(t, dur - 0.6, [r + 12, tn[1] - 12, tn[2] - 12], thin ? 0.05 : 0.032);
    ocarina(B.pad, t, hz(r), dur, 0.07, { attack: 1.4, release: 1.4, vib: 0.03, h2: 0.15, send: 0.4, scoop: 0 });
    tn.forEach((m, j) => ocarina(B.pad, t + 0.3 * j, hz(m - 12), dur - 0.3 * j, big ? 0.03 : 0.022, { attack: 1.8, release: 1.6, vib: 0.05, vibDelay: 1, send: 0.5, scoop: 0, pan: (j - 1) * 0.6 }));
    if (!thin) ocarina(B.bass, t, hz(33), dur, 0.1, { attack: 0.8, release: 1.2, vib: 0, h2: 0.25, h3: 0.08, send: 0.05, scoop: 0 });
    if (big) synthPad(t, [r + 12, ...tn.map((m) => m - 12)], dur, { amp: 0.022, from: 350, to: 1500, attack: 2, release: 2, send: 0.5 });
    // the piano: the root, low and soft, and in the chorus a slow climb through the chord
    if (!thin && sec !== "process") piano(t, r, dur, 0.3, -0.2);
    if (big || sec === "odorama") for (let b = 0; b < len; b++) [...tn, tn[0] + 12].forEach((m, q) => pluck(at(bar + b, q * 4), m, BEAT * 0.9, { amp: 0.012, pan: [-0.6, 0.6][q % 2], send: 0.55, decay: 0.3, bright: 1800 }));
    bar += len;
  }
  for (const bar of [0, 15, 30, 43, 63, 83, 104, 115]) bell(at(bar), 45, "bowl", "bronze", 0.22, 0, 8);
  bell(at(8), 57, "bowl", "bronze", 0.14, 0.3, 8); bell(at(108), 57, "bowl", "bronze", 0.14, -0.3, 8);
  SONG.lines.forEach((s, k) => {
    const lead = (s.g ?? 1.3) >= 1.3, first = at(s.b, s.s[0]), last = at(s.b, s.s.at(-1)), pan = [-0.4, 0.4][k % 2];
    if (lead) { // glass on the first note, the piano after the last
      bell(first, s.n[0] + 12, "glass", "glass", 0.05, pan, 4);
      piano(last + s.h * S16 * 0.5, s.n.at(-1) + 12, BEAT * 3, 0.24, -pan);
    }
    if (s.l === "ous4" || s.l === "ousss3") s.n.forEach((m, i) => { // the process has a pulse: a key and a breath on every ous
      const t = at(s.b, s.s[i]);
      keyDown(B.keys, t, "ous"[i % 3], 0.16, { send: 0.3 });
      ocarina(B.lead, t, hz(m + 12), S16 * 1.6, 0.035, { pan: -(s.pan ?? 0) * 2, send: 0.5, attack: 0.01, release: 0.2, decay: 0.25, floor: 0.1, vib: 0 });
    });
    if (section(s.b) === "chorus") s.n.forEach((m, i) => { // the vessel sings the chorus an octave over the voice
      const t = at(s.b, s.s[i]), next = i + 1 < s.n.length ? at(s.b, s.s[i + 1]) : t + s.h * S16;
      ocarina(B.lead, t, hz(m + 12), next - t - 0.03, 0.028, { pan: 0.3, send: 0.5, attack: 0.06, release: 0.25, vib: 0.08, vibDelay: 0.4 });
    });
  });
  // the words, painted: sugar cubes are keys, drops fall in glass, 625 is three piano notes
  "sugarcubes".split("").forEach((c, i) => keyDown(B.keys, at(64, 6 + i), c, 0.22, { send: 0.35 }));
  [78, 76, 73, 71, 69, 66, 64].forEach((m, i) => bell(at(70, 2 + i * 2), m, "glass", "glass", 0.045, (i - 3) * 0.25, 3));
  for (const bar of [98, 99]) for (const h of [0, 8]) [69, 73, 76].forEach((m, i) => piano(at(bar, h + i * 2) + 0.01, m + 12, BEAT, 0.22, 0.3));
  [33, 45, 52, 57, 61, 64, 69].forEach((m, j) => piano(at(115) + j * 0.09, m, BAR * 3, 0.4 - j * 0.03, (j - 3) * 0.12));
}
