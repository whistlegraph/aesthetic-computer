// arrangements/passthachubby.mjs — the song cut (65 bars, 2:02), from the reveal's band.
// Every line has a tune of its own in A major, on I–vi–IV–V in the verse and IV–V–I–vi in the chorus,
// and the ocarina types the tune the voice is singing. The score is in passthachubby.json.
//
// pickup 0 · verse 1–17 (the band drops out at 15) · chorus 17–33 · middle 33–41 · lift 41–45 · chorus 45–61 · outro 61–65
import { readFileSync } from "node:fs";
const SONG = JSON.parse(readFileSync(new URL("./passthachubby.json", import.meta.url), "utf8"));
export const chordAt = (bar) => SONG.chords[bar] ?? "tea";
export const LEVELS = [[0, -2], [9, -1.5], [17, 0], [33, -1.5], [41, -1], [45, 0.3], [61, -1]];
export const WIDTH = [[0, 1], [15, 1], [16.9, 0.65], [17, 1.15], [33, 1], [43, 1], [44.9, 0.6], [45, 1.2], [61, 1.2], [62, 1]];
export const IMPACTS = [
  { bar: 17, kind: "snap", duration: 1.6, strength: 0.6, hz: 1.4, damping: 1.4, glitch: 0.05, attack: 0.03, release: 0.4 },
  { bar: 45, kind: "burst", duration: 2, strength: 0.8, hz: 1.4, damping: 1.2, glitch: 0.08, attack: 0.03, release: 0.5 },
];
const SECTIONS = [["pickup", 1], ["verse", 9], ["verse2", 15], ["stop", 17], ["chorus", 33], ["middle", 41], ["lift", 45], ["last", 61], ["outro", 65]];
const section = (bar) => SECTIONS.find(([, end]) => bar < end)[0];

export function play({ BAR, S16, BEAT, at, KEY_MIDI, hz, B, keyDown, keyUp, spacebar, ocarina, typeLine, kick, clap, snare, crash, tomFill, guitar, synthPad, pluck, piano, roll, strum, ladder, hatsBar, subBar, air, bell, E7_16, E9_16, ROOT }) {
  for (const s of SONG.lines) { // the tune, typed under the voice that sings it (a bar early, so a pickup has a positive step)
    const sec = section(s.bar), amp = { verse: 0.06, verse2: 0.07, middle: 0.07 }[sec] ?? 0.1;
    const more = [...s.run].slice(1); // the last syllable's run, two sixteenths a note
    typeLine(s.keys + more.join(""), at(s.bar - 1), [...s.steps, ...more.map((_, i) => s.steps.at(-1) + 2 * (i + 1))].map((x) => x + 16), { until: 44, amp, pan: 0.25, keyVel: 0.35, send: 0.4 });
  }
  roll(at(0, 8), 6, 0.35);
  for (const s16 of [0, 4, 8]) piano(at(0, s16), [69, 73, 76][s16 / 4], BEAT * 2, 0.35, -0.2);
  for (let bar = 0; bar < 65; bar++) {
    const sec = section(bar), ch = chordAt(bar), r = ROOT[ch], turn = bar === 1 || chordAt(bar - 1) !== ch;
    const big = sec === "chorus" || sec === "last", verse = sec === "verse" || sec === "verse2";
    const tn = [...ch].map((c) => KEY_MIDI[c]).sort((x, y) => x - y);
    let len = 1; while (bar + len < 65 && len < 4 && chordAt(bar + len) === ch && section(bar + len) === sec) len++;
    // drums
    if (verse || big || (sec === "outro" && bar < 63)) for (let q = 0; q < 4; q++) kick(at(bar, q * 4), verse ? 0.85 : 1);
    if (sec === "lift" && bar < 43) { kick(at(bar)); kick(at(bar, 10)); }
    if (bar >= 5 && verse) hatsBar(bar, E7_16, false, 0.6);
    if (big) hatsBar(bar, E9_16, true, 0.8);
    if (sec === "lift" || (sec === "outro" && bar < 63)) hatsBar(bar, E7_16, false, 0.5);
    if (sec === "verse2" || big) for (const s16 of [4, 12]) { clap(at(bar, s16), 0.6); snare(at(bar, s16), big ? 0.9 : 0.6); }
    if (big) { snare(at(bar, 11), 0.25); if (bar % 4 === 0) clap(at(bar, 14)); }
    if ([17, 25, 45, 53, 61].includes(bar)) crash(at(bar));
    if ([8, 24, 32, 52, 60].includes(bar)) tomFill(bar, 4);
    if (bar === 15 || bar === 43) ladder(at(bar));
    // bass, chords
    if (verse || big || (sec === "outro" && bar < 63)) subBar(bar);
    if (turn && bar > 0 && sec !== "stop") strum(ch, at(bar), BAR * len - 0.05, { amp: big ? 0.045 : 0.04, keyVel: 0.3 });
    if (sec === "stop") strum(ch, at(bar), BAR - 0.05, { amp: 0.06 });
    if (sec === "verse2" && turn) guitar(at(bar), r, BAR * len - 0.1, { amp: 0.08, pan: 0.35, drive: 2 });
    if (big) for (const [side, det] of [[-0.75, -0.05], [0.75, 0.05]])
      [[0, "ring"], [6, "mute"], [8, "mute"], [11, "ring"]].forEach(([s16, how], j, a) =>
        guitar(at(bar, s16), r + det, (at(bar, a[j + 1]?.[0] ?? 16) - at(bar, s16)) * (how === "mute" ? 0.6 : 0.97),
          { power: ch !== "rib", drive: 3.5, amp: how === "ring" ? 0.06 : 0.045, mute: how === "mute", pan: side }));
    if (sec === "lift" || sec === "stop") for (let e8 = 0; e8 < 8; e8++) guitar(at(bar, e8 * 2), r, S16 * 1.6, { amp: 0.045 + 0.004 * e8, mute: true, pan: 0.3 });
    // piano: off-beat comping in the verse, whole chords in the chorus, a rolling figure in the middle
    if (bar > 0 && sec !== "middle" && sec !== "outro") {
      piano(at(bar), r - 12, BEAT * 3, 0.42, -0.25);
      for (const st of big ? [0, 6, 11] : [6, 14]) tn.forEach((m, j) => piano(at(bar, st) + j * 0.012, m, BEAT * 1.1, big ? 0.36 : 0.32, 0.2));
    }
    if (sec === "middle") {
      const up = [tn[0] - 12, tn[1] - 12, tn[2] - 12, ...tn, tn[2] - 12, tn[1] - 12];
      up.forEach((m, e8) => piano(at(bar, e8 * 2), m, BEAT * 1.6, 0.42, (e8 - 3.5) * 0.1));
      piano(at(bar), r - 12, BAR * 0.95, 0.5, -0.3);
      if (turn) bell(at(bar), tn[2] + 12, "glass", "glass", 0.1, [-0.4, 0.4][bar % 4 < 2 ? 0 : 1], 4);
    }
    // synths: a pad on every change, an arpeggio that thins out where the words are busiest
    if (turn && bar > 0) synthPad(at(bar), [r, ...tn], BAR * len, { amp: big ? 0.03 : 0.026, from: verse ? 700 : 1100, to: big ? 2800 : 1500, attack: 0.15 });
    if (verse || big || sec === "lift") {
      const cyc = [...tn, tn[0] + 12, tn[2], tn[1]];
      for (let s16 = 2; s16 < 16; s16 += 2) if (s16 % 4) pluck(at(bar, s16), cyc[(bar * 8 + s16 / 2) % cyc.length], S16 * 1.8, { amp: 0.016, pan: [-0.6, 0.6][(s16 >> 2) % 2], send: 0.35 });
    }
    if (big && bar % 2) [6, 14].forEach((s16, j) => bell(at(bar, s16), tn[j + 1] + 12, "handbell", "brass", 0.05, [-0.5, 0.5][j], 2));
    if ([17, 33, 45, 61].includes(bar)) bell(at(bar), 45, "church", "bronze", 0.25, 0, 6);
  }
  [33, 45, 52, 57, 61, 64, 69].forEach((m, j) => piano(at(61) + j * 0.03, m, BAR * 3.5, 0.65 - j * 0.03, (j - 3) * 0.12));
  spacebar(B.keys, at(64), 0.7); keyUp(B.keys, at(64) + 0.12, "space", 0.5);
}
