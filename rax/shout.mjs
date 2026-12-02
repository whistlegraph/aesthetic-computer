import { getNoteColorForOctave } from '../system/public/aesthetic.computer/lib/note-colors.mjs';

const digitNotes = [['g', 5], ['c', 4], ['d', 4], ['e', 4], ['f', 4], ['g', 4], ['a', 4], ['b', 4], ['b', 5], ['f', 5]];
const digitColors = digitNotes.map(([note, octave]) => {
  const [r, g, b] = getNoteColorForOctave(note, octave);
  return (r << 16) | (g << 8) | b;
});

// YWFT Processing Regular, sampled at 20 px/em for the count and 10 px/em for the invite.
const digits = {
  1: [
    "###..",
    "..#..",
    "..#..",
    "..#..",
    "..#..",
    "..#..",
    "..#..",
    "..#..",
    "..#..",
    "..#..",
    "..#..",
    "..#..",
    "..#..",
    "..#..",
    "..#..",
    "#####",
  ],
  2: [
    "#######.",
    ".......#",
    ".......#",
    ".......#",
    ".......#",
    ".......#",
    ".......#",
    ".######.",
    "#.......",
    "#.......",
    "#.......",
    "#.......",
    "#.......",
    "#.......",
    "#.......",
    "########",
  ],
  3: [
    "######.",
    "......#",
    "......#",
    "......#",
    "......#",
    "......#",
    "......#",
    "######.",
    "......#",
    "......#",
    "......#",
    "......#",
    "......#",
    "......#",
    "......#",
    "######.",
  ],
};

// Adjacent pixels break loose together. All positions follow the current server beat,
// so the fall is the same at every frame rate and a new digit starts intact.
export function countdownPixels(count, pixel, beat = 0, reducedMotion = false) {
  const rows = digits[count];
  if (!rows) return;
  const left = -Math.floor(rows[0].length / 2), color = digitColors[count];
  rows.forEach((row, y) => {
    for (let x = 0; x < row.length; x++) {
      if (row[x] !== '#') continue;
      const band = Math.floor(y / 3), segment = Math.floor(x / 3);
      const seed = (band * 7 + segment * 11 + Number(count) * 3) % 13;
      const release = .18 + band * .105 + seed * .003;
      const age = Math.max(0, beat - release);
      if (age > .25) continue;
      const drain = Math.max(0, Math.min(1, (beat - release + .1) / .1));
      const shade = Math.round(166 - 390 * age);
      const channel = shift => Math.round(((color >> shift) & 255) * (1 - drain) + shade * drain);
      const ink = drain ? (channel(16) << 16) | (channel(8) << 8) | channel(0) : color;
      const drift = reducedMotion ? 0 : Math.round((seed - 6) * 2.1 * age);
      const fall = reducedMotion ? 0 : Math.round(210 * age * age);
      pixel(left + x + drift, 7 - y - fall, ink);
    }
  });
}

// Same bitmap metrics as the small HUD face so both invite lines fit the QR border.
export const inviteGlyphs = {
  'R': [4, 8, 0, 0, 5, [240, 144, 144, 144, 240, 160, 144, 144]],
  'A': [4, 8, 0, 0, 5, [240, 144, 144, 144, 240, 144, 144, 144]],
  'X': [4, 8, 0, 0, 5, [144, 144, 144, 64, 176, 144, 144, 144]],
  '.': [1, 8, 0, 0, 2, [0, 0, 0, 0, 0, 0, 0, 128]],
  'a': [4, 8, 0, 0, 5, [0, 0, 240, 16, 240, 144, 144, 240]],
  'c': [4, 8, 0, 0, 5, [0, 0, 240, 128, 128, 128, 128, 240]],
};
