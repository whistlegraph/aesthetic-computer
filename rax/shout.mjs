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

export function countdownPixels(count, pixel) {
  const rows = digits[count];
  if (!rows) return;
  const left = -Math.floor(rows[0].length / 2);
  rows.forEach((row, y) => {
    for (let x = 0; x < row.length; x++) if (row[x] === '#') pixel(left + x, 7 - y, digitColors[count]);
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
