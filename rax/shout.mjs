import { getNoteColorForOctave } from '../system/public/aesthetic.computer/lib/note-colors.mjs';

const digitNotes = [['g', 5], ['c', 4], ['d', 4], ['e', 4], ['f', 4], ['g', 4], ['a', 4], ['b', 4], ['b', 5], ['f', 5]];
export const digitColors = digitNotes.map(([note, octave]) => {
  const [r, g, b] = getNoteColorForOctave(note, octave);
  return (r << 16) | (g << 8) | b;
});

// GNU Unifont 17.0.05, U+0030–0039. Copyright the Unifont contributors.
// SIL Open Font License 1.1: https://aesthetic.computer/aesel/UNIFONT-OFL-1.1.txt
// Each hex byte is one row of the original 8 × 16 bitmap.
const countdownGlyphs = [
  '00000000182442464A52624224180000',
  '000000000818280808080808083E0000',
  '000000003C4242020C102040407E0000',
  '000000003C4242021C020242423C0000',
  '00000000040C142444447E0404040000',
  '000000007E4040407C020202423C0000',
  '000000001C2040407C424242423C0000',
  '000000007E0202040404080808080000',
  '000000003C4242423C424242423C0000',
  '000000003C4242423E02020204380000',
].map(hex => Uint8Array.from(hex.match(/../g), byte => parseInt(byte, 16)));

// All ten glyphs have ink on rows 4–13, centered within an eight-pixel advance.
export function countdownPixels(digits, pixel) {
  for (let i = 0; i < digits.length; i++) {
    const glyph = countdownGlyphs[digits[i]];
    if (!glyph) continue;
    for (let row = 4; row < 14; row++) {
      for (let col = 0; col < 8; col++) {
        if (glyph[row] & (0x80 >> col)) pixel(i * 8 + col - digits.length * 4, 8 - row, digitColors[digits[i]]);
      }
    }
  }
}

// YWFT Processing Regular at its native 20 px/em grid (16-pixel capitals).
// Only the glyphs used by the streak announcements travel with the game.
const FACE = {
  '!': ['#', '#', '#', '#', '#', '#', '#', '#', '#', '#', '#', '#', '#', '.', '.', '#'],
  'A': ['.######.', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '########', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#'],
  'B': ['#######.', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#######.', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#######.'],
  'D': ['#######.', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#######.'],
  'E': ['#######', '#......', '#......', '#......', '#......', '#......', '#......', '#######', '#......', '#......', '#......', '#......', '#......', '#......', '#......', '#######'],
  'G': ['.#######', '#.......', '#.......', '#.......', '#.......', '#.......', '#.......', '#...####', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '.#######'],
  'I': ['#', '#', '#', '#', '#', '#', '#', '#', '#', '#', '#', '#', '#', '#', '#', '#'],
  'K': ['#....#', '#....#', '#....#', '#....#', '#...#.', '#...#.', '#...#.', '####..', '#...#.', '#...#.', '#...#.', '#....#', '#....#', '#....#', '#....#', '#....#'],
  'L': ['#.....', '#.....', '#.....', '#.....', '#.....', '#.....', '#.....', '#.....', '#.....', '#.....', '#.....', '#.....', '#.....', '#.....', '#.....', '######'],
  'M': ['###.....###', '#..#...#..#', '#..#...#..#', '#..#...#..#', '#..#...#..#', '#..#...#..#', '#..#...#..#', '#..#...#..#', '#...#.#...#', '#...#.#...#', '#...#.#...#', '#...#.#...#', '#...#.#...#', '#...#.#...#', '#....#....#', '#....#....#'],
  'O': ['.######.', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '.######.'],
  'R': ['#######.', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#######.', '#....#..', '#....#..', '#.....#.', '#.....#.', '#......#', '#......#'],
  'T': ['#######', '...#...', '...#...', '...#...', '...#...', '...#...', '...#...', '...#...', '...#...', '...#...', '...#...', '...#...', '...#...', '...#...', '...#...', '...#...'],
  'U': ['#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '#......#', '.######.'],
  'X': ['#.....#', '#.....#', '#.....#', '#.....#', '#.....#', '#.....#', '.##.##.', '...#...', '.##.##.', '#.....#', '#.....#', '#.....#', '#.....#', '#.....#', '#.....#', '#.....#'],
};
export const SHOUT_H = 16, SHOUT_GAP = 2, SHOUT_SPACE = 5;
const glyphWidth = ch => FACE[ch]?.[0].length || SHOUT_SPACE;
// How wide a shout is, in squares.
export function shoutWidth(text) {
  let w = 0;
  for (const ch of String(text).toUpperCase()) w += glyphWidth(ch) + SHOUT_GAP;
  return Math.max(0, w - SHOUT_GAP);
}
// Each letter of a shout `ms` after it began: { ch, x (its left, in squares from the shout's left), lift (squares up), rows, on }.
// A letter comes in after the one before it (45 ms apart), lands from above and bounces, each a beat behind its neighbour, and the bounce dies away.
export function shoutLetters(text, ms) {
  const out = [];
  let x = 0, i = 0;
  for (const ch of String(text).toUpperCase()) {
    if (ch === ' ') { x += SHOUT_SPACE + SHOUT_GAP; continue; }
    const t = ms - i * 45, rows = FACE[ch] || null;
    const fall = t < 120 ? (1 - Math.max(0, t) / 120) * 10 : 0; // dropped in from ten squares up
    const bounce = t >= 120 ? Math.abs(Math.sin((t - 120) / 150)) * 5 * Math.exp(-(t - 120) / 520) : 0;
    out.push({ ch, x, lift: Math.round(fall + bounce), rows, on: t >= 0, i });
    x += glyphWidth(ch) + SHOUT_GAP; i++;
  }
  return out;
}
