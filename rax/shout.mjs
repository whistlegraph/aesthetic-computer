// 📣 Shout
// The letters a streak is announced in ("DOUBLE KILL!"), and how they jump.
// A face of our own, drawn for this: heavy black-letter capitals seven squares
// wide and nine tall, each stem ending in a point that hangs under the line,
// so a word of them reads as cut from iron. Only the letters the shouts use
// are drawn; one that is not here is left as a gap.
const FACE = {
  A: ['..###..', '.##.##.', '##...##', '##...##', '#######', '##...##', '##...##', '##...##', '#.....#'],
  B: ['######.', '##...##', '##...##', '######.', '##...##', '##...##', '##...##', '######.', '#......'],
  D: ['#####..', '##..##.', '##...##', '##...##', '##...##', '##...##', '##..##.', '#####..', '#......'],
  E: ['#######', '##....#', '##.....', '#####..', '##.....', '##.....', '##....#', '#######', '#......'],
  G: ['.#####.', '##...##', '##.....', '##.....', '##.####', '##...##', '##...##', '.#####.', '......#'],
  I: ['#######', '..###..', '..###..', '..###..', '..###..', '..###..', '..###..', '#######', '...#...'],
  K: ['##...##', '##..##.', '##.##..', '####...', '####...', '##.##..', '##..##.', '##...##', '#.....#'],
  L: ['##.....', '##.....', '##.....', '##.....', '##.....', '##.....', '##....#', '#######', '#......'],
  M: ['##...##', '###.###', '#######', '##.#.##', '##...##', '##...##', '##...##', '##...##', '#.....#'],
  O: ['.#####.', '##...##', '##...##', '##...##', '##...##', '##...##', '##...##', '.#####.', '...#...'],
  R: ['######.', '##...##', '##...##', '######.', '####...', '##.##..', '##..##.', '##...##', '#.....#'],
  T: ['#######', '#.###.#', '..###..', '..###..', '..###..', '..###..', '..###..', '..###..', '...#...'],
  U: ['##...##', '##...##', '##...##', '##...##', '##...##', '##...##', '##...##', '.#####.', '...#...'],
  X: ['##...##', '##...##', '.##.##.', '..###..', '..###..', '.##.##.', '##...##', '##...##', '#.....#'],
  '!': ['..###..', '..###..', '..###..', '..###..', '..###..', '...#...', '.......', '..###..', '..###..'],
};
export const SHOUT_W = 7, SHOUT_H = 9, SHOUT_GAP = 1, SHOUT_SPACE = 4;
// How wide a shout is, in squares.
export function shoutWidth(text) {
  let w = 0;
  for (const ch of String(text).toUpperCase()) w += (ch === ' ' ? SHOUT_SPACE : SHOUT_W) + SHOUT_GAP;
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
    x += SHOUT_W + SHOUT_GAP; i++;
  }
  return out;
}
