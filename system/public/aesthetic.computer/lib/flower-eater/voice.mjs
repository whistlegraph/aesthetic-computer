// Cut points in milliseconds on @jeffrey's existing pop/flwe/vox takes.
// Each bite lets one piece of the sung whistlegraph out. Leave space for
// the player's rests. The last five cuts circle back on themselves.
export const cuts = [
  [11, 6255, 7615],
  [11, 7615, 9105],
  [7, 0, 1185],
  [4, 0, 1170],
  [4, 1170, 2530],
  [4, 2530, 3075],
  [4, 3075, 3890],
  [4, 3890, 5110],
  [3, 0, 812],
  [3, 812, 1895],
  [3, 1895, 2445],
  [3, 2445, 3665],
  [5, 0, 1040],
  [5, 1040, 2130],
  [5, 2130, 2935],
  [5, 2935, 3880],
  [10, 0, 840],
  [10, 840, 1375],
  [9, 0, 1085],
  [9, 1085, 1625],
  [9, 1625, 2840],
  [11, 3535, 4345],
  [11, 4345, 5165],
  [11, 5165, 5705],
  [11, 5705, 6255],
  [7, 0, 1185],
];
// Leave the tail longer than one decoder's MP3 priming delay. Rax
// addresses in seconds and AC addresses by fraction of the decoded reel.
export const lead = 32,
  gap = lead + 78;
export const lengths = cuts.map(([, start, end]) => end - start + gap);
export const missMs = 310;
export const reelMs = lengths.reduce((a, b) => a + b, missMs);

export function cue(index) {
  const n = cuts.length;
  const i = index < 0 ? n : index < n ? index : n - 5 + ((index - n) % 5);
  const offset = lengths.slice(0, i).reduce((a, b) => a + b, 0);
  const end = offset + (lengths[i] ?? missMs);
  return {
    offset: offset / 1000,
    duration: (end - offset) / 1000,
    from: offset / reelMs,
    to: end / reelMs,
    volume: 0.63,
  };
}
