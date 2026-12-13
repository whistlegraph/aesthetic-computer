// 🗣️ Vox: what a spoken line needs wherever it is shown. Chat (laer-klokken's
// room among them) and rax both draw the same speaker chip beside a line that
// has a voice, and light the word being said from the same timing table.
//
// A timing table is `[{ w, s, e }]`: a word and when it starts and ends, in
// seconds. Word i in the table is whitespace token i of the shown text, so the
// highlight is an index lookup and never a text match.

// A right-pointing cone with two sound waves, seven pixels tall. A lettered
// chip that small is a smudge; this silhouette reads as both play and speaker.
export const VOX_ICON_W = 8; // Cone in cols 0–3, then waves at cols 5 and 7.
export const VOX_ICON_H = 7;
export const VOX_CONE_ROWS = [1, 2, 3, 4, 3, 2, 1]; // Row widths, left-aligned.

// The chip's boxes as [x, y, w, h], y down from the top of the glyph.
export function voxIconBoxes() {
  return [
    ...VOX_CONE_ROWS.map((w, row) => [0, row, w, 1]),
    [5, 2, 1, 3], // Near wave.
    [7, 1, 1, 5], // Far wave.
  ];
}

// Amber at rest, pale while the render loads, lime while speaking.
export const VOX_INKS = {
  rest: [255, 170, 60],
  over: [255, 220, 120],
  loading: [255, 235, 180],
  speaking: [190, 255, 80],
};

// Whitespace tokens with char offsets: the same split the timing table uses.
export function voxTokenize(text) {
  const tokens = [];
  const re = /\S+/g;
  let m;
  while ((m = re.exec(text))) {
    tokens.push({ start: m.index, end: m.index + m[0].length });
  }
  return tokens;
}

// The index of the word being said `t` seconds in, or -1 before the first.
export function voxWordAt(words, t) {
  let index = -1;
  for (let i = 0; i < words.length; i += 1) {
    if (t >= words[i].s) index = i;
    else break;
  }
  return index;
}

// A timing table from ElevenLabs' per-character alignment. A [bracketed]
// delivery tag is a direction and not a word, so it is left out.
export function voxWords(alignment) {
  const chars = alignment?.characters || [];
  const starts = alignment?.character_start_times_seconds || [];
  const ends = alignment?.character_end_times_seconds || [];
  const words = [];
  let current = null, depth = 0;
  for (let i = 0; i < chars.length; i += 1) {
    if (chars[i] === "[") depth += 1;
    if (depth > 0 || /\s/.test(chars[i])) current = null;
    else if (current) { current.w += chars[i]; current.e = ends[i]; }
    else words.push((current = { w: chars[i], s: starts[i], e: ends[i] }));
    if (chars[i] === "]") depth = Math.max(0, depth - 1);
  }
  return words
    .filter((w) => Number.isFinite(w.s) && Number.isFinite(w.e))
    .map((w) => ({ w: w.w, s: Number(w.s.toFixed(3)), e: Number(w.e.toFixed(3)) }));
}
