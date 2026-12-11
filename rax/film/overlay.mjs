// 🎬 What a film lays over the world: the fade to black, a title card, a
// caption along the bottom. One drawing for the camera page (stage.mjs, on
// its 2D canvas) and for a bake (film-frame.mjs, into the frame's pixels),
// so a baked take carries the same words in the same place. It draws with a
// single `rect(x, y, w, h, [r, g, b], alpha)`.
//
// `state`: { fade: 0…1, card: { title, sub, alpha } | null, caption: text | null }
// (stage.mjs keeps it per frame and the recorder saves it with the frame).
import { glyphRows } from '../handle-font.mjs';
import { raxMark } from '../rax-mark.mjs';

const INK = [11, 13, 18], PAPER = [244, 241, 234], PINK = [255, 50, 150];

// AC's font_1: 6 columns, 10 rows, one square per pixel.
function write(rect, string, cx, top, unit, color, alpha = 1) {
  let left = Math.round(cx - ((string.length * 6 - 1) * unit) / 2);
  for (const raw of string) {
    const rows = glyphRows[raw.toLowerCase()] || glyphRows[raw] || glyphRows['?'] || [];
    rows.forEach((bits, row) => {
      for (let col = 0; col < 6; col++) if (bits & (1 << col)) rect(left + col * unit, top + row * unit, unit, unit, color, alpha);
    });
    left += 6 * unit;
  }
}
// The same, a letter at a time: `style(k)` for the k-th letter that is not a space gives [color, alpha, lift] (lift: drawn that many pixels higher).
function writeEach(rect, string, cx, top, unit, style, first = 0) {
  let left = Math.round(cx - ((string.length * 6 - 1) * unit) / 2), k = first;
  for (const raw of string) {
    if (raw !== ' ') {
      const [color, alpha, lift] = style(k++);
      const rows = glyphRows[raw.toLowerCase()] || glyphRows[raw] || glyphRows['?'] || [];
      rows.forEach((bits, row) => {
        for (let col = 0; col < 6; col++) if (bits & (1 << col)) rect(left + col * unit, top - lift + row * unit, unit, unit, color, alpha);
      });
    }
    left += 6 * unit;
  }
  return k;
}

// 🎤 How many of a line's letters (spaces aside) its voice has said, `seconds` into it: along the clip's mouth (voices.mjs, how open the jaw is every
// 40 ms), so a letter lights as the jaw works through it: a long open vowel takes its time and a pause holds. Fractional: the letter being said.
// With the clip's word times (voices.mjs wordsOf), each word's letters light evenly between its own start and end instead, and a pause holds.
export function spokenLetters(mouth, seconds, text, words = null) {
  const letters = text.replace(/\s/g, '').length, list = text.split(' ').filter(Boolean);
  if (words?.length === list.length) {
    let done = 0;
    for (let i = 0; i < list.length; i++) {
      const [start, end] = words[i];
      if (seconds <= start) return done;
      if (seconds < end) return done + (list[i].length * (seconds - start)) / (end - start);
      done += list[i].length;
    }
    return letters;
  }
  const open = [...mouth].map(Number);
  const total = open.reduce((a, v) => a + v, 0);
  if (!total) return letters;
  const at = Math.max(0, seconds / 0.04), whole = Math.min(open.length, Math.floor(at));
  let done = 0;
  for (let i = 0; i < whole; i++) done += open[i];
  if (whole < open.length) done += open[whole] * (at - whole);
  return Math.min(letters, (done / total) * letters);
}

// 🧩 A line's words in groups to show one at a time (--captions words), each up long enough to read: a word the voice is through in less than
// `min` seconds takes the next one with it (as long as the two fit a line), so a quick "not gonna do" goes up together and a long "meters." alone
// (2026-12-11, @jeffrey: "some words show up very quick"). When the voice reaches each letter comes from the mouth, as spokenLetters has it.
export function captionChunks(text, mouth, { min = 0.4, fit = 17, times = null } = {}) {
  const words = text.split(' ').filter(Boolean), n = words.join('').length, timed = times?.length === words.length;
  const open = [...(mouth || '')].map(Number), total = open.reduce((a, v) => a + v, 0), end = timed ? times.at(-1)[1] : open.length * 0.04;
  const timeOf = (k) => {
    if (!total) return 0;
    const want = (k / n) * total;
    let done = 0;
    for (let i = 0; i < open.length; i++) {
      if (open[i] > 0 && done + open[i] >= want) return (i + (want - done) / open[i]) * 0.04;
      done += open[i];
    }
    return end;
  };
  const chunks = [];
  let from = 0;
  words.forEach((word, i) => {
    const last = chunks.at(-1), at = timed ? times[i][0] : timeOf(from);
    if (last && at - last.at < min && last.text.length + 1 + word.length <= fit) { last.text += ' ' + word; last.letters += word.length; }
    else chunks.push({ text: word, from, letters: word.length, at });
    from += word.length;
  });
  // (The last group is up until the line goes, a quarter second after the voice: if even that is too quick, it joins the one before.)
  const tail = chunks.at(-1), before = chunks.at(-2);
  if (before && end + 0.25 - tail.at < min && before.text.length + 1 + tail.text.length <= fit) { before.text += ' ' + tail.text; before.letters += tail.letters; chunks.pop(); }
  return chunks;
}

export function shadowed(rect, s, cx, top, unit, color, alpha = 1) {
  const d = Math.max(1, Math.round(unit / 3));
  write(rect, s, cx + d, top + d, unit, INK, alpha);
  write(rect, s, cx, top, unit, color, alpha);
}

// Words onto lines of at most `fit` characters (a longer word keeps a line to itself).
function wrap(text, fit) {
  const lines = [];
  for (const word of text.split(' ')) {
    const last = lines.at(-1);
    if (last !== undefined && (last + ' ' + word).length <= fit) lines[lines.length - 1] = last + ' ' + word;
    else lines.push(word);
  }
  return lines;
}

// The unit follows the frame's shorter side, so a portrait film (a Short,
// 1080x1920) letters at the same size across its width as a landscape one
// does across its height; a caption too wide for the frame wraps upward.
// 🎯 AC's crosshair as rax draws it (wrist.mjs CURSOR_ARMS and CURSOR_DOT, precise.svg on a pixel grid): four cyan strokes and a white hotspot, outlined.
const CROSS_ARMS = [[-1, -5, 3, 2], [0, -6, 1, 4], [-1, 4, 3, 2], [0, 3, 1, 4], [-5, -1, 2, 3], [-6, 0, 4, 1], [4, -1, 2, 3], [3, 0, 4, 1]];
const CROSS_DOT = [[0, -1, 1, 1], [-1, 0, 3, 1], [0, 1, 1, 1]];
function crosshair(rect, cx, cy, k) {
  for (const [x, y, w, h] of [...CROSS_ARMS, ...CROSS_DOT]) rect(cx + (x - 1) * k, cy + (y - 1) * k, (w + 2) * k, (h + 2) * k, [0x10, 0x13, 0x1c], 1);
  for (const [x, y, w, h] of CROSS_ARMS) rect(cx + x * k, cy + y * k, w * k, h * k, [0, 255, 255], 1);
  for (const [x, y, w, h] of CROSS_DOT) rect(cx + x * k, cy + y * k, w * k, h * k, [255, 255, 255], 1);
}

// 🟥🟩🟦 The rax mark as the game draws it (rax-mark.mjs), typed on at the end of a film (2026-12-10, @jeffrey: "can the rax logo be branded and animated at end … with our cool
// branded type code from in game"): the r in its pink runs, then the confetti a, each row slipping as the mark's own glitch has it (a new throw every 70 ms while it types,
// then the house throw, slipping again for a beat now and then); the X drawn as its axes are, red X down from the top left, blue Z up from the bottom left, the green Y bar
// swept across; ".ac" last. Each pixel lands white and takes its colour, over its one-pixel drop shadow. `t` is seconds into the card, so a bake draws the same frame.
const hex = (c) => [parseInt(c.slice(1, 3), 16), parseInt(c.slice(3, 5), 16), parseInt(c.slice(5, 7), 16)];
function paintMark(rect, W, H, u, t, alpha, sub, titleMark) {
  const reveal = t * 1.5 / (titleMark?.revealSeconds || 1.5);
  const typing = reveal < 1.5, slip = !typing && t % 0.9 < 0.08;
  const m = raxMark({ suffix: '.ac', ...titleMark, seed: typing || slip ? 5 + (Math.floor(t / 0.07) % 89) : 5, glitch: typing || slip ? 0.45 : 0.3 });
  const k = Math.max(1, Math.min(u * 6, Math.floor((W * 0.86) / m.w))), d = Math.max(1, Math.round(k / 3));
  const left = Math.round((W - m.w * k) / 2), top = Math.round(H * (titleMark?.centerY ?? .5) - m.h * k * 0.75);
  const from = {};
  for (const p of m.pixels) { const r = p.role === 'x' || p.role === 'y' || p.role === 'z' ? 'X' : p.role; from[r] = Math.min(from[r] ?? Infinity, p.x); }
  const at = (p) => {
    if (p.role === 'r') return 0.05 + p.y * 0.018;
    if (p.role === 'a') return 0.3 + p.y * 0.018;
    if (p.role === 'x') return 0.55 + p.y * 0.03;
    if (p.role === 'z') return 0.55 + (9 - p.y) * 0.03;
    if (p.role === 'y') return 0.9 + (p.x - from.X) * 0.035;
    return 1.15 + (p.x - from.dot) * 0.012;
  };
  rect(0, 0, W, H, INK, (titleMark?.shade ?? .45) * alpha);
  const shown = m.pixels.filter((p) => reveal >= at(p));
  for (const p of shown) rect(left + p.x * k + d, top + p.y * k + d, k, k, INK, alpha);
  for (const p of shown) rect(left + p.x * k, top + p.y * k, k, k, reveal - at(p) < 0.05 ? PAPER : hex(p.color), alpha);
  if (sub && t > 1.4) shadowed(rect, sub, W / 2, top + (m.h + 6) * k, u * 2, PAPER, alpha * Math.min(1, (t - 1.4) / 0.3));
}

// A caption's shape in a W×H frame: its lines, the height of their block, its widest line, its letter size, and where a first-person line sits
// (the top of its block, high in a portrait frame) before anything moves it (stage.mjs dodges a name tag in the way).
// (In `words` mode one group of words is up at a time, larger: the block is its longest group, or longest word.)
export function captionShape(caption, W, H, mode = 'line', chunks = null) {
  const u = Math.max(1, Math.round(Math.min(W, H) / 360)), size = u * (mode === 'words' ? 3 : 2), fit = Math.max(8, Math.floor(((W * 0.92) / size - 4) / 6));
  const longest = (list) => list.reduce((a, b) => (b.length > a.length ? b : a), '');
  const lines = mode === 'words' ? [longest(chunks?.map((c) => c.text) ?? caption.split(' '))] : wrap(caption, fit);
  const step = 12 * size, block = (lines.length - 1) * step + 10 * size;
  const widest = Math.max(...lines.map((line) => (line.length * 6 + 4) * size));
  return { u, size, fit, lines, step, block, widest, high: Math.round(H * 0.28 - block / 2) };
}

export function paintOverlay(rect, W, H, { fade = 0, card = null, caption = null, captionAt = null, captionInks = null, captionSaid = null, captionMode = 'line', captionChunks: groups = null, cross = false, flash = 0 } = {}) {
  const u = Math.max(1, Math.round(Math.min(W, H) / 360));
  // 👁️ The fall screen: a body's own crosshair in the middle, and the white of a hit.
  if (cross) crosshair(rect, Math.round(W / 2), Math.round(H / 2), 2 * u);
  if (flash > 0) rect(0, 0, W, H, [255, 255, 255], flash);
  if (fade > 0) rect(0, 0, W, H, [0, 0, 0], fade);
  if (card?.mark && card.alpha > 0) paintMark(rect, W, H, u, card.t || 0, card.alpha, card.sub, card.titleMark);
  else if (card && card.alpha > 0) {
    const size = Math.min(u * 8, Math.floor((W * 0.8) / (card.title.length * 6)));
    shadowed(rect, card.title, W / 2, H / 2 - size * 8, size, PINK, card.alpha);
    if (card.sub) shadowed(rect, card.sub, W / 2, H / 2 + size * 5, u * 2, PAPER, card.alpha);
  }
  if (caption) {
    const words = captionMode === 'words' && captionSaid != null, shape = captionShape(caption, W, H, words ? 'words' : 'line', groups), { size, step, block, high } = shape;
    const n = caption.replace(/\s/g, '').length;
    // 💬 `words` mode (--captions words): only the word the voice is in is up, the last held through the line's tail, none before the voice starts
    // (2026-12-11, @jeffrey: "only show on screen words being said actively"). A line with no voice under it is up whole.
    let lines = shape.lines, from = 0;
    if (words) {
      let start = 0, pick = null;
      if (groups?.length) for (const group of groups) { if (captionSaid > group.from) pick = [group.text, group.from]; }
      else for (const word of caption.split(' ').filter(Boolean)) { if (captionSaid > start) pick = [word, start]; start += word.length; }
      lines = pick ? [pick[0]] : [];
      from = pick ? pick[1] : 0;
    }
    if (!lines.length) return;
    const widest = Math.max(...lines.map((line) => (line.length * 6 + 4) * size));
    // 💬 Where: `captionAt` [x, top] is under the speaker's face (stage.mjs), kept inside the picture and above the bottom fifth (a Short's own title and buttons);
    // without one (the voice the lens is in, a first-person line, or a speaker out of the picture), high in a portrait picture, a little over its upper third,
    // over a face in front rather than on it (2026-12-11, @jeffrey: "more like higher when its first person speaking"); the foot of a landscape one, as subtitles were.
    const margin = 6 * u;
    const first = captionAt ? Math.max(margin * 3, Math.min(H * 0.78 - block, captionAt[1]))
      : H > W ? high : H - 30 * u - (lines.length - 1) * step;
    const cx = captionAt ? Math.max(margin + widest / 2, Math.min(W - margin - widest / 2, captionAt[0])) : W / 2;
    // 🎨 The letters in the speaker's handle colours, spread along the line as they run along the handle (AC's own, a colour a letter); the voice
    // lights them as it says them (`captionSaid`, spokenLetters): one not yet said is dim paper, the one being said rises and flashes toward white,
    // and one said keeps its colour (2026-12-11, @jeffrey: "colored based on the handle … feeling like of the users' handles … highlight / animate
    // the characters as words are being said").
    const ink = (k) => (captionInks?.length ? captionInks[Math.min(captionInks.length - 1, Math.floor((k / n) * captionInks.length))] : PAPER);
    const style = (k) => {
      if (captionSaid == null) return [ink(k), 1, 0];
      const d = captionSaid - k;
      if (d <= 0) return [PAPER, 0.38, 0];
      if (d >= 1) return [ink(k), 1, 0];
      const pop = Math.sin(Math.PI * d);
      return [ink(k).map((v) => Math.round(v + (255 - v) * 0.55 * pop)), 1, Math.round(pop * 1.5 * size)];
    };
    // 🟦 Behind them, not a black bar but one in the speaker's own colour, its deepest shade halved, on a hard offset shadow; each letter casts
    // a sharp shadow of its own (2026-12-11, @jeffrey: "more colored background colors / sharp shadows over black bars behind captions").
    const deepest = captionInks?.length ? captionInks.reduce((a, c) => (c[0] * 0.3 + c[1] * 0.59 + c[2] * 0.11 < a[0] * 0.3 + a[1] * 0.59 + a[2] * 0.11 ? c : a)) : null;
    const back = deepest ? deepest.map((v) => Math.round(v * 0.5)) : INK, shade = back.map((v) => Math.round(v * 0.3));
    const drop = Math.max(1, Math.round(size / 2));
    let k = from;
    lines.forEach((line, i) => {
      const top = Math.round(first + i * step), width = (line.length * 6 + 4) * size, x = Math.round(cx - width / 2), y = top - 4 * u, h = (14 * size) / 2 + 6 * u;
      rect(x + size, y + size, width, h, shade, 0.9);
      rect(x, y, width, h, back, deepest ? 0.92 : 0.72);
      writeEach(rect, line, cx + drop, top + drop, size, (j) => [shade, style(j)[1], style(j)[2]], k);
      k = writeEach(rect, line, cx, top, size, style, k);
    });
  }
}

// A `rect` that paints into RGBA pixels (a bake's frame), blending by alpha.
export function pixelRect(pixels, W, H) {
  return (x, y, w, h, [r, g, b], alpha = 1) => {
    const x0 = Math.max(0, Math.round(x)), y0 = Math.max(0, Math.round(y));
    const x1 = Math.min(W, Math.round(x + w)), y1 = Math.min(H, Math.round(y + h)), keep = 1 - alpha;
    for (let row = y0; row < y1; row++) for (let col = x0, at = (row * W + x0) * 4; col < x1; col++, at += 4) {
      pixels[at] = pixels[at] * keep + r * alpha;
      pixels[at + 1] = pixels[at + 1] * keep + g * alpha;
      pixels[at + 2] = pixels[at + 2] * keep + b * alpha;
    }
  };
}
