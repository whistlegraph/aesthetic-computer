import { handleInk, INK, PAPER, ASK_MARK, askFaces } from './paint.mjs';
import { Ask } from './ask-word.mjs';
import { symbolSquares } from './symbols.mjs';
import { commentProfile } from './comment-voice.mjs';

const segmenter = Intl.Segmenter && new Intl.Segmenter(undefined, { granularity: 'grapheme' });
const layouts = new WeakMap();

// Widths in six-pixel cells. Keep font_1 for ordinary text. A composed
// emoji, a flag or a character outside the font occupies two cells.
function cells(s) {
  const cell = ch => ({ ch, width: /^[ -~·—]$/.test(ch) ? 1 : 2 });
  return segmenter ? Array.from(segmenter.segment(s), g => cell(g.segment)) : Array.from(s, cell);
}

export function chatLayout(line, columns, compact = false) {
  const saved = layouts.get(line);
  if (saved?.columns === columns && saved.compact === compact) return saved;
  const platform = ['tiktok','youtube','twitch'].includes(line.source) ? line.source : null;
  const title = platform ? (line.name || '@viewer').replace(/^(TikTok|YouTube|Twitch) /, '') :
    line.handle ? '@' + line.handle : line.name || 'guest ' + (line.seat + 1);
  const name = [];
  let indent = platform ? 3 : 1; // two cells for the icon, one following the name
  for (const glyph of cells(title)) {
    if (indent + glyph.width > columns - Math.min(8, Math.floor(columns / 2))) break;
    name.push(glyph);
    indent += glyph.width;
  }
  const room = columns - indent, rows = [[]];
  // Keep the receipt text and speech indices intact. Only the first word
  // of Aesel's successful queue acknowledgement gets the HUD stub.
  const queued = line.seat === -1 && line.name === 'Aesel' && !line.handle && !line.source &&
    new RegExp(`^${Ask} [0-9a-f]{6} queued$`).test(line.text);
  let used = 0;
  for (const [index, word] of line.text.split(' ').entries()) {
    if (!word) continue;
    const letters = queued && index === 0 ? [{ ch: ASK_MARK, width: 2, ask: true }] : cells(word);
    const width = letters.reduce((sum, g) => sum + g.width, 0);
    if (used && used + 1 + width > room) { rows.push([]); used = 0; }
    if (used) used++;
    for (const glyph of letters) {
      if (used + glyph.width > room) { rows.push([]); used = 0; }
      let run = rows.at(-1).at(-1);
      if (run?.index !== index) {
        run = { index, offset: used, width: 0, letters: [] };
        rows.at(-1).push(run);
      }
      run.letters.push(glyph);
      run.width += glyph.width;
      used += glyph.width;
    }
  }
  // Leave space for other people. Opening chat restores the whole message.
  if (compact && rows.length > 2) {
    rows.length = 2;
    const last = rows[1], limit = room - 3;
    while (last.length && last.at(-1).offset >= limit) last.pop();
    const run = last.at(-1);
    if (run) {
      while (run.offset + run.width > limit) run.width -= run.letters.pop().width;
      if (!run.width) last.pop();
    }
    const offset = last.length ? last.at(-1).offset + last.at(-1).width : 0;
    last.push({ index: null, offset, width: 3, letters: cells('...') });
  }
  const layout = { platform, tiktok:platform === 'tiktok', columns, compact, name, indent, rows };
  if (platform) layout.tagColor = commentProfile(title.replace(/^@/, '')).color;
  layouts.set(line, layout);
  return layout;
}

export function chatColors(line, members) {
  if (['tiktok','youtube','twitch'].includes(line.source) || !line.handle) return null;
  if (line.colors?.length) return line.colors;
  // Partition chat can arrive without colors. A seat may have changed owners.
  return members.find(m => m.handle?.toLowerCase() === line.handle.toLowerCase())?.colors || [];
}

// Read a new glyph once. Coalesce neighboring pixels of the same ink.
// Keep only a bounded set, independent of chat history or number of viewers.
export function chatGlyphCache(makeCanvas = () => document.createElement('canvas')) {
  const cache = new Map();
  let ctx;
  return ch => {
    if (cache.has(ch)) return cache.get(ch);
    const dots = [];
    try {
      if (!ctx) {
        const canvas = makeCanvas();
        canvas.width = canvas.height = 10;
        ctx = canvas.getContext('2d', { willReadFrequently: true });
        ctx.font = '8px "Apple Color Emoji", "Noto Color Emoji", "Segoe UI Emoji", sans-serif';
        ctx.textAlign = 'center';
        ctx.textBaseline = 'middle';
        ctx.fillStyle = 'white';
      }
      ctx.clearRect(0, 0, 10, 10);
      ctx.fillText(ch, 5, 5, 10);
      const { data } = ctx.getImageData(0, 0, 10, 10);
      for (let i = 0; i < 100; i++) {
        const k = 4 * i;
        if (data[k + 3] < 64) continue;
        const x = i % 10, y = Math.floor(i / 10);
        const ink = (data[k] << 16) | (data[k + 1] << 8) | data[k + 2];
        const last = dots.at(-1);
        if (last?.y === y && last.x + last.w === x && last.ink === ink) last.w++;
        else dots.push({ x, y, ink, w: 1 });
      }
    } catch { /* Canvas unavailable. Use the font's question mark. */ }
    if (cache.size >= 128) cache.delete(cache.keys().next().value);
    cache.set(ch, dots);
    return dots;
  };
}
const glyph = chatGlyphCache();

export function drawChatLabel({ rect, text, unit }, label, colors, x, y) {
  if (label.platform) {
    rect(x, y - 8 * unit, 0.000002, 10 * unit, 10 * unit, INK);
    symbolSquares(label.platform, PAPER, (c, r, ink) =>
      rect(x + c * unit, y + (1 - r) * unit, 0, unit, unit, ink));
    x += 12 * unit;
  }
  drawChatLetters({ rect, text, unit }, label.name, x, y, label.tagColor ?? PAPER, colors);
}

export function drawChatLetters({ rect, text, unit }, letters, x, y, color, colors) {
  for (const [i, { ch, width, ask }] of letters.entries()) {
    if (ask) {
      for (const { left, right, y: row, h } of askFaces) {
        rect(x + (left + 1) * unit, y + (row - 1) * unit, 0.000002, (right - left) * unit, h * unit, INK);
        rect(x + left * unit, y + row * unit, 0, (right - left) * unit, h * unit, 0xffd56b);
      }
      x += width * 6 * unit;
      continue;
    }
    const dots = width > 1 && glyph(ch);
    const ink = colors ? handleInk(colors, i) : color;
    if (dots?.length) {
      for (const d of dots)
        rect(x + d.x * unit, y + (1 - d.y) * unit, 0, d.w * unit, unit, d.ink === PAPER ? ink : d.ink);
    } else {
      const cx = x + (width * 3 - .5) * unit;
      const letter = width > 1 ? '?' : ch;
      text(letter, cx + unit, y - unit, 0.000002, unit, INK, !!colors);
      text(letter, cx, y, 0, unit, ink, !!colors);
    }
    x += width * 6 * unit;
  }
  return x;
}
