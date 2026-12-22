// A word in the scene has three pixel fonts. Hold the current face for
// another tenth of the distance at a boundary so footsteps don't flicker.
import { INK, handleInk } from './paint.mjs';
import { smallSpanWidth, spanWidth, drawSpans } from './highlight.mjs';
import { unifontLine } from './unifont.mjs';

export function worldFace(distance, previous, reach = 20, compact = false) {
  const far = reach * .45, near = reach * .16;
  if (compact) return distance > far ? 0 : 1;
  if (distance < 1.8) return 2;
  if (distance > far * (previous === undefined ? 1 : previous === 0 ? .9 : 1.1)) return 0;
  return distance < near * (previous === undefined ? 1 : previous === 2 ? 1.1 : .9) ? 2 : 1;
}

export function handleSpans(label, colors) {
  return Array.from(label, (text, i) => ({text, color:handleInk(colors, i)}));
}

export function worldLabel(spans, face, unit) {
  const line = face === 2 && spans.length ? unifontLine(spans.map(s => s.text).join('')) : null;
  const width = line ? line.width * unit : (face === 0 ? smallSpanWidth : spanWidth)(spans, unit);
  return { spans, face, line, width:Math.ceil(width) };
}

// The pen takes screen-right coordinates. Both the coloured letters and
// their hard shadows use the same grid, including on a moving camera.
export function drawWorldLabel(pen, { spans, face, line }, x, y, unit) {
  if (!line) {
    if (spans.length) drawSpans(pen, spans, x, y, unit, {shadow:INK, tiny:face === 0});
    return;
  }
  const left = x - Math.round(line.width / 2) * unit;
  let index = 0;
  for (const span of spans) for (const letter of span.text) {
    const pixels = line.letters[index++];
    if (!pixels) continue;
    for (const [col, row] of pixels) {
      const px = left + col * unit, py = y - row * unit;
      pen.rect(px + unit, py - unit, .000002, unit, unit, INK);
      pen.rect(px, py, .000001, unit, unit, span.color);
    }
  }
}
