import { handleInk, textGlyphs, textInkWidth } from './paint.mjs';

// Only the public name and its inks go into a print. A drone name, email
// or seat number is never a substitute for a missing handle.
export function gibHandle(member) {
  const name = typeof member?.handle === 'string' && member.handle.replace(/^@+/, '');
  if (!name) return null;
  const text = '@' + name;
  const colors = member.colors?.length === text.length ? member.colors : null;
  const inks = Array.from(text, (_, i) => handleInk(colors, i));
  return { text, inks, width:textInkWidth(text, true) };
}

// AC font_1 in its original six-column cells, including the @ at index
// zero. Give dark ink a light keyline instead of changing the saved RGB.
export function drawHandle(rect, handle, x, y, unit) {
  const letters = Array.from(handle.text);
  for (const outline of [true, false]) letters.forEach((ch, i) => {
    const color = handle.inks[i];
    if (outline && .299*(color>>16) + .587*(color>>8&255) + .114*(color&255) >= 112) return;
    const pad = outline ? unit * .28 : 0;
    for (const face of textGlyphs[ch] || textGlyphs['?']) {
      rect(x+(6*i+face.left)*unit-pad, y+(1-face.y-face.h)*unit-pad,
        (face.right-face.left)*unit+2*pad, face.h*unit+2*pad, outline ? 0xf4efff : color, outline);
    }
  });
}
