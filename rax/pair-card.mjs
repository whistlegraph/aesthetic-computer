import { model } from './paint.mjs';
import { drawSpans, spanWidth, smallSpanWidth } from './highlight.mjs';
import { unifontLine } from './unifont.mjs';

// A confirmation on the screen is distinct from the address under the QR.
// Keep the same fixed-width GNU Unifont cells as the phone, including a
// silent cell for the separator. The highlight never shifts the text.
export function pairCard(pack, W, H, hud, pair, now) {
  const { userCode, checking, number, until } = pair;
  if ((!userCode && !checking) || until <= now) return null;
  const letters = !userCode ? number : userCode.includes('-') ? userCode :
    userCode.slice(0, 4) + ' ' + userCode.slice(4);
  const code = unifontLine(letters, true);
  const { unit, safeX, safeY } = hud, pad = 8 * unit;
  const dark = 0x140d23, gold = 0xffe566, mint = 0xbaffed, pink = 0xffdbf0;
  const secs = Math.ceil((until - now) / 1000);
  const title = [{ text: 'sign in code', color: gold }];
  const under = [
    { text: userCode ? 'same on your phone? tap continue   ' : 'enter on your phone   ', color: 0xffffff },
    { text: Math.floor(secs / 60) + ':' + String(secs % 60).padStart(2, '0'), color: gold },
  ];
  if (smallSpanWidth(under, unit) + 2 * pad > W - 2 * safeX)
    under[0].text = userCode ? 'check phone  ' : 'enter on phone  ';
  const textW = Math.max(spanWidth(title, unit), smallSpanWidth(under, unit));
  // Capitals start on row four. Leave room for the tail of Q and one
  // clear pixel above and below the entire glyph on the lit cell.
  const rows = 13, capTop = 4, topGap = 17 * unit;
  const max = Math.min(6, Math.floor(W * .62 / (code.width * unit)), Math.floor((H * .55 - 35 * unit) / (rows * unit)));
  for (let k = Math.max(1, max); k >= 1; k--) {
    const big = k * unit, wide = code.width * big;
    const underTop = topGap + rows * big + 5 * unit;
    const w = Math.ceil(Math.max(textW, wide) / unit) * unit + 2 * pad, h = underTop + 13 * unit;
    const at = pack.place('pair-code', { x: Math.round((W - w) / 2 / unit) * unit,
      y: Math.max(safeY, Math.round((H * .38 - h / 2) / unit) * unit), w, h });
    if (!at) continue;
    const left = at.x - W / 2, top = H / 2 - at.y, bottom = top - h, cx = left + w / 2;
    const draw = active => model(({ rect: raw, text, small }) => {
      const rect = (x,y,z,w,h,c) => raw(-x-w,y,z,w,h,c);
      const pen = { rect, text, small };
      rect(left, bottom, .000004, w, h, dark);
      rect(left, bottom + unit, .000003, unit, h - 2 * unit, 0x4df0c0);
      rect(left + w - unit, bottom + unit, .000003, unit, h - 2 * unit, 0xff5fb4);
      rect(left + unit, bottom, .000003, w - 2 * unit, unit, 0x8f6bff);
      rect(left + unit, top - unit, .000003, w - 2 * unit, unit, gold);
      drawSpans(pen, title, cx, top - 5 * unit, unit, { shadow: null });
      const x0 = cx - wide / 2, y0 = top - topGap + (capTop - 1) * big;
      code.letters.forEach((pixels, i) => {
        const lit = active === i;
        if (lit) rect(x0 + pixels.left * big, top - topGap - rows * big, .000002, 8 * big, rows * big, gold);
        const color = lit ? dark : i < 4 ? mint : i === 4 ? 0xffffff : pink;
        for (const [x, y] of pixels) rect(x0 + x * big, y0 - (y + 1) * big, 0, big, big, color);
      });
      drawSpans(pen, under, cx, top - underTop, unit, { shadow: null, tiny: true });
    });
    return { letters, draw };
  }
  return null;
}
