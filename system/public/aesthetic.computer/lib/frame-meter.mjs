// The meter is independent of a piece's font, current page and GPU recorder.
// Draw its small transferable bitmap even while the first piece is loading.
import { glyphs, ascent } from "./chunky-font.mjs";

// Fit the shared panel above the piece controls, even on narrow screens.
export function layoutPieceMeter(chart, rows, { width, height, backend }) {
  const badge = width < 280 || height < 132;
  const short = height < 250;
  const fit = chart.layout(rows, {
    screenW: width, backend,
    screenH: badge ? Math.min(height, 21) : Math.floor(height / 2),
    top: badge ? 3 : short ? 8 : 21,
    margin: short || badge ? 3 : 6,
  });
  fit.left = Math.max(0, width - fit.width - (short || badge ? 3 : 6));
  return fit;
}

export function renderFrameMeter(chart, layout) {
  const { width, height, left, top } = layout;
  const pixels = new Uint8ClampedArray(width * height * 4);
  function box(x, y, w, h, color, layer, alpha = 1) {
    const r = color >> 16, g = (color >> 8) & 255, b = color & 255;
    const right = Math.min(x + w, width), bottom = Math.min(y + h, height);
    for (let row = Math.max(0, y); row < bottom; row++) {
      for (let col = Math.max(0, x), i = (row * width + col) * 4; col < right; col++, i += 4) {
        if (alpha === 1 || !pixels[i + 3]) {
          pixels[i] = r;
          pixels[i + 1] = g;
          pixels[i + 2] = b;
          pixels[i + 3] = alpha * 255;
        } else {
          const behind = pixels[i + 3] * (1 - alpha);
          const opacity = 255 * alpha + behind;
          pixels[i] = (255 * alpha * r + behind * pixels[i]) / opacity;
          pixels[i + 1] = (255 * alpha * g + behind * pixels[i + 1]) / opacity;
          pixels[i + 2] = (255 * alpha * b + behind * pixels[i + 2]) / opacity;
          pixels[i + 3] = opacity;
        }
      }
    }
  }
  function text(value, x, y, color) {
    for (const ch of value) {
      const [w, h, dx, dy, advance, bits] = glyphs[ch] || glyphs[ch === "–" ? "-" : "?"];
      for (let row = 0; row < h; row++) {
        for (let col = 0; col < w; col++) {
          if (bits[row] & (128 >> col)) box(x + dx + col, y + ascent - h - dy + row, 1, 1, color);
        }
      }
      x += advance;
      if (x >= width) break;
    }
  }
  chart.draw({
    box,
    measure(value) {
      let span = -1;
      for (const ch of value) span += (glyphs[ch] || glyphs["?"])[4];
      return span;
    },
    band(start, end, ink) {
      box(0, start, width, end - start, 0x111a28, 0, .74);
      box(0, start, width, end - start, ink, 0, .09);
    },
    text(value, x, y, ink) {
      text(value, x + 1, y + 1, 0x181818);
      text(value, x, y, ink);
    },
  }, layout);
  return { left, top, width, height, pixels };
}
