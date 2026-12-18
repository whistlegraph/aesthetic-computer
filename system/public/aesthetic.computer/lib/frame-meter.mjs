// The meter is independent of a piece's font, current page and GPU recorder.
// Draw its small transferable bitmap even while the first piece is loading.
import { glyphs, ascent } from "./chunky-font.mjs";

export function renderFrameMeter(chart, layout) {
  const { width, height, left, top, rows } = layout;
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
  chart.draw({ box, text }, rows, layout);
  return { left, top, width, height, pixels };
}
