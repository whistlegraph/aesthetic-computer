// Text for a GPU frame (lib/gpu-frame.mjs).
//
// The software rasterizer draws each glyph once, into a cell of an atlas;
// after that a character is one GLYPH op, a tinted quad the renderer samples
// from the atlas. The letters are the rasterizer's own pixels, so text on
// the GPU path looks exactly as it does on the pixel buffer, in any typeface.
//
//   const atlas = new GlyphAtlas(6, 12);
//   atlas.text(frame, "hej", x, y, (ch) => painting(6, 12, (p) => p.ink(255, 255, 255).write(ch, { x: 0, y: 0 })));
//   gpuFrame.send(frame.take(), false, null, atlas.take());
//
// `draw(ch)` returns a buffer ({ pixels, width, height }) with the glyph in
// white on nothing. A glyph that comes back blank (its typeface still
// loading) is asked for again on a later frame.

const COLUMNS = 32;
const RETRY_EVERY = 30; // frames between asks for a glyph that drew blank

export class GlyphAtlas {
  constructor(cellWidth, cellHeight, advance = cellWidth) {
    this.cellWidth = cellWidth; this.cellHeight = cellHeight; this.advance = advance;
    this.width = COLUMNS * cellWidth; this.height = 4 * cellHeight;
    this.pixels = new Uint8Array(this.width * this.height * 4);
    this.cells = new Map(); // character → cell index
    this.blank = new Map(); // character → frames until it is asked for again
    this.dirty = false;
  }

  // The cell a character lives in, drawing it on first use. -1: nothing to draw.
  cell(ch, draw) {
    const known = this.cells.get(ch);
    if (known !== undefined) return known;
    if (ch === " ") return -1;
    const wait = this.blank.get(ch);
    if (wait > 0) { this.blank.set(ch, wait - 1); return -1; }
    const glyph = draw(ch);
    let inked = false;
    if (glyph?.pixels) for (let i = 3; i < glyph.pixels.length; i += 4) if (glyph.pixels[i]) { inked = true; break; }
    if (!inked) { this.blank.set(ch, RETRY_EVERY); return -1; }
    const index = this.cells.size;
    if ((Math.floor(index / COLUMNS) + 1) * this.cellHeight > this.height) this.growRows();
    const cx = (index % COLUMNS) * this.cellWidth, cy = Math.floor(index / COLUMNS) * this.cellHeight;
    const w = Math.min(glyph.width, this.cellWidth), h = Math.min(glyph.height, this.cellHeight);
    for (let y = 0; y < h; y++) {
      const from = y * glyph.width * 4, to = ((cy + y) * this.width + cx) * 4;
      this.pixels.set(glyph.pixels.subarray(from, from + w * 4), to);
    }
    this.cells.set(ch, index);
    this.dirty = true;
    return index;
  }

  growRows() {
    const next = new Uint8Array(this.width * this.height * 2 * 4);
    next.set(this.pixels);
    this.pixels = next; this.height *= 2;
  }

  // Record a line of text into a frame, in the frame's current ink. Returns its width.
  text(frame, str, x, y, draw) {
    const { cellWidth: w, cellHeight: h, advance } = this;
    for (const ch of str) {
      const index = this.cell(ch, draw);
      if (index >= 0) frame.glyph(x, y, w, h, (index % COLUMNS) * w, Math.floor(index / COLUMNS) * h);
      x += advance;
    }
    return str.length * advance;
  }

  // The atlas to send with a frame when it changed since the last take, or null.
  take() {
    if (!this.dirty) return null;
    this.dirty = false;
    return { pixels: this.pixels.slice(), width: this.width, height: this.height };
  }
}
