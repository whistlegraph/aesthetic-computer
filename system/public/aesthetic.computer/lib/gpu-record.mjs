// A recorder for the software rasterizer (lib/graph.mjs `record`).
//
// A piece that paints with the ordinary calls (wipe, ink, box, line, write,
// paste) can have its frame recorded as a GPU display list (gpu-frame.mjs)
// instead of rasterized: graph.mjs hands its leaf drawing here while a
// recorder is set. Glyphs and small pasted images go into one atlas, drawn
// once by the rasterizer itself, so the picture is made of the same pixels.
// The mask is applied here, by cutting each box, glyph and image to it.
//
// Not recorded, and so not seen in a recorded frame: fades, rotated or
// cropped pastes, ImageBitmaps, and a second image over MAX_IMAGE in one
// frame (one such image, a backdrop, has a texture of its own).

import { GpuFrame, OP } from "./gpu-frame.mjs";

const ATLAS_WIDTH = 2048, ATLAS_MAX_HEIGHT = 4096, MAX_IMAGE = 512, GAP = 1;

// The painting and the in-progress brush share one texture, stacked vertically.
// Both change in place. A WeakMap keyed on their arrays would show stale ink.
// Only the tip changes on a drag. On lift we refresh the base and clear the
// preview together so neither half can get a frame ahead of the other.
class PaintingTexture {
  constructor(base, brush) {
    this.base = base;
    this.brush = brush;
    this.fresh = true;
  }

  // Generated brushes redraw their whole preview on the CPU. Bound the
  // actual changes, including the pixels a translated mark just vacated.
  // Brushes with explicit dirty rectangles never allocate this extra copy.
  previewChange() {
    const { pixels, width, height } = this.brush;
    if (pixels.byteOffset & 3) return { x: 0, y: 0, width, height };
    const now = new Uint32Array(pixels.buffer, pixels.byteOffset, width * height);
    const old = this.previous;
    if (!old || old.length !== now.length) {
      this.previous = now.slice();
      return { x: 0, y: 0, width, height };
    }
    let left = width, right = -1, top = height, bottom = -1;
    for (let y = 0, row = 0; y < height; y++, row += width) {
      let x = 0;
      while (x < width && old[row + x] === now[row + x]) x++;
      if (x === width) continue;
      if (y < top) top = y;
      bottom = y;
      if (x < left) left = x;
      x = width - 1;
      while (x > right && old[row + x] === now[row + x]) x--;
      if (x > right) right = x;
    }
    if (bottom < 0) return null;
    old.set(now.subarray(top * width, (bottom + 1) * width), top * width);
    return { x: left, y: top, width: right - left + 1, height: bottom - top + 1 };
  }

  take(allowPalette) {
    const { base, brush } = this;
    const { width, height } = base;
    let region = brush.dirty;
    brush.dirty = null;
    if (region?.preview) region = this.previewChange();
    else if (region) this.previous = null;
    // Index zero is transparent. When switching from ordinary RGBA, replace
    // the entire brush layer once so transparent RGB can't become stamp IDs.
    if (region || !allowPalette) {
      const next = allowPalette && region?.indexed?.palette.length <= 524288 ? region.indexed : null;
      if (next && next === this.indexed && next.dirty) region = next.dirty;
      else if ((next || (!region && this.indexed)) && region !== "all") {
        region = { x: 0, y: 0, width, height };
      }
      if (next) next.dirty = null;
      this.indexed = next;
    }
    const ink = this.indexed ? new Uint8Array(this.indexed.ids.buffer) : brush.pixels;
    if (this.fresh || region === "all") {
      this.fresh = false;
      const pixels = new Uint8Array(width * height * 8);
      pixels.set(base.pixels);
      pixels.set(ink, base.pixels.length);
      return { width, height: height * 2, pixels };
    }
    if (!region || !region.width || !region.height) return null;
    const { x, y, width: w, height: h, both } = region;
    const stride = w * 4;
    const preview = both ? stride * h : 0;
    const pixels = new Uint8Array(preview + stride * h);
    for (let row = 0; row < h; row++) {
      const at = ((y + row) * width + x) * 4;
      if (both) pixels.set(base.pixels.subarray(at, at + stride), row * stride);
      pixels.set(ink.subarray(at, at + stride), preview + row * stride);
    }
    const patch = { x, y: both ? y : height + y, width: w, height: h };
    if (both) patch.secondY = height + y;
    return { width, height: height * 2, pixels, patch };
  }
}

// The painting label occupies the top of the atlas. Store stamp colors
// backwards from the last texel so both shaders can locate them by ID
// without a new texture binding or changes to the label's coordinates.
function withPalette(label, palette) {
  const width = Math.max(256, label?.width || 0);
  const rows = 2 ** Math.ceil(Math.log2(Math.ceil(palette.length / width)));
  const height = (label?.height || 0) + rows;
  const pixels = new Uint8Array(width * height * 4);
  if (label) {
    const stride = label.width * 4;
    for (let y = 0; y < label.height; y++) {
      pixels.set(label.pixels.subarray(y * stride, (y + 1) * stride), y * width * 4);
    }
  }
  const dst = new Uint32Array(pixels.buffer);
  for (let i = 0; i < palette.length; i++) dst[dst.length - 1 - i] = palette[i];
  return { pixels, width, height };
}

// FNV-1a over the pixels, a word at a time where the array allows it.
function contentHash(px) {
  let h = 0x811c9dc5;
  if ((px.byteOffset & 3) === 0) {
    const words = new Uint32Array(px.buffer, px.byteOffset, px.length >> 2);
    for (let i = 0; i < words.length; i++) { h ^= words[i]; h = Math.imul(h, 0x01000193); }
  } else for (let i = 0; i < px.length; i++) { h ^= px[i]; h = Math.imul(h, 0x01000193); }
  return h >>> 0;
}

export class Recorder {
  // rasterize(drawing, scale, thickness) → { pixels, width, height, originX, originY }, white on nothing.
  constructor(rasterize) {
    this.rasterize = rasterize;
    this.frame = new GpuFrame(1 << 18);
    this.target = null; // the pixel buffer this recorder stands for
    this.clip = null;
    this.width = ATLAS_WIDTH; this.height = 512;
    this.pixels = new Uint8Array(this.width * this.height * 4);
    this.shelfX = 0; this.shelfY = 0; this.shelfH = 0;
    this.glyphs = new WeakMap(); // drawing → Map("scale:thickness" → cell | null)
    this.images = new WeakMap(); // image.pixels → cell | null
    this.byContent = new Map(); // "WxH:hash" → cell | null
    this.runs = new Map(); // key → { ops, x, y, until }: drawing recorded once and replayed shifted (run)
    this.scratch = new GpuFrame(1 << 12);
    this.tint = [0, 0, 0, 255];
    this.frameNo = 0;
    this.dirty = false; this.full = false;
    this.large = null; this.largeUsed = false; this.largeDirty = false; // the one image too big for the atlas
  }

  begin(target, screenW = 0, screenH = 0, base = null, brush = null) {
    if (base && brush) {
      if (this.painting?.base !== base || this.painting.brush !== brush) {
        this.painting = new PaintingTexture(base, brush);
        this.large = null;
      }
    } else this.painting = null;
    this.screenW = screenW; this.screenH = screenH;
    this.target = target; this.frame.reset(); this.clip = null; this.largeUsed = false; this.frameNo += 1;
    if (this.full) { // start the atlas over; what is still drawn comes back as it is used
      this.full = false; this.pixels.fill(0); this.shelfX = this.shelfY = this.shelfH = 0;
      this.glyphs = new WeakMap(); this.images = new WeakMap(); this.byContent = new Map(); this.runs.clear(); this.dirty = true;
    }
  }
  get ops() { return this.frame.ops; }

  // A place in the atlas for w×h pixels, or null when it is full.
  place(w, h) {
    if (w > this.width) return null;
    if (this.shelfX + w > this.width) { this.shelfY += this.shelfH + GAP; this.shelfX = 0; this.shelfH = 0; }
    while (this.shelfY + h > this.height) {
      if (this.height * 2 > ATLAS_MAX_HEIGHT) { this.full = true; return null; }
      const next = new Uint8Array(this.width * this.height * 2 * 4);
      next.set(this.pixels); this.pixels = next; this.height *= 2;
    }
    const at = { u: this.shelfX, v: this.shelfY };
    this.shelfX += w + GAP; if (h > this.shelfH) this.shelfH = h;
    return at;
  }

  // Copy a w×h block of `from` (stride fromWidth, starting at sx, sy) into the atlas.
  store(from, fromWidth, sx, sy, w, h) {
    const at = this.place(w, h);
    if (!at) return null;
    for (let y = 0; y < h; y++) {
      const start = ((sy + y) * fromWidth + sx) * 4;
      this.pixels.set(from.subarray(start, start + w * 4), ((at.v + y) * this.width + at.u) * 4);
    }
    this.dirty = true;
    return at;
  }

  mask(box) { this.clip = box ? { x: box.x, y: box.y, w: box.width ?? box.w, h: box.height ?? box.h } : null; }
  ink(c) { const f = this.frame; f.r = c[0]; f.g = c[1]; f.b = c[2]; f.a = c[3] ?? 255; }

  clear(c, mask) {
    if (mask) { this.ink(c); this.frame.box(mask.x, mask.y, mask.width ?? mask.w, mask.height ?? mask.h, 1); }
    else this.frame.clear(c[0], c[1], c[2], 255);
  }

  box(x, y, w, h, c) {
    const k = this.clip;
    if (k) {
      const x2 = Math.min(x + w, k.x + k.w), y2 = Math.min(y + h, k.y + k.h);
      x = Math.max(x, k.x); y = Math.max(y, k.y); w = x2 - x; h = y2 - y;
    }
    if (w <= 0 || h <= 0) return;
    this.ink(c); this.frame.box(x, y, w, h, 1);
  }

  line(x0, y0, x1, y1, thickness, c) {
    const k = this.clip;
    if (k && (Math.max(x0, x1) < k.x || Math.min(x0, x1) >= k.x + k.w || Math.max(y0, y1) < k.y || Math.min(y0, y1) >= k.y + k.h)) return;
    if (thickness <= 1 && x0 === x1) return this.box(x0, Math.min(y0, y1), 1, Math.abs(y1 - y0) + 1, c); // exact pixels
    this.ink(c); this.frame.line(x0, y0, x1, y1, thickness);
  }

  // A quad of the atlas: w×h on screen at x, y from the uw×uh texels at u, v, cut to the mask.
  quad(x, y, w, h, u, v, uw, uh, large = false) {
    const k = this.clip;
    if (k) {
      const sx = uw / w, sy = uh / h;
      const x1 = Math.max(x, k.x), y1 = Math.max(y, k.y), x2 = Math.min(x + w, k.x + k.w), y2 = Math.min(y + h, k.y + k.h);
      if (x2 <= x1 || y2 <= y1) return;
      u += (x1 - x) * sx; v += (y1 - y) * sy; uw = (x2 - x1) * sx; uh = (y2 - y1) * sy;
      x = x1; y = y1; w = x2 - x1; h = y2 - y1;
    }
    if (large) this.frame.big(x, y, w, h, u, v, uw, uh); else this.frame.image(x, y, w, h, u, v, uw, uh);
  }

  glyph(drawing, x, y, scale, thickness, c) {
    let sizes = this.glyphs.get(drawing);
    if (!sizes) this.glyphs.set(drawing, (sizes = new Map()));
    const key = scale + ":" + thickness;
    let cell = sizes.get(key);
    if (cell === undefined) {
      const img = this.rasterize(drawing, scale, thickness);
      let minX = img.width, minY = img.height, maxX = -1, maxY = -1;
      for (let py = 0, i = 3; py < img.height; py++) for (let px = 0; px < img.width; px++, i += 4) if (img.pixels[i]) {
        if (px < minX) minX = px; if (px > maxX) maxX = px; if (py < minY) minY = py; if (py > maxY) maxY = py;
      }
      cell = null;
      if (maxX >= 0) {
        const w = maxX - minX + 1, h = maxY - minY + 1, at = this.store(img.pixels, img.width, minX, minY, w, h);
        if (at) cell = { u: at.u, v: at.v, w, h, dx: minX - img.originX, dy: minY - img.originY };
      }
      sizes.set(key, cell);
    }
    if (!cell) return;
    this.ink(c);
    this.quad(x + cell.dx, y + cell.dy, cell.w, cell.h, cell.u, cell.v, cell.w, cell.h);
  }

  // In a painting, both large layers are in BIG. If nothing else used the
  // atlas, keep a single label texture. Animated ink must not allocate an
  // atlas cell for every color the label passes through.
  label(image, x, y) {
    if (!this.painting || this.shelfX || this.shelfY) return this.image(image, x, y, 1);
    const { width, height, pixels } = image;
    const key = width + "x" + height + ":" + contentHash(pixels);
    if (key !== this.labelKey || this.painting.indexed || this.painting.brush.dirty?.indexed) {
      this.labelKey = key;
      this.labelAtlas = { width, height, pixels: new Uint8Array(pixels) };
    }
    this.ink([255, 255, 255, 255]);
    this.quad(x, y, width, height, 0, 0, width, height, false);
  }

  // True when the paste was recorded; false sends it to the pixel buffer.
  image(from, x, y, scale) {
    const px = from?.pixels, fw = from?.width, fh = from?.height;
    if (!px || !(fw > 0) || !(fh > 0) || px.length !== fw * fh * 4) return false;
    const large = fw > MAX_IMAGE || fh > MAX_IMAGE;
    const layer = this.painting && (from === this.painting.base || from === this.painting.brush);
    if (large && !layer && (this.painting || (this.largeUsed && this.large?.pixels !== px))) return false;
    let w = fw, h = fh;
    if (typeof scale === "number") { if (!(scale > 0)) return false; w = Math.round(fw * scale); h = Math.round(fh * scale); }
    else if (scale && typeof scale === "object") {
      if (scale.angle || scale.crop || scale.anchor) return false;
      if (scale.width !== undefined && scale.height !== undefined) { w = scale.width; h = scale.height; }
      else if (typeof scale.scale === "number" && scale.scale > 0) { w = Math.round(fw * scale.scale); h = Math.round(fh * scale.scale); }
      else if (scale.scale !== undefined) return false;
    }
    if (!(w > 0) || !(h > 0)) return false;
    const f = this.frame; f.r = f.g = f.b = 255; f.a = 255;
    if (layer) {
      this.quad(x, y, w, h, 0, from === this.painting.brush ? fh : 0, fw, fh, true);
      return true;
    }
    if (large) {
      if (this.large?.pixels !== px) { this.large = { pixels: px, width: fw, height: fh }; this.largeDirty = true; }
      this.largeUsed = true;
      this.quad(x, y, w, h, 0, 0, fw, fh, true);
      return true;
    }
    let cell = this.images.get(px);
    if (cell === undefined) {
      // An image made anew each frame with the same pixels (the corner label)
      // is one cell: found by what it holds, not by which array holds it.
      const key = fw + "x" + fh + ":" + contentHash(px);
      cell = this.byContent.get(key);
      if (cell === undefined) { cell = this.store(px, fw, 0, 0, fw, fh); this.byContent.set(key, cell); }
      this.images.set(px, cell);
    }
    if (!cell) return false;
    this.quad(x, y, w, h, cell.u, cell.v, fw, fh);
    return true;
  }

  // Drawing that depends only on `key`, apart from where it is: recorded the
  // first time, then replayed moved to (x, y) without running `draw` again.
  // The mask is applied at replay, so a run half under it is still whole
  // here. A run is recorded afresh about once a second (a glyph that was
  // still loading shows up then), each run on its own frame.
  run(key, x, y, draw) {
    let run = this.runs.get(key);
    if (!run || run.until < this.frameNo) {
      const frame = this.frame, clip = this.clip, scratch = this.scratch;
      scratch.reset(); this.frame = scratch; this.clip = null;
      try { draw(); } finally { this.frame = frame; this.clip = clip; }
      if (this.runs.size > 6000) this.runs.clear();
      run = { ops: scratch.take(), x, y, until: this.frameNo + 100 + ((Math.random() * 80) | 0) };
      // The rasterizer leaves out what is off the screen: a run that is
      // empty, starts above or left of the screen, or reaches its bottom or
      // right edge is not kept, and is recorded again until it is whole.
      if (x >= 0 && y >= 0 && this.whole(run.ops)) this.runs.set(key, run); else this.runs.delete(key);
    }
    this.replay(run.ops, x - run.x, y - run.y);
  }

  whole(o) {
    const W = this.screenW, H = this.screenH, M = 20, n = o.length;
    if (!n || !W) return false;
    for (let i = 0; i < n;) {
      const op = o[i];
      let x, y, r, b;
      if (op === OP.BOX) { x = o[i + 1]; y = o[i + 2]; r = x + o[i + 3]; b = y + o[i + 4]; i += 10; }
      else if (op === OP.IMAGE || op === OP.BIG) { x = o[i + 1]; y = o[i + 2]; r = x + o[i + 3]; b = y + o[i + 4]; i += 13; }
      else if (op === OP.LINE) { x = Math.min(o[i + 1], o[i + 3]); y = Math.min(o[i + 2], o[i + 4]); r = Math.max(o[i + 1], o[i + 3]); b = Math.max(o[i + 2], o[i + 4]); i += 10; }
      else if (op === OP.CLEAR) { i += 5; continue; }
      else return false;
      if (x < 0 || y < 0 || r > W - M || b > H - M) return false;
    }
    return true;
  }

  replay(o, dx, dy) {
    const c = this.tint, n = o.length;
    for (let i = 0; i < n;) {
      const op = o[i];
      if (op === OP.BOX) { c[0] = o[i + 6]; c[1] = o[i + 7]; c[2] = o[i + 8]; c[3] = o[i + 9]; this.box(o[i + 1] + dx, o[i + 2] + dy, o[i + 3], o[i + 4], c); i += 10; }
      else if (op === OP.IMAGE || op === OP.BIG) {
        const f = this.frame; f.r = o[i + 9]; f.g = o[i + 10]; f.b = o[i + 11]; f.a = o[i + 12];
        this.quad(o[i + 1] + dx, o[i + 2] + dy, o[i + 3], o[i + 4], o[i + 5], o[i + 6], o[i + 7], o[i + 8], op === OP.BIG); i += 13;
      }
      else if (op === OP.LINE) { c[0] = o[i + 6]; c[1] = o[i + 7]; c[2] = o[i + 8]; c[3] = o[i + 9]; this.line(o[i + 1] + dx, o[i + 2] + dy, o[i + 3] + dx, o[i + 4] + dy, o[i + 5], c); i += 10; }
      else if (op === OP.CLEAR) i += 5;
      else break; // nothing else is recorded here
    }
  }

  // The frame's commands, and the atlas when it changed since the last take.
  take() {
    let atlas = this.labelAtlas ?? null;
    this.labelAtlas = null;
    if (this.dirty) {
      this.dirty = false;
      this.labelKey = null;
      atlas = { pixels: this.pixels.slice(), width: this.width, height: this.height };
    }
    let big = this.painting?.take(!this.shelfX && !this.shelfY && (atlas?.height ?? 0) <= 2048) ?? null;
    if (big) big.painting = true;
    const palette = this.painting?.indexed?.palette;
    if (palette && (big || atlas)) {
      atlas = withPalette(atlas, palette);
      if (big) big.indexed = true;
    }
    if (this.largeDirty && this.large) { this.largeDirty = false; big = { pixels: new Uint8Array(this.large.pixels), width: this.large.width, height: this.large.height }; }
    return { buffer: this.frame.take(), atlas, big };
  }
}
