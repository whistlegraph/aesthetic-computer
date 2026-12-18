// Line, 25.09.30 (Rewritten 25.04.07)
// Freehand line brush with per-gesture alpha.
//
// Usage:
//   line purple          → freehand 1px purple lines
//   line:3 purple        → freehand 3px purple lines
//   line:3 blue 128      → freehand 3px blue at 50% alpha
//   line:5 erase         → remove alpha along the stroke

import { nopaint_generateColoredLabel } from "../systems/nopaint.mjs";
import { isFadeColor } from "../lib/num.mjs";

let colorParams, colorWords, opaqueParams, strokeAlpha, thickness, randomColor, erasing;
let fadeAt, fadePath, savedHud, dirty, tip, thin, bounds, strokeLabel;
let colorIndex = -1; // -1 = user-specified or random, 0+ = palette index.
const points = [];
const segmentColors = [];

const palette = [
  { name: "red",     rgb: [255, 0, 0] },
  { name: "orange",  rgb: [255, 165, 0] },
  { name: "yellow",  rgb: [255, 255, 0] },
  { name: "green",   rgb: [0, 128, 0] },
  { name: "cyan",    rgb: [0, 255, 255] },
  { name: "blue",    rgb: [0, 0, 255] },
  { name: "purple",  rgb: [128, 0, 128] },
  { name: "white",   rgb: [255, 255, 255] },
  { name: "gray",    rgb: [128, 128, 128] },
  { name: "black",   rgb: [0, 0, 0] },
];

const system = "nopaint";

function boot({ params, num, colon, hud, abstract, gpuFrame, dark, theme, system: { nopaint } }) {
  if (gpuFrame) {
    gpuFrame.paints = true;
    gpuFrame.probe();
  }
  // Keep the color words separate from alpha so shortcuts can round-trip
  // grayscale, named and multi-channel inputs through the prompt.
  const words = params.flatMap(word => word.split(",")).filter(Boolean);
  randomColor = !words.length || words[0] === "random";
  const parsed = words.length === params.length
    ? nopaint.color ?? num.parseColor(words.slice())
    : num.parseColor(words.slice());
  const isFade = isFadeColor(parsed);
  const alpha = isFade ? parsed.alpha
    : parsed.length === 2 || parsed.length === 4 ? parsed.at(-1) : 255;
  strokeAlpha = Math.max(0, Math.min(255, Number(alpha ?? 255))) / 255;
  colorWords = words.slice(0, words.length >= 3 ? 3 : 1);
  colorParams = randomColor ? [] : parsed;
  fadeAt = isFade ? abstract.fade(parsed.fadeString) : null;
  erasing = parsed[0] === -1 && parsed[1] === -1 && parsed[2] === -1;
  // Preview an erasure over the same matte used by No Paint. The buffer's
  // alpha is the mask, so crossing a stroke never erases it twice.
  if (erasing) opaqueParams = Array(3).fill(theme[dark ? "dark" : "light"].wipeBG);
  else if (isFade) opaqueParams = fadeAt?.(0, 0, 0) ?? [0, 0, 0];
  else if (parsed.length === 1 || parsed.length === 2) opaqueParams = [parsed[0]];
  else opaqueParams = parsed.slice(0, 3);

  savedHud = hud;
  colorIndex = -1;
  thickness = Math.max(1, Math.min(parseInt(colon[0]) || 1, 50));
  clearStroke();
  updateLabel();
}

// 🔔 Pleasant sine-wave chirp with value-based pitch and brightness.
// Maps a normalized value [0..1] to a musical pitch within a pentatonic scale
// so sequential tweaks feel tonal rather than atonal.
function chirp(sound, normalizedValue, { bright = 1 } = {}) {
  if (!sound?.synth) return;
  // Major pentatonic scale (C D E G A), two octaves.
  const scale = [0, 2, 4, 7, 9, 12, 14, 16, 19, 21, 24];
  const idx = Math.max(0, Math.min(scale.length - 1, Math.round(normalizedValue * (scale.length - 1))));
  const semitone = scale[idx];
  // Base ~C4 (261.63) then scale up with value.
  const tone = 261.63 * Math.pow(2, semitone / 12);
  sound.synth({
    type: "sine",
    tone,
    beats: 0.12,
    attack: 0.008,
    decay: 0.92,
    volume: 0.09 * bright,
  });
}

function act({ event: e, net, needsPaint, sound, num, system: { nopaint } }) {
  if (e.is("touch") && e.button === 1) {
    nopaint.cancelStroke();
    nopaint.gestureRecord.length = 0;
    clearStroke();
    colorIndex = (colorIndex + 1) % palette.length;
    const entry = palette[colorIndex];
    colorParams = opaqueParams = entry.rgb;
    colorWords = [entry.name];
    randomColor = erasing = false;
    fadeAt = null;
    strokeAlpha = 1;
    chirp(sound, colorIndex / (palette.length - 1), { bright: 1.1 });
  } else if (e.is("scroll")) {
    const next = Math.max(1, Math.min(thickness - Math.sign(e.y), 50));
    if (next === thickness) return;
    thickness = next;
    chirp(sound, (thickness - 1) / 49);
  } else if (e.is("keyboard:down:[") || e.is("keyboard:down:]")) {
    const step = e.is("keyboard:down:]") ? 1 : -1;
    strokeAlpha = Math.max(0, Math.min(10, Math.round(strokeAlpha * 10) + step)) / 10;
    chirp(sound, strokeAlpha, { bright: 0.5 + strokeAlpha * 0.7 });
  } else {
    // Capture each input, even when a whole gesture lands before one paint.
    if (nopaint.is("painting") && (e.is("touch:1") || e.is("draw:1"))) {
      if (e.is("touch:1")) clearStroke();
      appendPoint(nopaint.brush, num);
    }
    return;
  }

  tip = thin = fadePath = null;
  dirty = points.length > 0;
  updateLabel(net);
  needsPaint();
}

function updateLabel(net) {
  const modifiers = thickness > 1 ? `:${thickness}` : "";
  const params = colorWords.slice();
  const alpha = Math.round(strokeAlpha * 255);
  if (strokeAlpha < 1) {
    if (!params.length) params.push("random");
    params.push(String(alpha));
  }
  const color = isFadeColor(colorParams) ? { ...colorParams, alpha }
    : randomColor ? [] : [...opaqueParams, alpha];
  nopaint_generateColoredLabel("line", color, params, modifiers, { hud: savedHud });
  strokeLabel = [`line${modifiers}`, ...params].join("~");
  net?.rewrite("/" + strokeLabel);
}

function clearStroke() {
  points.length = segmentColors.length = 0;
  tip = thin = bounds = fadePath = null;
  dirty = false;
}

function appendPoint(point, num) {
  if (!point) return;
  const last = points.at(-1);
  if (last && last.x === point.x && last.y === point.y) return;
  points.push({ x: point.x, y: point.y });
  if (!bounds) bounds = { x: Infinity, y: Infinity, right: -Infinity, bottom: -Infinity };
  bounds.x = Math.min(bounds.x, point.x);
  bounds.y = Math.min(bounds.y, point.y);
  bounds.right = Math.max(bounds.right, point.x);
  bounds.bottom = Math.max(bounds.bottom, point.y);
  if (randomColor && segmentColors.length < Math.max(1, points.length - 1)) {
    segmentColors.push(num.randIntArr(255, 3));
  }
  dirty = true;
}

// No Paint calls brush before presenting the preview and once more on lift.
// Only redraw when input changes. A crossing within a gesture gets alpha once.
function brush(api) {
  const { page, ink, setBufferAlpha, num, lift, system: { nopaint } } = api;
  if (lift) appendPoint(nopaint.finalEndPoint, num);
  if (!dirty) return;
  dirty = false;
  if (!fadeAt && (thickness > 1 || randomColor)) return extendStroke(api, nopaint.buffer);
  if (!fadeAt && opaqueParams.every(Number.isFinite)) return extendThinStroke(api, nopaint.buffer);
  const region = clippedBounds(nopaint.buffer);
  markDirty(nopaint.buffer, region);
  if (fadeAt) return drawFade(api, nopaint.buffer, region);
  page(nopaint.buffer).wipe(255, 0);

  if (points.length === 1) {
    const { x, y } = points[0];
    ink(segmentColors[0] ?? opaqueParams).line(x, y, x, y, thickness);
  } else {
    ink(opaqueParams).pppline(points.slice());
  }
  if (strokeAlpha < 1) setBufferAlpha(nopaint.buffer, strokeAlpha, region);
}

function clippedBounds(buffer) {
  // Changing width during a stroke must also clear the old, wider outline.
  const pad = bounds.pad = Math.max(bounds.pad || 0, Math.ceil(thickness / 2) + 1);
  const x = Math.max(0, Math.floor(bounds.x) - pad), y = Math.max(0, Math.floor(bounds.y) - pad);
  return { x, y,
    width: Math.max(0, Math.min(buffer.width, Math.ceil(bounds.right) + pad + 1) - x),
    height: Math.max(0, Math.min(buffer.height, Math.ceil(bounds.bottom) + pad + 1) - y) };
}

// Stream the same one-pixel elbow filter as pppline. The next sample may
// remove only the previous pixel. Remember what was under it at crossings.
function extendThinStroke({ page, flatten, abstract }, buffer) {
  if (!thin) {
    page(buffer).wipe(255, 0);
    flatten();
    const [r, g = r, b = r] = opaqueParams;
    const rgba = new Uint8ClampedArray([r, g, b, Math.round(strokeAlpha * 255)]);
    thin = { count: 0, color: new Uint32Array(rgba.buffer)[0] };
    markDirty(buffer, clippedBounds(buffer));
  }
  const { width, height, pixels } = buffer;
  const view = new Uint32Array(pixels.buffer, pixels.byteOffset, width * height);
  const add = p => {
    const { prev, last, keep } = thin;
    const skip = !keep && prev && last &&
      (prev.x === last.x || prev.y === last.y) &&
      (p.x === last.x || p.y === last.y) &&
      prev.x !== p.x && prev.y !== p.y;
    if (skip && thin.at >= 0) view[thin.at] = thin.under;
    thin.keep = skip;
    thin.prev = last;
    thin.last = p;
    thin.at = p.x < 0 || p.y < 0 || p.x >= width || p.y >= height ? -1 : p.y * width + p.x;
    if (thin.at >= 0) {
      thin.under = view[thin.at];
      view[thin.at] = thin.color;
    }
  };
  for (; thin.count < points.length; thin.count++) {
    const b = points[thin.count], a = points[thin.count - 1] ?? b;
    const samples = abstract.bresenham(a.x, a.y, b.x, b.y);
    for (let i = thin.count === 0 ? 0 : 1; i < samples.length; i++) add(samples[i]);
    const x = Math.max(0, Math.floor(Math.min(a.x, b.x)));
    const y = Math.max(0, Math.floor(Math.min(a.y, b.y)));
    markDirty(buffer, { x, y,
      width: Math.max(0, Math.min(width, Math.floor(Math.max(a.x, b.x)) + 1) - x),
      height: Math.max(0, Math.min(height, Math.floor(Math.max(a.y, b.y)) + 1) - y) });
  }
}

function segmentBounds({ width, height }, a, b) {
  const pad = Math.ceil(thickness / 2);
  const x = Math.max(0, Math.floor(Math.min(a.x, b.x)) - pad);
  const y = Math.max(0, Math.floor(Math.min(a.y, b.y)) - pad);
  return { x, y,
    width: Math.max(0, Math.min(width, Math.ceil(Math.max(a.x, b.x)) + pad + 1) - x),
    height: Math.max(0, Math.min(height, Math.ceil(Math.max(a.y, b.y)) + pad + 1) - y) };
}

// Smoothing depends on one future point. Restore only the last segment
// before extending it so a turn can't erase an earlier crossing.
function saveTip(view, stride, region) {
  const { x, y, width, height } = region;
  const pixels = new Uint32Array(width * height);
  for (let row = 0; row < height && width; row++) {
    const at = (y + row) * stride + x;
    pixels.set(view.subarray(at, at + width), row * width);
  }
  return { region, pixels };
}

function restoreTip(view, stride, { region, pixels }) {
  const { x, y, width, height } = region;
  for (let row = 0; row < height && width; row++) {
    view.set(pixels.subarray(row * width, (row + 1) * width), (y + row) * stride + x);
  }
}

function extendStroke({ ink, page, flatten, setBufferAlpha, lift }, buffer) {
  const target = page(buffer);
  const start = tip?.index ?? 0;
  const view = new Uint32Array(buffer.pixels.buffer, buffer.pixels.byteOffset, buffer.width * buffer.height);
  if (tip) {
    markDirty(buffer, tip.region);
    restoreTip(view, buffer.width, tip);
  } else {
    target.wipe(255, 0);
    markDirty(buffer, clippedBounds(buffer));
  }

  const offset = Math.max(0, start - 1);
  const path = thickness === 1 ? points.slice(offset) : smoothStroke(points.slice(offset));
  const last = Math.max(0, points.length - 2);
  for (let i = start; i <= last; i++) {
    const a = path[i - offset], b = path[i - offset + 1] ?? a;
    const region = segmentBounds(buffer, a, b);
    markDirty(buffer, region);
    if (i === last && !lift) {
      flatten();
      tip = { ...saveTip(view, buffer.width, region), index: i };
    }
    ink(segmentColors[i] ?? opaqueParams).line(a.x, a.y, b.x, b.y, thickness);
    if (strokeAlpha < 1) setBufferAlpha(buffer, strokeAlpha, region);
  }
}

function markDirty(buffer, region) {
  const prior = buffer.dirty;
  if (prior === "all" || !region.width || !region.height) return;
  if (!prior) {
    buffer.dirty = region;
    return;
  }
  const x = Math.min(prior.x, region.x), y = Math.min(prior.y, region.y);
  buffer.dirty = { x, y, both: prior.both,
    width: Math.max(prior.x + prior.width, region.x + region.width) - x,
    height: Math.max(prior.y + prior.height, region.y + region.height) - y };
}

// A looping stroke can cover its own pixels many times. Drop hidden
// stamps occasionally, before the next tip is saved, and upload the new IDs.
function compactStamps(path, stride, region) {
  if (path.distances.length < (path.limit ?? 8192)) return;
  const remap = new Uint32Array(path.distances.length);
  const live = [0];
  for (let y = region.y; y < region.y + region.height; y++) {
    const start = y * stride + region.x;
    for (let p = start; p < start + region.width; p++) {
      const old = path.ids[p];
      if (!old) continue;
      if (!remap[old]) remap[old] = live.push(path.distances[old]) - 1;
      path.ids[p] = remap[old];
    }
  }
  path.distances = live;
  path.limit = Math.max(8192, live.length * 2);
  markDirty(path, region);
}

// A gradient stretches with the path. Cache the stamp that won each pixel,
// then recolor visible stamps by distance. Only the last segment is provisional.
function drawFade({ page, flatten, abstract, lift }, buffer, region) {
  page(buffer);
  flatten();
  const { width, height, pixels } = buffer;
  const view = new Uint32Array(pixels.buffer, pixels.byteOffset, width * height);
  const spans = abstract.roundBrush(thickness);
  fadePath ??= { ids: new Uint32Array(width * height), distances: [0],
    colors: new Uint32Array(256), next: 1, length: 0 };
  const { ids } = fadePath;
  const offset = Math.max(0, fadePath.next - 2);
  const stroke = thickness > 1 ? smoothStroke(points.slice(offset)) : points;
  const point = i => stroke[thickness > 1 ? i - offset : i];
  if (tip) {
    restoreTip(ids, width, tip);
    markDirty(fadePath, tip.region);
  }
  compactStamps(fadePath, width, region);
  const { distances } = fadePath;
  function stamp(x, y, distance) {
    const id = distances.push(distance) - 1;
    for (const [dy, left, right] of spans) {
      if (y + dy < 0 || y + dy >= height) continue;
      const start = Math.max(0, x + left), end = Math.min(width, x + right + 1);
      if (end <= start) continue;
      const row = (y + dy) * width;
      ids.fill(id, row + start, row + end);
    }
  }

  const last = Math.max(1, points.length - 1);
  let total, committed;
  for (let i = fadePath.next; i <= last; i++) {
    const a = point(i - 1), b = point(i) ?? a;
    const patch = segmentBounds(buffer, a, b);
    markDirty(fadePath, patch);
    if (i === last) {
      committed = distances.length;
      if (!lift) tip = saveTip(ids, width, patch);
    }
    const start = fadePath.length;
    total = start + Math.hypot(b.x - a.x, b.y - a.y);
    const length = total - start;
    const steps = Math.max(1, Math.ceil(length));
    if (!length) stamp(Math.round(a.x), Math.round(a.y), start);
    else for (let j = i === 1 ? 0 : 1; j <= steps; j++) {
      const t = j / steps;
      stamp(Math.round(a.x + (b.x - a.x) * t), Math.round(a.y + (b.y - a.y) * t), start + t * length);
    }
    if (i !== last) fadePath.length = total;
  }
  fadePath.next = last;
  if (fadePath.colors.length < distances.length) fadePath.colors = new Uint32Array(distances.length * 2);
  const colors = fadePath.colors;
  colors.fill(0, 0, distances.length);
  const rgba = new Uint8ClampedArray(4), packed = new Uint32Array(rgba.buffer);
  const alpha = Math.round(strokeAlpha * 255);
  for (let y = region.y; y < region.y + region.height; y++) {
    const start = y * width + region.x;
    for (let p = start; p < start + region.width; p++) {
      const id = ids[p];
      if (id && !colors[id]) {
        rgba.set(fadeAt(distances[id] / (total || 1)));
        rgba[3] = alpha;
        colors[id] = packed[0];
      }
      view[p] = colors[id];
    }
  }
  // Keep the raster for exports, fallback and lift. Larger previews can
  // update just the changed stamp IDs and the palette of colors.
  if (!lift && buffer.dirty && buffer.dirty !== "all" && !buffer.dirty.both &&
      region.width * region.height > Math.max(16384, distances.length * 2)) {
    fadePath.palette = colors.subarray(0, distances.length);
    buffer.dirty.indexed = fadePath;
  }
  distances.length = committed;
}

function bake({ paste, flatten, system: { nopaint, painting } }) {
  let dirty;
  if (points.length) {
    const { buffer } = nopaint;
    const region = clippedBounds(buffer);
    if (erasing) {
      flatten();
      const { x, y, width, height } = region;
      const { pixels } = painting;
      for (let row = y; row < y + height; row++) {
        let i = (row * buffer.width + x) * 4 + 3;
        for (let end = i + width * 4; i < end; i += 4) {
          const mask = buffer.pixels[i];
          if (!mask) continue;
          pixels[i] = Math.round(pixels[i] * (255 - mask) / 255);
          if (!pixels[i]) pixels[i - 3] = pixels[i - 2] = pixels[i - 1] = 0;
        }
      }
    } else paste(buffer);
    // A lift changes both layers in the same rectangle. Include a previous
    // tap if several gestures arrived before a single display frame.
    markDirty(buffer, region);
    if (buffer.dirty && buffer.dirty !== "all") dirty = { ...buffer.dirty, both: true };
  }
  clearStroke();
  return { label: strokeLabel, dirty };
}

function paint({ ink, pen, system: { nopaint } }) {
  if (nopaint.is("painting") || nopaint.is("panning") || !pen) return;
  const size = thickness * nopaint.zoomLevel;
  if (size <= 2) return;
  const alpha = Math.round(strokeAlpha * 100);
  const rgb = randomColor ? [255, 255, 255] : opaqueParams.slice(0, 3);
  ink(...rgb, alpha).line(pen.x, pen.y, pen.x, pen.y, size);
  return true;
}

// Machine-readable No Paint proposal contract. This lives beside the real
// brush so the surfer does not maintain a second imitation of Line.
const nopaintProposal = Object.freeze({
  version: 1,
  slug: "line",
  label: "Line",
  compatible: true,
  parameters: Object.freeze({
    color: Object.freeze({ type: "rgba", alpha: [24, 192] }),
    thickness: Object.freeze({ type: "integer", min: 1, max: 50 }),
    points: Object.freeze({ type: "path", min: 4, max: 18 }),
    durationFrames: Object.freeze({ type: "integer", min: 24, max: 120 }),
  }),
  generate({ random, width, height, base }) {
    const pointCount = 4 + Math.floor(random() * 15);
    const start = { x: base.x, y: base.y };
    const end = {
      x: Math.min(width - 1, base.x + base.w),
      y: Math.min(height - 1, base.y + base.h),
    };
    const points = Array.from({ length: pointCount }, (_, index) => {
      const t = pointCount === 1 ? 0 : index / (pointCount - 1);
      const sway = Math.sin(t * Math.PI * (1 + Math.floor(random() * 4))) * base.drift;
      return Object.freeze({
        x: Math.max(0, Math.min(width - 1,
          Math.round(start.x + (end.x - start.x) * t + sway))),
        y: Math.max(0, Math.min(height - 1,
          Math.round(start.y + (end.y - start.y) * t - sway * 0.65))),
      });
    });
    const shortSide = Math.min(width, height);
    const maxThickness = Math.max(1, Math.min(50, Math.floor(shortSide * 0.12)));
    const thickness = 1 + Math.floor(random() * maxThickness);
    // Keep the whole stroke visible, including rounded caps and a little
    // breathing room. Scale the path inward so it keeps its shape at edges.
    const inset = Math.min(Math.floor((shortSide - 1) / 2),
      Math.ceil(thickness / 2) + Math.max(2, Math.round(shortSide * 0.04)));
    const insetPoints = points.map(({ x, y }) => Object.freeze({
      x: Math.round(inset + x / Math.max(1, width - 1) * (width - 1 - inset * 2)),
      y: Math.round(inset + y / Math.max(1, height - 1) * (height - 1 - inset * 2)),
    }));
    const alpha = 24 + Math.floor(random() * 169);
    const color = Object.freeze([base.color[0], base.color[1], base.color[2], alpha]);
    const durationFrames = 24 + Math.floor(random() * 97);
    return Object.freeze({
      ...base,
      color,
      thickness,
      points: Object.freeze(insetPoints),
      brush: Object.freeze({
        slug: "line",
        params: Object.freeze(color.map(String)),
        colon: Object.freeze([String(thickness)]),
        parameters: Object.freeze({ thickness, alpha, pointCount, durationFrames }),
      }),
    });
  },
  render({ ink }, score, frame) {
    const duration = score.brush.parameters.durationFrames;
    const visible = Math.max(2, Math.ceil(score.points.length * Math.min(1, frame / duration)));
    for (let index = 1; index < visible; index += 1) {
      const from = score.points[index - 1];
      const to = score.points[index];
      ink(score.color).line(from.x, from.y, to.x, to.y, score.thickness);
    }
  },
});

function meta() {
  return {
    title: "Line",
    desc: "Freehand line brush with per-gesture alpha.",
    controls: "drag to draw a continuous freehand line; release to bake the stroke",
    keys: "[ / ] decrease/increase opacity; scroll to change thickness; middle-click cycles palette colors",
    params: "color (e.g. red, erase, fade:red-blue, or r,g,b[,a]); :n for thickness (e.g. line:3)",
    example: "line:3 blue 128",
  };
}

export { boot, act, brush, paint, bake, meta, nopaintProposal, system };

// ── Helpers ──

function smoothStroke(raw) {
  if (raw.length < 3) return raw;
  const out = [raw[0]];
  for (let i = 1; i < raw.length - 1; i++) {
    const p = raw[i - 1], c = raw[i], n = raw[i + 1];
    const s = 0.25;
    out.push({ x: c.x * (1 - s) + (p.x + n.x) * s / 2, y: c.y * (1 - s) + (p.y + n.y) * s / 2 });
  }
  out.push(raw[raw.length - 1]);
  return out;
}
