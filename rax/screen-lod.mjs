// 🖥️ How much a standing screen is worth from where the eye is: its pixel
// grid (level of detail) and how often its program steps (computational
// level of detail). A screen across the room is a coarse grid stepping a
// few times a second; walked up to, it sharpens and runs at full rate; out
// of sight it holds its last frame and computes nothing.
//
// The tiers are for a screen SCREEN_SPAN metres wide. `within` is metres
// from the eye to the screen's middle.
// Only simplify small remote figures after frame quality has stepped down.
// Hysteresis keeps a walking figure from flickering at the threshold.
export function coarseLimbs(distance, level, previous = false) {
  if (level < 2) return false;
  const threshold = level >= 4 ? 6 : level === 3 ? 9 : 14;
  return distance > threshold - (previous ? 1 : 0);
}

// Preserve the caps and every joint, using alternate vertices on each ring.
export function limbRows(start, rings, sides, coarse) {
  const step = coarse ? 2 : 1;
  const rows = [[start]];
  for (let r = 0; r < rings; r++)
    rows.push(Array.from({ length: sides / step }, (_, j) => start + 1 + r * sides + j * step));
  rows.push([start + 1 + rings * sides]);
  return rows;
}

export const MAX_FOCUS_ZOOM = 2.5;
export const OBJECT_PROXY_DISTANCE = 64;
// Measure the active client's presentation clock separately from the room's
// fixed tick. One slow frame cannot resize the targets, and a cheap renderer
// on a refresh-capped display keeps its detail.
export class FrameQuality {
  level = 0;
  last = null;
  elapsed = 0;
  frames = 0;
  missed = 0;
  busy = 0;
  recovery = 0;
  severe = 0;

  sample(now, active, workMs, gpuMs, pending = 0) {
    const gap = now - (this.last ?? now);
    this.last = active ? now : null;
    if (!active || gap <= 0 || gap > 250) {
      this.elapsed = this.frames = this.missed = this.busy = this.recovery = this.severe = 0;
      return;
    }
    this.elapsed += gap;
    this.frames++;
    if (gap > 19) this.missed++;
    // One completion marker is issued every six submissions. Two still
    // outstanding means an entire sample period has passed without a
    // completion. Timely callbacks during that backlog aren't headroom
    // for more detail. Only count the backlog as work on missed frames.
    if (pending >= 2) this.recovery = 0;
    if (workMs >= 9 || gpuMs >= 13 || (pending >= 2 && gap > 19)) this.busy++;
    if (this.elapsed < 1100) return;
    // Only halve the world resolution after two busy windows below 25 fps
    // at the old floor. A stable 30 Hz display keeps its existing detail.
    this.severe = this.level === 3 && this.elapsed > 40 * this.frames &&
      this.busy >= this.frames * .5 ? this.severe + 1 : 0;
    if (this.missed >= this.frames * .22 && this.busy >= this.frames * .2) {
      if (this.level < 3 || this.severe >= 2) this.level++;
      this.recovery = 0;
    } else if (this.missed < this.frames * .06 && this.busy < this.frames * .25) {
      if (++this.recovery >= 8) {
        this.level = Math.max(0, this.level - 1);
        this.recovery = 0;
      }
    } else this.recovery = 0;
    this.elapsed = this.frames = this.missed = this.busy = 0;
  }
}

export const WORLD_SCALES = [1, .85, .72, .6, .5];

// Both GPU renderers draw a wide image and a crop. Focusing a screen
// moves the crop to its glass and samples it through the visible screen
// mask. Supersample that crop up to 2× per axis, even on a coarse HUD.
// Keep extra pixels within the 2560 × 1600 budget and preserve existing AA.
export function lensScales(lens, {width, height}, mapped = false) {
  const aa = Math.max(1, Math.min(3, Math.round(lens.aa || 1)));
  const over = Math.max(1, Math.min(2, lens.over || 1)) * aa;
  const fovea = lens.fovea > 0 && lens.fovea < 1 ? lens.fovea : 0;
  const grid = (lens.baseWidth || width) / width;
  const wide = over * (lens.worldScale || 1);
  if (!fovea) return {aa, fovea, sizes:[wide * grid, 1 / Math.max(width, height)]};
  let detail = wide * (mapped || lens.smooth ? grid : 1) * fovea;
  const core = !!lens.core && !lens.readingDisplay && !lens.bokeh && !lens.daylight && !lens.blueprint;
  if (lens.readingDisplay) {
    const crop = over * fovea;
    // A docked stone can fill almost the entire iPhone view. Shed the
    // extra samples with the world, keeping at least one per output pixel.
    const scale = lens.iphoneDisplay && aa === 1 ? lens.worldScale || 1 : 1;
    detail = Math.max(crop, Math.min(2 * crop * scale, 2560 / width, 1600 / height));
  } else if (core && aa === 1) {
    // The crop is in the *wide* picture. Buy actual output samples in
    // the middle, independent of HUD density. Scale back before dropping
    // the wide image another tier. A zoom or explicit AA may already win.
    const density = [1.8, 1.35, 1][lens.qualityLevel || 0] || 0;
    detail = Math.max(detail, Math.min(density * over * fovea, 2048 / width, 1280 / height));
  }
  // At 60% and 50%, keep the same render targets and concentrate the
  // middle samples around the aim point. Preserve custom and reading crops.
  const playCrop = core && aa === 1 && fovea === .36;
  const crop = playCrop && lens.qualityLevel === 3 ? .24
    : playCrop && lens.qualityLevel === 4 ? .20 : fovea;
  return {aa, fovea:crop, core, sizes:[wide * .5 * grid, detail]};
}

// Distance is already corrected for zoom. Keep close objects at full detail.
export function objectProxyScale(distance, level) {
  const end = level === 4 ? 36 : OBJECT_PROXY_DISTANCE;
  return Math.max(0, Math.min(1, (distance - (end - 16)) / 16));
}

export const SCREEN_SPAN = 4;
export const SCREEN_TIERS = [
  { within: 1.5, cols: 256, hz: 20 },
  { within: 4, cols: 192, hz: 20 },
  { within: 10, cols: 128, hz: 20 },
  { within: 22, cols: 64, hz: 12 },
  { within: 45, cols: 32, hz: 6 },
  { within: Infinity, cols: 16, hz: 2 },
];
export const screenRows = (cols) => Math.round((cols * 9) / 16);
// A tier is held until the eye is SLACK past its far edge, so a screen
// does not flicker between two grids at a boundary.
const SLACK = 1.2;
// The grid and the step rate for a screen `distance` metres off. `cols` is
// the grid it has now (0 for none); `seen` is false when it is out of view.
export function screenDetail(distance, { cols = 0, seen = true, level = 0 } = {}) {
  if (level === 4 && distance > 4) distance += distance - 4;
  let i = SCREEN_TIERS.findIndex((t) => distance < t.within);
  if (i < 0) i = SCREEN_TIERS.length - 1; // (a distance that is no number, as when an eye or a wrist has no place yet this frame: the coarsest grid, never a thrown frame)
  const held = SCREEN_TIERS.findIndex((t) => t.cols === cols);
  // Coming away from a finer grid: keep it a little longer.
  if (held >= 0 && held < i && distance < SCREEN_TIERS[held].within * SLACK) i = held;
  // Unseen: no steps, and no finer grid than the one it has.
  if (!seen) return { cols: cols || SCREEN_TIERS.at(-1).cols, hz: 0 };
  return { cols: SCREEN_TIERS[i].cols, hz: SCREEN_TIERS[i].hz };
}
// Whether a screen at (x, z), facing `yaw` degrees, is in front of an eye
// looking along `look` (a unit vector on the ground plane): close screens
// always count, the rest must fall inside a wide cone.
export function screenSeen(eye, look, screen) {
  const dx = screen.x - eye.x, dz = screen.z - eye.z, d = Math.hypot(dx, dz);
  if (d < SCREEN_SPAN) return true;
  return (dx * look.x + dz * look.z) / d > 0.2;
}
// One grid's pixels carried into another, nearest cell to nearest cell, so
// a screen that sharpens starts from the picture it already showed.
export function carryPixels(from, fromCols, fromRows, to, toCols, toRows) {
  for (let j = 0; j < toRows; j++) {
    const sj = Math.min(fromRows - 1, Math.floor((j * fromRows) / toRows));
    for (let i = 0; i < toCols; i++) {
      const si = Math.min(fromCols - 1, Math.floor((i * fromCols) / toCols));
      const a = (sj * fromCols + si) * 4, b = (j * toCols + i) * 4;
      to[b] = from[a];
      to[b + 1] = from[a + 1];
      to[b + 2] = from[a + 2];
      to[b + 3] = from[a + 3];
    }
  }
  return to;
}
