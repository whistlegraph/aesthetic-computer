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
//
// Two ladders come out of it (2026-12-24, @jeffrey: "less late frames", and
// "the edges of foveation are way too chunky"). `level` is what the frame
// sheds on the main thread and the card both: coarse limbs, cheap light,
// fewer things. `picture` is how small the world's picture is drawn, and it
// is stepped only when a smaller picture can help: the card is behind, or
// the late frames were mostly not our own work. A main thread that ran long
// used to cost the picture its pixels as well, which bought nothing back.
const RECOVERY = 8, RECOVERY_MOST = 256, CARD_LATE = 50, CARD_STUCK = 120, DRAIN = 1500;
export const PICTURE_MOST = 5;
export class FrameQuality {
  level = 0;
  singleView = false;
  picture = 0; // 0: the wide picture at its finest (lensScales `sharp`); 1: at half the grid, as it always was; then WORLD_SCALES one by one
  last = null;
  elapsed = 0;
  frames = 0;
  missed = 0;
  busy = 0;
  recovery = 0;
  severe = 0;
  heavy = 0;
  backlog = 0;
  reports = 0;
  late = 0;
  stuck = 0;
  run = 0; // late reports one after the other
  rise = 0; // windows in a row with the card on time: the picture's own way back, whatever the main thread is doing
  wait = RECOVERY; // good windows before the picture is tried one step finer
  roseAt = -Infinity;
  fellAt = -Infinity;
  // A phone with a 120 Hz screen (`quick`, set by the view). Once some of its
  // pictures do come 8 ms apart it is `fast`, and then work that costs it
  // that rate is shed too, and detail is not given back while it would.
  // `picture` has no part in this: 120 a second is never bought with a
  // coarser picture.
  quick = false;
  fast = false;
  brief = 0;
  skipped = 0;
  long = 0;
  pace = 17; // the time between frames, eased: a marker goes out every six of them
  runAt = 0;
  stuckAt = 0;

  clear() { this.brief = this.skipped = this.long = this.elapsed = this.frames = this.missed = this.busy = this.heavy = this.backlog = this.reports = this.late = 0; }
  // The picture one step smaller. A step finer that did not last half a
  // minute is waited for twice as long the next time: a scene the card
  // cannot carry is not tried again every nine seconds.
  fall(now) {
    if (this.picture >= PICTURE_MOST) return;
    this.picture++;
    if (now - this.roseAt < 30000) this.wait = Math.min(RECOVERY_MOST, this.wait * 2);
    this.fellAt = now;
  }

  sample(now, active, workMs, gpuMs, pending = 0) {
    const gap = now - (this.last ?? now);
    this.last = active ? now : null;
    if (!active || gap <= 0 || gap > 250) {
      this.clear();
      this.recovery = this.severe = this.stuck = this.run = this.rise = 0;
      return;
    }
    this.pace += (Math.min(gap, 17) - this.pace) * .05;
    this.elapsed += gap;
    this.frames++;
    if (gap < 11) this.brief++;
    if (gap > 12) this.skipped++;
    if (workMs >= 7) this.long++;
    if (gap > 19) {
      this.missed++;
      if (workMs >= 9) this.heavy++;
    }
    // One completion marker is issued every six submissions. Two still
    // outstanding means an entire sample period has passed without a
    // completion. Timely callbacks during that backlog aren't headroom
    // for more detail. Only count the backlog as work on missed frames.
    // (Two markers are a fifth of a second at 60 and a tenth at 120, where
    // any hiccup leaves two out: every one began the wait for a finer
    // picture again, and an iPhone that kept up stayed at 60% for good. So
    // all of these are counted in time: more markers on a faster screen.)
    const queued = pending >= Math.max(2, Math.round(2 * 16.7 / this.pace));
    if (queued) { this.recovery = this.rise = 0; this.backlog++; }
    if (gpuMs > 0) {
      // The card's report is heard on the main thread, so a main thread
      // that runs long hears it late: a report counts against the card
      // only when it is frames behind this frame's own gap. (Blueberry
      // under load drew a frame in 22 ms, heard its reports at 40 to 60,
      // and lost its picture for a card that sat idle.)
      // After a step down the card is still finishing what was queued at
      // the larger size: for a second and a half its reports say nothing
      // of the new one. (Counted, they took a second step for nothing:
      // neo, full screen at the finest grain, 100% to 85% and on to 72%.)
      const draining = now - this.fellAt < DRAIN;
      this.reports++;
      const late = !draining && gpuMs >= Math.max(CARD_LATE, gap * 3);
      if (late) this.late++;
      // WebKit queues what the card cannot finish: the callbacks stay on
      // time while the picture runs a third of a second behind the hand.
      // Two reports that far behind, one after the other, step the picture
      // at once, before the count; so do three that are late at all, which
      // is the queue growing (70, 88, 91 ms, a tenth of a second apart).
      // One alone is a hitch of our own.
      this.run = late ? this.run + 1 : 0;
      if (this.run === 1) this.runAt = now;
      this.stuck = !draining && gpuMs >= Math.max(CARD_STUCK, gap * 4) ? this.stuck + 1 : 0;
      if (this.stuck === 1) this.stuckAt = now;
      const quickly = this.pace < 13; // (reports come closer together than a tenth of a second)
      if (((this.stuck >= 2 && (!quickly || now - this.stuckAt >= 90)) || (this.run >= 3 && (!quickly || now - this.runAt >= 180))) && this.picture < PICTURE_MOST - 1) {
        this.stuck = this.run = this.rise = 0;
        this.fall(now);
        this.clear();
        return;
      }
    }
    if (workMs >= 9 || gpuMs >= 13 || (queued && gap > 19)) this.busy++;
    if (this.elapsed < 1100) return;
    // Only halve the world resolution after two busy windows below 25 fps
    // at the old floor. A stable 30 Hz display keeps its existing detail.
    this.severe = this.level === 3 && this.elapsed > 40 * this.frames &&
      this.busy >= this.frames * .5 ? this.severe + 1 : 0;
    const slow = this.missed >= this.frames * .22 && this.busy >= this.frames * .2;
    this.fast = this.quick && this.brief >= this.frames * .1;
    const short = this.fast && this.long >= this.frames * .25;
    if (slow) {
      if (this.level < 3 || this.severe >= 2) this.level++;
      this.recovery = 0;
    } else if (short) {
      if (this.level < 3 && this.skipped >= this.frames * .25) this.level++;
      this.recovery = 0;
    } else if (this.missed < this.frames * .06 && this.busy < this.frames * .25) {
      if (++this.recovery >= RECOVERY) {
        this.level = Math.max(0, this.level - 1);
        this.recovery = 0;
      }
    } else this.recovery = 0;
    // The picture answers to the card alone. It is made smaller when the
    // card is behind, or when a slow second was mostly not our own work.
    // It comes back by seconds in which the card kept up, and a busy main
    // thread does not hold it down: the bounce loop on a laptop drew for
    // 15 ms a frame with the card idle, and a picture that had lost two
    // steps at the page's start never got them back.
    const behind = this.backlog >= this.frames * .2 || (this.reports >= 2 && this.late * 2 >= this.reports) ||
      (slow && this.heavy * 2 < this.missed);
    if (behind) {
      if (this.picture < PICTURE_MOST - 1 || this.severe >= 2) this.fall(now);
      this.rise = 0;
    } else if (!this.backlog && this.late < 2) {
      if (this.wait > RECOVERY && this.roseAt > this.fellAt && now - this.roseAt > 90000) this.wait = RECOVERY;
      if (this.picture > 0 && ++this.rise >= this.wait) {
        this.picture--;
        this.roseAt = now;
        this.rise = 0;
      }
    } else this.rise = 0;
    // A second view costs both world passes and a full fusion pass. At
    // the lower tiers, prefer a steady view to losing another picture
    // step. Wait for two tiers of headroom before asking for it again.
    if (slow && (this.level >= 3 || this.picture >= 4)) this.singleView = true;
    else if (this.level <= 1 && this.picture <= 2) this.singleView = false;
    this.clear();
  }
}

export const WORLD_SCALES = [1, .85, .72, .6, .5];
// What a `picture` step asks of the lens: whether the wide picture is drawn
// at its finest, and the world's scale (the same scales, one step later).
export const pictureScale = (picture) => WORLD_SCALES[Math.max(0, Math.min(WORLD_SCALES.length - 1, picture - 1))];

// 👁️ The wide picture's pixels. Round the sharp middle the world is drawn at
// half the grid, and on a grid that is itself three screen pixels wide (Rax
// under the prompt, or at a chosen density) that left blocks six screen
// pixels across. With room on the card (`sharp`) it is drawn up to the whole
// grid, inside this many pixels: full in a window, about seven tenths of a
// laptop's whole screen. A full grid there cost the card 21 ms a frame in
// the flood and in Blackout (an A18 Pro, 939 by 588); half took it at 60.
export const FAR_PIXELS = 280000;
// 🔳 A native world (view.mjs `nativeWorld`: the canvas holds the screen's own
// pixels and the HUD's grid is laid over it) is drawn whole at one sample a
// screen pixel, inside NATIVE_PIXELS; past the first picture step at half.
export const NATIVE_PIXELS = 2560 * 1600;
export function farShare(lens, width, height, grid = 1) {
  if (lens.native && !lens.iphoneDisplay && !lens.readingDisplay) {
    if (!lens.sharp) return .5;
    const over = Math.max(1, Math.min(2, lens.over || 1)) * Math.max(1, Math.min(3, Math.round(lens.aa || 1)));
    const room = Math.sqrt(NATIVE_PIXELS / Math.max(1, width * height)) / over;
    return room >= .97 ? 1 : Math.max(.5, room);
  }
  if (!lens.sharp || lens.smooth || lens.iphoneDisplay || lens.readingDisplay) return .5;
  const over = Math.max(1, Math.min(2, lens.over || 1)) * Math.max(1, Math.min(3, Math.round(lens.aa || 1)));
  const room = Math.sqrt(FAR_PIXELS / Math.max(1, width * grid * height * grid)) / over;
  return room >= .97 ? 1 : Math.max(.5, room);
}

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
  } else if (core && aa === 1 && !lens.native) { // (a native world's middle is already one sample a screen pixel)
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
  return {aa, fovea:crop, core, sizes:[wide * farShare(lens, width, height, grid) * grid, detail]};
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
