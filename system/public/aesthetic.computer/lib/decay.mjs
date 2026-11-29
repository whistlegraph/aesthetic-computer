// 🥀 Decay
// A page in view, with focus, where nothing has drawn for QUIET wears away:
// its colour drains, bands of it drop out and it jolts sideways, more the
// longer the quiet lasts, and it is whole again at the next frame drawn.
//
// It stands where a reload stood. The Mac app used to load the page afresh
// when the picture went quiet, and on 2026-11-29 did that to a rax that was
// drawing. Now a quiet picture only looks it, and the app loads a page again
// only when its thread stops answering (boot.mjs, the pulse).
//
// The wear is CSS on the root element, so it shows on whatever is on screen
// (the stage, the glaze, a sheet's frame) and needs no loop of a piece's.

const QUIET = 15000; // ms without a frame before the wear starts
const WORN = 45000; // ms more until it is worn through
const root = document.documentElement;
const calm = window.matchMedia?.("(prefers-reduced-motion: reduce)");

let drewAt = performance.now();
let wearing = 0; // The fast timer, while the page is worn.

// A frame was drawn: by the piece, a sheet, or a guest that says so.
export function drew() {
  drewAt = performance.now();
  if (wearing) mend();
}

// 0 whole, 1 worn through. Quiet while unseen is forgiven: a window behind
// others may be throttled to silence.
export function level(now = performance.now()) {
  if (document.hidden || !document.hasFocus()) {
    drewAt = now;
    return 0;
  }
  return Math.min(1, Math.max(0, (now - drewAt - QUIET) / WORN));
}

function mend() {
  clearInterval(wearing);
  wearing = 0;
  root.style.filter = root.style.clipPath = root.style.translate = "";
}

// The bands kept, as one polygon running down the left edge between them.
function bands(cuts) {
  cuts.sort((a, b) => a[0] - b[0]);
  const points = [];
  let top = 0;
  const keep = (to) => {
    if (to > top) points.push(`0 ${top}%`, `100% ${top}%`, `100% ${to}%`, `0 ${to}%`);
  };
  for (const [y, h] of cuts) {
    keep(y);
    top = Math.max(top, y + h);
  }
  keep(100);
  return `polygon(${points.join(",")})`;
}

function wear() {
  const l = level();
  if (l <= 0) return mend();
  const r = Math.random;
  const still = calm?.matches; // Reduced motion: the colour drains, nothing moves.
  const flash = !still && r() < 0.04 * l ? " invert(1)" : "";
  const hue = still ? 0 : (r() - 0.5) * 120 * l;
  root.style.filter = `saturate(${1 - 0.85 * l}) contrast(${1 + 0.7 * l}) hue-rotate(${hue}deg)${flash}`;
  if (still) return;
  const cuts = [];
  for (let i = Math.round(r() * 7 * l); i > 0; i--) cuts.push([r() * 98, 0.4 + r() * 5 * l]);
  root.style.clipPath = cuts.length ? bands(cuts) : "";
  root.style.translate = r() < 0.35 * l ? `${Math.round((r() - 0.5) * 40 * l)}px 0` : "";
}

setInterval(() => {
  if (!wearing && level() > 0) wearing = setInterval(wear, 90);
}, 1000);
