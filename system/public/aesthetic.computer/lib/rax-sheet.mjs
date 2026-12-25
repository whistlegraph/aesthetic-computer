// Prompt normally hosts Rax. A direct visit to Rax reverses those roles.
// A cold prompt only previews the world. Returning to Prompt keeps it live.
import { BUTTON, connectedPads, padHasFocus } from "./gamepad.mjs";
import { paintCorner, cornerLift, cornerKey } from "./rax-corner.mjs";

// rax's own sky, behind a guest still loading: night under a dark prompt, day under a light one.
const PAPER = { dark: "#0f1118", light: "#cfe3f5" };
const systemDark = () => window.matchMedia?.("(prefers-color-scheme: dark)").matches !== false;
let dark = null; // The prompt's theme once it says; until then, the system's.
const paper = () => ((dark ?? systemDark()) ? PAPER.dark : PAPER.light);
const GUEST = "/rax/?embed=prompt";

const overGame = window.parent !== window && (window.frameElement?.dataset?.raxWindow === "prompt-overlay" ||
  (window.name === "rax-prompt" && /^https:\/\/rax\.ac\//.test(document.referrer)));
const gameOrigin = overGame && document.referrer ? new URL(document.referrer).origin : location.origin;
const game = (action, value) => parent.postMessage({ type: "rax:prompt", action, value }, gameOrigin);
// 🔬 Over the game the prompt is drawn at the game's density, one value for
// both (2026-12-14, @jeffrey: "make sure our prompt and rax dpy / density
// never goes out of sync with one another!"). The game keeps it (rax.ac's own
// storage; rax/prompt-layer.mjs) and says it with every word to this page; a
// change made here goes up to it (bios `changeDensity`), and the grid this
// page reports carries the density it was laid at.
const sameDensity = (a, b) => Math.abs(a - b) < 1e-3;
const gameGrid = () => {
  const g = grid();
  return g && { ...g, density: window.acDensity?.() };
};
function takeDensity(value) {
  if (!(value > 0) || !window.acDensity || sameDensity(window.acDensity(), value)) return;
  window.acSetDensity?.(value);
  // This screen could not take it exactly (whole pixels in the Mac app): the game keeps what it could.
  if (!sameDensity(window.acDensity(), value)) game("density", window.acDensity());
}
let overOpen = false; // The game has lifted this page over itself.
if (overGame) addEventListener("message", e => {
  if (e.source !== parent || e.origin !== gameOrigin) return;
  if (e.data?.type === "rax:paper:chart") return showChart(e.data.box);
  if (e.data?.type !== "rax:paper") return;
  gameChart = e.data.open && e.data.chart;
  overOpen = e.data.open === true;
  if (Number.isFinite(e.data.density)) takeDensity(e.data.density);
  if (e.data.open) { resumePrompt(); typeWords(e.data.words); }
  else pausePrompt();
});
// ⌫ Backspace in the world opens the prompt with the place typed in it.
function typeWords(text) {
  if (typeof text === "string" && /^[a-z0-9@ ,.-]{1,80}$/.test(text))
    window.acSEND?.({ type: "piece:act-alert", content: { name: "rax:words", text } });
}

let frame, blueprint = false, gameChart = false;
// 🕸️ A guest that draws with WebGPU says so (`rax:sheet:wires`), and the paper is see-through over its
// live world from then on, as it is after a return from the world: one renderer and one meter under
// the prompt (2026-12-20, @jeffrey: "shouldnt it always default to our wgpu renderer in prompt").
let wires = false;
// The paper and visible world share the page's display clock. Moving the
// sheet preserves that cadence and any explicit maxfps setting.
function layWires() {
  if (!wires || !confirmed || blueprint || !said || away || visiting || overGame || state !== "parked") return;
  blueprint = true;
  const s = stage();
  if (s) s.style.opacity = ".76";
  placeCursor();
  post({ type: "rax:sheet", open: false, blueprint: true });
}
let state = "cold"; // cold | parked | moving | open
let pausedLoop = false;
let awaitingCaret = 0, caretTrip = 0;
let liveEntry = false, awaitingWorld = 0;
let historyEntry = false; // We pushed a /rax/ entry for the open sheet.
let swallowPop = false;
let said = false; // The guest has run to the end of its script and said hello.
let pendingShow = 0; // A show asked for before the guest was ready.
let asked = null; // A room asked for before the guest was ready to go there.
// 🧭 The open world's address, as the guest reports it on hello and on every
// move: a game's own word (/botbop, /botbop~name), /rax~room, or /rax/.
let here = "/rax/";

const post = (message) =>
  frame?.contentWindow?.postMessage(message, location.origin);
// 📐 The prompt's pixel grid (bios sets window.acFrameGrid on every frame):
// the guest lays its pixels on it, so the world and the paper share one scale.
const grid = () => window.acFrameGrid || null;

// The chart is already in the WebGPU image. Leave just that rectangle
// uncovered on light and dark paper. Coordinates arrive in CSS pixels.
function showChart(box) {
  const sheet = stage();
  if (!sheet) return;
  if (!box || !window.acRaxSheet.profiling) { sheet.style.clipPath = ""; return; }
  const rect = sheet.getBoundingClientRect();
  const x = (box.x - rect.left) + "px", y = (box.y - rect.top) + "px";
  const r = (box.x + box.w - rect.left) + "px", b = (box.y + box.h - rect.top) + "px";
  sheet.style.clipPath = `polygon(evenodd, 0 0, 100% 0, 100% 100%, 0 100%, 0 0, ${x} ${y}, ${r} ${y}, ${r} ${b}, ${x} ${b}, ${x} ${y})`;
}
const stage = () => document.getElementById("aesthetic-computer");

// The sheet owns this sprite across the paper, the flight, and ordinary aiming.
let mimeUp = false; // The mime feed is off its slot: the crosshair is the curtain's, not the feed's.
addEventListener("ac:mime-sheet", (e) => { mimeUp = !!e.detail?.up; placeCursor(); });
let cursor, entryVisible = false, near = false, gameAim = null, cursorInk = "";
let fold, underside, caretHome, liftedInk;
const reducedMotion = matchMedia("(prefers-reduced-motion: reduce)");

let foldLoop = 0, foldStep = -1, foldTravel = 0, foldSide = 32, maskSide = 0;

function drawFold() {
  const c = document.createElement("canvas");
  c.width = c.height = foldSide;
  c.setAttribute("aria-hidden", "true");
  Object.assign(c.style, { position: "fixed", zIndex: "1000", pointerEvents: "none", imageRendering: "pixelated", display: "none" });
  return c;
}

// The corner is painted on the page's own pixels (lib/rax-corner.mjs): the
// flap and the glint. (The flap carried the word RAX, fraying off its edges,
// until 2026-12-10, @jeffrey: "can we remove the 'RAX' word from bottom right".)
function animateFold(now) {
  foldLoop = 0;
  const motion = !reducedMotion.matches, side = foldSide;
  const breath = motion ? (1 - Math.cos(now / 590)) / 2 : 0;
  const lift = cornerLift(side, { breath, near, travel: foldTravel });
  const key = cornerKey(side, lift, now, motion);
  if (key !== foldStep) {
    foldStep = key;
    if (fold.width !== side) fold.width = fold.height = side;
    const ctx = fold.getContext("2d");
    ctx.putImageData(new ImageData(paintCorner(side, lift, { now, motion }), side, side), 0, 0);
  }
  if (!reducedMotion.matches && fold.style.display !== "none" && !document.hidden)
    foldLoop = requestAnimationFrame(animateFold);
}

// 📄 The paper's back, printed once at lift-off on the front's pixels: the
// flap's own grey with the front's print showing faintly through it (the turn
// mirrors it, as a back would), its edges lit as the flap's are. (It was the
// front itself under a cream wash: a flat grey slab, its far edge a seam as it
// crossed, 2026-12-09.)
function printUnderside() {
  const sheet = stage(), g = grid();
  if (!sheet || !g) return;
  const box = sheet.getBoundingClientRect();
  if (!box.width || !box.height) return;
  const W = underside.width = Math.max(1, Math.round(box.width / g.pixel));
  const H = underside.height = Math.max(1, Math.round(box.height / g.pixel));
  const ctx = underside.getContext("2d");
  ctx.fillStyle = BACK.paper;
  ctx.fillRect(0, 0, W, H);
  ctx.imageSmoothingEnabled = false;
  const layers = Array.from(sheet.querySelectorAll(":scope > canvas"), canvas => ({
    canvas, style: getComputedStyle(canvas), rect: canvas.getBoundingClientRect(),
  })).sort((a, b) => (parseInt(a.style.zIndex) || 0) - (parseInt(b.style.zIndex) || 0));
  for (const { canvas, style, rect } of layers) {
    if (!rect.width || !rect.height || style.visibility === "hidden" || !canvas.width || !canvas.height) continue;
    ctx.globalAlpha = Number(style.opacity) * BACK.showThrough;
    ctx.drawImage(canvas, (rect.left - box.left) / g.pixel, (rect.top - box.top) / g.pixel,
      rect.width / g.pixel, rect.height / g.pixel);
  }
  ctx.globalAlpha = 1;
  ctx.fillStyle = BACK.edge;
  ctx.fillRect(0, 0, W, 1); ctx.fillRect(0, 0, 1, H); ctx.fillRect(0, H - 1, W, 1); ctx.fillRect(W - 1, 0, 1, H);
}
const BACK = { paper: "#bab8b5", edge: "#fff9e9", showThrough: .14 };

// Keep the paper's hit surface intact underneath the visual mask: a staircase
// on the corner's own pixels, so the cut meets the flap's crease exactly.
const foldMask = (side) => {
  const steps = Array.from({ length: side }, (_, i) => `H${side - 1 - i}v1`).join("");
  return 'url("data:image/svg+xml,' + encodeURIComponent(
    `<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 ${side} ${side}" shape-rendering="crispEdges"><path d="M0 0H${side}${steps}H0Z"/></svg>`
  ) + '"), linear-gradient(black,black), linear-gradient(black,black)';
};

function placeFold(g, visible, t) {
  const sheet = stage();
  if (!fold || !sheet) return;
  const turning = visible && t > 0 && t < 1;
  if (underside) underside.style.display = turning ? "block" : "none";
  fold.style.display = visible && !turning ? "block" : "none";
  foldTravel = t;
  if (!visible) {
    cancelAnimationFrame(foldLoop); foldLoop = 0;
    if (sheet.style.maskImage) sheet.style.mask = "";
    const clip = blueprint || state === "open" ? "" : "inset(50%)";
    if (frame && frame.style.clipPath !== clip) frame.style.clipPath = clip;
    return;
  }
  const box = sheet.getBoundingClientRect();
  const size = Math.min((g.raxCornerSize ?? 32) * g.pixel, box.width * .3, box.height * .36);
  foldSide = Math.max(8, Math.round(size / g.pixel)); // (one of the corner's pixels to one of the page's)
  if (!turning && !foldLoop) animateFold(performance.now());
  // The paper contains transparent pixels. Clip the live guest itself so weather
  // can only be seen through the corner, including before the first paper frame.
  const right = box.right + (innerWidth - box.right) * t;
  const bottom = box.bottom + (innerHeight - box.bottom) * t;
  const opening = size + (innerWidth + innerHeight - size) * t;
  // The pixel grid can stop a fraction of a grid cell above the viewport.
  // Continue the exposed triangle through that strip, keeping its crease aligned.
  const edgeBottom = bottom + Math.max(0, Math.min(g.pixel, innerHeight - bottom));
  if (frame) frame.style.clipPath = blueprint ? "" : `polygon(${right}px ${edgeBottom}px, ${right - opening - (edgeBottom - bottom)}px ${edgeBottom}px, ${right}px ${bottom - opening}px)`;
  if (turning) {
    // Reflect across x + y = hinge. Clip the original rectangle before reflecting
    // so its far edges leave the viewport naturally on both halves of the turn.
    const hinge = right + bottom - opening - box.left - box.top;
    const edge = hinge / Math.SQRT2;
    sheet.style.mask = `linear-gradient(135deg, black ${edge}px, transparent ${edge}px)`;
    Object.assign(underside.style, {
      width: box.width + "px", height: box.height + "px", left: box.left + "px", top: box.top + "px",
      clipPath: `polygon(100% 100%, ${hinge - box.height}px 100%, 100% ${hinge - box.width}px)`,
      transform: `matrix(0,-1,-1,0,${hinge},${hinge})`,
    });
    return;
  }
  if (!sheet.style.maskImage.includes("data:image/svg+xml") || maskSide !== foldSide) {
    maskSide = foldSide;
    sheet.style.maskImage = foldMask(foldSide);
    sheet.style.maskRepeat = "no-repeat";
    sheet.style.maskPosition = "right bottom, left top, left top";
  }
  const span = size.toFixed(2) + "px", restOfSheet = `max(0px, calc(100% - ${span}))`;
  sheet.style.maskSize = `${span} ${span}, ${restOfSheet} 100%, 100% ${restOfSheet}`;
  Object.assign(fold.style, { width: size + "px", height: size + "px", left: box.right - size + "px", top: box.bottom - size + "px", opacity: String(1 - t) });
}

// The fold is a DOM overlay. Hide it in the focus event, before WebKit
// resizes the viewport and before the worker paints the editing UI.
const promptInputId = "software-keyboard-input";
let keyboardViewport = null;
function keyboardCoversCorner() {

  if (!keyboardViewport) return false;
  const viewport = window.visualViewport;
  if (viewport && Math.abs(viewport.width - keyboardViewport.width) < 2 &&
      viewport.height < keyboardViewport.height - 2) return true;
  if (document.activeElement?.id !== promptInputId) keyboardViewport = null;
  return false;
}
addEventListener("focusin", e => {
  if (e.target.id !== promptInputId) return;
  const viewport = window.visualViewport;
  if (viewport && !keyboardViewport) keyboardViewport = { width: viewport.width, height: viewport.height };
  placeCursor();
});
addEventListener("focusout", e => { if (e.target.id === promptInputId) placeCursor(); });
window.visualViewport?.addEventListener("resize", () => { if (keyboardViewport) placeCursor(); });

function placeCursor() {
  const g = grid();
  if (!g) return;
  if (overGame) {
    if (!fold) document.body.append(fold = drawFold());
    placeFold(g, entryVisible && !away && !mimeUp && !keyboardCoversCorner(), 0);
    return;
  }
  if (!cursor) return;
  const playing = state === "open";
  const visible = !away && said && (playing ? !!gameAim : !mimeUp && (state === "moving" || (entryVisible && !keyboardCoversCorner())));
  const t = Math.min(1, Math.max(0, y / Math.max(1, innerHeight)));
  // Clear the paper during the first part of the descent. The camera
  // keeps moving after the crease is offscreen.
  const reveal = Math.min(1, t * 2.6);
  placeFold(g, visible && !playing && reveal < 1, reveal);
  if (state === "moving" && reveal === 1) frame.style.clipPath = "";
  const flying = visible && state === "moving" && !awaitingWorld && !awaitingCaret && !reducedMotion.matches;
  cursor.hidden = !visible || (!playing && !flying);
  cursor.style.display = cursor.hidden ? "none" : "block";
  if (cursor.hidden) return;
  const px = playing ? gameAim.pixel : g.pixel;
  const homeX = g.left + ((caretHome?.x ?? 6) + (caretHome?.w ?? 6) / 2) * g.pixel;
  const homeY = g.top + ((caretHome?.y ?? 6) + (caretHome?.h ?? 9) / 2) * g.pixel;
  const centerX = innerWidth / 2, centerY = innerHeight / 2;
  const x = playing ? gameAim.x : homeX + (centerX - homeX) * t;
  const cy = playing ? gameAim.y : homeY + (centerY - homeY) * t;
  const half = playing ? gameAim.half : (gameAim?.half ?? 7);
  const ink = playing ? gameAim.color : (gameAim?.color ?? 0x00ffff);
  const side = 2 * (half + 2);
  const phase = playing ? 1 : Math.min(1, Math.max(0, (t - .12) / .78));
  const step = Math.round(phase * 16);
  const w = Math.min(side - 2, caretHome?.w || 6), h = Math.min(side - 2, caretHome?.h || 9);
  const key = [half, ink, step, w, h].join("/");
  if (key !== cursorInk) {
    cursorInk = key;
    cursor.width = cursor.height = side;
    const ctx = cursor.getContext("2d"), mid = side / 2, f = step / 16;
    const left = Math.floor(mid - w / 2), top = Math.floor(mid - h / 2);
    const mix = (a, b) => Math.round(a + (b - a) * f);
    const edge = ctx.createLinearGradient(left, top, left + w, top + h);
    edge.addColorStop(0, "#ff99dc"); edge.addColorStop(.5, "#a1eefd"); edge.addColorStop(1, "#ffc78d");
    if (liftedInk && step < 8) {
      ctx.globalAlpha = 1 - step / 8;
      ctx.drawImage(liftedInk, left, top, w, h);
      ctx.globalAlpha = 1;
    }
    for (const shadow of [1, 0]) {
      if (!step && (shadow || liftedInk)) continue;
      ctx.fillStyle = shadow ? "#181818" : "#" + ink.toString(16).padStart(6, "0");
      for (const dx of [-1, 1]) for (const dy of [-1, 1]) {
        const x = mix(dx < 0 ? left : left + w - 1, mid + (dx < 0 ? -half - 1 : half)) + shadow;
        const y = mix(dy < 0 ? top : top + h - 1, mid + (dy < 0 ? -half - 1 : half)) + shadow;
        const armX = mix(Math.ceil(w / 2), 4), armY = mix(Math.ceil(h / 2), 4);
        const corner = () => {
          ctx.fillRect(x - (dx > 0 ? armX - 1 : 0), y, armX, 1);
          ctx.fillRect(x, y - (dy > 0 ? armY - 1 : 0), 1, armY);
        };
        corner();
        if (!shadow && step < 16) {
          ctx.save(); ctx.fillStyle = edge; ctx.globalAlpha = 1 - f; corner(); ctx.restore();
        }
      }
      if (step >= 6) {
        const dot = step < 12 ? 1 : 2;
        ctx.fillRect(mid - Math.floor(dot / 2) + shadow, mid - Math.floor(dot / 2) + shadow, dot, dot);
      }
    }
  }
  cursor.style.width = cursor.style.height = side * px + "px";
  cursor.style.transform = `translate(${Math.round(x - side * px / 2)}px,${Math.round(cy - side * px / 2)}px)`;
}

function aim(pose) {
  gameAim = pose;
  if (state === "open") placeCursor();
}

// 🥁 A frame out of the render tree is given no frames by the browser. The
// guest now takes its frames from this page's clock (lib/frame-clock.mjs),
// which would call it all the same, so the clock is told to hold it too.
function stow(on) {
  if (frame) frame.style.display = on ? "none" : "";
  window.acFrameClock?.hold("rax", on);
}

function ensure() {
  if (frame) return frame;
  frame = document.createElement("iframe");
  frame.inert = true;
  frame.src = GUEST;
  frame.title = "rax";
  frame.allow = "autoplay; fullscreen; pointer-lock; xr-spatial-tracking; gamepad; clipboard-write; accelerometer; gyroscope";
  Object.assign(frame.style, {
    position: "fixed",
    inset: "0",
    width: "100%",
    height: "100%",
    border: "0",
    zIndex: "-1", // An underlay: beneath the stage, over the page's backdrop.
    display: away ? "none" : "",
    background: paper(),
    clipPath: "inset(50%)",
    colorScheme: "normal",
    pointerEvents: "none",
  });
  stow(away);
  cursor = document.createElement("canvas");
  cursor.id = "rax-sheet-reticle";
  cursor.hidden = true;
  cursor.setAttribute("aria-hidden", "true");
  Object.assign(cursor.style, { position: "fixed", left: "0", top: "0", zIndex: "1001", pointerEvents: "none", imageRendering: "pixelated" });
  fold = drawFold();
  underside = document.createElement("canvas");
  underside.id = "rax-sheet-underside";
  underside.setAttribute("aria-hidden", "true");
  Object.assign(underside.style, { position: "fixed", pointerEvents: "none", zIndex: "999",
    display: "none", transformOrigin: "0 0", imageRendering: "pixelated" });
  document.body.append(frame, fold, underside, cursor);
  state = "parked";
  return frame;
}

// The curtain is clear from the start, so the guest goes in at once.
function warm() {
  confirmed = true;
  clearTimeout(earlyTimer);
  ensure();
  if (!said && !away) loading(true);
  layWires();
}

// ⚡ The guest is started by bios as the page boots, before the prompt piece
// has run (2026-12-04: it began ~0.45 s after the prompt, all of it spent
// waiting on the disk worker), so rax loads alongside the prompt. The prompt's
// `warm` then confirms it; a prompt that never asks for it (a theme of its
// own) has it taken away again.
let confirmed = false, earlyTimer = 0;
// 🌍 Under any other piece the world loads too, off stage and still (`offstage`), and is kept: the prompt, or a
// landing, finds it already there (2026-12-20, @jeffrey: "lets try and always load rax from now on").
export function raxSheetEarly({ under = false } = {}) {
  if (overGame || window.frameElement?.dataset?.raxWindow || window.acPREVIEW_OR_ICON || frame) return;
  if (under) away = true;
  ensure();
  if (!under) earlyTimer = setTimeout(() => { if (!confirmed && state === "parked") abandon(); }, 8000);
}
function abandon() {
  for (const el of [frame, fold, underside, cursor]) el?.remove();
  frame = fold = underside = cursor = null;
  state = "cold";
  said = false;
}

// ⏳ Until the guest says hello, the prompt's crosshair is covered by a loader on
// its exact square (16 prompt pixels, 14 in from the bottom-right): its four
// corners chase in a dim cyan, and it takes the pointer, so an early tap or
// hover never reaches the crosshair under it (2026-11-12).
let loader = null, loaderRaf = 0;
function placeLoader() {
  const g = grid();
  if (!loader || !g) return;
  // (A pixel wider than the crosshair on every side: the crosshair's shadow falls one pixel right of it and one below, and under a loader of its exact square that shadow stood out beside the loader's own corners as a second, darker cursor while they chased. 2026-11-28.)
  const px = g.pixel, side = 18;
  Object.assign(loader.style, {
    left: `${g.left + (g.width - 14 - side + 1) * px}px`,
    top: `${g.top + (g.height - 14 - side + 1) * px}px`,
    width: `${side * px}px`,
    height: `${side * px}px`,
    background: paper(),
  });
}
function loading(on) {
  if (on && !loader) {
    loader = document.createElement("canvas");
    loader.width = loader.height = 18;
    loader.title = "rax is loading";
    loader.setAttribute("aria-label", "rax is loading");
    Object.assign(loader.style, {
      position: "fixed",
      zIndex: "10",
      imageRendering: "pixelated",
      cursor: "progress",
      pointerEvents: "auto",
      transition: "opacity 150ms",
    });
    const swallow = (e) => { e.preventDefault(); e.stopPropagation(); };
    for (const t of ["pointerdown", "pointerup", "click", "touchstart", "touchend", "mousedown", "mouseup"])
      loader.addEventListener(t, swallow, { passive: false });
    document.body.append(loader);
    placeLoader();
    const ctx = loader.getContext("2d");
    // The reticle's four L corners (arm 4, one pixel thick) about a dot.
    const corners = [[1, 1, 1, 1], [16, 1, -1, 1], [16, 16, -1, -1], [1, 16, 1, -1]];
    const tick = (now) => {
      if (!loader) return;
      ctx.clearRect(0, 0, 18, 18);
      const lit = Math.floor(now / 140) % 4;
      corners.forEach(([x, y, dx, dy], k) => {
        ctx.fillStyle = k === lit ? "#00ffff" : k === (lit + 3) % 4 ? "rgba(0,255,255,0.45)" : "rgba(0,255,255,0.18)";
        for (let i = 0; i < 4; i++) {
          ctx.fillRect(x + dx * i, y, 1, 1);
          ctx.fillRect(x, y + dy * i, 1, 1);
        }
      });
      ctx.fillStyle = `rgba(0,255,255,${0.25 + 0.2 * Math.sin(now / 200)})`;
      ctx.fillRect(8, 8, 2, 2);
      loaderRaf = requestAnimationFrame(tick);
    };
    loaderRaf = requestAnimationFrame(tick);
  } else if (!on && loader) {
    const el = loader;
    loader = null;
    cancelAnimationFrame(loaderRaf);
    el.style.opacity = "0";
    el.style.pointerEvents = "none";
    setTimeout(() => el.remove(), 160);
  }
}

// 🔁 The prompt sleeps while the paper is away.
function pausePrompt() {
  if (pausedLoop || window.__acLoopPaused) return;
  pausedLoop = true;
  window.acPAUSE?.();
}
function resumePrompt() {
  if (!pausedLoop) return;
  pausedLoop = false;
  window.acRESUME?.();
}

// 🧭 History: an open world is one entry; Back closes it.
function enterHistory() {
  if (historyEntry) return;
  history.pushState({ acRaxSheet: true }, "", here);
  historyEntry = true;
}
function leaveHistory() {
  if (!historyEntry) return;
  historyEntry = false;
  swallowPop = true;
  history.back();
}

// Called by bios's popstate handler; true means the sheet took it.
function popstate(e) {
  if (swallowPop) {
    swallowPop = false;
    return true;
  }
  if (state === "open" || (state === "moving" && toward === "open")) {
    historyEntry = false;
    hide();
    return true;
  }
  if (e?.state?.acRaxSheet) {
    historyEntry = true; // Forward into a rax entry: open it again.
    show();
    return true;
  }
  return false;
}

// Cold entry runs from the corner to the bowl. Returning is immediate.
let y = 0;
let goal = 0;
let toward = null;
const BEAT = 1500; // Open the paper, cross the rim, settle into the body.
let loop = 0;
let lastStep = 0;
let from = 0, began = 0; // The move's start value and time.
function write() {
  placeCursor();
  const s = stage();
  if (s) s.style.opacity = state === "open" || y * 2.6 >= innerHeight ? "0" : "";
  window.acMeterPaint?.(); // A slide frame is a painted frame to the frame meter.
}

function run() {
  if (loop) cancelAnimationFrame(loop);
  lastStep = performance.now();
  from = y;
  began = lastStep;
  loop = requestAnimationFrame(step);
}

function run2() {
  if (loop) return;
  loop = requestAnimationFrame(step);
}

function step(now) {
  loop = 0;
  lastStep = now;
  const t = Math.min(1, (now - began) / BEAT);
  y = t >= 1 ? goal : from + (goal - from) * t;
  write();
  if (y !== goal) return run2();
  if (toward === null) return;
  toward = null;
  opened();
}

function show(room) {
  ensure();
  // An address like /botbop arrives through the prompt as
  // /prompt~botbop~!autorun; Back from the world returns to the plain prompt.
  if (/~!autorun$/.test(location.pathname)) history.replaceState(history.state, "", "/");
  if (room) {
    if (said) post({ type: "rax:sheet", room });
    else asked = room;
  }
  if (state === "open" || toward === "open") return;
  if (away) return; // Another piece has the stage: the world is not there to drop into.
  rest(false); // Dropping in wakes the world.
  if (!said) {
    // Nothing to drop onto yet: wait for the guest, then let it go. A room
    // asked for by address waits longer: the page and the world load together.
    clearTimeout(pendingShow);
    pendingShow = setTimeout(() => (pendingShow = 0), room ? 20000 : 4000);
    return;
  }
  const returning = blueprint;
  blueprint = false;
  const trip = ++caretTrip;
  state = "moving";
  toward = "open";
  if (liveEntry && !returning && !room) {
    // Keep the corner folded until the guest has painted a live frame.
    // A hung guest must still let the user reach its recovery screen.
    awaitingWorld = setTimeout(() => worldReady(trip), 6000);
  }
  post({ type: "rax:sheet", open: true, trip: awaitingWorld ? trip : undefined });
  if (returning || reducedMotion.matches) {
    if (!awaitingWorld) openNow();
    return;
  }
  gameAim = { x: innerWidth / 2, y: innerHeight / 2, half: 7, pixel: grid()?.pixel || 1, color: 0x00ffff };
  const s = stage();
  if (s) {
    s.style.opacity = "";
    s.style.willChange = "mask-image";
  }
  // Let the disk present one frame with its caret lifted before freezing the paper.
  awaitingCaret = setTimeout(() => depart(trip), 450);
  window.acSEND?.({ type: "piece:act-alert", content: { name: "rax:caret:lift", trip } });
}

function openNow() {
  toward = null;
  y = goal = innerHeight;
  opened();
}

function worldReady(trip) {
  if (!awaitingWorld || trip !== caretTrip || toward !== "open") return;
  clearTimeout(awaitingWorld); awaitingWorld = 0;
  if (!awaitingCaret) depart(trip);
}

function depart(trip) {
  if (trip !== caretTrip || toward !== "open" || loop) return;
  clearTimeout(awaitingCaret); awaitingCaret = 0;
  if (awaitingWorld) return;
  if (reducedMotion.matches) return openNow();
  goal = innerHeight;
  printUnderside();
  pausePrompt();
  run();
}

function hide() {
  if (!frame || state === "parked" || state === "cold") return;
  clearTimeout(awaitingCaret);
  awaitingCaret = 0;
  clearTimeout(awaitingWorld);
  awaitingWorld = 0;
  toward = null;
  cancelAnimationFrame(loop);
  loop = 0;
  blueprint = !visiting;
  home();
}

function opened() {
  state = "open";
  window.acVisits?.action("rax_entered"); // Once per page visit, including repeat visitors.
  write();
  post({ type: "rax:sheet", phase: "opened" }); // The paper is gone: the guest may show its HUD.
  pausePrompt();
  enterHistory();
  // An underlay sits beneath the body for hit testing, so the open world
  // comes forward to take clicks; the stage is off screen anyway.
  frame.style.zIndex = "1000";
  frame.inert = false;
  const prompt = document.getElementById("ac-prompt-controls");
  if (prompt) prompt.inert = true;
  frame.style.pointerEvents = "auto";
  // No host cursor over the world: the guest hides its own, and the mouse
  // is usually captured, so nothing is left to flicker at the frame's edge.
  document.documentElement.style.cursor = "none";
  document.body.style.cursor = "none";
  nativeCursorHidden(true);
  frame.contentWindow?.focus();
  meterGuest();
}

// 📊 The Mac app's frame meter counts the piece's painted frames, which stop
// while the loop sleeps under the world. Count the guest's frames instead.
function meterGuest() {
  const guest = frame.contentWindow;
  if (!guest || !window.acMeterPaint) return;
  const generation = ++meterGeneration;
  const tick = () => {
    if (state !== "open" || generation !== meterGeneration) return;
    window.acMeterPaint();
    guest.requestAnimationFrame(tick);
  };
  guest.requestAnimationFrame(tick);
}
let meterGeneration = 0;

function home() {
  frame.inert = true;
  const prompt = document.getElementById("ac-prompt-controls");
  if (prompt) prompt.inert = false;
  state = "parked";
  y = goal = 0;
  frame.style.pointerEvents = "none";
  frame.style.zIndex = "-1"; // Back beneath the stage for the paper to cover.
  placeCursor();
  const s = stage();
  if (s) Object.assign(s.style, { opacity: blueprint ? ".76" : "", willChange: "" });
  document.documentElement.style.cursor = "";
  document.body.style.cursor = "";
  nativeCursorHidden(false);
  resumePrompt();
  window.acSEND?.({ type: "piece:act-alert", content: "rax:caret:home" });
  post({ type: "rax:sheet", open: false, blueprint });
  leaveHistory();
  window.focus();
  prompt?.querySelector('[data-action="rax"]')?.focus({ preventScroll: true });
  if (visiting) { visiting = false; offstage(true); } // The stage is the piece's own again.
}

addEventListener("resize", () => {
  if (state !== "open") return;
  y = goal = innerHeight;
  write();
});

addEventListener("keydown", e => {
  if ((state !== "open" && toward !== "open") || e.key !== "Escape") return;
  e.preventDefault();
  e.stopImmediatePropagation();
  if (!e.repeat) hide();
}, true);

let startWas = false, withView = false, startAt = 0, startedOnPrompt = false;
// (The FF1's kiosk can leave the keyboard's focus with the game's page while this one is up over it: lib/gamepad.mjs `padHasFocus`, and rax's own `ff1Player`.)
const ff1 = /\bRaxFF1\/\d+\b/.test(navigator.userAgent);
setInterval(() => {
  let down = false, view = false;
  const pads = connectedPads();
  if (!pads.length || !(overGame ? overOpen && (padHasFocus() || ff1) : padHasFocus()) || window.acMimeSheet?.up) {
    startWas = pads.some(pad => pad.buttons[BUTTON.START]?.pressed);
    startedOnPrompt = withView = false;
    startAt = 0;
    return;
  }
  for (const pad of pads) {
    if (pad.buttons[BUTTON.START]?.pressed) down = true;
    if (pad.buttons[BUTTON.VIEW]?.pressed) view = true;
  }
  if (down && view) withView = true;
  // While the paper is down START is rax's own (2026-11-29, the Rax Input
  // Decree): tapped it is rax's $ menu, held it leaves, and rax says so
  // (`rax:sheet:leave`). Here it only lifts the paper from the prompt's side.
  // A guest that does not answer is still left: START held two seconds.
  if (down && !startWas) {
    startAt = performance.now();
    startedOnPrompt = overGame ? !away : state === "parked" && !away;
  }
  if (down && state === "open" && !withView && startAt && performance.now() - startAt > 2000) { startAt = 0; hide(); }
  if (!down && startWas && startedOnPrompt && !withView) {
    // 🎮 Over the game (rax.ac, the FF1's television) there is no sheet here: START hands the screen back to the game under this page, signed in or not (2026-12-14, @jeffrey: "start doesnt open rax if ur not logged in?" … "make sure my controller can go to prompt and back like normal").
    if (overGame) { if (!away) game("show"); }
    else if (state === "parked" && !away) show();
  }
  if (!down && !view) withView = false;
  startWas = down;
}, 50);

// ⬆️ Up: the guest says when it is ready and when the player leaves.
addEventListener("message", (e) => {
  if (!frame || e.origin !== location.origin || e.source !== frame.contentWindow) return;
  const d = e.data || {};
  if (d.type === "rax:sheet:chart") return showChart(d.box);
  if (d.type === "rax:sheet:ready") return worldReady(d.trip);
  if (d.type === "rax:sheet:wires") { wires = true; return layWires(); }
  if (d.type === "rax:sheet:hello") {
    said = true;
    liveEntry = !!d.liveEntry;
    gameChart = !!d.chart;
    placeCursor();
    loading(false);
    // This module can load after bios last reported focus: ask the window.
    if (!document.hasFocus() && state === "parked") resting = true;
    post({ type: "rax:sheet", open: state === "open" || toward === "open", trip: awaitingWorld ? caretTrip : undefined, blueprint: blueprint && !away, grid: grid(), rest: resting, away, ...(dark === null ? {} : { dark }) });
    if (away) stow(true); // (loaded under a piece that is not the prompt: uni's `ready`)
    // A server restart reloads the guest without moving the host's paper.
    // Restore the completed transition too: otherwise its HUD stays hidden
    // and the native frame meter is still attached to the discarded document.
    if (state === "open") {
      post({ type: "rax:sheet", phase: "opened" });
      meterGuest();
    }
    if (asked) {
      post({ type: "rax:sheet", room: asked });
      asked = null;
    }
    if (pendingShow) {
      clearTimeout(pendingShow);
      pendingShow = 0;
      show();
    }
  }
  else if (d.type === "rax:sheet:leave") { hide(); typeWords(d.words); }
  // 🥀 The guest drew (about once a second, in its own words): the page is
  // not quiet, whatever became of the meter's chain in the guest's window.
  else if (d.type === "rax:sheet:drew") window.acDrew?.();
  else if (d.type === "rax:sheet:place" && /^\/[a-z0-9~/-]{1,48}$/.test(d.path || "")) {
    here = d.path;
    if (historyEntry && location.pathname !== here) history.replaceState(history.state, "", here);
  }
  // ⌘+ / ⌘− / ⌘0 in the world: the prompt's density is the world's pixel
  // size; the reframe sends the new grid back down (framed).
  // Rax already drew the readout. Only change the grid, even if the
  // prompt has returned by the time this message arrives.
  else if (d.type === "rax:sheet:density" && [-1, 0, 1].includes(d.step)) {
    window.acChangeDensity?.(d.step, { readout: false });
  }
});

// 💤 A window in the background: the world under a parked paper keeps
// turning smoothly, capped at rax/client.mjs BACKGROUND_FPS, so several AC
// windows side by side stay alive and cost little (2026-11-08). bios calls `windowFocus` whenever
// document.hasFocus() changes — a window that opened behind another never
// sees a blur event — and only a parked paper rests.
let resting = false;
function rest(on) {
  if (on === resting) return;
  resting = on;
  if (said) post({ type: "rax:sheet", rest: on });
}
function windowFocus(focused) {
  rest(!focused && (state === "parked" || state === "cold"));
}

// 🚪 Another piece has the stage (notepat, a painting): the world under it is
// unseen, so its frame leaves the render tree and the guest stops stepping
// and drawing until the prompt is back. A background window still turns
// (`rest`); a covered one does nothing. bios calls this on every piece load.
let away = false;
function offstage(on) {
  if (on && window.acRaxSheet.profiling) showChart(null);
  if (overGame) { away = !!on; placeCursor(); game("piece", away); return; }
  on = !!on && state !== "open" && state !== "moving";
  if (on === away) return;
  away = on;
  if (blueprint) {
    const s = stage();
    if (s) s.style.opacity = away ? "" : ".76";
  }
  placeCursor();
  stow(away);
  // The loading canvas lives on the body and intercepts clicks. Retire it
  // with the prompt even when the guest hasn't answered yet.
  if (frame && !said) loading(!away);
  // Tell the guest why it is hidden before it decides whether to release
  // a live seat. Restore the same underlay when the prompt comes back.
  if (said) post({ type: "rax:sheet", away, ...(blueprint && { open: false, blueprint: !away }) });
  layWires(); // (back on the prompt)
}

// 🌌 The space outside rax (the uni piece) is paper over the world too. It
// loads the guest while its ship is moored (`ready`), drops into a room when
// the ship lands (`visit`), and has the stage back when the player leaves:
// Escape, the corner block and Back all return to uni, not the prompt.
let visiting = false;
function visit(room) {
  ensure();
  visiting = true;
  offstage(false);
  show(room);
}

// The Mac app reasserts its own cursor on every mouse event; tell it when the
// world hides the pointer, or the two fight and it flickers (2026-11-08).
function nativeCursorHidden(on) {
  try {
    window.webkit?.messageHandlers?.iOSApp?.postMessage(JSON.stringify({ type: "cursor:hidden", body: on }));
  } catch {}
}

// bios reframed: pass the new grid down.
function framed() {
  placeCursor();
  placeLoader();
  if (overGame) game("grid", gameGrid());
  else if (said) post({ type: "rax:sheet", grid: grid() });
}

// 🌗 The prompt's theme (its `dark` / `light` commands can differ from the
// system's): the room under the paper wears the same one.
function theme(value) {
  dark = typeof value === "boolean" ? value : null;
  if (frame) frame.style.background = paper();
  if (loader) loader.style.background = paper();
  if (said && dark !== null) post({ type: "rax:sheet", dark });
}

window.acRaxSheet = {
  // One meter: wherever the Rax world is the prompt's ground, its panel is the meter and AC's own graph is not drawn (2026-12-20, @jeffrey: "can we get rid of the old prompt one i guess / fold them in"; the two overlapped). Over a game that is always, from the first frame and not from the game's first word; on AC's own page, from the moment the world says it draws with WebGPU, before the paper has gone see-through.
  get profiling() { return !away && (overGame || (gameChart && (blueprint || wires))); },
  toggleProfiler() {
    if (overGame) game("toggle-chart");
    else post({ type: "rax:sheet", toggleChart: true });
  },
  // bios changed the density here (⌘± ⌘0, a pad's View and d-pad): over a game, the game keeps it (null: back to its default).
  densityChanged(value) { if (overGame) game("density", value); },
  aim, get traveling() { return state !== "open"; }, get cornerWeight() { return 1 - Math.min(1, y / Math.max(1, innerHeight)); }, popstate, framed, windowFocus, offstage, get up() { return state === "open" || state === "moving"; } }; // (`up`: rax has the screen, and the pad with it)

// Messages from the prompt piece:
//   { action: "warm" }   load the guest on idle
//   { action: "show" }   drop the paper into the world (value: a room to go to)
//   { action: "hide" }   bring the paper back
//   { action: "theme" }  the prompt is dark (true) or light (false)
// And from uni: { action: "ready" } loads the guest, { action: "visit" } drops in (value: a room).
export function raxSheet({ action, value } = {}) {
  // 🪟 This page is in a window in the world (rax/ac-window.mjs): it opens no world of its own.
  if (overGame) {
    if (action === "show" || action === "visit") game("show", value);
    if (action === "warm") game("ready", gameGrid());
    if (action === "entry") { entryVisible = !!value; placeCursor(); }
    if (action === "near") near = value > 1;
    return;
  }
  if (window.frameElement?.dataset?.raxWindow) return;
  // 🖼️ A preview or an icon is nobody: its world would stand in rax as a person (2026-12-25, a render worker's three tabs were "+ 3 others").
  if (action === "warm" && window.acPREVIEW_OR_ICON) return;
  if (action === "warm") warm();
  else if (action === "show") show(value);
  else if (action === "hide") hide();
  else if (action === "ready") {
    // Warm the room for a landing without drawing it behind the flight scene.
    if (!visiting) offstage(true);
    ensure();
  }
  else if (action === "visit") visit(value);
  else if (action === "theme") theme(value);
  // The crosshair's breadth as the pointer nears: the room scales with it.
  else if (action === "caret") caretHome = value;
  else if (action === "caret-lifted" && value?.trip === caretTrip && awaitingCaret) {
    if (value.rect) caretHome = value.rect;
    liftedInk = null;
    if (caretHome && value.pixels?.length === 4 * caretHome.w * caretHome.h) {
      liftedInk = document.createElement("canvas");
      liftedInk.width = caretHome.w; liftedInk.height = caretHome.h;
      const pixels = new Uint8ClampedArray(value.pixels);
      liftedInk.getContext("2d").putImageData(new ImageData(pixels, caretHome.w, caretHome.h), 0, 0);
    }
    cursorInk = "";
    requestAnimationFrame(() => depart(value.trip));
  }
  else if (action === "entry") { entryVisible = !!value; placeCursor(); }
  else if (action === "near") { near = value > 1; placeCursor(); post({ type: "rax:sheet", near: value }); }
}
