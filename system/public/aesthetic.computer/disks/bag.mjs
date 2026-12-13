// bag, 26.07.12
// A "bag" is a curated container of mixed media — pieces, paintings, kidlisp,
// tapes, whatever. Carry it by its handle: type `^reel` (the ^ is the handle,
// the box below holds the bag's name) to open a bag's listing. Bare `bag`
// lists every bag. Tap an item to open it at the right address for its type.
//
// Scrolling matches colors.mjs / chat.mjs: drag (draw → delta.y), two-finger /
// wheel (scroll → e.y), plus inertial fling + spring bounce at the edges, and
// arrow / page keys.
//
// Bags are admin-curated in /aesthetic.computer/bags.json (@jeffrey only for
// now; a user-facing bagging flow can come later without changing this piece).

import { LAK_THEMES, temaTick } from "./common/laklok-tema.mjs";
import { sackPalette } from "./common/sack-palette.mjs";
import { layoutPixelControls, paintPixelDocument } from "../lib/ui/pixel-controls.mjs";

const ROW_H = 24;
let headerH = 22, doc, layout, palette;

// scroll physics (from chat.mjs)
const FRICTION = 0.92;
const MIN_VEL = 0.5;
const BOUNCE_K = 0.15;
const BOUNCE_DAMP = 0.7;
const OVERSCROLL = 60;
const DRAG_THRESH = 5;

const sigils = { piece: "", kidlisp: "$", painting: "#", tape: "!" };
const itemAddress = item => (sigils[item.type] || "") + item.code;

let state = "loading"; // loading | ready | index | error
let bagName = null;
let bag = null; // { title, description, color, items:[] }
let bags = null; // whole map, for index mode
let error = "";

// scroll state (scroll <= 0; 0 = top). Mirrors colors.mjs sign convention.
let scroll = 0;
let scrollVel = 0;
let flinging = false;
let dragging = false;
let dragStart = null;
let contentH = 0; // total content height (set each paint)
let viewH = 0; // scroll viewport height (set each paint)


const minScroll = () => Math.min(0, viewH - contentH); // most-negative scroll
function clampScroll(soft) {
  const min = minScroll();
  const pad = soft ? OVERSCROLL : 0;
  if (scroll > pad) scroll = pad;
  if (scroll < min - pad) scroll = min - pad;
}
function rowAt(x, y) {
  if (y < headerH) return;
  const localY = y - headerH - scroll;
  return layout?.boxes.find(b => b.address && x >= b.x && x < b.x + b.w &&
    localY >= b.y && localY < b.y + b.h);
}

async function load() {
  try {
    const res = await fetch("/aesthetic.computer/bags.json", {cache:"no-cache"});
    if (!res.ok) throw new Error("HTTP " + res.status);
    const data = await res.json();
    bags = data.bags || {};
    if (!bagName) {
      state = "index";
      return;
    }
    const found = bags[bagName];
    if (!found) {
      state = "error";
      error = "no bag named ^" + bagName;
      return;
    }
    bag = found;
    state = "ready";
  } catch (e) {
    state = "error";
    error = String(e?.message || e);
  }
}

function boot({ params, wipe, hud }) {
  palette = sackPalette(LAK_THEMES.himmel);
  wipe(...palette.bg);
  state = "loading"; doc = layout = undefined;
  scroll = scrollVel = 0; flinging = dragging = false; dragStart = null;
  const raw = (params?.[0] || "").replace(/^\^/, "").trim().toLowerCase();
  bagName = raw || null;
  // AC draws the corner label — set it once here so the bag name shows there
  // (and don't redraw it in the piece, or it looks doubled).
  hud?.label?.(bagName ? "^" + bagName : "bag");
  load();
}

// Inertial fling + spring bounce (chat.mjs physics, colors.mjs sign).
function sim({needsPaint}) {
  if (temaTick("himmel", needsPaint)) palette = sackPalette(LAK_THEMES.himmel);
  if (!flinging) return;
  const min = minScroll();
  const out = scroll > 0 || scroll < min;
  if (out) {
    const target = scroll > 0 ? 0 : min;
    const disp = scroll - target;
    scrollVel -= disp * BOUNCE_K;
    scrollVel *= BOUNCE_DAMP;
    scroll += scrollVel;
    if (Math.abs(disp) < 0.5 && Math.abs(scrollVel) < MIN_VEL) {
      scroll = target;
      scrollVel = 0;
      flinging = false;
    }
  } else {
    scrollVel *= FRICTION;
    scroll += scrollVel;
    if (scroll > 0 || scroll < min) scrollVel *= 0.5;
    if (Math.abs(scrollVel) < MIN_VEL) {
      scrollVel = 0;
      flinging = false;
    }
  }
}

function documentLines() {
  if (state === "loading") return [[{ kind: "muted", text: "Opening bag…" }]];
  if (state === "error") return [[{kind: "error", text: error}], [{kind: "button", text: "All bags", address: "^"}]];
  if (state === "index") return Object.entries(bags).flatMap(([name, entry]) => {
    const line = [{kind: "button", text: "^" + name, address: "^" + name},
      {kind: "muted", text: String(entry.items?.length || 0)}];
    return entry.description ? [line, [{kind: "muted", text: entry.description}]] : [line];
  });
  const lines = bag.description ? [[{kind: "muted", text: bag.description}]] : [];
  for (const item of bag.items || []) {
    lines.push([{kind: "link", text: (sigils[item.type] || "") + (item.name || item.code), address: itemAddress(item)}]);
  }
  return lines;
}

function paint(api) {
  headerH = 22 + (api.display?.safeTop || 0);
  if (!doc || doc.state !== state || doc.width !== api.screen.width) {
    doc = { state, width: api.screen.width, em: 9, target: ROW_H, lines: documentLines() };
    layout = layoutPixelControls(api, doc);
  }
  contentH = layout.height;
  viewH = Math.max(1, api.screen.height - headerH);
  paintPixelDocument(api, layout, doc, { scroll: -scroll, focus: null, hover: null }, palette, headerH);
}

function act({ event: e, jump }) {
  if (state === "loading") return;

  if (e.is("touch")) {
    dragStart = { x: e.x, y: e.y };
    dragging = false;
    flinging = false;
    scrollVel = 0;
  }

  // Drag scroll (direct manipulation) — colors.mjs: scroll += delta.y.
  if (e.is("draw")) {
    if (dragStart && !dragging) {
      if (
        Math.abs(e.y - dragStart.y) > DRAG_THRESH ||
        Math.abs(e.x - dragStart.x) > DRAG_THRESH
      )
        dragging = true;
    }
    flinging = false;
    scrollVel = scrollVel * 0.4 + (e.delta?.y || 0) * 0.6; // EMA for fling
    scroll += e.delta?.y || 0;
    clampScroll(true); // soft: allow overscroll while dragging
  }

  // Two-finger / trackpad / wheel — colors.mjs: scroll -= e.y.
  if (e.is("scroll")) {
    flinging = false;
    scroll -= e.y || e.delta?.y || 0;
    clampScroll(false);
  }

  // Keyboard scrolling.
  if (e.is("keyboard:down:arrowdown")) { scroll -= ROW_H; clampScroll(false); }
  if (e.is("keyboard:down:arrowup")) { scroll += ROW_H; clampScroll(false); }
  if (e.is("keyboard:down:pagedown")) { scroll -= viewH; clampScroll(false); }
  if (e.is("keyboard:down:pageup")) { scroll += viewH; clampScroll(false); }

  if (e.is("lift")) {
    if (dragging && Math.abs(scrollVel) > MIN_VEL) {
      flinging = true; // fling with momentum
    } else if (!dragging && dragStart) {
      const hit = rowAt(dragStart.x, dragStart.y); // it was a tap → open it
      if (hit) jump(hit.address);
    }
    dragging = false;
    dragStart = null;
  }
}

export { boot, sim, paint, act };
