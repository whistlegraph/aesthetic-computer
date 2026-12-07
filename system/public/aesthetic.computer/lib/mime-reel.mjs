// 🎞️ Mime Reel
// One AC runtime with live, silent object neighbors. Prepared object instances
// paint while sliding into view and become the active piece without restarting.
// Other pieces retain their captured-frame / poster fallback.
//
// It only runs in a noauth MIME runtime (`?noauth=true&mime=1&reel=1`), so a
// stranger's piece never sees the viewer's session. The prompt's mime sheet
// hosts this runtime in a single frame and owns the trip back to the prompt.
//
//   idle → drag → settle → (waiting → jumping → loading → reveal) → idle
//
// Input belongs to the piece except for a vertical drag. A press is held back
// until it shows what it is: a mostly-vertical move moves the reel, any other
// move, a lift or a still hold (HOLD ms) hands the held events to the piece in
// order. So taps, sideways drags and press-and-hold drawing all reach the card.

import { objectPiece as makeObject, isObjectLisp } from "./object/viewer.mjs?v=live-6";
import { qrcode as qr, ErrorCorrectLevel } from "../dep/@akamfoad/qr/qr.mjs";

const objects = new Map(); // address → prepared module; bounded to nearby cards
const hudFrames = new Map();

// Disk calls this at activation, reusing the exact instance painted in the swipe.
export function objectPiece(source, address) {
  let entry = objects.get(address);
  if (!entry || entry.source !== source) {
    entry = { source, piece: makeObject(source, address) };
    objects.set(address, entry);
  }
  return entry.piece;
}

// Save complete native overlays for revisits and for the outgoing live frame.
export function observe(overlays, screen) {
  if (phase !== "idle" || !cards[index] || !objects.has(cards[index].address)) return;
  const key = cards[index].key;
  let hud = hudFrames.get(key);
  if (!hud) hudFrames.set(key, hud = { layers: [] });
  hud.w = screen.width;
  hud.h = screen.height;
  let count = 0;
  for (const overlay of Object.values(overlays)) {
    const img = overlay?.img;
    if (!img?.pixels) continue;
    let pixels = hud.layers[count]?.img.pixels;
    if (pixels?.length !== img.pixels.length) pixels = new Uint8ClampedArray(img.pixels.length);
    pixels.set(img.pixels); // Disk may transfer or repaint its source after this frame.
    hud.layers[count++] = { ...overlay, img: { ...img, pixels } };
  }
  hud.layers.length = count;
}

const MEDIA = [23, 21, 38, 255]; // mime's dark media colour
const SLOP = 10; // px of movement before a press says what it is
const HOLD = 180; // ms a still press waits before it belongs to the piece
const COMMIT = 0.38; // screens of deliberate travel to commit a card
const FLICK = 0.0009; // screens per ms that also finish a trip...
const FLICK_MIN = 0.06; // ...once it has gone at least this far
const REVEAL = 180; // ms to blend a preview into its first live frames
const GLIDE = 58; // ms time constant of a settle
const LOAD_TIMEOUT = 10000; // a card that never paints still gets revealed
const FRAMES_KEPT = 6;

let send, jump, needsPaint, preload, createPreview;
let hosted = false; // Inside the prompt's mime sheet.
let open = true; // Hosted reels start parked until the sheet opens.

const cards = [];
const seen = new Set();
let page = 0;
let hasMore = true;
let fetching = null;
const seed = Math.floor(Math.random() * 1e9);

let index = -1; // The card on screen; -1 before the first one lands.
let phase = "idle";
let arrival = null; // Loading runs independently of a live card's next gesture.
let trip = 0; // Invalidates jumps queued behind a previous piece load.
let composed = false; // The displayed live preview already contains its HUD.
let offset = 0; // px; > 0 shows the next card coming up from below.
let goal = 0;
let toward = 0; // A settle's direction: 1 next, -1 previous, 0 back home.
let lastStep = 0;
let current = null; // { w, h, pixels }: the image standing in for this card.
let loadSince = 0;
let revealSince = 0;
let gpuPreviewSent = false;
let neighbors = null; // Fixed for one gesture, including its loading handoff.
let revealBacking = null; // One clean frame for the duration of a reveal.
let restore = null; // Clean piece pixels to resume after a cancelled swipe.

let frozen = false; // The next frame is captured as `current` before drawing.
let firstCard = false; // The first card's reveal tells the host we're ready.
let lastW = 0, lastH = 0; // Screen height at the last drawn frame.

let gesture = null; // { mode: "pending" | "reel" | "piece" | "eat", ... }
let wheel = null; // One bounded, reversible drag until release.
let pullNote = 0; // Signed pitch step last sent to the speaker.
let pad = null; // { travel }: a pad's stick is pushing the reel.
let pulling = false; // A downward drag on the first card went to the host.

const frames = new Map(); // card key → { w, h, pixels }, the last frame seen
const posters = new Map(); // card key → pending request or native-size pixels
const warmed = new Set();
let blank = null; // { w, h, pixels } in MEDIA

// 🚪 Called by disk once, when the runtime boots in reel mode.
export function start(options) {
  ({ send, jump, needsPaint, preload, createPreview } = options);
  hosted = options.hosted === true;
  open = !hosted;
  if (hosted) post({ type: "mime:sheet:hello" });
  more().then(() => {
    if (cards.length) go(0, true);
    else post({ type: "mime:sheet:ready" }); // Nothing to show, but not stuck.
  });
}

export function setOpen(on) {
  open = on === true;
  if (!open) {
    gesture = null;
    pad = null;
    if (wheel) endWheel(true);
    else if (phase === "drag") settle(0);
    soundPull(0);
  } else if (index >= 0) at();
}

function post(message) {
  send({ type: "mime:reel", content: message });
}

function at() {
  const card = cards[index];
  if (card && open) post({ type: "mime:sheet:at", permalink: card.permalink, address: card.address });
}

// 📰 The feed, a page at a time. Only cards that run as AC pieces.
function more() {
  if (fetching || !hasMore) return fetching || Promise.resolve();
  fetching = fetch("/api/mime?feed=1&page=" + page + "&seed=" + seed)
    .then((r) => (r.ok ? r.json() : Promise.reject(new Error(r.status))))
    .then((data) => {
      page += 1;
      hasMore = data.hasMore === true;
      for (const post of data.recent || []) {
        const card = toCard(post);
        if (!card || seen.has(card.key)) continue;
        seen.add(card.key);
        cards.push(card);
      }
      if (index >= 0) warm();
    })
    .catch((err) => {
      console.warn("🎞️ Reel: feed unavailable", err);
      hasMore = false;
    })
    .finally(() => (fetching = null));
  return fetching;
}

const ADDRESS =
  /^(\$?[A-Za-z0-9_-]{1,64}|@[A-Za-z0-9_.-]{1,64}\/[A-Za-z0-9_-]{1,100})$/;

function toCard(post) {
  const media = post?.media;
  if (!media || typeof media.code !== "string") return null;
  let address, poster = null, label;
  if (media.kind === "kidlisp") {
    address = "$" + media.code;
    poster = encodeURIComponent(address);
    label = "$" + media.code;
  } else if (media.kind === "piece") {
    // A registered piece runs at its handle address, which rides in the URL.
    address = media.code;
    try {
      const home = new URL(media.url || "", "https://aesthetic.computer");
      if (home.origin === "https://aesthetic.computer" && home.pathname.length > 1)
        address = decodeURIComponent(home.pathname.slice(1));
    } catch {}
    label = address;
  } else return null; // Video, docs, packs and replays stay on mime.ac.
  if (!ADDRESS.test(address)) return null;
  const title = media.title && media.title !== label ? label + " · " + media.title : label;
  return {
    key: post.code,
    permalink: post.code,
    address,
    poster,
    caption: title + (post.name ? "  " + post.name : ""),
  };
}

// 🧭 Put card `i` on screen.
function go(i, first = false, preview = null) {
  const card = cards[i];
  if (!card) return;
  if (!first && open && i !== index) post({ type: "mime:sheet:turn", direction: Math.sign(i - index) });
  index = i;
  offset = goal = 0;
  toward = 0;
  phase = "waiting"; // Until disk can take the jump (a load may be in flight).
  arrival = "waiting";
  const ticket = ++trip;
  loadSince = performance.now();
  current = preview || imageFor(card, current?.w, current?.h) || current;
  neighbors = null;
  warm();
  if (cards.length - i < 4) more();
  at();
  jump(card.address, () => {
    if (ticket !== trip) return false;
    arrival = "jumping";
    if (phase === "waiting") phase = "jumping";
    return true;
  });
  needsPaint();
  if (first) firstCard = true;
}

// Disk calls this when a piece load swaps in its module.
export function loadStarted() {
  if (arrival !== "jumping") return;
  arrival = "loading";
  if (phase === "jumping") phase = "loading";
}

function reveal(screen) {
  if (screen?.pixels && sized(current, screen.width, screen.height)) {
    // Keep the exact displayed preview, including its AC caption.
    current = { w: screen.width, h: screen.height, pixels: new Uint8ClampedArray(screen.pixels) };
    phase = "reveal";
    revealSince = performance.now();
    gpuPreviewSent = false;
  } else {
    phase = "idle";
    current = null;
  }
  if (firstCard) {
    firstCard = false;
    post({ type: "mime:sheet:ready" });
  }
  needsPaint();
}

// 🖼️ Images that stand in for a card.
function remember(card, frame) {
  if (!card || !frame?.pixels) return;
  frames.delete(card.key);
  frames.set(card.key, {
    w: frame.w, h: frame.h, pixels: frame.pixels,
  });
  while (frames.size > FRAMES_KEPT) frames.delete(frames.keys().next().value);
}

function imageFor(card, w, h) {
  if (!card || !w || !h) return null;
  const frame = frames.get(card.key);
  if (frame && frame.w === w && frame.h === h) return frame;
  return sized(posters.get(card.key)?.image, w, h);
}

// Ask the oven for the same pixel grid the piece will run on. A square grab
// scaled to cover this rectangle changes the camera at the loading handoff.
function warmPoster(card) {
  const w = lastW, h = lastH;
  if (!card?.poster || posters.has(card.key) || objects.has(card.address) ||
      typeof createImageBitmap !== "function" || Math.min(w, h) < 32 || Math.max(w, h) > 1000) return;
  const request = {};
  posters.set(card.key, request);
  fetch(`https://oven.aesthetic.computer/grab/png/${w}/${h}/${card.poster}`)
    .then(response => response.ok ? response.blob() : Promise.reject())
    .then(blob => createImageBitmap(blob))
    .then(bitmap => {
      try {
        if (posters.get(card.key) !== request || bitmap.width !== w || bitmap.height !== h) return;
        const ctx = new OffscreenCanvas(w, h).getContext("2d");
        ctx.drawImage(bitmap, 0, 0);
        request.image = { w, h, pixels: ctx.getImageData(0, 0, w, h).data };
      } finally { bitmap.close(); }
    })
    .catch(() => {});
}

function warm() {
  // Fill disk's source cache without booting extra runtimes.
  for (const i of [index + 1, index + 2, index + 3, index + 4]) {
    const card = cards[i];
    if (!preload || !card || (warmed.has(card.key) && (objects.has(card.address) || !card.object))) continue;
    warmed.add(card.key);
    Promise.resolve().then(() => preload(card.address)).then(source => {
      if (isObjectLisp(source) && cards.slice(Math.max(0, index - 1), index + 5).includes(card)) {
        card.object = true;
        objectPiece(source, card.address);
      }
    }).catch(() => warmed.delete(card.key));
  }
  const nearby = new Set(cards.slice(Math.max(0, index - 2), index + 6).map(card => card.key));
  const addresses = new Set(cards.slice(Math.max(0, index - 2), index + 6).map(card => card.address));
  for (const address of objects.keys()) if (!addresses.has(address)) objects.delete(address);
  for (const key of hudFrames.keys()) if (!nearby.has(key)) hudFrames.delete(key);
  for (const key of posters.keys()) if (!nearby.has(key)) posters.delete(key);
  for (const i of [index, index - 1, index + 1, index + 2]) warmPoster(cards[i]);
}

function blankFor(w, h) {
  if (blank?.w === w && blank?.h === h) return blank;
  const pixels = new Uint8ClampedArray(w * h * 4);
  for (let i = 0; i < pixels.length; i += 4) pixels.set(MEDIA, i);
  return (blank = { w, h, pixels, blank: true });
}

// ✋ Pens. Return true when the reel keeps the event (it may hand it on later).
export function pen(data, dispatch) {
  if (!open || index < 0) return false;
  const name = data.name;
  if (name !== "touch" && name !== "draw" && name !== "lift") return false;
  const now = performance.now();
  if (!data.isPrimary) {
    // A second finger means the piece: hand over a press still deciding.
    if (gesture?.mode === "pending") return handOver(dispatch), false;
    return gesture?.mode === "reel" || gesture?.mode === "eat";
  }

  if (name === "touch") {
    wheel = null;
    if (phase === "settle" && toward && neighbors?.has(toward))
      go(index + toward, false, neighbors.get(toward));
    if (phase === "drag" || phase === "settle") {
      // Catch the reel mid-glide.
      gesture = { mode: "reel", y0: data.y + offset, samples: [[now, data.y]] };
      phase = "drag";
      toward = 0;
      return true;
    }
    if (phase !== "idle" && !canSwipePreview()) {
      gesture = { mode: "eat" }; // A static preview cannot accept piece input yet.
      return true;
    }
    gesture = { mode: "pending", x0: data.x, y0: data.y, t0: now, held: [data] };
    return true;
  }

  if (!gesture) return false;

  if (gesture.mode === "piece" || gesture.mode === "eat") {
    const eat = gesture.mode === "eat";
    if (name === "lift") gesture = null;
    return eat;
  }

  if (gesture.mode === "pending") {
    gesture.held.push(data);
    const dx = data.x - gesture.x0, dy = data.y - gesture.y0;
    if (name === "lift") return handOver(dispatch, true);
    if (Math.abs(dy) > SLOP && Math.abs(dy) > Math.abs(dx) * 1.4) {
      engage(data, now, dispatch);
      return true;
    }
    if (Math.hypot(dx, dy) > SLOP) return handOver(dispatch);
    return true;
  }

  // mode === "reel"
  if (name === "draw") {
    gesture.samples.push([now, data.y]);
    while (gesture.samples.length > 2 && now - gesture.samples[0][0] > 100)
      gesture.samples.shift();
    if (gesture.pull) return true; // The host follows this one itself.
    follow(gesture.y0 - data.y);
    return true;
  }
  if (name === "lift") {
    const g = gesture;
    gesture = null;
    if (g.pull) return true; // Bios ends the pull from its own pointerup.
    const [t0, y0] = g.samples[0], [t1, y1] = g.samples.at(-1);
    const v = now - t1 <= 100 && t1 > t0 ? (y0 - y1) / (t1 - t0) : 0;
    release(v);
    return true;
  }
  return true;
}

function handOver(dispatch, ended = false) {
  if (arrival) {
    gesture = ended ? null : { mode: "eat" };
    return true; // Never deliver taps to the outgoing piece while loading.
  }
  const held = gesture.held;
  gesture = ended ? null : { mode: "piece" };
  for (const e of held) dispatch(e);
  return true;
}

function engage(data, now, dispatch) {
  const g = gesture;
  const downward = data.y > g.y0; // Pulling the previous card down.
  if (downward && index === 0 && hosted) {
    gesture = { mode: "reel", pull: true, samples: [[now, data.y]] };
    post({ type: "mime:sheet:pull", start: true });
    return;
  }
  gesture = { mode: "reel", y0: g.y0, samples: [[g.t0, g.y0], [now, data.y]] };
  composed = phase !== "idle";
  phase = "drag";
  toward = 0;
  frozen = true;
  follow(g.y0 - data.y);
}

// Where the reel wants to be, bounded by the cards that exist.
function follow(next) {
  const h = lastH || 1;
  let o = next;
  if (o < 0 && index === 0) o *= 0.3; // Nothing above: rubber band.
  if (o > 0 && index === cards.length - 1) o *= 0.3;
  goal = Math.max(-h, Math.min(h, o));
  offset = goal; // A finger is followed exactly.
  soundPull(Math.round(offset / h * 16)); // Follow input even when a paint is late.
  needsPaint();
}

function release(v = 0) {
  const h = lastH || 1;
  const frac = offset / h;
  let dir = 0;
  if (Math.abs(frac) >= COMMIT) dir = Math.sign(frac);
  else if (Math.abs(v / h) > FLICK && Math.abs(frac) > FLICK_MIN && Math.sign(v) === Math.sign(frac))
    dir = Math.sign(frac);
  if (dir > 0 && !cards[index + 1]) dir = 0;
  if (dir < 0 && !cards[index - 1]) dir = 0;
  settle(dir);
}

function settle(dir) {
  soundPull(0);
  toward = dir;
  goal = dir * (lastH || 1);
  phase = "settle";
  lastStep = performance.now();
  needsPaint();
}

// The scrolling document sends displacement and its native gesture end.
export function scroll(content) {
  if (!open || index < 0) return false;
  const dy = content?.y || 0, dx = content?.x || 0;
  if (content?.end) {
    endWheel(content.cancel === true);
    if (hosted) post({ type: "mime:sheet:wheel", end: true, cancel: content.cancel === true });
    return true;
  }
  if (!dy || Math.abs(dx) > Math.abs(dy)) return false;
  if (gesture || pad) return true;
  if (arrival && !canSwipePreview()) return true;
  const h = lastH || 1;
  if (!wheel) {
    if (dy < 0 && index === 0 && !offset) {
      if (hosted) post({ type: "mime:sheet:wheel", dy: -dy });
      return true;
    }
    if (phase === "settle" && toward === Math.sign(dy) && sized(neighbors?.get(toward), lastW, lastH)) {
      // Move the origin to the incoming card without moving either image.
      const dir = toward, previous = current, position = offset - dir * h;
      go(index + dir, false, neighbors.get(dir));
      neighbors = neighborImages(lastW, h);
      neighbors.set(-dir, previous);
      offset = position;
    } else if (phase !== "drag" && phase !== "settle") {
      composed = phase !== "idle";
      frozen = true;
    }
    wheel = { travel: offset };
    phase = "drag";
    toward = 0;
  }
  wheel.travel = Math.max(-h, Math.min(h, wheel.travel + dy));
  follow(wheel.travel);
  return true;
}

function endWheel(cancel = false) {
  if (!wheel) return;
  wheel = null;
  const dir = Math.sign(offset);
  settle(!cancel && cards[index + dir] && Math.abs(offset) >= lastH / 2 ? dir : 0);
}

// 🎮 A pad's stick pushes the reel as a finger that never lifts would: `dy` is
// this tick's travel in screens (> 0 brings the next card up), `end` the stick
// back at rest. The nearest card settles on release. While held, the stick controls the whole trip.
export function stick(content) {
  if (!open || index < 0) return;
  if (content?.end) {
    if (!pad) return;
    pad = null;
    if (phase === "drag") release(0);
    return;
  }
  const h = lastH || 1, dy = (content?.dy || 0) * h;
  if (gesture || wheel) return void (pad = null); // A finger or a wheel has it.
  if (!dy) return;
  if (phase === "settle" && toward) return; // A card is turning: let it land.
  if ((phase === "waiting" || phase === "jumping" || phase === "loading") && !canSwipePreview()) return;
  if (!pad) {
    if (dy > 0 && index === cards.length - 1 && phase !== "settle") return;
    if (dy < 0 && index === 0 && phase !== "settle") {
      if (hosted) post({ type: "mime:sheet:stick-home", dy: dy / h });
      return;
    }
    pad = { travel: phase === "settle" ? offset : 0 };
    if (phase !== "drag" && phase !== "settle") {
      composed = phase !== "idle";
      frozen = true;
    }
    phase = "drag";
    toward = 0;
  }
  const travel = pad.travel + dy;
  if (hosted && index === 0 && travel < 0) {
    pad = null;
    follow(0);
    settle(0);
    post({ type: "mime:sheet:stick-home", dy: travel / h });
    return;
  }
  pad.travel = Math.max(index === 0 ? 0 : -h, Math.min(index === cards.length - 1 ? 0 : h, travel));
  follow(pad.travel);
  if (Math.abs(offset) >= h) {
    pad = null;
    release(0);
  }
}

// ⌨️ Page Up / Page Down step a card; every other key belongs to the piece.
export function key(data) {
  if (!open || index < 0 || !data.name?.startsWith("keyboard:down")) return false;
  const k = data.key;
  if (k !== "PageDown" && k !== "PageUp") return false;
  if (phase !== "idle" && !canSwipePreview()) return true;
  const dir = k === "PageDown" ? 1 : -1;
  if (dir < 0 && index === 0) {
    if (hosted) post({ type: "mime:sheet:back" });
    return true;
  }
  if (!cards[index + dir]) return true;
  composed = phase !== "idle";
  frozen = true;
  phase = "settle";
  toward = dir;
  goal = dir * (lastH || 1);
  lastStep = performance.now();
  needsPaint();
  return true;
}

// 🎨 Per frame. `hold` says whether the piece's own paint should be skipped
// and the reel drawn instead; disk calls it before painting.
function canSwipePreview() {
  return current !== null; // A cold card can keep sliding while its source arrives.
}

export function busy() {
  return phase !== "idle" || frozen;
}

function setSize(w, h) {
  if (!w || !h || (w === lastW && h === lastH)) return;
  lastW = w;
  lastH = h;
  posters.clear();
  if (index >= 0) warm();
}

export function hold(pieceReady, screen) {
  setSize(screen?.width, screen?.height);
  if (restore && screen?.pixels) {
    if (restore.w === screen.width && restore.h === screen.height) screen.pixels.set(restore.pixels);
    restore = null;
  }
  if (gesture?.mode === "pending" && performance.now() - gesture.t0 > HOLD)
    gesture.timedOut = true; // Handed over by `tick` before the next pens.
  if (arrival === "loading" && pieceReady) {
    arrival = null;
    if (phase === "loading") {
      reveal(screen);
      return false;
    }
  }
  if ((phase === "waiting" || phase === "jumping" || phase === "loading") &&
      performance.now() - loadSince > LOAD_TIMEOUT) {
    arrival = null;
    reveal(screen);
    return false;
  }
  return (phase !== "idle" && phase !== "reveal") || frozen;
}

// Disk calls this at the top of each frame's pens, to hand over a press that
// has been held still long enough.
export function tick(dispatch, pending = []) {
  // A slow render must not turn a queued swipe into a stationary hold.
  if (pending.some(e => e.isPrimary && (e.name === "draw" || e.name === "lift"))) return;
  if (gesture?.mode === "pending" &&
      (gesture.timedOut || performance.now() - gesture.t0 > HOLD))
    handOver(dispatch);
}

export function draw($, overlays = {}) {
  const { screen } = $;
  const w = screen.width, h = screen.height, px = screen.pixels;
  if (!px || !w || !h) return;
  setSize(w, h);

  if (phase === "reveal") {
    // Let the piece paint normally, then blend complete AC frames so its HUD
    // appears with the artwork. Restore its clean backing before the next paint.
    if (!sized(revealBacking, w, h)) revealBacking = { w, h, pixels: new Uint8ClampedArray(px.length) };
    revealBacking.pixels.set(px);
    restore = revealBacking;
    const live = { w, h, pixels: px };
    for (const overlay of Object.values(overlays)) composite(live, overlay);
    const t = Math.min(1, (performance.now() - revealSince) / REVEAL);
    const amount = t * t * (3 - 2 * t);
    if (($.gpuFrame?.sent || $.webgpu?.enabled) && sized(current, w, h)) {
      // The live picture is on a separate GPU canvas. Give BIOS the native
      // preview once and let the display compositor fade it over that surface.
      overlays.reelGpuReveal = { opacity: 1 - amount };
      if (!gpuPreviewSent) overlays.reelGpuReveal.pixels = current.pixels;
      gpuPreviewSent = true;
    } else if (sized(current, w, h)) {
      gpuPreviewSent = false;
      const incoming = Math.round(amount * 256), outgoing = 256 - incoming;
      const preview = current.pixels;
      if (!incoming) px.set(preview);
      else if (outgoing) {
        for (let i = 0; i < px.length; i++) px[i] = (preview[i] * outgoing + px[i] * incoming + 128) >> 8;
      }
    }
    consume(overlays);
    if (t === 1) { phase = "idle"; current = null; revealBacking = null; }
    needsPaint();
    return;
  }

  if (frozen) {
    revealBacking = null;
    frozen = false;
    // A second flick can adopt a neighbor before the previous slide lands.
    // The screen still contains strips of two cards; go() kept the complete one.
    if (!(composed && arrival && sized(current, w, h))) {
      const backing = composed ? null : { w, h, pixels: new Uint8ClampedArray(px) };
      current = { w, h, pixels: new Uint8ClampedArray(px), backing };
    }
    // BIOS normally paints these after the piece. Freeze them into the same
    // screen before moving it, then suppress the stationary copies below.
    if (!composed) for (const overlay of Object.values(overlays)) composite(current, overlay);
    composed = false;
    if (!arrival) remember(cards[index], current);
    neighbors = neighborImages(w, h);
  }

  if (phase === "settle") {
    const now = performance.now();
    const dt = Math.min(64, now - lastStep);
    lastStep = now;
    goal = toward * h;
    const gap = goal - offset;
    offset = Math.abs(gap) < 1 ? goal : offset + gap * (1 - Math.exp(-dt / GLIDE));
  }

  // Only neighbors ready when the gesture began can turn live: a late fetch
  // must not replace a poster halfway through a swipe.
  const o = Math.round(offset);
  if (Math.abs(o) < h && (current?.live || ((phase === "drag" || phase === "settle") && objects.has(cards[index]?.address)))) {
    const live = liveFor(cards[index], w, h, current);
    if (live) current = { ...live, backing: current?.backing };
  }
  const dir = Math.sign(o);
  if (neighbors?.get(dir)?.live) {
    const live = liveFor(cards[index + dir], w, h, neighbors.get(dir));
    if (live) neighbors.set(dir, live);
  }
  const here = sized(current, w, h) || imageFor(cards[index], w, h) || blankFor(w, h);
  blit(px, w, h, here, -o);
  const next = sized(neighbors?.get(1), w, h) || blankFor(w, h);
  const previous = sized(neighbors?.get(-1), w, h) || blankFor(w, h);
  if (o > 0) blit(px, w, h, next, h - o);
  if (o < 0) blit(px, w, h, previous, -h - o);

  caption($, cards[index], -o, h, here);
  if (o > 0) caption($, cards[index + 1], h - o, h, next);
  if (o < 0) caption($, cards[index - 1], -h - o, h, previous);
  if (phase === "drag" || phase === "settle") {
    // A short stitch at each edge rides the seam. It brightens past halfway
    // and disappears when the two cards no longer share the screen.
    if (o && Math.abs(o) < h) {
      const seam = o > 0 ? h - o : -o;
      const length = Math.min(w >> 1, 2 + Math.round(5 * Math.sin(Math.PI * Math.abs(o) / h)));
      const color = Math.abs(o) >= h / 2 ? [255, 220, 145, 255] : [166, 193, 225, 255];
      for (let x = 0; x < length; x++) {
        px.set(color, (seam * w + x) * 4);
        px.set(color, (seam * w + w - 1 - x) * 4);
      }
    }
  }
  // The translated image already owns these layers, even on the frame that
  // settles or starts loading. BIOS must not paint another HUD over it.
  consume(overlays);

  if (phase === "settle" && offset === goal) {
    if (toward === 0) {
      phase = arrival || "idle";
      restore = current?.backing || null;
      if (!arrival) current = null;
      neighbors = null;
      needsPaint();
    } else {
      const next = index + toward;
      const preview = sized(neighbors?.get(toward), w, h) || blankFor(w, h);
      go(next, false, preview);
    }
  } else if (phase !== "idle") needsPaint();
}

function soundPull(step) {
  if (pullNote === step) return;
  pullNote = step;
  post({ type: "mime:sheet:tension", step });
}

function neighborImages(w, h) {
  return new Map([-1, 1].map(dir => {
    const card = cards[index + dir];
    // Pin eligibility now, render only when this side becomes visible.
    const frame = imageFor(card, w, h) || blankFor(w, h);
    return [dir, objects.has(card?.address) ? { ...frame, live: true } : frame];
  }));
}

function sized(image, w, h) {
  return image && image.w === w && image.h === h ? image : null;
}

// Copy a full-width image into the screen with its top edge at `top`.
function blit(px, w, h, image, top) {
  const y0 = Math.max(0, top), y1 = Math.min(h, top + h);
  if (y1 <= y0) return;
  const row = w * 4;
  px.set(image.pixels.subarray((y0 - top) * row, (y1 - top) * row), y0 * row);
}

function caption($, card, top, h, image) {
  if (!card || top >= h || top + h <= 0) return;
  if (image && !image.blank) return; // Captured HUD travels with its frame; posters need no extra label.
  // Anchor to the card, never clamp its label to the viewport edge.
  const y = top + h - 18;
  if (y < 0 || y >= h) return;
  $.ink(0, 0, 0, 160).write(card.caption, { x: 7, y: y + 1 });
  $.ink(255, 255, 255).write(card.caption, { x: 6, y });
}

function consume(overlays) {
  for (const [name, overlay] of Object.entries(overlays)) {
    if (overlay?.img?.pixels) delete overlays[name];
  }
}

// Composite a raster HUD layer at its normal AC coordinates. Do not mutate
// its source buffer: the runtime may cache it for later frames.
function composite(frame, overlay) {
  const image = overlay?.img;
  if (!image?.pixels || !Number.isFinite(overlay.x) || !Number.isFinite(overlay.y)) return;
  const x = Math.round(overlay.x), y = Math.round(overlay.y);
  const alpha = Math.max(0, Math.min(1, overlay.opacity ?? 1));
  for (let sy = Math.max(0, -y); sy < Math.min(image.height, frame.h - y); sy++) {
    for (let sx = Math.max(0, -x); sx < Math.min(image.width, frame.w - x); sx++) {
      const src = (sy * image.width + sx) * 4, dst = ((sy + y) * frame.w + sx + x) * 4;
      const a = image.pixels[src + 3] / 255 * alpha;
      if (!a) continue;
      const b = frame.pixels[dst + 3] / 255 * (1 - a), out = a + b;
      for (let c = 0; c < 3; c++) frame.pixels[dst + c] = (image.pixels[src + c] * a + frame.pixels[dst + c] * b) / out;
      frame.pixels[dst + 3] = out * 255;
    }
  }
}

// Render only visible model neighbors. The same renderer, camera and animation
// clock are used by the active piece; no second runtime or audio is booted.
function liveFor(card, w, h, previous) {
  const entry = objects.get(card?.address);
  if (!entry || !createPreview) return null;
  const paint = sized(previous, w, h)?.paint || createPreview(w, h);
  const rendered = paint(api => {
    entry.piece.paint(api);
    const saved = hudFrames.get(card.key);
    if (saved?.w === w && saved.h === h) {
      const frame = { w, h, pixels: api.screen.pixels };
      for (const overlay of saved.layers) composite(frame, overlay);
    } else {
      // The active corner label uses the default font_1, already loaded by disk.
      api.ink(230, 232, 240).write(card.address, { x: 6, y: 10 }, undefined, undefined, false);
      const badge = entry.qr ||= qrImage(card.address);
      const x0 = w - badge.width - 5, y0 = h - badge.height - 6;
      api.paste(badge, x0, y0);
      const tw = card.address.length * 4;
      api.ink("black").box(w - tw - 6, y0 - 9, tw + 2, 9);
      api.ink("white").write(card.address, { x: w - tw - 5, y: y0 - 9 }, undefined, undefined, false, "MatrixChunky8");
    }
  });
  return rendered?.pixels ? { w, h, pixels: rendered.pixels, live: true, paint } : null;
}

// The address never changes. Paste its opaque badge as one image each frame.
function qrImage(address) {
  const rows = qr("https://aesthetic.computer/" + address, { errorCorrectLevel: ErrorCorrectLevel.M }).modules;
  const size = rows.length, pixels = new Uint8ClampedArray(size * size * 4);
  for (let y = 0; y < size; y++) for (let x = 0; x < size; x++) {
    const i = (y * size + x) * 4;
    pixels.fill(rows[y][x] ? 0 : 255, i, i + 3);
    pixels[i + 3] = 255;
  }
  return { width: size, height: size, pixels };
}
