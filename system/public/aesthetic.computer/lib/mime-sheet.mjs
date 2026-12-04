// 🎭 Mime Sheet
// The prompt as the first post of the mime feed. This page is the host: it
// keeps a same-origin frame of the mime reel (the guest) parked below
// the screen, and one engine moves both ways. A single number, the feed's top
// edge on screen, places the frame there and the prompt a screen above it,
// written in the same frame, so the two never drift apart.
//
// Down:  a curtain swipe (`grab` from the prompt piece), two-finger scroll or
//        the down arrow on the prompt.
// Up:    the guest, sitting on its first card at the top of its own scroll,
//        forwards pulls, wheel deltas and the up arrow (`pull`, `wheel`, `back`).
// Both:  follow the input, then settle on release: past half the screen the
//        trip finishes, anything less eases back to where it was. No flicks,
//        no notches that jump: the sheet is wherever the input brought it.
//
//   cold → parked → moving → open → moving → parked
//
// The prompt's loop pauses the moment the sheet starts moving and resumes
// only once it is home again, so the slide spends the main thread on the
// slide. The guest also holds its frame during the trip. It stays promoted
// while parked (translated
// a screen down), so its first appearance costs no paint. The address bar
// follows the card's piece address and Back closes.

import { sheetPointer } from "./sheet-pointer.mjs?v=viewport-2";

const MEDIA = "#171526"; // mime's dark media colour, behind a guest still loading
// The guest is the mime reel: the whole feed as one noauth AC runtime, cards
// swiped between inside it (lib/mime-reel.mjs). localStorage "mime-classic"
// set to "1" brings back the DOM feed (/mime/?embed=prompt), which speaks the
// same protocol.
const GUEST = (() => {
  try {
    if (localStorage.getItem("mime-classic") === "1") return "/mime/?embed=prompt";
  } catch {}
  return "/mime-reel?noauth=true&mime=1&reel=1&nogap=true&nosource=true";
})();
const COMMIT = 0.5; // of the screen: the halfway line decides, nothing else

let frame;
let state = "cold"; // cold | parked | moving | open
// Every change of state is told to the page, so the rax sheet can hide its
// crosshair while the feed is off its slot (it belongs to the curtain alone).
function setState(next) {
  if (next === state) return;
  state = next;
  dispatchEvent(new CustomEvent("ac:mime-sheet", { detail: { up: next === "moving" || next === "open" } }));
}
let pausedLoop = false;
const followPointer = sheetPointer();
let historyEntry = false; // We pushed a /mime/?p= entry for the open sheet.
let swallowPop = false;
let lastAddress = null;
let promptTitle = null;
let lastPermalink = null; // The guest's card on screen, as last announced.
const reelGuest = GUEST.startsWith("/mime-reel?");
let entryMethod = "prompt_key";
let trackingOpen = false;
let armed = false; // The prompt says its curtain is up and empty.

const post = (message) =>
  frame?.contentWindow?.postMessage(message, location.origin);
// 📏 Every word to the guest about the sheet carries the prompt's density, so
// the feed is drawn in the pixels of the screen it slides up under.
const sheet = (message) =>
  post({ type: "mime:sheet", ...message, density: window.acDensity?.() });
const stage = () => document.getElementById("aesthetic-computer");

function ensure() {
  if (frame) return frame;
  frame = document.createElement("iframe");
  frame.src = GUEST;
  frame.title = "mime";
  frame.allow = "autoplay; fullscreen; clipboard-write";
  Object.assign(frame.style, {
    position: "fixed",
    inset: "0",
    width: "100%",
    height: "100%",
    border: "0",
    zIndex: "1000",
    background: MEDIA, // Never white; transparent once the guest is ready.
    colorScheme: "normal", // Matching schemes keep the frame see-through.
    transform: "translateY(100%)",
    willChange: "transform", // Promoted from the start: rastered before any swipe.
    // Parked means unseen, not only out of frame: the feed's first card has
    // flashed full-screen over the prompt while the page loads or leaves.
    // Opacity keeps the layer rastered, so showing it is still free.
    opacity: "0",
    pointerEvents: "none",
  });
  document.body.append(frame);
  setState("parked");
  return frame;
}

function warm() {
  if (frame) return;
  const go = () => ensure();
  if (window.requestIdleCallback) requestIdleCallback(go, { timeout: 4000 });
  else setTimeout(go, 1500);
}

// 🔁 The prompt sleeps while the feed covers it.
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

// 🧭 History: an open sheet is one entry; Back closes it.
function enterHistory() {
  const url = lastAddress ? "/" + lastAddress
    : "/mime/" + (lastPermalink ? "?p=" + encodeURIComponent(lastPermalink) : "");
  if (lastAddress) document.title = lastAddress;
  if (!historyEntry) {
    history.pushState({ acMimeSheet: true }, "", url);
    historyEntry = true;
  } else history.replaceState({ acMimeSheet: true }, "", url);
}
function leaveHistory() {
  if (!historyEntry) return;
  historyEntry = false;
  swallowPop = true;
  history.back();
}

// Called first by bios's popstate handler; true means the sheet took it.
function popstate(e) {
  if (swallowPop) {
    swallowPop = false;
    return true;
  }
  if (state === "open" || (state === "moving" && toward === 0)) {
    historyEntry = false;
    settle(innerHeight);
    return true;
  }
  if (e?.state?.acMimeSheet) {
    historyEntry = true; // Forward into a sheet entry: open it again.
    entryMethod = "prompt_history";
    settle(0);
    return true;
  }
  return false;
}

// 📐 One position for both: the feed's top edge at `y`, the prompt above it.
// Live input follows the finger on the next frame. Only release eases out.
let y = innerHeight;
let goal = innerHeight;
let toward = null; // A settle in flight: 0 (open) or innerHeight (home).
let loop = 0;
let glides = [];

function write() {
  const s = stage();
  frame.style.transform = `translateY(${y}px)`;
  if (s) s.style.transform = y >= innerHeight ? "" : `translateY(${y - innerHeight}px)`;
  window.acMeterPaint?.();
}

function still() {
  cancelAnimationFrame(loop);
  loop = 0;
  if (glides.length) {
    // Pick up the composited position if a wheel or stick interrupts the glide.
    y = goal = frame.getBoundingClientRect().top;
    for (const animation of glides) animation.cancel();
    glides = [];
    write();
  }
}

function follow(next) {
  goal = Math.max(0, Math.min(innerHeight, next));
  if (!loop) loop = requestAnimationFrame(() => {
    loop = 0;
    y = goal;
    write();
  });
}

// Begin moving from wherever things are, a glide in progress included.
function begin() {
  const f = ensure();
  still();
  if (trackingOpen) window.acAccountActivity?.feedSample(null, false);
  if (state === "parked") {
    promptTitle = document.title;
    y = goal = innerHeight;
  }
  sheet({ open: true, playing: false });
  f.style.opacity = "1"; // Seen from the first pixel of the trip.
  setState("moving");
  toward = null;
  pausePrompt(); // The last frame rides along; the loop is back at home().
  const s = stage();
  if (s) s.style.willChange = "transform";
}

// Glide to 0 (open) or innerHeight (home) from wherever the sheet is now.
function settle(target) {
  stickTrip = false;
  const f = ensure();
  if (state === "parked" && target === 0) begin();
  else if (state === "open" && target === innerHeight) begin();
  // Include the last sample even when release arrives before the next paint.
  still();
  y = goal;
  write();
  setState("moving");
  toward = target;
  f.style.pointerEvents = "none";
  const finish = () => {
    y = goal = target;
    write();
    toward = null;
    target === 0 ? opened() : home();
  };
  const distance = Math.abs(target - y) / innerHeight;
  if (distance < 0.001 || matchMedia("(prefers-reduced-motion: reduce)").matches) return finish();
  const timing = { duration: 160 + 200 * Math.sqrt(distance), fill: "forwards", easing: "cubic-bezier(.22,.68,.12,1)" };
  const animate = (el, offset) => el.animate([y, target].map(at => ({
    transform: `translateY(${at - offset}px)`,
  })), timing);
  const slide = animate(f, 0);
  const s = stage();
  glides = s ? [slide, animate(s, innerHeight)] : [slide];
  slide.onfinish = () => {
    if (glides[0] !== slide) return;
    const finished = glides;
    glides = [];
    finish();
    for (const animation of finished) animation.cancel();
  };
}

function opened() {
  if (!trackingOpen) {
    trackingOpen = true;
    window.acAccountActivity?.feedOpen(entryMethod);
  }
  setState("open");
  sheet({ open: true, playing: true });
  write();
  pausePrompt();
  enterHistory();
  // The prompt's glaze (now see-through over the curtain) must not tint the
  // open feed: it rests until the sheet is home.
  const gz = document.querySelector('canvas[data-type="glaze"]');
  if (gz) gz.style.visibility = "hidden";
  meterGuest();
  frame.style.pointerEvents = "auto";
  frame.contentWindow?.focus();
}

// 📊 The Mac app's frame meter counts the piece's painted frames, which stop
// while the loop sleeps under the sheet. Over mime the frames on screen are
// the guest's: count its animation frames instead, so the meter reads the
// feed rather than zero.
function meterGuest() {
  const guest = frame.contentWindow;
  if (!guest || !window.acMeterPaint) return;
  const tick = () => {
    if (state !== "open") return;
    window.acMeterPaint();
    guest.requestAnimationFrame(tick);
  };
  guest.requestAnimationFrame(tick);
}

function home() {
  if (promptTitle !== null) document.title = promptTitle;
  const gz = document.querySelector('canvas[data-type="glaze"]');
  if (gz) gz.style.visibility = "";
  if (trackingOpen) window.acAccountActivity?.feedClose("prompt");
  trackingOpen = false;
  setState("parked");
  still();
  y = goal = innerHeight;
  Object.assign(frame.style, {
    transform: "translateY(100%)",
    opacity: "0",
    pointerEvents: "none",
  });
  const s = stage();
  if (s) Object.assign(s.style, { transform: "", willChange: "" });
  resumePrompt();
  sheet({ open: false }); // Park the guest on its slot.
  leaveHistory();
  window.focus();
}

// Release: past the halfway line the trip finishes, short of it the sheet
// eases back where it came from. `travel` is how far toward the other end
// the input went.
function release(from, travel) {
  const done = travel >= innerHeight * COMMIT;
  if (from === "home") settle(done ? 0 : innerHeight);
  else settle(done ? innerHeight : 0);
}

// ✋ Down: a curtain swipe, handed over by the prompt piece once it engages.
function grab() {
  if (state !== "parked" && state !== "cold") return;
  followPointer((delta, end) => {
    if (state !== "moving") {
      entryMethod = "prompt_swipe";
      begin();
    }
    follow(innerHeight + delta);
    if (end) release("home", end === "pointercancel" ? 0 : -delta);
  });
}

// 🖱️ Wheels, either way. Every delta — a trackpad's stream and momentum, a
// mouse notch, a line or page step — is so much travel, and the sheet follows
// it; nothing jumps the sheet open. The stream ends after a short silence and
// the halfway line decides, or crossing it mid-stream finishes the trip.
// `dy` > 0 always means "toward the other end".
let wheel = null;

function wheelStep(from, dy, mode) {
  const px = mode === 1 ? dy * 16 : mode === 2 ? dy * innerHeight : dy;
  if (!wheel) {
    if (px <= 0) return;
    if (from === "home") entryMethod = "prompt_wheel";
    begin(); // Mid-glide, this carries on from the live y.
    wheel = { from, travel: from === "home" ? innerHeight - y : y, timer: 0 };
  }
  wheel.travel = Math.max(0, wheel.travel + px);
  follow(wheel.from === "home" ? innerHeight - wheel.travel : wheel.travel);
  clearTimeout(wheel.timer);
  if (wheel.travel >= innerHeight * COMMIT) {
    // The opening flick has spent its turn. Let the reel recognize its tail
    // and the next flick, whichever window the browser sends the events to.
    if (from === "home" && reelGuest) post({ type: "mime:sheet:scroll", pixels: px, spent: true });
    return endWheel();
  }
  wheel.timer = setTimeout(() => endWheel(), 140);
}

function endWheel() {
  if (!wheel) return;
  clearTimeout(wheel.timer);
  const { from, travel } = wheel;
  wheel = null;
  release(from, travel);
}

addEventListener("wheel", (e) => {
  if (e.ctrlKey || !e.deltaY || Math.abs(e.deltaX) > Math.abs(e.deltaY)) return;
  if (reelGuest && (state === "open" || (state === "moving" && toward === 0))) {
    // WebKit can keep targeting the prompt until the mouse moves, even with
    // the guest focused. Wheel events delivered inside the iframe don't bubble here.
    const pixels = e.deltaMode === 1 ? e.deltaY * 16 : e.deltaMode === 2 ? e.deltaY * innerHeight : e.deltaY;
    post({ type: "mime:sheet:scroll", pixels });
    e.stopImmediatePropagation();
    return;
  }
  if (!armed) return;
  // Parked, or easing home after a short pull: a new scroll picks it back up.
  const home = state === "cold" || state === "parked" || (state === "moving" && toward === innerHeight);
  if (wheel?.from === "home" || (!wheel && home))
    wheelStep("home", e.deltaY, e.deltaMode);
}, { capture: true, passive: true });

// ⬆️ Up: the guest forwards what happens at the top of its first card.
let pull = false;

addEventListener("message", (e) => {
  if (!frame || e.origin !== location.origin || e.source !== frame.contentWindow) return;
  const d = e.data || {};
  if (d.type === "mime:activity") {
    if (trackingOpen) window.acAccountActivity?.feedSample(d.contentId, d.active === true && state === "open");
  } else if (d.type === "mime:sheet:hello") sheet({ open: state !== "parked" && state !== "cold", playing: state === "open" });
  else if (d.type === "mime:sheet:ready") frame.style.background = "transparent";
  else if (d.type === "mime:sheet:at") {
    lastPermalink = d.permalink || null;
    lastAddress = typeof d.address === "string" && /^(\$?[A-Za-z0-9_-]{1,64}|@[A-Za-z0-9_.-]{1,64}\/[A-Za-z0-9_-]{1,100})$/.test(d.address) ? d.address : null;
    if (historyEntry) enterHistory();
  } else if (d.type === "mime:sheet:pull") {
    if (d.end) {
      if (pull) release("open", goal);
      pull = false;
    } else {
      if (!pull) {
        if (state !== "open") return;
        begin();
        pull = true;
      }
      follow(d.dy);
    }
  } else if (d.type === "mime:sheet:stick-home") {
    if (state === "open" && stickDirection < 0 && Number.isFinite(d.dy) && d.dy < 0) {
      begin();
      stickTrip = true;
      slideStick(d.dy);
    }
  } else if (d.type === "mime:sheet:wheel") {
    if (wheel?.from === "open" || (!wheel && state === "open")) wheelStep("open", d.dy, d.mode);
  } else if (d.type === "mime:sheet:back") {
    if (state === "open") settle(innerHeight);
  }
});

addEventListener("pagehide", () => {
  if (trackingOpen) window.acAccountActivity?.feedClose("pagehide");
  trackingOpen = false;
});
addEventListener("pageshow", () => {
  if (state === "open" && !trackingOpen) {
    trackingOpen = true;
    window.acAccountActivity?.feedOpen("prompt_history");
  }
});
// 🎮 A pad (lib/pad-cursor.mjs): a step down from the armed curtain opens the
// feed; once open a step is the guest's Page key, a card each way, and Page Up
// on its first card comes home (`back`, above).
function padStep(dir) {
  if (state === "open") {
    const guest = frame.contentWindow;
    const key = dir > 0 ? "PageDown" : "PageUp";
    for (const type of ["keydown", "keyup"]) {
      guest?.document.body?.dispatchEvent(new guest.KeyboardEvent(type, {
        key, code: key, bubbles: true, cancelable: true,
      }));
    }
  } else if (dir > 0 && armed && (state === "parked" || state === "cold")) {
    entryMethod = "prompt_key";
    settle(0);
  }
}
// 🎮 A pad's right stick (lib/pad-cursor.mjs), as a finger that never lifts:
// `f` is this tick's travel in screens, > 0 down the feed, 0 once at rest.
// From the armed curtain it pulls the sheet up; over the feed it pushes the
// reel's cards, whose first card hands an upward push back to the sheet.
// A held stick controls both halves of the slide. Releasing between cards
// settles to the nearest one; crossing the edge carries on into the reel.
let stickTrip = false;
let stickDirection = 0;
let stickSent = false;

function slideStick(f) {
  still();
  y = goal = Math.max(0, Math.min(innerHeight, y - f * innerHeight));
  write(); // The caller already runs on the display's animation frame.
  if (y > 0 && y < innerHeight) return;
  stickTrip = false;
  if (y === 0) opened();
  else home();
}

function stick(f) {
  stickDirection = Math.sign(f);
  if (!f) {
    if (stickSent) post({ type: "mime:sheet:stick", end: true });
    stickSent = false;
    if (stickTrip) {
      stickTrip = false;
      settle(y <= innerHeight * COMMIT ? 0 : innerHeight);
    }
    return;
  }
  if (wheel || pull) return;
  if (stickTrip && state !== "moving") stickTrip = false;
  if (!stickTrip) {
    if (state === "open") {
      stickSent = true;
      post({ type: "mime:sheet:stick", dy: f });
      return;
    }
    if (state === "moving" && toward !== null) {
      begin(); // Pick up a settling sheet at its displayed position.
    } else if (armed && f > 0 && (state === "parked" || state === "cold")) {
      entryMethod = "prompt_key";
      begin();
    } else return;
    stickTrip = true;
  }
  slideStick(f);
}
window.acMimeSheet = {
  popstate,
  step: padStep,
  stick,
  // The prompt's density changed: the parked feed follows at once.
  resize() {
    if (glides.length) settle(toward === 0 ? 0 : innerHeight);
    if (state === "open") write();
    if (frame && (state === "parked" || state === "open")) sheet({ open: state === "open", playing: state === "open" });
  },
  home() { if (state === "open" || state === "moving") settle(innerHeight); },
  get up() { return state === "open" || state === "moving"; }, // (`up`: the feed has the screen)
};

// Messages from the prompt piece:
//   { action: "warm" }              load the guest on idle
//   { action: "grab" }              take over the active native swipe
//   { action: "show" }              open without a drag (down arrow)
//   { action: "armed", on }         the curtain is up and empty (wheel pulls)
export function mimeSheet({ action, on } = {}) {
  if (action === "warm") warm();
  else if (action === "armed") armed = !!on;
  else if (action === "bump") {
    if (armed && (state === "cold" || state === "parked") && !matchMedia("(prefers-reduced-motion: reduce)").matches) {
      stage()?.animate([{ translate: "0 0" }, { translate: "0 -4px", offset: 0.35 },
        { translate: "0 1px", offset: 0.7 }, { translate: "0 0" }], { duration: 260, easing: "ease-out" });
    }
  }
  else if (action === "grab") grab();
  else if (action === "show") {
    entryMethod = "prompt_key";
    if (state === "parked" || state === "cold") settle(0);
  }
}
