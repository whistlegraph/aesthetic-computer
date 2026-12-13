// 🎮 Pad Cursor
// A game controller's stick moves a cursor over the prompt and its buttons
// click, so someone holding only a pad can press what a mouse can.
//
//   left stick   move
//   A (0)        the mouse button: down on press, up on release (a drag is
//                the stick moving while A is held)
//   R3 (11)      toggle the frame chart
//   View (8)     tap for fullscreen; hold with D-pad up/down for pixel density
//   View+START   nothing here: on a Mac, Slab takes the pad for the pointer
//   B (1)        close the keyboard or mime feed; otherwise Escape
//   START (9)    off the prompt: back to it (Escape, as the keyboard has it).
//                On the prompt lib/rax-sheet.mjs hears START itself.
//
// On the curtain the right stick pushes the mime feed (lib/mime-sheet.mjs):
// down opens it and goes on a card, up comes back a card and then home; the
// d-pad also turns cards inside the feed, and B comes home from anywhere in it.
//
// X starts the prompt typing, and then the pad is a keyboard of rings
// (lib/pad-ring.mjs, drawn by lib/pad-deck.mjs):
//
//   left stick   point at a word: only the words that make a valid command
//                here (a command, then its parameters' values)
//   A (0)        write the word pointed at
//   LB (4)       the next twelve words
//   right stick  point at a petal of the letter wheel; the face buttons then
//                type its four signs (Y top, B right, A bottom, X left)
//   LT (6)       held: the wheel's digits and signs
//   X (2)        Backspace       Y (3)    space
//   RT (7)       Enter           RB (5)   Tab (complete)
//   d-pad        the arrow keys: history up and down, the caret left and right
//   B (1)        stop typing
//
// The deck also draws what each button does, as rax does in its world.
//
// The piece is told nothing new: the presses are PointerEvents sent to the
// element under the cursor, which bubble to the window where lib/pen.mjs
// listens, and the keys are the page's own (a KeyboardEvent, or the letter
// written into the focused text field as a key would write it). Neither pen
// nor keyboard asks whether an event is trusted.
//
// Every piece gets the cursor (A clicks, START goes back to the prompt), and
// with it what a mouse and keys give a piece, so a piece that scrolls and
// takes arrow keys is played from a pad with nothing written for it:
//
//   right stick  the wheel: a `scroll` in the piece's `act`, faster the
//                further it is pushed (up and down, and side to side)
//   d-pad        the arrow keys, repeating while held
//   a text field the piece opens (A on it): the letter wheel and the keys
//                above, with no word ring (the words are the prompt's commands)
//
// The exception is a piece that reads the pad itself: a cursor sliding about under a game's
// stick would be worse than none. Such a piece says so with
// `export const pad = true` (lib/disk.mjs passes it on as
// `window.acPieceReadsPad`); PAD_PIECES names the ones from before that.

import { BUTTON, connectedPads, padHasFocus } from "./gamepad.mjs";
import { performanceAxis } from "./split-gamepads.mjs";
import { padDeck } from "./pad-deck.mjs";
import { aim, grammar, offer, more, SLICES, PETALS, SIGNS, FACE } from "./pad-ring.mjs";

const { hypot, min, max, floor, abs } = Math;

const DEAD = 0.15; // The same dead zone lib/gamepad.mjs uses.
const SWIPE = 2.2; // Screens a second the right stick pushes the mime feed, pressed all the way.
const WHEEL = 1.6; // Screens a second the right stick scrolls a piece, pressed all the way.
const BADGES = ["A", "B", "X", "Y", "LB", "RB", "LT", "RT", "START"]; // The buttons the deck lights while held.
const SIZE = 3;

// Pieces known to read the pad: START is theirs (a pause, a rematch).
const PAD_PIECES = /(?:^|\/)(?:1v1|arena|fight|gamepad|gameboy|land|nes|toss|rax)(?:[.:~]|$)/;

export function padCursor({ canvas, piece, performanceMode = () => undefined, playStick }) {
  let stickX = 0, stickY = 0;
  function playSolo(pads) {
    let x = 0, y = 0;
    for (const pad of pads) {
      const ax = performanceAxis(pad.axes[0]), ay = performanceAxis(pad.axes[1]);
      if (Math.abs(ax) > Math.abs(x)) x = ax;
      if (Math.abs(ay) > Math.abs(y)) y = ay;
    }
    if (x === stickX && y === stickY) return;
    stickX = x; stickY = y;
    playStick(x, y);
  }
  let x, y; // Where the cursor is, in CSS pixels (kept fractional).
  let cell; // The piece pixel last told to the pen, as "x,y".
  let point = { clientX: 0, clientY: 0 }; // The visible hotspot, in page coordinates.
  let shown = false, down = false, target = null;
  let raf = 0, last = 0;
  let mouse; // The real pointer's last place, to tell a move from a re-sent one.
  let was = []; // Each button last tick.
  let viewUsed = false;
  let both = false; // View and START were down together in this hold.
  let hand = false; // The pad was the last thing touched: its hints are up.
  const again = []; // When a held button next repeats.
  let words = null, loading = false; // The grammar the word ring offers from (lib/pad-ring.mjs).
  let page = 0, paged = ""; // Which twelve words are up, and for what line.
  let ringed = false; // X asked for the rings; until then a focused field leaves the stick the cursor.
  let guestDocument;
  const deck = padDeck();

  // The app replaces the system cursor with `html, body, body * { cursor:
  // url(...) !important }`; a class on <html> makes these selectors heavier.
  const style = document.createElement("style");
  style.textContent = `html.prompt-pointer-hidden, html.prompt-pointer-hidden body, html.prompt-pointer-hidden body * { cursor: none !important; }
#pad-cursor { position: fixed; left: 0; top: 0; display: none; pointer-events: none; z-index: 2147483646; image-rendering: pixelated; }
html.pad-cursor #pad-cursor { display: block; }`;
  document.head.append(style);

  // A light point marks the active piece pixel for a pad.
  const face = document.createElement("canvas");
  face.id = "pad-cursor";
  face.width = face.height = SIZE;
  const g = face.getContext("2d");
  document.body.append(face);

  function draw() {
    g.clearRect(0, 0, SIZE, SIZE);
    g.fillStyle = "rgba(0, 0, 0, 0.75)";
    g.fillRect(0, 0, SIZE, SIZE);
    g.fillStyle = down ? "#ffe066" : "#fff";
    g.fillRect(1, 1, 1, 1);
  }
  draw();

  // Draw every stick sample. The piece only needs a move when its pixel changes.
  function place(force = false, dx = 0, dy = 0) {
    const r = canvas.getBoundingClientRect();
    const sx = r.width / canvas.width, sy = r.height / canvas.height;
    if (!sx || !sy) return;
    x = min(max((x ?? r.x + r.width / 2) + dx, r.x), r.right - 0.01);
    y = min(max((y ?? r.y + r.height / 2) + dy, r.y), r.bottom - 0.01);
    face.style.width = `${SIZE * sx}px`;
    face.style.height = `${SIZE * sy}px`;
    face.style.transform = `translate3d(${x - SIZE * sx / 2}px, ${y - SIZE * sy / 2}px, 0)`;
    point = { clientX: x, clientY: y };
    const next = `${floor((x - r.x) / sx)},${floor((y - r.y) / sy)}`;
    if (!force && cell === next) return;
    cell = next;
    send("pointermove", -1);
  }
  // A mouse's events, at the cursor, to whatever is under it. (The cursor's
  // own canvas takes no pointer events, so it is never the one found.)
  function send(type, button, to) {
    const el = to || document.elementFromPoint(point.clientX, point.clientY) || window;
    const init = { bubbles: true, cancelable: true, composed: true, view: window, ...point, screenX: point.clientX, screenY: point.clientY, button, buttons: down ? 1 : 0 };
    el.dispatchEvent(type.startsWith("pointer")
      ? new PointerEvent(type, { ...init, pointerId: 1, pointerType: "mouse", isPrimary: true, pressure: down ? 0.5 : 0 })
      : new MouseEvent(type, init));
    return el;
  }

  function press() {
    down = true;
    draw();
    target = send("pointerdown", 0);
    send("mousedown", 0, target);
  }

  // `click` follows only a release over what was pressed, as a mouse's does.
  function release(click = true) {
    if (!down) return;
    down = false;
    draw();
    const el = send("pointerup", 0);
    send("mouseup", 0, el);
    if (click && el === target) send("click", 0, el);
    target = null;
  }

  function show() {
    if (shown) return;
    shown = true;
    document.documentElement.classList.add("pad-cursor");
    place(true);
  }

  function hide() {
    release(false);
    if (!shown) return;
    shown = false;
    document.documentElement.classList.remove("pad-cursor");
  }

  // A key, down and up, bubbling from its normal DOM target.
  const CODES = { Escape: 27, Enter: 13, Tab: 9, Backspace: 8, Shift: 16, ArrowLeft: 37, ArrowUp: 38, ArrowRight: 39, ArrowDown: 40 };
  function key(name, to = document.activeElement || document.body) {
    for (const type of ["keydown", "keyup"]) to.dispatchEvent(new KeyboardEvent(type, { key: name, code: name, keyCode: CODES[name], which: CODES[name], bubbles: true, cancelable: true }));
  }
  const escape = () => key("Escape");

  // The text field being typed in, if one is (the prompt's is bios's hidden input).
  const field = () => {
    const el = document.activeElement;
    return el?.id === "software-keyboard-input" ? el : null;
  };
  // Any key but Escape and Tab on the curtain gives the hidden input focus
  // (lib/keyboard.mjs `focusHandler`), and the prompt starts typing.
  const open = () => key("Shift");

  // Type as a keyboard would. A focused field's letters and Backspace reach
  // the piece from the field's own `input` event, so they are written into
  // it; its other keys are key events, as they are from a keyboard.
  function write(el, from, end, text) {
    if (from === end && !text) return;
    el.value = el.value.slice(0, from) + text + el.value.slice(end);
    el.setSelectionRange(from + text.length, from + text.length);
    el.dispatchEvent(new Event("input", { bubbles: true }));
  }
  function type(name) {
    if (!field()) open();
    const el = field();
    if (!el) return;
    const start = el.selectionStart ?? el.value.length, end = el.selectionEnd ?? start;
    if (name.length === 1 || name === "Backspace") {
      const from = name === "Backspace" && start === end ? max(0, start - 1) : start;
      return write(el, from, end, name.length === 1 ? name : "");
    }
    key(name, el);
    // The caret follows an arrow, as the browser moves it after a real one.
    if (name === "ArrowLeft" || name === "ArrowRight") {
      const to = max(0, min(el.value.length, (start === end ? start : name === "ArrowLeft" ? start + 1 : end - 1) + (name === "ArrowLeft" ? -1 : 1)));
      el.setSelectionRange(to, to);
    }
  }

  // A word from the ring takes the place of the part of it already written,
  // and a space follows it when the command takes more.
  function say(word, partial) {
    const el = field();
    if (!el) return;
    const start = el.selectionStart ?? el.value.length, end = el.selectionEnd ?? start;
    const before = el.value.slice(0, start - partial.length) + word;
    write(el, start - partial.length, end, word + (more(words, before, word) ? " " : ""));
  }

  // What can be written, once, the first time the pad types.
  function learn() {
    if (words || loading) return;
    loading = true;
    Promise.all([
      fetch("/docs.json").then((r) => r.json()),
      fetch("/api/piece-hit?top=100").then((r) => r.json()).then((h) => h.pieces || []).catch(() => []),
    ]).then(([docs, hits]) => { words = grammar(docs, hits); })
      .catch(() => {})
      .finally(() => { loading = false; });
  }

  // A stick's push past the dead zone, rescaled so it starts from nothing.
  function stick(ax = 0, ay = 0) {
    const m = hypot(ax, ay);
    if (m < DEAD) return null;
    const t = min(1, (m - DEAD) / (1 - DEAD));
    return { x: (ax / m) * t, y: (ay / m) * t, t };
  }

  function tick(now) {
    raf = 0;
    const pads = connectedPads();
    if (!pads.length) { playSolo([]); was = []; both = viewUsed = hand = false; window.acMimeSheet?.stick(0); deck.hide(); return hide(); } // Woken again by `gamepadconnected`.
    raf = requestAnimationFrame(tick);
    const dt = min(0.05, (now - last) / 1000); // A stalled frame is not a leap.
    last = now;

    const on = Array.from({ length: 16 }, (_, i) => pads.some((p) => p.buttons[i]?.pressed || p.buttons[i]?.value > 0.5));
    const prev = was;
    was = on;
    const pushed = (i) => on[i] && !prev[i];
    // A held button says itself again, as a held key does.
    const held = (i) => {
      if (!on[i]) return false;
      if (prev[i] && now < again[i]) return false;
      again[i] = now + (prev[i] ? 70 : 350);
      return true;
    };
    // View and START held together are not the app's: on a Mac, Slab hears
    // them and takes the pad for the pointer. So each acts when it is let go,
    // and only if the other was never down with it.
    if (on[8] && on[9]) both = true;
    const let8 = prev[8] && !on[8] && !both && !viewUsed, let9 = prev[9] && !on[9] && !both;
    if (!on[8]) viewUsed = false;
    if (!on[8] && !on[9]) both = false;
    const edge = { r3: pushed(11), a: pushed(0), b: pushed(1), start: let9, up: !on[0] && prev[0] };

    // Rax has the screen and the pad while its sheet is up; a window nobody
    // is looking at moves nothing.
    if (!padHasFocus() || window.acRaxSheet?.up) {
      playSolo([]);
      if (on[BUTTON.VIEW]) viewUsed = true;
      window.acMimeSheet?.stick(0);
      deck.hide();
      return hide();
    }

    const densityHeld = on[BUTTON.VIEW] && !both;
    if (densityHeld && (on[BUTTON.DUP] || on[BUTTON.DDOWN])) {
      viewUsed = true;
      const step = Number(!!pushed(BUTTON.DUP)) - Number(!!pushed(BUTTON.DDOWN));
      if (step) window.acChangeDensity?.(step);
    }

    const name = piece() || "";
    const onPrompt = /(?:^|\/)prompt$/.test(name);
    if (!onPrompt && (window.acPieceReadsPad || PAD_PIECES.test(name))) {
      document.documentElement.classList.remove("prompt-pointer-hidden");
      hide();
      deck.hide();
      return;
    }

    if (let8) {
      const native = window.webkit?.messageHandlers?.fullscreen;
      if (native) native.postMessage({ on: true });
      else {
        const root = document.documentElement;
        const toggle = document.fullscreenElement || document.webkitFullscreenElement
          ? (document.exitFullscreen || document.webkitExitFullscreen)?.call(document)
          : (root.requestFullscreen || root.webkitRequestFullscreen)?.call(root);
        toggle?.catch(() => {}); // Some browsers require a keyboard or pointer gesture.
      }
    }

    // The Mac app receives the same button directly through GameController.
    if (edge.r3 && !navigator.userAgent.includes("AestheticMac")) {
      window.acFpsHud?.(localStorage.getItem("ac:fps-hud") !== "1");
    }

    // The split conductor routes sticks by seat. A solo deck has one seat.
    // Claim both sticks before either can move a cursor or synthesize a wheel.
    const controlMode = performanceMode();
    if (controlMode || stickX || stickY) playSolo(controlMode === "solo" ? pads : []);
    if (controlMode) {
      document.documentElement.classList.remove("prompt-pointer-hidden");
      hide();
      deck.hide();
      if (edge.start) escape();
      return;
    }

    // The stick pushed furthest leads. (The 8BitDo Micro's axes past the
    // first two are noise: see lib/gamepad.mjs.)
    let left, right, rawLeft = [0, 0], rawRight = [0, 0], lit;
    for (const p of pads) {
      const l = stick(p.axes[0], p.axes[1]);
      const r = /2dc8.*9020/.test(p.id) ? null : stick(p.axes[2], p.axes[3]);
      if (l && l.t > (left?.t || 0)) { left = l; rawLeft = [p.axes[0], p.axes[1]]; }
      if (r && r.t > (right?.t || 0)) { right = r; rawRight = [p.axes[2], p.axes[3]]; }
    }

    if (left || right || on.some(Boolean)) {
      hand = true;
      document.documentElement.classList.add("prompt-pointer-hidden");
    }
    // Any other piece: the stick moves the cursor, A clicks, the right stick
    // is the wheel, the d-pad the arrows, and START comes home. A field the
    // piece has opened is typed in below, as the prompt's is.
    if (!onPrompt && !field()) {
      steer(left, dt);
      wheel(right, dt);
      for (const [i, arrow] of [[12, "ArrowUp"], [13, "ArrowDown"], [14, "ArrowLeft"], [15, "ArrowRight"]]) if (!(densityHeld && i < 14) && held(i)) key(arrow);
      if (edge.a) shown ? press() : show();
      if (edge.up) release();
      if (edge.start) escape();
      return deck.hide(); // (No hints over a piece's own buttons.)
    }

    const feed = onPrompt ? window.acMimeSheet : null;
    if (!field()) ringed = false;
    else if (!onPrompt) ringed = true; // A piece's field is open: the pad types in it.
    const mode = feed?.up ? "mimes" : ringed ? "type" : "curtain";
    // Input in the focused mime iframe doesn't bubble to the parent.
    const guest = feed?.up ? document.activeElement?.contentDocument : null;
    if (guest !== guestDocument) {
      guestDocument?.removeEventListener("pointermove", real, true);
      guestDocument?.removeEventListener("pointerdown", real, true);
      guestDocument?.removeEventListener("keydown", realKey, true);
      guest?.addEventListener("pointermove", real, true);
      guest?.addEventListener("pointerdown", real, true);
      guest?.addEventListener("keydown", realKey, true);
      guestDocument = guest;
    }

    // A swipe: the right stick pushes the feed up or down as a finger would,
    // faster the further it is pressed (gently near the middle, to peek at the
    // next card and let it fall back); the d-pad turns a whole card. While
    // typing, the sticks point into the rings and the d-pad arrows.
    const push = mode !== "type" && right && abs(right.y) > abs(right.x) ? right.y : 0;
    feed?.stick(push * (0.35 + 0.65 * abs(push)) * SWIPE * dt);
    const swipe = mode === "mimes" && !densityHeld ? (pushed(13) ? 1 : pushed(12) ? -1 : 0) : 0;

    lit = new Set(BADGES.filter((b) => on[BUTTON[b]]));
    if (on[12] || on[13] || on[14] || on[15]) lit.add("D");
    if (push) lit.add("RS");
    let rings = null;
    const draw = () => hand ? deck.draw({ mode, held: lit, point: shown ? point : null, rings }) : deck.hide();

    // The feed has the screen: the pad only turns its cards and comes home.
    if (mode === "mimes") {
      hide();
      if (swipe) feed.step(swipe);
      if (edge.b) feed.home();
      return draw();
    }

    // Typing: the sticks point into the rings and the cursor rests.
    if (mode === "type") {
      hide();
      if (onPrompt) learn();
      const el = field();
      const line = el.value.slice(0, el.selectionStart ?? el.value.length);
      const { partial, words: all } = offer(onPrompt ? words : null, line); // (The words are the prompt's commands: a piece's field has the wheel alone.)
      if (line !== paged) { paged = line; page = 0; }
      const pages = Math.max(1, Math.ceil(all.length / SLICES));
      if (pushed(4)) page = (page + 1) % pages;
      page = min(page, pages - 1);
      const up = all.slice(page * SLICES, page * SLICES + SLICES);
      const word = left ? aim(rawLeft[0], rawLeft[1], up.length) : -1;
      const petals = on[6] ? SIGNS : PETALS;
      const petal = right ? aim(rawRight[0], rawRight[1], petals.length) : -1;
      if (petal >= 0) {
        // The face buttons spell, each the sign in its place on the petal.
        for (const b of [0, 1, 2, 3]) if (pushed(b)) type(petals[petal][FACE[b]]);
        again[2] = again[3] = Infinity; // Do not run on into delete and space.
      } else {
        if (held(2)) type("Backspace");
        if (held(3)) type(" ");
        if (edge.a && word >= 0) say(up[word], partial);
        if (edge.b) { ringed = false; field()?.blur(); }
      }
      if (pushed(7)) type("Enter");
      if (pushed(5)) type("Tab");
      for (const [i, arrow] of [[12, "ArrowUp"], [13, "ArrowDown"], [14, "ArrowLeft"], [15, "ArrowRight"]]) if (!(densityHeld && i < 14) && held(i)) type(arrow);
      rings = { words: up, word, partial, page, pages, loading: onPrompt && !words, petals, petal };
      return draw();
    }

    steer(left, dt);

    if (pushed(2)) {
      again[2] = Infinity; // Release the opening X before using it to delete.
      open();
      ringed = true;
    }

    // A first press of A with no cursor up shows where it is; it does not
    // click somewhere unseen.
    if (edge.a) shown ? press() : show();
    if (edge.up) release();
    if (edge.b) escape();
    draw();
  }

  // The right stick is the wheel: gently near the middle, a screen and more a
  // second pressed all the way. The event is a mouse's own, at the cursor, so
  // bios sends the piece the `scroll` it would for a wheel.
  function wheel(right, dt) {
    if (!right) return;
    const far = max(innerWidth, innerHeight) * WHEEL * right.t * dt;
    const el = document.elementFromPoint(point.clientX, point.clientY) || window;
    el.dispatchEvent(new WheelEvent("wheel", { bubbles: true, cancelable: true, composed: true, view: window, ...point, deltaX: right.x * far, deltaY: right.y * far, deltaMode: 0 }));
  }

  // The left stick moves the cursor, faster the further it is pushed.
  function steer(left, dt) {
    if (!left) return;
    show();
    const full = max(innerWidth, innerHeight) * 1.1;
    const l = full * (0.65 + 0.35 * left.t);
    place(false, left.x * l * dt, left.y * l * dt);
  }

  const wake = () => {
    if (raf) return;
    last = performance.now();
    raf = requestAnimationFrame(tick);
  };

  // The real mouse or a finger takes over, and the cursor starts from there
  // next time. Chrome re-sends a still mouse's move when the page under it
  // changes; that is not the hand.
  const real = (e) => {
    if (!e.isTrusted) return;
    if (e.pointerType === "mouse" && e.type === "pointermove" && mouse && mouse.x === e.screenX && mouse.y === e.screenY) return;
    mouse = e.pointerType === "mouse" ? { x: e.screenX, y: e.screenY } : null;
    x = e.clientX;
    y = e.clientY;
    hand = false;
    document.documentElement.classList.toggle("prompt-pointer-hidden", e.pointerType !== "mouse" && /(?:^|\/)prompt$/.test(piece() || ""));
    hide();
  };
  for (const type of ["pointermove", "pointerdown"]) window.addEventListener(type, real, true);
  const realKey = (e) => { if (e.isTrusted) hand = false; };
  window.addEventListener("keydown", realKey, true);

  window.addEventListener("blur", () => playSolo([]));
  document.addEventListener("visibilitychange", () => { if (document.hidden) playSolo([]); });
  window.addEventListener("gamepadconnected", wake);
  wake(); // A pad already here (the tick stops itself if there is none).
}
