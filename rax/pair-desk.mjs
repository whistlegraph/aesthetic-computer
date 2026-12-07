import { Controller, padName } from './controller.mjs';
import { seatIdleSeconds } from './net.mjs';

// 📱 The tab's side of a pairing (pairing.mjs): while it looks on with nobody
// signed in it keeps one live code from its socket, asked for again before
// the code runs out, and forgets it with the socket. A code lives in this
// page's memory only: a reload asks for a new one.
// (prompt.ac sends the phone on to aesthetic.computer, keeping the path and the fragment, so the phone's own AC sign-in is the one asked: a shorter address, a smaller code. 2026-11-30.)
// (rax.ac/pair since 2026-11-30: a phone not signed in goes straight to hi.aesthetic.computer from there and comes back to rax.ac, whose own sign-in Auth0 returns to. Twenty-seven letters with the code, the same small QR.)
export const PAIR_URL = 'https://rax.ac/pair#';
const SETTLE = 1500; // a walker between rooms looks gated for a moment: wait it out
const EARLY = 30000; // a code shown has at least this long left to be scanned and approved

export function createPairDesk() {
  let socket = null, since = 0, asked = 0, pair = null, needsHandle = false;
  return {
    // What the room said back: a code, or that it is asking too fast.
    hear(ws, data, now = performance.now()) {
      if (ws !== socket) return;
      if (data.error && pair?.url === PAIR_URL + data.code) {
        needsHandle = data.error === 'handle';
        pair = null;
        asked = 0;
        return;
      }
      if (typeof data.code !== 'string' || !/^\d{4}$/.test(data.number || '')) return;
      const userCode = /^[A-Z0-9]{4}-?[A-Z0-9]{4}$/.test(data.userCode) ? data.userCode : null;
      if (userCode) needsHandle = false;
      pair = { url: PAIR_URL + data.code, number: data.number, address: /^\d{4}$/.test(data.address) ? data.address : null, checking: !!data.checking, userCode, needsHandle, until: now + (data.ttl || 0) };
    },
    // Called every frame: what to draw (or null), asking the socket as needed.
    want(ws, wanted, now = performance.now()) {
      if (!wanted || ws?.readyState !== 1) return (socket = pair = null);
      if (ws !== socket) { socket = ws; since = now; asked = 0; pair = null; needsHandle = false; }
      if (pair && pair.until <= now) pair = null;
      const due = !pair || pair.until - now < EARLY;
      if (due && now - since > SETTLE && (!asked || now - asked > 20000)) {
        asked = now;
        ws.send(JSON.stringify({ type: 'pair' }));
      }
      return pair;
    },
  };
}

// The FF1 embeds the primary world. Its second view opens another world socket
// in the same room, with its own player identity and one physical pad per view.
// Standalone FF1 Chromium identifies its kiosk in the UA on every navigation,
// including sign-in returns and split-screen frames. Older artwork runs embedded.
const consoleFlag = new URLSearchParams(globalThis.location?.search).get('console');
export const ff1Player = consoleFlag !== '0' && (consoleFlag === 'ff1'
  || /\bRaxFF1\/\d+\b/.test(globalThis.navigator?.userAgent || '')
  || Array.from(globalThis.location?.ancestorOrigins || []).includes('http://127.0.0.1:8080'));
const secondFrame = ff1Player ? window.frameElement?.closest('iframe[data-rax-second-pad]') : null;
export const localSeat = Number(secondFrame?.dataset.raxSeat || (secondFrame ? 1 : 0));
export const secondPlayer = localSeat !== 0;
const slots = [null, null, null, null], frames = [null, null, null, null]; // (four views at most: a quarter of the screen each)
const preferred = [null, null, null, null], lastBattery = [null, null, null, null];
let previousPads = null;
const padActivity = new Map();
function activePads(pads, now) {
  const present = Array.from(pads).filter(p => p?.connected && p.axes.length >= 2);
  for (const id of padActivity.keys()) if (!present.some(p => p.index === id)) padActivity.delete(id);
  const warnings = window.raxIdleSeconds ??= {};
  for (const p of present) {
    let state = padActivity.get(p.index);
    if (!state) {
      state = { at: now, idle: false, a: false, sticks: new Controller() };
      padActivity.set(p.index, state);
    }
    const a = !!p.buttons[0]?.pressed;
    if (state.idle && a && !state.a) { state.idle = false; state.at = now; }
    state.a = a;
    // Count the two gameplay sticks relative to their learned resting points.
    const axes = state.sticks.settle(p);
    if (axes.some(v => Math.abs(v) > .20) || p.buttons.some(b => b.pressed || b.value > .25)) state.at = now;
  }
  let active = present.filter(p => !padActivity.get(p.index).idle).length;
  // 🪑 A view is let go by the room's rule, not one kept here (2026-12-06, @jeffrey: "the 'move your stick to stay' is weird / it should follow the server idle rules"). Each view says when it last sent the room a sign of a hand (client.mjs `seatActiveAt`), and the seconds shown count to the room's own moment (net.mjs `seatIdleSeconds`); a view with no body has no countdown, as the room has no rule for it. The half closes when the room says the seat is gone ('seat-idle'), and A opens it again. (Before: thirty seconds of a still pad, counted here, with two pads up; the room knew nothing of it and kept its own three minutes.)
  const wall = Date.now();
  // Keep the most recently used view if both pads have been put down.
  for (const p of present.slice().sort((a,b) => padActivity.get(a.index).at - padActivity.get(b.index).at || slots.indexOf(b.index) - slots.indexOf(a.index))) {
    const state = padActivity.get(p.index), seat = slots.indexOf(p.index);
    if (seat < 0 || state.idle) continue;
    warnings[seat] = seatIdleSeconds(window.raxSeatActive?.[seat], wall);
    if (!window.raxSeatLetGo?.[seat]) continue;
    window.raxSeatLetGo[seat] = false;
    if (active > 1) { state.idle = true; active--; }
  }
  return present.filter(p => !padActivity.get(p.index).idle).map(p => p.index);
}
if (ff1Player && !secondPlayer) {
  try { const saved = JSON.parse(window.sessionStorage.getItem('rax:pad-slots'));
    if (Array.isArray(saved)) saved.slice(0, 4).forEach((v, i) => { if (Number.isInteger(v)) preferred[i] = v; });
  } catch {}
}
export const tvWindow = () => secondPlayer ? window.parent : window;
// 🛬 A split screen starts as one thing (2026-12-06, @jeffrey: "when split screen starts can the animation / initialization be uniform / not like one then the other"). The view already there used to carry on, half as wide, while the new one flew in beside it. Now every view flies from the moment the new half is made (`updateSplit`), holds until the new one has its first picture of the room (client.mjs `arrivalFlight` says so here), and all land together on one clock: the wall's, since each frame's own starts when it loads.
const SPLIT_HOLD_MS = 6000; // (a new half that never lands does not keep the others flying)
const smooth = t => { t = Math.max(0, Math.min(1, t)); return t * t * (3 - 2 * t); };
export function splitFlightAt(arrival, wall) {
  if (!arrival) return 0;
  const rise = smooth((wall - arrival.at) / 230);
  if (!arrival.landed && wall - arrival.at < SPLIT_HOLD_MS) return rise;
  return rise * (1 - smooth((wall - Math.max(arrival.landed || arrival.at + SPLIT_HOLD_MS, arrival.at + 230)) / 420));
}
export const splitFlight = () => ff1Player ? splitFlightAt(tvWindow().raxSplitArrival, Date.now()) : 0;
export function splitLanded() {
  const arrival = tvWindow().raxSplitArrival;
  if (arrival && !arrival.landed && arrival.seat === localSeat) arrival.landed = Date.now();
}
export const splitActive = () => secondPlayer || frames.some(Boolean);
export function splitSeats() {
  if (!ff1Player || (tvWindow().raxLocalSlots?.length || 0) < 2) return null;
  return tvWindow().raxHudSeats ??= [null, null, null, null];
}
export function playerPads(pads) {
  if (secondPlayer) return Array.from(pads).filter(p => p?.index === Number(secondFrame.dataset.raxSecondPad));
  return ff1Player ? Array.from(pads).filter(p => p?.index === slots[0]) : pads;
}
export const preferredPad = seat => slots[seat];
export const padBrowser = () => secondPlayer ? window.parent.navigator : globalThis.navigator;

export function updateSplit(pads, room, now = performance.now()) {
  if (!ff1Player || secondPlayer) return;
  const ids = activePads(pads, now);
  const key = ids.join(',');
  for (let s = 0; s < slots.length; s++) {
    const level = window.raxPadLevels?.[slots[s]];
    if (Number.isFinite(level)) lastBattery[s] = level;
  }
  if (previousPads === key) return;
  const was = [...slots];
  for (let s = 0; s < slots.length; s++) if (!ids.includes(slots[s])) slots[s] = null;
  for (const id of ids) {
    if (slots.includes(id)) continue;
    const kept = preferred.findIndex((p,s) => p === id && slots[s] === null);
    const seat = kept < 0 ? slots.indexOf(null) : kept;
    if (seat >= 0) slots[seat] = preferred[seat] = id;
  }
  try { window.sessionStorage.setItem('rax:pad-slots', JSON.stringify(preferred)); } catch {}
  previousPads = key;
  const active = window.raxLocalSlots = slots.map((id,s) => id === null ? -1 : s).filter(s => s >= 0);
  const shown = active.length ? active : [0];
  const root = document.documentElement;
  root.classList.toggle('rax-split', shown.length > 1);
  root.classList.toggle('rax-second-alone', shown.length === 1 && shown[0] !== 0);
  root.classList.toggle('rax-three', shown.length === 3);
  root.classList.toggle('rax-four', shown.length === 4);
  for (let s = 0; s < slots.length; s++) {
    if (was[s] !== slots[s]) {
      if (window.raxHudSeats) window.raxHudSeats[s] = null;
      if (window.raxIdleSeconds) window.raxIdleSeconds[s] = 0;
      if (window.raxSeatActive) window.raxSeatActive[s] = null;
      if (window.raxSeatLetGo) window.raxSeatLetGo[s] = false;
      const idle = !!padActivity.get(was[s])?.idle;
      if (s === 0 && idle) window.dispatchEvent(new Event('rax-local-idle'));
      if (s === 0 && slots[s] !== null) window.dispatchEvent(new Event('rax-local-return'));
      const notices = window.raxPadNotices ??= [];
      const pad = Array.from(pads).find(p => p && p.index === slots[s]);
      notices.push({seat:s, idle, connected:slots[s] !== null, name:pad && padName(pad.id), level:lastBattery[s], at:performance.now()});
      if (notices.length > 3) notices.shift();
      if (slots[s] !== null) lastBattery[s] = null;
    }
    let frame = frames[s];
    if (s && slots[s] === null) {
      frame?.remove(); frames[s] = null;
      if (window.raxHudSeats) window.raxHudSeats[s] = null;
      continue;
    }
    if (s && !frame) {
      frame = frames[s] = document.createElement('iframe');
      frame.dataset.raxSeat = String(s); frame.dataset.raxSecondPad = String(slots[s]);
      frame.title = 'Rax player ' + (s + 1); frame.allow = 'gamepad; autoplay';
      const url = new URL(location.href); url.searchParams.delete('embed');
      if (room) url.pathname = url.pathname.replace(/(?:~[^/]*)?$/, '~' + encodeURIComponent(room));
      frame.src = url.href; document.body.append(frame);
      window.raxSplitArrival = { seat: s, at: Date.now(), landed: 0 }; // 🛬 (every view flies in with it: `splitFlight`)
    }
    if (frame) frame.dataset.raxSecondPad = String(slots[s]);
    const el = frame || document.getElementById('game'), pos = shown.indexOf(s);
    if (!el) continue;
    // 🪟 Four views are the screen's quarters, and nobody's view moves to make them: the first stays top left and gives up its lower half, the second and third stay where three had them (right, top and bottom), and the fourth takes the quarter under the first.
    const left = pos < 1 || pos === 3 ? '0px' : '50%';
    const width = pos < 0 ? '1px' : shown.length === 1 ? '100%' : pos === 0 ? '50%' : '50%';
    for (const [k,val] of Object.entries({left, width, top:pos >= 2 ? '50%' : '0px', height:shown.length === 4 || (shown.length === 3 && pos > 0) ? '50%' : '100%'}))
      el.style.setProperty('--rax-pane-' + k, val);
  }
}
function playerStorage(store) {
  const keyFor = key => secondPlayer && /^(rax|dool)[-:]/.test(key) ? 'rax:player' + (localSeat + 1) + ':' + key : key;
  return {
    getItem: key => window[store].getItem(keyFor(key)),
    setItem: (key, value) => window[store].setItem(keyFor(key), value),
    removeItem: key => window[store].removeItem(keyFor(key)),
  };
}

export const playerLocal = playerStorage('localStorage');
export const playerSession = playerStorage('sessionStorage');
