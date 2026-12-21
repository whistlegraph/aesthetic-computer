import { Controller, padName } from './controller.mjs';
import { seatIdleSeconds } from './net.mjs';

// 📱 The tab's side of a pairing (pairing.mjs): while it looks on with nobody
// signed in it keeps one live code from its socket, asked for again before
// the code runs out, and forgets it with the socket. A code lives in this
// page's memory only: a reload asks for a new one.
// (The phone's code once named prompt.ac, which forwarded to aesthetic.computer; it is rax.ac/pair now, and nothing may depend on prompt.ac. 2026-12-07.)
// (rax.ac/pair since 2026-11-30: a phone not signed in goes straight to hi.aesthetic.computer from there and comes back to rax.ac, whose own sign-in Auth0 returns to. Twenty-seven letters with the code, the same small QR.)
export const PAIR_URL = 'https://rax.ac/pair#';
const SETTLE = 1500; // a walker between rooms looks gated for a moment: wait it out
const EARLY = 30000; // a code shown has at least this long left to be scanned and approved

export function createPairDesk() {
  let socket = null, since = 0, asked = null, pair = null, needsHandle = false;
  return {
    // What the room said back: a code, or that it is asking too fast.
    hear(ws, data, now = performance.now()) {
      if (ws !== socket) return;
      if (data.error && pair?.url === PAIR_URL + data.code) {
        needsHandle = data.error === 'handle';
        pair = null;
        asked = null;
        return;
      }
      if (typeof data.code !== 'string' || !/^\d{4}$/.test(data.number || '')) return;
      const userCode = /^[A-Z0-9]{4}-?[A-Z0-9]{4}$/.test(data.userCode) ? data.userCode : null;
      if (userCode) needsHandle = false;
      pair = { url: PAIR_URL + data.code, number: data.number, address: /^\d{4}$/.test(data.address) ? data.address : null, checking: !!data.checking, userCode, needsHandle, until: now + (data.ttl || 0) };
    },
    // Called every frame: what to draw (or null), asking the socket as needed.
    want(ws, wanted, now = performance.now(), settled = false) {
      if (!wanted || ws?.readyState !== 1) return (socket = pair = null);
      if (ws !== socket) { socket = ws; since = now; asked = null; pair = null; needsHandle = false; }
      if (pair && pair.until <= now) pair = null;
      const due = !pair || pair.until - now < EARLY;
      if (due && (settled || now - since > SETTLE) && (asked == null || now - asked > 20000)) {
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
const nativeFF1 = /\bRaxFF1\/\d+\b/.test(globalThis.navigator?.userAgent || '');
export const ff1Player = consoleFlag !== '0' && (consoleFlag === 'ff1' || nativeFF1
  || Array.from(globalThis.location?.ancestorOrigins || []).includes('http://127.0.0.1:8080'));
export const ff1Artwork = ff1Player && !nativeFF1;
const secondFrame = ff1Player ? window.frameElement?.closest('iframe[data-rax-second-pad]') : null;
// 🧵 A view in a process of its own (2026-12-06, @jeffrey: "we can keep 4 player splitscreen at 144fps"). Views that share an address share one thread, and take turns on it: four of them drew 58 frames a second on a machine where each alone drew 143. A view loaded from an address of its own (p2.rax.ac, p3, p4: `viewOrigin`) is given its own process by the browser, and so its own thread; measured, four such drew 136 each. It cannot read the first view's window, so what the views share (`tvWindow`) is said between them in messages (`shared`, below), and it draws its own canvas where the first view used to draw for it.
const viewQuery = new URLSearchParams(globalThis.location?.search);
const apartSeat = ff1Player && !secondFrame && globalThis.window && window.parent !== window && /^[1-3]$/.test(viewQuery.get('seat') || '') ? Number(viewQuery.get('seat')) : 0;
export const apart = apartSeat > 0;
export const localSeat = apart ? apartSeat : Number(secondFrame?.dataset.raxSeat || (secondFrame ? 1 : 0));
export const secondPlayer = localSeat !== 0;
// Where the view of seat `s` is loaded from when it is to have a process of its own, or null (then it is a frame of this same address, as before). ?views=one keeps them all here.
const loopback = /^(127\.\d+\.\d+\.\d+|localhost)$/;
function viewOrigin(s) {
  if (viewQuery.get('views') === 'one' || apartFailed) return null;
  if (location.hostname === 'rax.ac') return `https://p${s + 1}.rax.ac`;
  if (viewQuery.get('views') === 'apart' && loopback.test(location.hostname) && location.port) return `${location.protocol}//${location.hostname}:${Number(location.port) + s}`; // (a test on one machine: the same server on the next ports)
  return null;
}
let apartFailed = false;
const friendly = (origin) => { try { const h = new URL(origin).hostname; return h === 'rax.ac' || (loopback.test(h) && loopback.test(location.hostname)); } catch { return false; } };
const parentOrigin = apart ? (location.ancestorOrigins?.[0] || (document.referrer ? new URL(document.referrer).origin : '')) : '';
// 📨 What the views share, as this view has heard it. The first view's window is the one true copy; each other view keeps this one, hears changes twenty times a second and says its own part back.
const shared = apart ? { innerWidth: Number(viewQuery.get('tw')) || innerWidth * 2, innerHeight: Number(viewQuery.get('th')) || innerHeight * 2, raxPane: { left: 0, top: 0 }, raxPad: Number(viewQuery.get('pad')), acDensity: viewQuery.get('td') } : null;
const SHARED_KEYS = ['raxLocalSlots', 'raxHudSeats', 'raxPadTags', 'raxSplitArrival', 'raxIdleSeconds', 'raxPadLevels', 'raxPadTints', 'raxBoxesUntil', 'raxSoloPosition', 'raxStatusStrip', 'innerWidth', 'innerHeight'];
const OWN_ROWS = ['raxHudSeats', 'raxPadTints', 'raxSeatActive']; // (each view writes its own seat's entry of these)
const SAID_BY_ANY = ['raxBoxesUntil', 'raxSoloPosition']; // (any view may change these for all)
let forwardedPad = null;
// 🪪 A television's sign-in for a seat: the grant its phone gave, and the owner it was given to. The server takes the two together or not at all, so they are kept and handed on together.
function seatProfile(s) {
  try {
    const at = 'rax:player' + (s + 1) + ':', owner = localStorage.getItem(at + 'rax-owner'), grant = localStorage.getItem(at + 'rax:tv-grant');
    return owner && /^[a-f0-9]{64}$/.test(grant || '') ? { owner, grant } : null;
  } catch { return null; }
}
function keepSeatProfile(s, profile) {
  if (typeof profile?.owner !== 'string' || !profile.owner || profile.owner.length > 200 || !/^[a-f0-9]{64}$/.test(profile.grant || '')) return;
  const at = 'rax:player' + (s + 1) + ':';
  localStorage.setItem(at + 'rax-owner', profile.owner);
  localStorage.setItem(at + 'rax:tv-grant', profile.grant);
}
if (apart && friendly(parentOrigin)) try {
  const { raxGrant, raxOwner } = JSON.parse(window.name || '{}');
  if (!seatProfile(localSeat)) keepSeatProfile(localSeat, { owner: raxOwner, grant: raxGrant });
  window.name = '';
} catch {}
if (apart && friendly(parentOrigin)) {
  const heard = {};
  addEventListener('message', (e) => {
    if (e.source !== window.parent || e.origin !== parentOrigin) return;
    if (e.data?.type === 'rax:pad') { forwardedPad = { ...e.data.pad, at: performance.now() }; return; }
    if (e.data?.type !== 'rax:tv') return;
    for (const [key, json] of Object.entries(e.data.state)) {
      heard[key] = json;
      const mine = OWN_ROWS.includes(key) ? shared[key]?.[localSeat] : undefined;
      shared[key] = json === undefined ? undefined : JSON.parse(json);
      if (mine !== undefined && shared[key]) shared[key][localSeat] = mine;
    }
  });
  let landedSaid = 0, fresh = true, profileSaid = 'null';
  const say = () => {
    const report = { type: 'rax:view', seat: localSeat, fresh, pads: Array.from(navigator.getGamepads?.() || []).filter(p => p?.connected && p.index === shared.raxPad).length };
    try {
      report.rows = JSON.stringify(Object.fromEntries(OWN_ROWS.map(key => [key, shared[key]?.[localSeat] ?? null])));
      if (shared.raxSeatLetGo?.[localSeat]) { report.letGo = true; shared.raxSeatLetGo[localSeat] = false; }
      // (Signed in or out here: the first view keeps it too, for a view of this seat made another way.)
      const profile = JSON.stringify(seatProfile(localSeat));
      if (profile !== profileSaid) report.profile = profileSaid = profile;
      const arrival = shared.raxSplitArrival;
      if (arrival?.landed && arrival.seat === localSeat && landedSaid !== arrival.at) { report.landed = arrival.landed; landedSaid = arrival.at; }
      for (const key of SAID_BY_ANY) { const json = JSON.stringify(shared[key]); if (json !== heard[key]) { (report.said ??= {})[key] = json; heard[key] = json; } }
    } catch {}
    window.parent.postMessage(report, parentOrigin);
    fresh = false;
  };
  setInterval(say, 50);
  say();
}
// (To the first view from one apart: leave the whole screen for `href`.)
export function leaveSplit(href) { if (apart) window.parent.postMessage({ type: 'rax:leave', href }, parentOrigin); else window.parent.location.assign(href); }
// Where this view's pane stands on the television, in its pixels.
export const paneOffset = () => apart ? shared.raxPane : { left: window.frameElement?.offsetLeft || 0, top: window.frameElement?.offsetTop || 0 };
const slots = [null, null, null, null], frames = [null, null, null, null]; // (four views at most: a quarter of the screen each)
// 🎮 Which pad sat in which seat, by the pad's name, kept over a restart: a seat has its own sign-in, so a pad that came back to another seat would play as somebody else. (Its number is the browser's, and good only until the browser closes.)
const SEAT_PADS = 'rax:seat-pads';
export function seatForPad(id, name, { slots, preferred, names }) {
  const free = s => slots[s] === null;
  const byNumber = preferred.findIndex((p, s) => p === id && free(s));
  if (byNumber >= 0) return byNumber;
  const byName = names.findIndex((n, s) => n && n === name && free(s) && preferred[s] === null);
  return byName >= 0 ? byName : slots.indexOf(null);
}
const seatPads = [null, null, null, null];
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
  try { const saved = JSON.parse(window.localStorage.getItem(SEAT_PADS));
    if (Array.isArray(saved)) saved.slice(0, 4).forEach((v, i) => { if (typeof v === 'string') seatPads[i] = v; });
  } catch {}
}
export const tvWindow = () => apart ? shared : secondPlayer ? window.parent : window;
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
  if (apart) {
    const own = Array.from(pads).filter(p => p?.index === shared.raxPad);
    // (🎮 A browser that will not show this frame the pad: the first view reads it and says it over, a frame late.)
    return own.length || !forwardedPad || forwardedPad.index !== shared.raxPad || performance.now() - forwardedPad.at > 500 ? own : [forwardedPad];
  }
  if (secondPlayer) return Array.from(pads).filter(p => p?.index === Number(secondFrame.dataset.raxSecondPad));
  return ff1Player ? Array.from(pads).filter(p => p?.index === slots[0]) : pads;
}
export const preferredPad = seat => slots[seat];
export const padBrowser = () => secondPlayer && !apart ? window.parent.navigator : globalThis.navigator;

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
    const name = Array.from(pads).find(p => p?.index === id)?.id || null;
    const seat = seatForPad(id, name, { slots, preferred, names: seatPads });
    if (seat >= 0) { slots[seat] = preferred[seat] = id; seatPads[seat] = name; }
  }
  try { window.localStorage.setItem(SEAT_PADS, JSON.stringify(seatPads)); } catch {}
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
      const own = viewOrigin(s);
      if (own) { // 🧵 (a process of its own: see `apart`)
        const there = new URL(own); url.protocol = there.protocol; url.host = there.host;
        for (const [k, v] of Object.entries({ seat: s, pad: slots[s], tw: innerWidth, th: innerHeight, td: topDensity() })) if (v !== null) url.searchParams.set(k, v);
        frame.dataset.raxApart = '1';
        // 🪪 (The sign-in this television remembers for that seat goes with it once: the new address has its own storage, and would ask them to pair again.)
        const profile = seatProfile(s);
        if (profile) frame.name = JSON.stringify({ raxGrant: profile.grant, raxOwner: profile.owner });
        keepApart(frame, s);
      }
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
// 📨 The first view's side of the views apart: it says what is shared to each (only what has changed since it last said it), hears each one's own part, and reads a pad for a view whose browser will not show it one.
const apartSaid = new Map(); // frame → { key: json last said, heardAt }
let apartTimer = null, padLoop = 0;
const APART_SILENCE_MS = 3000;
function keepApart(frame, seat) {
  const said = { made: performance.now(), loaded: 0, heard: 0, wantsPad: false };
  apartSaid.set(frame, said);
  frame.addEventListener('load', () => { said.loaded = performance.now(); });
  apartTimer ??= setInterval(sayApart, 50);
}
const topDensity = () => { try { return localStorage.getItem('ac-density'); } catch { return null; } }; // (the grain chosen on this screen is every view's: each address keeps its own storage)
function sayApart() {
  const now = performance.now();
  const common = { acDensity: JSON.stringify(topDensity()) }; // (written out once a turn, for every view)
  for (const key of SHARED_KEYS) { try { common[key] = JSON.stringify(window[key]); } catch {} }
  for (const [frame, said] of apartSaid) {
    const s = frames.indexOf(frame);
    if (s < 0 || !frame.isConnected) { apartSaid.delete(frame); continue; }
    // A view that never answers (the address is not there, or the browser will not load it) is made again as a frame of this address, and no more are tried apart.
    // (One that has loaded speaks at once, so silence after that is a page the browser put there instead: the FF1's player does. No use waiting the whole twelve seconds.)
    if (!said.heard && (now - said.made > 12000 || (said.loaded && now - said.loaded > APART_SILENCE_MS))) {
      console.warn('rax: the view at ' + frame.src + ' did not answer; splitting within this page instead.');
      apartFailed = true; apartSaid.delete(frame); frame.remove(); frames[s] = null; previousPads = null;
      continue;
    }
    if (!said.heard) continue; // (nothing is said to a view until it has spoken: it is not there to hear it)
    const state = {};
    for (const [key, json] of Object.entries({ ...common, raxPane: JSON.stringify({ left: frame.offsetLeft, top: frame.offsetTop }), raxPad: JSON.stringify(slots[s]) }))
      if (said[key] !== json) { said[key] = json; state[key] = json; }
    if (Object.keys(state).length) frame.contentWindow?.postMessage({ type: 'rax:tv', state }, new URL(frame.src).origin);
  }
  if (!apartSaid.size) { clearInterval(apartTimer); apartTimer = null; }
  if (!padLoop && [...apartSaid.values()].some(said => said.wantsPad)) padLoop = requestAnimationFrame(sayPads);
}
function sayPads() {
  padLoop = 0;
  const pads = navigator.getGamepads?.() || [];
  let any = false;
  for (const [frame, said] of apartSaid) {
    const s = frames.indexOf(frame), p = said.wantsPad && s > 0 ? pads[slots[s]] : null;
    if (!said.wantsPad) continue;
    any = true;
    if (p?.connected) frame.contentWindow?.postMessage({ type: 'rax:pad', pad: { index: p.index, id: p.id, connected: true, mapping: p.mapping, timestamp: p.timestamp, axes: Array.from(p.axes), buttons: p.buttons.map(b => ({ pressed: b.pressed, touched: b.touched, value: b.value })) } }, new URL(frame.src).origin);
  }
  if (any) padLoop = requestAnimationFrame(sayPads);
}
if (ff1Player && !secondPlayer && globalThis.window) addEventListener('message', (e) => {
  const frame = frames.find(f => f && f.dataset.raxApart && f.contentWindow === e.source);
  const said = frame && apartSaid.get(frame), s = frames.indexOf(frame), d = e.data;
  if (!said || e.origin !== new URL(frame.src).origin || !d) return;
  if (d.type === 'rax:leave') { try { const to = new URL(d.href); if (['aesthetic.computer', 'rax.ac', location.hostname].includes(to.hostname)) location.assign(to.href); } catch {} return; }
  if (d.type !== 'rax:view' || d.seat !== s) return;
  if (d.fresh) for (const key of Object.keys(said)) if (!['made', 'loaded', 'heard', 'wantsPad'].includes(key)) delete said[key]; // (a view newly loaded has heard nothing)
  said.heard = performance.now();
  said.wantsPad = d.pads === 0;
  try {
    for (const [key, row] of Object.entries(JSON.parse(d.rows || '{}'))) if (OWN_ROWS.includes(key)) (window[key] ??= key === 'raxHudSeats' ? [null, null, null, null] : {})[s] = row ?? undefined;
    if (typeof d.profile === 'string') {
      const profile = JSON.parse(d.profile);
      if (profile) keepSeatProfile(s, profile); else localStorage.removeItem('rax:player' + (s + 1) + ':rax:tv-grant');
    }
    if (d.letGo) (window.raxSeatLetGo ??= {})[s] = true;
    const arrival = window.raxSplitArrival;
    if (d.landed && arrival && !arrival.landed && arrival.seat === s) arrival.landed = d.landed;
    for (const [key, json] of Object.entries(d.said || {})) if (SAID_BY_ANY.includes(key)) { window[key] = json === undefined ? undefined : JSON.parse(json); said[key] = json; } // (not said back to the view that said it)
  } catch {}
});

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
