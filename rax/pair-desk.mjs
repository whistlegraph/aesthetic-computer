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
// FF OS 3.2 loads the artwork directly. Its boot playlist identifies the TV
// using the console view flag. Older firmware embeds Rax in the local player.
export const ff1Player = new URLSearchParams(globalThis.location?.search).get('console') === 'ff1'
  || Array.from(globalThis.location?.ancestorOrigins || []).includes('http://127.0.0.1:8080');
const secondFrame = ff1Player ? window.frameElement?.closest('iframe[data-rax-second-pad]') : null;
export const secondPlayer = !!secondFrame;
let primary = null, second = null;

export const splitActive = () => secondPlayer || !!second;
export const tvWindow = () => secondPlayer ? window.parent : window;
export function splitSeats() {
  if (!ff1Player || !splitActive()) return null;
  const root = tvWindow();
  if (!root.document.documentElement.classList.contains('rax-split') || root.document.documentElement.classList.contains('rax-second-alone')) return null;
  return root.raxHudSeats ??= [null, null];
}

export function playerPads(pads) {
  if (secondPlayer) return Array.from(pads).filter(p => p?.index === Number(secondFrame.dataset.raxSecondPad));
  if (second) return Array.from(pads).filter(p => p?.index === primary);
  return pads;
}

// Both views read the same browser slots, including before the child gets focus.
export const padBrowser = () => secondPlayer ? window.parent.navigator : globalThis.navigator;

export function updateSplit(pads, room) {
  if (!ff1Player || secondPlayer) return;
  const present = Array.from(pads).filter(p => p?.connected && p.axes.length >= 2);
  // Keep a surviving second player in their own world if player one turns off.
  const previousSecond = second && present.find(p => p.index === Number(second.dataset.raxSecondPad));
  if (!present.some(p => p.index === primary)) primary = present.find(p => p !== previousSecond)?.index ?? null;
  const other = previousSecond || present.find(p => p.index !== primary);
  if (!other) {
    if (second) {
      window.raxHudSeats = null;
      second.remove();
      second = null;
      document.documentElement.classList.remove('rax-split', 'rax-second-alone');
    }
    return;
  }
  if (second) {
    document.documentElement.classList.toggle('rax-second-alone', primary === null);
    if (Number(second.dataset.raxSecondPad) !== other.index) second.dataset.raxSecondPad = String(other.index);
    return;
  }
  second = document.createElement('iframe');
  second.dataset.raxSecondPad = String(other.index);
  second.title = 'Rax player two';
  second.allow = 'gamepad; autoplay';
  const url = new URL(location.href);
  url.searchParams.delete('embed');
  // Enter the room the first player is in, including after an in-game crossing.
  if (room) url.pathname = url.pathname.replace(/(?:~[^/]*)?$/, '~' + encodeURIComponent(room));
  second.src = url.href;
  document.documentElement.classList.add('rax-split');
  document.body.append(second);
}

function playerStorage(store) {
  const keyFor = key => secondPlayer && /^(rax|dool)[-:]/.test(key) ? 'rax:player2:' + key : key;
  return {
    getItem: key => window[store].getItem(keyFor(key)),
    setItem: (key, value) => window[store].setItem(keyFor(key), value),
    removeItem: key => window[store].removeItem(keyFor(key)),
  };
}

export const playerLocal = playerStorage('localStorage');
export const playerSession = playerStorage('sessionStorage');
