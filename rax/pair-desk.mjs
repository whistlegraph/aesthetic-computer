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
