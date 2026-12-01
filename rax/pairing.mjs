// 📱 Signing a screen in from a phone. A tab that is looking on asks its
// socket for a code and shows it as a QR; a phone already signed in to AC
// opens the page the QR names and, on a tap, posts the code with its own
// access token. The token is verified here and the waiting socket is told
// who it now is. Nothing but the handle goes to the tab: the token stays on
// this side, and nothing is minted that outlives the socket.
//
// A code is 42 random bits, lives two minutes, works once, and is kept in
// memory only, with the socket that asked for it. Codes and tokens are never
// logged.
import { randomBytes } from 'node:crypto';
import { pairNumber, CODE } from './pair-number.mjs';

// At most `max` in any `windowMs`, per key (an IP, a socket).
function limiter(max, windowMs, now) {
  const seen = new Map();
  return (key) => {
    const at = now();
    if (seen.size > 4096) for (const [k, v] of seen) if (at - v.at >= windowMs) seen.delete(k);
    if (seen.size > 8192) return false; // a flood of new keys: nobody new for a moment
    let v = seen.get(key);
    if (!v || at - v.at >= windowMs) seen.set(key, (v = { at, n: 0 }));
    return ++v.n <= max;
  };
}

export const PAIR_LIMITS = {
  ttl: 120000,
  live: 2, // codes a socket holds at once: the one shown and the one before it
  createPerSocket: [12, 600000],
  createPerIp: [40, 600000],
  approvePerIp: [10, 60000],
  approvePerSocket: [20, 600000],
  whoPerIp: [20, 60000],
  fails: 5, // refused approvals before a code is thrown away
  codes: 4096,
};

export function createPairing({ verify, handleOf = (a) => a?.handle || null, now = Date.now, limits = {}, authorizeDevice, showDeviceCode } = {}) {
  const L = { ...PAIR_LIMITS, ...limits };
  const codes = new Map(); // code → { socket, approve, until, fails }
  const made = limiter(...L.createPerSocket, now), madeFrom = limiter(...L.createPerIp, now);
  const tried = limiter(...L.approvePerIp, now), triedOn = limiter(...L.approvePerSocket, now);
  const started = limiter(...L.approvePerIp, now);
  const asked = limiter(...L.whoPerIp, now);
  const discard = (code) => {
    codes.get(code)?.controller?.abort();
    codes.delete(code);
  };
  const sweep = () => { for (const [code, e] of codes) if (e.until <= now()) discard(code); };
  const live = (code) => {
    const e = codes.get(code);
    if (e && e.until <= now()) discard(code);
    return codes.get(code) || null;
  };
  const drop = (socket) => { for (const [code, e] of codes) if (e.socket === socket) discard(code); };
  async function seat(code, entry, token) {
    let account = null;
    try { account = await verify(token); } catch {}
    if (live(code) !== entry) return { status: 410, error: 'gone' };
    const handle = account && handleOf(account);
    if (!handle) {
      if (++entry.fails >= L.fails) discard(code);
      return account ? { status: 403, error: 'handle' } : { status: 401, error: 'account' };
    }
    drop(entry.socket);
    return entry.approve(account, token) ? { status: 200, ok: true, handle } : { status: 410, error: 'gone' };
  }
  return {
    get size() { return codes.size; },
    drop,
    // A new code for this socket. `approve(account)` is the socket's own
    // sign-in: it answers whether the socket took it.
    async create(socket, ip, approve) {
      if (!made(socket) || !madeFrom(ip || 'unknown')) return { error: 'slow' };
      sweep();
      const mine = [...codes].filter(([, e]) => e.socket === socket);
      const pending = mine.find(([, e]) => e.device);
      if (pending) {
        const [code, e] = pending;
        return { code, number: await pairNumber(code), userCode: e.userCode, ttl: e.until - now() };
      }
      if (codes.size >= L.codes) return { error: 'busy' };
      for (const [code] of mine.slice(0, Math.max(0, mine.length - L.live + 1))) discard(code);
      // (Seven URL-safe letters, 42 bits: short enough that its address is a small QR (2026-11-30, @jeffrey). A guess is worth little: a code lives two minutes, five wrong tries throw it away, an address gets ten tries a minute, and one that lands only seats the guesser on someone's screen.)
      const code = randomBytes(6).toString('base64url').slice(0, 7);
      codes.set(code, { socket, approve, until: now() + L.ttl, fails: 0 });
      return { code, number: await pairNumber(code), ttl: L.ttl };
    },
    async device(code, ip) {
      if (!started(ip || 'unknown')) return { status: 429, error: 'slow' };
      const entry = live(code);
      if (!entry) return { status: 410, error: 'gone' };
      if (!authorizeDevice) return { status: 200, mode: 'browser' };
      if (!triedOn(entry.socket)) return { status: 429, error: 'slow' };
      if (!entry.device) {
        // Only one pending grant per screen, including across QR rotations.
        for (const [other, e] of codes) if (other !== code && e.socket === entry.socket) discard(other);
        entry.controller = new AbortController();
        const signal = AbortSignal.any([entry.controller.signal, AbortSignal.timeout(Math.max(1, entry.until - now()))]);
        entry.device = (async () => {
          const grant = await authorizeDevice(signal);
          if (signal.aborted || live(code) !== entry) throw Error('Pair expired');
          entry.userCode = grant.userCode;
          showDeviceCode(entry.socket, { code, number: await pairNumber(code), userCode: grant.userCode, ttl: entry.until - now() });
          void grant.token().then(token => seat(code, entry, token))
            .catch(() => ({ error: 'ended' })).then(result => {
              if (codes.get(code) !== entry) return;
              discard(code);
              showDeviceCode(entry.socket, { code, error: result.error || 'ended' });
            });
          return grant.url;
        })();
      }
      try { return { status: 200, url: await entry.device }; }
      catch { discard(code); return { status: 503, error: 'unavailable' }; }
    },
    // The phone asks whose token it holds, to name the handle before the tap.
    async who(token, ip) {
      if (!asked(ip || 'unknown')) return { status: 429, error: 'slow' };
      if (typeof token !== 'string' || !token || token.length > 7500) return { status: 400, error: 'bad' };
      let account = null;
      try { account = await verify(token); } catch {}
      const handle = account && handleOf(account);
      return handle ? { status: 200, ok: true, handle } : account ? { status: 403, error: 'handle' } : { status: 401, error: 'account' };
    },
    // The phone's word: this code, and who I am. → { status, ok, handle, error }
    async approve(code, token, ip) {
      if (!tried(ip || 'unknown')) return { status: 429, error: 'slow' };
      if (typeof code !== 'string' || !CODE.test(code) || typeof token !== 'string' || !token || token.length > 7500)
        return { status: 400, error: 'bad' };
      const entry = live(code);
      if (!entry) return { status: 410, error: 'gone' };
      if (!triedOn(entry.socket)) return { status: 429, error: 'slow' };
      return seat(code, entry, token);
    },
  };
}

// Who is asking, behind Caddy and the edge: their word for it is taken only
// when the connection itself comes from this machine.
export function ipOf(req) {
  const peer = req.socket?.remoteAddress || '';
  if (!/^(::1|127\.|::ffff:127\.)/.test(peer)) return peer;
  const told = req.headers['cf-connecting-ip'] || String(req.headers['x-forwarded-for'] || '').split(',').pop().trim();
  return (typeof told === 'string' && /^[0-9a-f:.]{3,45}$/i.test(told) && told) || peer;
}

// A small JSON body, or null.
export async function jsonBody(req, max = 9000) {
  let size = 0;
  const parts = [];
  try {
    for await (const part of req) {
      if ((size += part.length) > max) return null;
      parts.push(part);
    }
    return JSON.parse(Buffer.concat(parts).toString());
  } catch {
    return null;
  }
}
