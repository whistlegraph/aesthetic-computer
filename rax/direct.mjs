// 🛣️ The game socket's straight road to California (2026-12-21, @jeffrey:
// "340ms to rax seems like a lot"). The page comes through Cloudflare, and one
// connection in two from Los Angeles was carried by way of Dublin, Paris or
// London, and stayed there for as long as it was open. ca.rax.ac is the same
// server without the edge in front (lith/Caddyfile). It takes this one socket.
// When it does not answer, the next try goes by the edge, as all did before.
export const STRAIGHT = 'ca.rax.ac';
export const ROUTE_PROBE = 'rax-route-v1';
const WAIT = 4000, REST = 30000; // ms: for it to open, and before it is tried again
const HOME = /^((p[2-4]\.)?rax\.ac|(www\.)?aesthetic\.computer)$/;
const SLOW_MS = 900, SUSTAIN_MS = 2000, PROBE_MS = 2500;

// A deliberate reconnect can end a round or forget a one-visit phone
// pairing. Leave these on the ordinary silent-socket recovery path.
export function canReroute(snapshot, seat, member, canResume) {
  return !!snapshot && seat >= 0 && !!member && (!member.signedIn || !!canResume) &&
    snapshot.court?.status !== 'live' && !snapshot.duel?.holders?.includes(seat) &&
    snapshot.training?.seat !== seat;
}

// Only the current page remembers the preference. An unopened socket and a
// measured switch both need to influence the next call to connect().
export function gameRoutes() {
  let edgeUntil = -Infinity, checkAfter = -Infinity;
  return function open(url, { where = globalThis.location, Socket = globalThis.WebSocket, now = () => performance.now() } = {}) {
    if (!HOME.test(where?.host || '') || url.host !== where.host || url.protocol !== 'wss:' ||
        !/^\/(?:rax\/|dool\/)?play$/.test(url.pathname)) return new Socket(url);
    const direct = directURL(url);
    let straight = now() >= edgeUntil, socket;
    if (straight) {
      try { socket = new Socket(direct); }
      catch { straight = false; edgeUntil = now() + REST; }
    }
    socket ??= new Socket(url);
    if (straight) {
      // Sign-in and release checks use the logical page origin.
      Object.defineProperty(socket, 'url', { value: url.href });
      socket.straight = true;
    }
    const other = new URL(straight ? url : direct);
    other.search = ''; // No room, passage, identity or game parameters on a probe.
    let opened = false, since = null, previous = -Infinity, probe, deadline, measured;
    const cancel = () => {
      clearTimeout(deadline);
      const old = probe;
      probe = null;
      old?.close();
    };
    const reset = () => {
      since = measured = null;
      cancel();
    };
    const useOther = () => {
      edgeUntil = straight ? now() + REST : -Infinity;
      reset();
    };
    const slow = setTimeout(() => {
      if (!opened) { useOther(); socket.close(); }
    }, WAIT);
    socket.addEventListener('open', () => { opened = true; clearTimeout(slow); });
    socket.addEventListener('close', () => {
      clearTimeout(slow);
      reset();
      if (!opened) useOther();
    });
    function sample() {
      checkAfter = now() + 10000;
      let candidate, sent, replies = 0, worst = 0;
      try { probe = candidate = new Socket(other, ROUTE_PROBE); }
      catch { return; }
      deadline = setTimeout(cancel, PROBE_MS);
      const ping = () => {
        if (candidate !== probe) return;
        sent = now();
        try { candidate.send('?'); } catch { cancel(); }
      };
      candidate.onopen = ping;
      candidate.onmessage = ({data}) => {
        if (candidate !== probe) return;
        if (data !== '!' || sent == null) return cancel();
        worst = Math.max(worst, now() - sent);
        if (++replies < 2) return ping();
        measured = worst;
        cancel();
      };
      candidate.onclose = candidate.onerror = () => { if (candidate === probe) cancel(); };
    }
    socket.raxRoute = {
      name: straight ? 'direct' : 'edge',
      timeout: useOther,
      reset,
      get checking() { return !!probe; },
      // Decide on a foreground frame, never in the probe callback. Recheck
      // the live socket after the measurement, including time spent hidden.
      switchIfSlow(delay) {
        const at = now(), gap = at - previous;
        previous = at;
        if (!opened || socket.readyState !== 1 || !(delay >= SLOW_MS)) {
          if (since != null) reset();
          return false;
        }
        if (gap > 350) reset();
        since ??= at;
        if (measured != null) {
          const faster = measured < Math.min(450, delay / 2);
          if (!faster) { reset(); return false; }
          useOther();
          checkAfter = at + REST;
          return true;
        }
        if (!probe && at >= checkAfter && at - since >= SUSTAIN_MS) sample();
        return false;
      },
    };
    return socket;
  };
}

export const gameSocket = gameRoutes();

function directURL(url) {
  const road = new URL(url);
  road.host = STRAIGHT;
  road.pathname = '/rax/play';
  if (globalThis.raxCountry) road.searchParams.set('country', globalThis.raxCountry); // (index.html asks the edge for it)
  return road;
}
