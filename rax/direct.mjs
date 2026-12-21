// 🛣️ The game socket's straight road to California (2026-12-21, @jeffrey:
// "340ms to rax seems like a lot"). The page comes through Cloudflare, and one
// connection in two from Los Angeles was carried by way of Dublin, Paris or
// London, and stayed there for as long as it was open. ca.rax.ac is the same
// server without the edge in front (lith/Caddyfile). It takes this one socket.
// When it does not answer, the next try goes by the edge, as all did before.
export const STRAIGHT = 'ca.rax.ac';
const WAIT = 4000, REST = 30000; // ms: for it to open, and before it is tried again
const HOME = /^(p[2-4]\.)?rax\.ac$/;
let restUntil = -Infinity;

export function gameSocket(url, { where = globalThis.location, Socket = globalThis.WebSocket, now = () => performance.now() } = {}) {
  if (!HOME.test(where?.host || '') || url.host !== where.host || now() < restUntil) return new Socket(url);
  const road = new URL(url);
  road.host = STRAIGHT;
  road.pathname = '/rax/play';
  if (globalThis.raxCountry) road.searchParams.set('country', globalThis.raxCountry); // (index.html asks the edge for it)
  const socket = new Socket(road);
  // It is the page's own server: whoever asks where this socket goes (sign-in, releases) hears the page's address.
  Object.defineProperty(socket, 'url', { value: url.href });
  socket.straight = true;
  let opened = false;
  const slow = setTimeout(() => { if (!opened) socket.close(); }, WAIT);
  socket.addEventListener('open', () => { opened = true; clearTimeout(slow); });
  socket.addEventListener('close', () => { clearTimeout(slow); if (!opened) restUntil = now() + REST; });
  return socket;
}
