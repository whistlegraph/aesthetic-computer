// Agent Mark, 26.11.29
// 🤖 An agent linked to a handle stands after that handle, in the piece's own
// pixels: an antenna and a head, 7 × 7. This is the one drawing of it and the
// one link to the presence relay (the room lib/agent-presence.mjs joins for
// the tab's title), shared by every piece that shows the handle: the prompt,
// chat. No page element is laid over a picture for it.
//   linkAgents($.handle())      each paint; null on leave. Returns how many are linked.
//   drawAgentMark($, x, y)      the mark, its top left at x, y.

export const AGENT_MARK = { w: 7, h: 7 };

const GREEN = [70, 200, 90], PINK = [180, 72, 135], DEEP = [120, 44, 92], WHITE = [255, 255, 255];
const BOXES = [
  [2, 0, 3, 1, GREEN], [3, 1, 1, 1, GREEN], // antenna
  [1, 2, 5, 1, PINK], [0, 3, 7, 3, PINK], [1, 6, 5, 1, DEEP], // head and jaw
  [1, 4, 1, 1, WHITE], [5, 4, 1, 1, WHITE], // eyes
];
export function drawAgentMark({ ink }, x, y) {
  for (const [dx, dy, w, h, color] of BOXES) ink(color).box(x + dx, y + dy, w, h);
}

const RELAY = "wss://session-server.aesthetic.computer/agent-presence";
const RETRY_MS = 30000;
const link = { room: null, socket: null, agents: 0, tryAt: 0 };

export function linkAgents(handle) {
  const room = String(handle || "").toLowerCase().replace(/^@/, "");
  const fits = /^[a-z0-9_-]{1,32}$/.test(room), now = Date.now();
  if (link.room !== (fits ? room : null)) {
    try { link.socket?.close(); } catch {}
    Object.assign(link, { room: fits ? room : null, socket: null, agents: 0, tryAt: 0 });
  }
  if (!link.room || link.socket || now < link.tryAt || typeof WebSocket === "undefined") return link.agents;
  link.tryAt = now + RETRY_MS;
  let socket;
  try { socket = new WebSocket(`${RELAY}?room=${link.room}&role=surface`); } catch { return link.agents; }
  link.socket = socket;
  socket.onmessage = (e) => {
    try {
      const said = JSON.parse(e.data);
      if (said.type === "agent-presence:status" && link.socket === socket) link.agents = (said.content?.agents || []).length;
    } catch {}
  };
  socket.onclose = () => { if (link.socket === socket) { link.socket = null; link.agents = 0; } };
  socket.onerror = () => { try { socket.close(); } catch {} };
  return link.agents;
}
