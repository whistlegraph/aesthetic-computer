// Agent Presence (client), 26.09.03
// Connects this AC surface to the presence relay under the user's handle and
// says in the tab's title when an agent is linked in. The mark itself is not
// the page's: a piece that shows the handle draws it after the name, in its
// own pixels (lib/agent-mark.mjs: the prompt, chat; rax draws its own), so no
// page element is laid over a picture.

const RELAY_HOST = "session-server.aesthetic.computer";
const RETRY_MS = 30 * 1000;

let socket = null;
let currentRoom = null;
let retryTimer = null;

// The tab says so: while an agent is linked the title starts with a
// robot, kept there when a piece renames the tab, and taken off after.
const ROBOT = "🤖 ";
let titleLinked = false;
let titleWatch = null;
function markTitle() {
  const bare = document.title.startsWith(ROBOT) ? document.title.slice(ROBOT.length) : document.title;
  const want = titleLinked ? ROBOT + bare : bare;
  if (document.title !== want) document.title = want;
}
function linkTitle(linked) {
  titleLinked = linked;
  if (!titleWatch && typeof MutationObserver === "function") {
    titleWatch = new MutationObserver(markTitle);
    titleWatch.observe(document.head, { subtree: true, childList: true, characterData: true });
  }
  markTitle();
}

// 🤝 One link for the window: a world under the page reads the count here instead of opening its own (rax/client.mjs `linkAgents`).
const show = (agents) => {
  window.acAgentPresence = { room: currentRoom, agents: agents.length, linked: !!socket };
  linkTitle(agents.length > 0);
};

function connect(room) {
  const dev = location.hostname === "localhost";
  const url = dev
    ? `ws://localhost:8889/agent-presence?room=${room}&role=surface`
    : `wss://${RELAY_HOST}/agent-presence?room=${room}&role=surface`;
  try {
    socket = new WebSocket(url);
  } catch {
    return; // No relay reachable; the mark just never lights.
  }
  socket.onmessage = (event) => {
    let message;
    try { message = JSON.parse(event.data); } catch { return; }
    if (message.type === "agent-presence:status") {
      show(message.content?.agents || []);
    }
  };
  const retry = () => {
    socket = null;
    show([]);
    if (currentRoom !== room) return; // Superseded by a newer start.
    clearTimeout(retryTimer);
    retryTimer = setTimeout(() => {
      if (currentRoom === room && !socket) connect(room);
    }, RETRY_MS);
  };
  socket.onclose = retry;
  socket.onerror = () => socket?.close();
}

// Idempotent: bios calls this whenever the handle lands or changes.
export function startAgentPresence({ room }) {
  const name = String(room || "").toLowerCase().replace(/^@/, "");
  if (!/^[a-z0-9_-]{1,32}$/.test(name)) return;
  if (name === currentRoom && socket) return;
  currentRoom = name;
  clearTimeout(retryTimer);
  if (socket) { try { socket.close(); } catch { /* replaced */ } socket = null; }
  connect(name);
}
