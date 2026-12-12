// agent-link — the 🤖 after the handle. AC's presence relay keeps a room per
// handle; an agent attached to it (acin, a coach) is counted there, and every
// surface that shows the handle marks it: the prompt and chat draw a 7 x 7
// robot (system lib/agent-mark.mjs), rax its own. This is the terminal's:
// join the room as a surface, keep the count, say when it changes.

const RELAY = "wss://session-server.aesthetic.computer/agent-presence";
const RETRY_MS = 30_000;

export const AGENT_MARK = "🤖";

export class AgentLink {
  constructor({ onchange = () => {}, connect = (url) => new WebSocket(url), retryMs = RETRY_MS } = {}) {
    Object.assign(this, { onchange, connect, retryMs, room: null, socket: null, agents: 0, timer: null });
  }

  // The handle on show; null or a name the relay would refuse leaves the room.
  watch(handle) {
    const name = String(handle || "").toLowerCase().replace(/^@/, "");
    const room = /^[a-z0-9_-]{1,32}$/.test(name) ? name : null;
    if (room === this.room) return;
    this.close();
    this.room = room;
    if (room) this.#open(room);
  }

  close() {
    clearTimeout(this.timer);
    const socket = this.socket;
    this.room = this.socket = this.timer = null;
    try { socket?.close(); } catch {}
    this.#count(0);
  }

  #count(agents) {
    if (agents === this.agents) return;
    this.agents = agents;
    this.onchange(agents);
  }

  #open(room) {
    let socket;
    try { socket = this.connect(`${RELAY}?room=${room}&role=surface`); } catch { return this.#retry(room); }
    this.socket = socket;
    socket.onmessage = (event) => {
      if (this.socket !== socket) return;
      try {
        const said = JSON.parse(event.data);
        if (said.type === "agent-presence:status") this.#count((said.content?.agents || []).length);
      } catch {}
    };
    socket.onclose = () => {
      if (this.socket !== socket) return;
      this.socket = null;
      this.#count(0);
      this.#retry(room);
    };
    socket.onerror = () => { try { socket.close(); } catch {} };
  }

  #retry(room) {
    clearTimeout(this.timer);
    this.timer = setTimeout(() => { if (this.room === room && !this.socket) this.#open(room); }, this.retryMs);
    this.timer.unref?.();
  }
}
