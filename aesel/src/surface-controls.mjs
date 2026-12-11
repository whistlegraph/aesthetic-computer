// Session-owned links for Aesel chat. Pane presence reports the handle's
// surface count; only the Rax lane can ask a tab for its own frame stats.
import { EventEmitter } from "node:events";
import { RaxLink } from "./rax-link.mjs";

const tool = {
  name: "ac_surface",
  description: "Link your AC Pane badge or inspect your signed-in Rax tab. Rax state reads the room; perf reads client FPS and renderer, plus a profile with seconds. Connections stay open between turns.",
  input_schema: {
    type: "object",
    properties: {
      surface: { type: "string", enum: ["pane", "rax"] },
      action: { type: "string", enum: ["status", "attach", "state", "perf", "detach"] },
      seconds: { type: "integer", minimum: 1, maximum: 10 },
    },
    required: ["surface", "action"],
    additionalProperties: false,
  },
};

class PanePresence extends EventEmitter {
  constructor(handle, WebSocketImpl, relay) {
    super();
    const url = new URL("/agent-presence", relay);
    url.search = new URLSearchParams({ room: handle, role: "agent", label: "aesel" });
    this.status = "connecting";
    const socket = new WebSocketImpl(url);
    this.socket = socket;
    socket.onmessage = ({ data }) => {
      if (this.socket !== socket) return;
      let message;
      try { message = JSON.parse(data); } catch { return; }
      const { type, content } = message || {};
      if (type === "agent-presence:error") return this.end(content?.message || "Presence relay refused the connection.");
      if (type !== "agent-presence:status" || content?.room !== handle || !Number.isInteger(content.surfaces)) return;
      this.surfaces = content.surfaces;
      this.status = this.surfaces > 0 ? "linked" : "waiting";
      this.emit("status");
    };
    socket.onclose = () => this.end("Presence relay disconnected.");
    socket.onerror = () => this.end("Could not reach the presence relay.");
  }

  end(reason) {
    if (!this.socket) return;
    const socket = this.socket;
    this.socket = null;
    this.status = "ended";
    this.reason = reason;
    this.surfaces = undefined;
    try { socket.close(); } catch {}
    this.emit("status");
  }
}

function awaitHandshake(link, waitMs) {
  if (link.status !== "connecting") return;
  return new Promise((resolve) => {
    const done = () => {
      clearTimeout(timer);
      link.off("status", done);
      resolve();
    };
    const timer = setTimeout(done, waitMs);
    link.once("status", done);
  });
}

export function createSurfaceControls({
  session,
  WebSocketImpl = globalThis.WebSocket,
  presenceRelay = process.env.AC_PRESENCE_RELAY || "wss://session-server.aesthetic.computer",
  handshakeMs = 2500,
} = {}) {
  const links = new Map();
  let owner;
  let closed = false;

  function detach(surface) {
    const link = links.get(surface);
    links.delete(surface);
    link?.end();
  }

  function syncAccount() {
    const current = session?.signedIn ? session.handle?.toLowerCase() : null;
    if (owner !== current) {
      for (const surface of links.keys()) detach(surface);
      owner = current;
    }
    return current;
  }
  session?.on?.("change", syncAccount);

  function status(surface) {
    const link = links.get(surface);
    const state = link?.status || "idle";
    const result = { surface, handle: owner || null, status: state };
    if (!owner) return { ...result, status: "signed-out", next: "Sign in with /login." };
    if (state === "ended") return { ...result, reason: link.reason, operations: ["attach"] };
    if (state === "idle") return { ...result, operations: surface === "rax" ? ["attach", "state", "perf"] : ["attach"] };
    if (state === "connecting") return { ...result, next: "The handshake is pending. Check status." };
    if (surface === "pane") return {
      ...result, source: "AC handle presence relay", surfaces: link.surfaces, operations: ["status", "detach"],
      ...(state === "waiting" && { next: "Open an AC surface signed in with this handle." }),
    };
    if (state === "asking") return { ...result, next: "Press Enter in your Rax tab to approve Aesel." };
    if (state === "waiting") return { ...result, next: "Open a Rax tab signed in with this handle." };
    return { ...result, operations: ["state", "perf", "detach"] };
  }

  return {
    tools: () => [tool],
    has: (name) => name === tool.name,
    async run(name, { surface, action = "status", seconds } = {}) {
      if (closed) throw new Error("This surface session has closed.");
      if (name !== tool.name || !["rax", "pane"].includes(surface)) throw new Error("Choose the pane or rax surface.");
      if (!tool.input_schema.properties.action.enum.includes(action)) throw new Error("Unknown surface action.");
      if (seconds !== undefined && (action !== "perf" || !Number.isInteger(seconds) || seconds < 1 || seconds > 10)) {
        throw new Error("Use 1 to 10 seconds for a Rax profile.");
      }
      const handle = syncAccount();
      if (action === "detach") detach(surface);
      if (!handle || action === "status" || action === "detach") return status(surface);
      if (surface === "pane" && action !== "attach") throw new Error("Pane supports badge presence. Choose rax for room and frame stats.");

      let link = links.get(surface);
      if (!link || (link.status === "ended" && action === "attach")) {
        if (surface === "pane") {
          if (!/^[a-z0-9_-]{1,32}$/.test(handle)) throw new Error("This handle has no presence room.");
          link = new PanePresence(handle, WebSocketImpl, presenceRelay);
        } else {
          link = new RaxLink({ WebSocketImpl, token: () => handle === syncAccount() && session.token() });
          link.connect();
        }
        links.set(surface, link);
      }
      await awaitHandshake(link, handshakeMs);
      syncAccount();
      if (links.get(surface) !== link || action === "attach" || link.status !== "flying") return status(surface);

      const result = action === "perf" ? await link.call("perf", { ms: (seconds || 0) * 1000 }) : await link.call("state");
      syncAccount();
      if (links.get(surface) !== link) return status(surface);
      if (!result || result.ok === false) return { ...status(surface), error: result?.error || "No answer from the tab." };
      if (action === "state") {
        const { room, place, you, connected } = result;
        return { ...status(surface), source: "Rax tab state", room, place, you, connected };
      }
      const { backend, pace, mode, sections, top, ms } = result;
      return {
        ...status(surface), source: "Rax tab frame stats", renderer: backend ?? null,
        fps: pace?.frames > 0 ? pace.fps ?? null : null, frames: pace?.frames ?? null,
        ...(seconds !== undefined && { mode, ms, pace, sections, top }),
      };
    },
    close() {
      closed = true;
      session?.off?.("change", syncAccount);
      for (const surface of links.keys()) detach(surface);
    },
  };
}
