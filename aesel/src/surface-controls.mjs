// Session-owned links for Aesel chat. Pane presence reports the handle's
// surface count; only the Rax lane can ask a tab for its own frame stats.
import { EventEmitter } from "node:events";
import { RaxLink } from "./rax-link.mjs";

const scenes = ["rax", "prompt", "prompt-over-rax"];
const tool = {
  name: "ac_surface",
  description: "Link Pane or inspect a signed-in Rax tab. For FPS use sample, a read-only wait for one stable scene and loaded revision. Returns callback and draw FPS, p95 gap and stalls. state reads the room. perf with seconds instruments functions.",
  input_schema: {
    type: "object",
    properties: {
      surface: { type: "string", enum: ["pane", "rax"] },
      action: { type: "string", enum: ["status", "attach", "state", "sample", "perf", "detach"] },
      seconds: { type: "integer", minimum: 1, maximum: 10 },
      waitSeconds: { type: "integer", minimum: 0, maximum: 30, default: 5 },
      scene: { type: "string", enum: scenes },
      revision: { type: "string", pattern: "^[0-9a-fA-F]{7,40}$" },
      focused: { type: "boolean" },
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

function awaitHandshake(link, waitMs, sample, signal) {
  const pending = () => link.status === "connecting" || (sample && link.status === "waiting");
  if (!pending() || waitMs <= 0 || signal?.aborted) return;
  return new Promise((resolve) => {
    const changed = () => { if (!pending()) done(); };
    const done = () => {
      clearTimeout(timer);
      link.off("status", changed);
      signal?.removeEventListener("abort", done);
      resolve();
    };
    const timer = setTimeout(done, waitMs);
    link.on("status", changed);
    signal?.addEventListener("abort", done, { once: true });
  });
}

// Only carry comparable measurements from this particular approved tab.
const sameSetup = ["scene", "focused", "renderer", "width", "height", "dpr", "resting", "stallMs"];
const rates = ["displayFps", "drawFps", "p95Ms", "stalls"];
const revisionLabel = value => typeof value === "string" && /^(?:local|[a-f0-9]{7,40})$/i.test(value);
const reasonText = value => typeof value === "string" && value.trim()
  ? value.replace(/[\p{Cc}\p{Cf}]+/gu, " ").trim().slice(0, 160) || "Frame sample failed." : "Frame sample failed.";
function measurement(result, target, previous) {
  if (!result) return { error: "No answer from the tab." };
  if (result.ok === false) {
    const { scene, revision, focused } = result.observed || {};
    return { error: reasonText(result.error), ...(result.observed && {observed: {
      ...(scenes.includes(scene) && {scene}), ...(revisionLabel(revision) && {revision}),
      ...(typeof focused === "boolean" && {focused}),
    }}) };
  }
  if (result.mode !== "cadence") return { error: "This tab does not support read-only frame samples. Load a current build." };
  if (result.ok !== true || !scenes.includes(result.scene) || (target.scene && target.scene !== result.scene) ||
      !revisionLabel(result.revision) || !revisionLabel(result.bootRevision) ||
      (target.revision && !result.revision.toLowerCase().startsWith(target.revision.toLowerCase())) ||
      typeof result.focused !== "boolean" || typeof result.resting !== "boolean" ||
      (target.focused !== undefined && target.focused !== result.focused) ||
      typeof result.renderer !== "string" || !/^[\w.-]{1,48}$/.test(result.renderer) ||
      !["width","height","frames"].every(k=>Number.isSafeInteger(result[k]) && result[k]>0) ||
      !["dpr","stallMs"].every(k=>Number.isFinite(result[k]) && result[k]>0) ||
      !Number.isSafeInteger(result.draws) || result.draws < 0 ||
      !Number.isInteger(result.stalls) || result.stalls > result.frames ||
      ![...rates, "ms"].every(k => Number.isFinite(result[k]) && result[k] >= 0) || result.ms < target.sampleMs ||
      result.p95Ms > result.ms || Math.abs(result.displayFps-result.frames*1000/result.ms) > .15 ||
      Math.abs(result.drawFps-result.draws*1000/result.ms) > .15) {
    return { error: "Incomplete or mismatched frame sample." };
  }
  const keys = [...sameSetup, "revision", "bootRevision", "ms", "frames", "draws", ...rates];
  const sample = Object.fromEntries(keys.map(k => [k, result[k]]));
  if (previous && sameSetup.every(k => previous[k] === sample[k]) && previous.seconds === target.sampleMs / 1000) {
    sample.before = { revision: previous.revision, bootRevision: previous.bootRevision, ms: previous.ms,
      ...Object.fromEntries(rates.map(k => [k, previous[k]])) };
  }
  return sample;
}

export function createSurfaceControls({
  session,
  WebSocketImpl = globalThis.WebSocket,
  presenceRelay = process.env.AC_PRESENCE_RELAY || "wss://session-server.aesthetic.computer",
  handshakeMs = 2500,
} = {}) {
  const links = new Map();
  const samples = new WeakMap();
  const retained = new WeakSet();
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
    if (state === "ended") return { ...result, reason: reasonText(link.reason), operations: ["attach"] };
    if (state === "idle") return { ...result, operations: surface === "rax" ? ["attach", "state", "sample", "perf"] : ["attach"] };
    if (state === "connecting") return { ...result, next: "The handshake is pending. Check status." };
    if (surface === "pane") return {
      ...result, source: "AC handle presence relay", surfaces: link.surfaces, operations: ["status", "detach"],
      ...(state === "waiting" && { next: "Open an AC surface signed in with this handle." }),
    };
    if (state === "asking") return { ...result, next: "Press Enter in your Rax tab to approve Aesel." };
    if (state === "waiting") return { ...result, next: "Open a Rax tab signed in with this handle." };
    return { ...result, operations: ["state", "sample", "perf", "detach"] };
  }

  return {
    tools: () => [tool],
    has: (name) => name === tool.name,
    lastSample() {
      syncAccount();
      const last = samples.get(links.get("rax"));
      return last && { ...last };
    },
    clearSamples() { samples.delete(links.get("rax")); },
    async run(name, { surface, action = "status", seconds, waitSeconds, scene, revision, focused } = {}, { signal } = {}) {
      signal?.throwIfAborted();
      if (closed) throw new Error("This surface session has closed.");
      if (name !== tool.name || !["rax", "pane"].includes(surface)) throw new Error("Choose the pane or rax surface.");
      if (!tool.input_schema.properties.action.enum.includes(action)) throw new Error("Unknown surface action.");
      const sample = action === "sample";
      if (seconds !== undefined && ((!sample && action !== "perf") || !Number.isInteger(seconds) || seconds < 1 || seconds > 10)) {
        throw new Error("Use 1 to 10 seconds for a Rax sample or profile.");
      }
      if ((!sample && [waitSeconds, scene, revision, focused].some(value => value !== undefined)) ||
          (waitSeconds !== undefined && (!Number.isInteger(waitSeconds) || waitSeconds < 0 || waitSeconds > 30)) ||
          (scene !== undefined && !scenes.includes(scene)) || (focused !== undefined && typeof focused !== "boolean") ||
          (revision !== undefined && (typeof revision !== "string" || !/^[0-9a-f]{7,40}$/i.test(revision)))) {
        throw new Error("Use sample with a Rax scene, 7–40 character revision, boolean focus and 0–30 seconds to wait.");
      }
      const handle = syncAccount();
      if (action === "detach") detach(surface);
      if (!handle || action === "status" || action === "detach") return status(surface);
      if (surface === "pane" && action !== "attach") throw new Error("Pane supports badge presence. Choose rax for room and frame stats.");

      let link = links.get(surface);
      const retry = sample && ["the tab closed", "idle"].includes(link?.reason);
      if (!link || (link.status === "ended" && (action === "attach" || retry))) {
        if (surface === "pane") {
          if (!/^[a-z0-9_-]{1,32}$/.test(handle)) throw new Error("This handle has no presence room.");
          link = new PanePresence(handle, WebSocketImpl, presenceRelay);
        } else {
          link = new RaxLink({ WebSocketImpl, token: () => handle === syncAccount() && session.token() });
          link.connect();
        }
        links.set(surface, link);
      }
      if (!sample) retained.add(link);
      const waitMs = sample ? (waitSeconds ?? 5) * 1000 : handshakeMs;
      const until = Date.now() + waitMs;
      await awaitHandshake(link, waitMs, sample, signal);
      syncAccount();
      if (sample && links.get(surface) === link && ["connecting", "waiting"].includes(link.status)) {
        if (!retained.has(link) && link.listenerCount("status") === 0) detach(surface);
        signal?.throwIfAborted();
        return { surface, handle, status:status(surface).status, error: "No signed-in Rax tab became available in time." };
      }
      signal?.throwIfAborted();
      if (links.get(surface) !== link || action === "attach" || link.status !== "flying") return status(surface);

      retained.add(link);
      // A previous client ignores sampleMs. ms:0 prevents starting its profiler.
      const target = { ms: 0, sampleMs: (seconds ?? 2) * 1000, waitMs: Math.max(0, until - Date.now()), scene, revision, focused };
      const result = sample
        ? await link.request("perf", [target], { signal, timeoutMs: target.waitMs + target.sampleMs + 3000 })
        : action === "perf" ? await link.call("perf", { ms: (seconds || 0) * 1000 }) : await link.call("state");
      signal?.throwIfAborted();
      syncAccount();
      if (links.get(surface) !== link || link.status !== "flying") return status(surface);
      if (sample) {
        const data = measurement(result, target, samples.get(link));
        if (!data.error) {
          const { before, ...current } = data;
          samples.set(link, { ...current, seconds: target.sampleMs / 1000 });
        }
        return { ...status(surface), source: "Rax tab frame sample", ...data };
      }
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

// Direct terminal access uses the same signed-in session, validation and
// cancellation as a model call. No inference round trip.
export function sampleRequest(text) {
  const input = {surface: "rax", action: "sample"};
  for (const word of String(text || "").trim().split(/\s+/).filter(Boolean)) {
    if (scenes.includes(word) && !input.scene) input.scene = word;
    else if (/^[0-9a-f]{7,40}$/i.test(word) && !input.revision) input.revision = word;
    else if (/^(?:[1-9]|10)s?$/.test(word) && !input.seconds) input.seconds = parseInt(word, 10);
    else if (/^(?:un)?focused$/.test(word) && input.focused === undefined) input.focused = word === "focused";
    else if (/^wait=(?:\d|[12]\d|30)$/.test(word) && input.waitSeconds === undefined) input.waitSeconds = Number(word.slice(5));
    else throw Error("/sample [rax|prompt|prompt-over-rax] [1–10s] [revision] [focused|unfocused] [wait=0–30]");
  }
  return input;
}

export function sampleText(value) {
  if (value.error || !value.frames) {
    const {scene, revision} = value.observed || {};
    return [value.error || value.reason || value.next || value.status, scene, revision].filter(Boolean).join(" · ");
  }
  const label = [value.scene, value.revision, value.renderer, value.focused ? "focused" : "unfocused",
    value.width + "×" + value.height, "DPR " + value.dpr];
  const reading = r => r.displayFps + " callback fps · " + r.drawFps + " draw fps · p95 " + r.p95Ms +
    " ms · " + r.stalls + " stalls ≥" + value.stallMs + " ms · " + r.ms + " ms";
  return [label.join(" · "), reading(value), value.before && "Before (" + value.before.revision + ") " + reading(value.before)].filter(Boolean).join("\n");
}
