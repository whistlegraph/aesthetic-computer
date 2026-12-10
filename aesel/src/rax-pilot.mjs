// 🛸 The RAX cockpit's pilot (2026-12-09): a few words in, the drone's calls
// out. One turn of Aesel's hosted inference (paid in braincells, the route
// every hosted request takes; the ledger sees it as aesel-rax) with the rax
// lane's calls as its tools (rax-link.mjs → the page's rax/agent.mjs). It
// calls them until what was asked is done, then says so in a line.

import { SITE } from "./ac-session.mjs";
import { DEFAULT_AC_MODEL } from "./provider-defaults.mjs";

const object = (properties = {}, required = []) => ({ type: "object", properties, required, additionalProperties: false });
export const PILOT_TOOLS = Object.freeze([
  { name: "rax_state", description: "Where the drone is and what is near. Returns room, place, you {x, y, z, yaw, facing, health, holding, seated} and nearby [{name, kind, distance in metres, where (ahead / behind / to the left / right), compass}], nearest first. Call it before choosing where to go.", input_schema: object() },
  { name: "rax_walk_to", description: "Go to something nearby by its name (as rax_state lists it), its id, or a side of the room (north, south, east, west), or to a point {x, z}. Resolves when there, when blocked, or after up to 30 seconds.", input_schema: object({ target: { type: "string" }, x: { type: "number" }, z: { type: "number" }, within: { type: "number", description: "How close counts as there, in metres (default 1.5)." } }) },
  { name: "rax_look", description: "Turn to face something nearby by name, or to a yaw in degrees (0 north, 90 east, 180 south, -90 west) and a pitch (up positive).", input_schema: object({ target: { type: "string" }, yaw: { type: "number" }, pitch: { type: "number" } }) },
  { name: "rax_move", description: "Hold the stick: fwd and right from -1 to 1, for up to 20 seconds. For short hops and dodges; use rax_walk_to to go somewhere.", input_schema: object({ fwd: { type: "number" }, right: { type: "number" }, seconds: { type: "number" } }, ["seconds"]) },
  { name: "rax_say", description: "Say something in the room's chat, as the person flying.", input_schema: object({ text: { type: "string" } }, ["text"]) },
  { name: "rax_jump", description: "Jump.", input_schema: object() },
  { name: "rax_use", description: "Use what is in reach (a board, a door, a button).", input_schema: object() },
  { name: "rax_drop", description: "Drop what the drone is holding.", input_schema: object() },
  { name: "rax_perf", description: "How the person's rax tab is running. With no seconds: frames a second, the gap and the work between frames (p50, p95, max, in ms), and what each part of a frame cost. With seconds (1 to 10) it also times the page's own functions for that long and lists the costliest by self time. Read only; the room does not see it.", input_schema: object({ seconds: { type: "number", description: "How long to time the functions; leave out for the frame stats alone." } }) },
  { name: "rax_stop", description: "Stop walking or moving.", input_schema: object() },
]);

// A tool call as one of the lane's calls, or null.
export function laneCall(name, input = {}) {
  const n = (v) => (Number.isFinite(v) ? v : undefined);
  switch (name) {
    case "rax_state": return { verb: "state", args: [] };
    case "rax_walk_to": {
      const to = typeof input.target === "string" && input.target ? input.target : Number.isFinite(input.x) && Number.isFinite(input.z) ? { x: input.x, z: input.z } : null;
      return to === null ? null : { verb: "walkTo", args: [to, { within: n(input.within) ?? 1.5, seconds: 30 }] };
    }
    case "rax_look": return { verb: "look", args: [typeof input.target === "string" && input.target ? input.target : { yaw: n(input.yaw), pitch: n(input.pitch) }] };
    case "rax_move": return { verb: "move", args: [{ fwd: n(input.fwd) ?? 0, right: n(input.right) ?? 0, seconds: Math.min(20, Math.max(0, n(input.seconds) ?? 1)) }] };
    case "rax_say": return typeof input.text === "string" && input.text.trim() ? { verb: "say", args: [input.text.trim().slice(0, 200)] } : null;
    case "rax_jump": return { verb: "jump", args: [] };
    case "rax_use": return { verb: "use", args: [] };
    case "rax_drop": return { verb: "drop", args: [] };
    case "rax_perf": return { verb: "perf", args: [{ ms: Math.min(10, Math.max(0, n(input.seconds) ?? 0)) * 1000 }] };
    case "rax_stop": return { verb: "stop", args: [] };
    default: return null;
  }
}

export const PILOT_SYSTEM = [
  "You are the pilot in the RAX cockpit: you fly the person's own drone in rax, Aesthetic Computer's shared 3D world, through the tools.",
  "Do what is asked with the tools, then answer in one short line, the way a pilot reports over the radio: what you did and what you see. No lists, no markdown.",
  "Interpret the request as a goal. For an open-ended goal, inspect the current scene with rax_state, choose a suitable target, and carry out the steps. Check tool results before reporting success. Names in rax_walk_to and rax_look are the names rax_state gives.",
  "Speak in the room (rax_say) only when asked to say something, and say exactly that.",
  "If a tool answers ok: false, say why in a few words and stop, or try one other way.",
].join("\n");

// Anthropic-style streamed events → the assistant's blocks and why it stopped.
async function readStream(response, onText) {
  const reader = response.body.getReader(), decoder = new TextDecoder();
  const blocks = [], partial = new Map();
  let tail = "", stop = "end_turn";
  for (;;) {
    const { value, done } = await reader.read();
    if (done) break;
    tail += decoder.decode(value, { stream: true });
    let cut;
    while ((cut = tail.indexOf("\n")) !== -1) {
      const line = tail.slice(0, cut).trim();
      tail = tail.slice(cut + 1);
      if (!line.startsWith("data:")) continue;
      let event;
      try { event = JSON.parse(line.slice(5).trim()); } catch { continue; }
      if (event.type === "error") throw new Error(event.error?.message || "the pilot's line broke");
      if (event.type === "content_block_start") {
        const b = event.content_block || {};
        blocks[event.index] = b.type === "tool_use" ? { type: "tool_use", id: b.id, name: b.name, input: {} } : { type: "text", text: b.text || "" };
      } else if (event.type === "content_block_delta") {
        const b = blocks[event.index], d = event.delta || {};
        if (d.type === "text_delta" && b) { b.text += d.text; onText?.(d.text); }
        if (d.type === "input_json_delta") partial.set(event.index, (partial.get(event.index) || "") + (d.partial_json || ""));
      } else if (event.type === "content_block_stop") {
        const b = blocks[event.index];
        if (b?.type === "tool_use" && partial.has(event.index)) { try { b.input = JSON.parse(partial.get(event.index) || "{}"); } catch { b.input = {}; } }
      } else if (event.type === "message_delta" && event.delta?.stop_reason) stop = event.delta.stop_reason;
    }
  }
  return { blocks: blocks.filter(Boolean).filter((b) => b.type !== "text" || b.text), stop };
}

// The last few exchanges, cut where a person's words begin (never between a call and its answer).
export function keepHistory(messages, most = 16) {
  if (messages.length <= most) return messages;
  let start = messages.length - most;
  while (start < messages.length && !(messages[start].role === "user" && typeof messages[start].content === "string")) start++;
  return messages.slice(start);
}

// One ask, flown. call(verb, ...args) is the lane's (RaxLink#call). onEvent
// hears { kind: "tool", name, words } before each call and { kind: "result", ok, error } after.
export async function pilotTurn({ ask, history = [], call, token, site = SITE, model = DEFAULT_AC_MODEL, fetchImpl = fetch, onEvent = () => {}, signal, maxSteps = 8 }) {
  const bearer = typeof token === "function" ? await token() : token;
  if (!bearer) throw new Error("not signed in — run /login");
  const messages = [...history, { role: "user", content: ask }];
  let said = "";
  for (let step = 0; step < maxSteps; step++) {
    const response = await fetchImpl(`${site}/api/easel-inference`, {
      method: "POST", signal,
      headers: { "Content-Type": "application/json", Authorization: `Bearer ${bearer}`, "x-ac-client": "aesel-rax" },
      body: JSON.stringify({ model, system: PILOT_SYSTEM, messages, tools: PILOT_TOOLS, max_tokens: 1024 }),
    });
    if (!response.ok) {
      const refusal = (await response.json().catch(() => null))?.error;
      throw Object.assign(new Error(refusal?.message || `the pilot could not be reached (HTTP ${response.status})`), { status: response.status });
    }
    const { blocks, stop } = await readStream(response, (text) => onEvent({ kind: "text", text }));
    messages.push({ role: "assistant", content: blocks.length ? blocks : [{ type: "text", text: "…" }] });
    said = blocks.filter((b) => b.type === "text").map((b) => b.text).join("").trim() || said;
    const uses = blocks.filter((b) => b.type === "tool_use");
    if (stop !== "tool_use" || !uses.length) return { text: said, history: keepHistory(messages) };
    const results = [];
    for (const use of uses) {
      const lane = laneCall(use.name, use.input);
      onEvent({ kind: "tool", name: use.name, input: use.input });
      const result = lane ? await call(lane.verb, ...lane.args) : { ok: false, error: `no tool called ${use.name}` };
      onEvent({ kind: "result", name: use.name, ok: result?.ok !== false, error: result?.error || null });
      results.push({ type: "tool_result", tool_use_id: use.id, content: JSON.stringify(result ?? null).slice(0, 6000), ...(result?.ok === false ? { is_error: true } : {}) });
    }
    messages.push({ role: "user", content: results });
  }
  return { text: said || "out of steps; say what next", history: keepHistory(messages) };
}
