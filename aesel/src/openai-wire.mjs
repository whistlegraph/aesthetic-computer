// openai-wire.mjs — OpenAI's Responses API behind AcServer's Anthropic loop.
//
// AcServer (ac-server.mjs) speaks the Anthropic Messages API: it posts
// {system, messages, tools, max_tokens, stream} and reads content_block_* and
// message_delta events back. OpenAI serves neither, so this module translates
// both ways and is handed to the loop as its `fetch`. The loop, its history,
// tools and approvals stay exactly as they are; only the wire changes.
//
// The Responses API rather than Chat Completions: its stream says when each
// output item is finished (response.output_item.done), which is what the loop
// needs to run a tool the moment its arguments close (content_block_stop).
// Chat Completions streams tool-call fragments by index and only says they
// are done when the whole response is, and it cannot carry a reasoning model's
// work across tool rounds.

import { usageCounts } from "./usage-receipt.mjs";

export const OPENAI_RESPONSES = "https://api.openai.com/v1/responses";

const textOf = (content) => typeof content === "string" ? content
  : Array.isArray(content) ? content.map((b) => b?.type === "text" ? b.text : b?.type === "image" ? "[image]" : JSON.stringify(b)).join("\n")
  : JSON.stringify(content ?? "");

function userPart(block) {
  if (block.type === "text") return { type: "input_text", text: block.text };
  if (block.type === "image" && block.source?.type === "base64") return { type: "input_image", image_url: `data:${block.source.media_type};base64,${block.source.data}` };
  if (block.type === "image" && block.source?.type === "url") return { type: "input_image", image_url: block.source.url };
  return { type: "input_text", text: textOf([block]) };
}

// Anthropic messages → Responses `input` items. A tool_use becomes a
// function_call, a tool_result a function_call_output keyed by the same id;
// results go before any text in the same user turn, since they answer the
// calls that came just before it.
//
// `reasoning` maps a call id to the encrypted reasoning items that preceded
// that call, kept by openaiFetch; a reasoning model then picks its tool
// rounds up where it left off instead of re-deriving its plan.
export function toInput(messages, reasoning = null) {
  const input = [];
  for (const message of messages) {
    const blocks = typeof message.content === "string" ? [{ type: "text", text: message.content }] : message.content || [];
    if (message.role === "assistant") {
      const text = blocks.filter((b) => b.type === "text" && b.text).map((b) => b.text).join("");
      if (text) input.push({ role: "assistant", content: [{ type: "output_text", text }] });
      for (const b of blocks) if (b.type === "tool_use") {
        for (const item of reasoning?.get(b.id) || []) input.push(item);
        input.push({ type: "function_call", call_id: b.id, name: b.name, arguments: JSON.stringify(b.input ?? {}) });
      }
      continue;
    }
    for (const b of blocks) if (b.type === "tool_result") {
      const output = textOf(b.content);
      input.push({ type: "function_call_output", call_id: b.tool_use_id, output: b.is_error ? `Error: ${output}` : output });
    }
    const parts = blocks.filter((b) => b.type !== "tool_result").map(userPart);
    if (parts.length) input.push({ role: "user", content: parts });
  }
  return input;
}

// The loop's request body → a Responses request. Cache hints and Anthropic's
// `thinking` have no meaning here and are dropped; OpenAI caches long
// prefixes on its own. `store: false` keeps the conversation off OpenAI's
// servers: the loop already sends the whole history every round.
export function toResponsesRequest(body, { maxOutputTokens = 0, reasoning = null } = {}) {
  const system = Array.isArray(body.system) ? body.system.map((b) => b.text).filter(Boolean).join("\n\n") : body.system || "";
  const cap = maxOutputTokens > 0 ? Math.min(maxOutputTokens, body.max_tokens || maxOutputTokens) : body.max_tokens;
  return {
    model: body.model,
    ...(system ? { instructions: system } : {}),
    input: toInput(body.messages || [], reasoning),
    ...(body.tools?.length ? { tools: body.tools.map((t) => ({ type: "function", name: t.name, description: t.description || "", parameters: t.input_schema || { type: "object", properties: {} }, strict: false })) } : {}),
    ...(cap ? { max_output_tokens: cap } : {}),
    ...(body.reasoning?.effort ? { reasoning: { effort: body.reasoning.effort } } : {}),
    stream: true,
    store: false,
    include: ["reasoning.encrypted_content"],
  };
}

// OpenAI counts cached tokens inside input_tokens; Anthropic (and energy.mjs)
// count them apart.
export function toUsage(usage = {}) {
  const counts = usageCounts(usage, {inclusiveInput: true});
  return {
    ...(counts.input !== null && {input_tokens: counts.input}),
    ...(counts.output !== null && {output_tokens: counts.output}),
    ...(counts.cacheRead !== null && {cache_read_input_tokens: counts.cacheRead}),
    ...(counts.cacheWrite !== null && {cache_creation_input_tokens: counts.cacheWrite}),
    ...(counts.reasoningTokens != null && {output_tokens_details: {reasoning_tokens: counts.reasoningTokens}}),
  };
}

// One Responses stream event → zero or more Anthropic stream events. `state`
// carries what spans events: which outputs are tool calls, their arguments so
// far, and whether any tool was called.
export function translateEvent(event, state) {
  const out = [];
  const index = event.output_index ?? 0;
  switch (event.type) {
    case "response.created":
      out.push({ type: "message_start", message: { id: event.response?.id, model: event.response?.model, usage: {} } });
      break;
    case "response.output_item.added":
      if (event.item?.type === "function_call") {
        state.calls.set(index, { args: "" });
        out.push({ type: "content_block_start", index, content_block: { type: "tool_use", id: event.item.call_id, name: event.item.name } });
      }
      break;
    case "response.output_text.delta":
      if (event.delta) out.push({ type: "content_block_delta", index, delta: { type: "text_delta", text: event.delta } });
      break;
    case "response.reasoning_summary_text.delta":
      if (event.delta) out.push({ type: "content_block_delta", index, delta: { type: "thinking_delta", thinking: event.delta } });
      break;
    case "response.function_call_arguments.delta": {
      const call = state.calls.get(index);
      if (call && event.delta) {
        call.args += event.delta;
        out.push({ type: "content_block_delta", index, delta: { type: "input_json_delta", partial_json: event.delta } });
      }
      break;
    }
    case "response.output_item.done": {
      if (event.item?.type === "reasoning" && event.item.encrypted_content) {
        const { id, summary = [], encrypted_content } = event.item;
        state.thoughts.push({ type: "reasoning", id, summary, encrypted_content });
      }
      if (event.item?.type === "function_call" && state.reasoning) {
        state.reasoning.set(event.item.call_id, state.thoughts);
        state.thoughts = [];
      }
      const call = state.calls.get(index);
      if (call && event.item?.type === "function_call") {
        // A provider may send the arguments whole, only here.
        if (!call.args && event.item.arguments) out.push({ type: "content_block_delta", index, delta: { type: "input_json_delta", partial_json: event.item.arguments } });
        out.push({ type: "content_block_stop", index });
        state.calls.delete(index);
        state.called = true;
      }
      break;
    }
    case "response.completed":
    case "response.incomplete": {
      const reason = event.response?.incomplete_details?.reason;
      const stop = event.type === "response.incomplete" && reason === "max_output_tokens" ? "max_tokens" : state.called ? "tool_use" : "end_turn";
      out.push({ type: "message_delta", delta: { stop_reason: stop }, usage: toUsage(event.response?.usage) });
      break;
    }
    case "response.failed":
      out.push({ type: "error", error: { message: event.response?.error?.message || "OpenAI response failed" } });
      break;
    case "error":
      out.push({ type: "error", error: { message: event.message || event.error?.message || "OpenAI stream error" } });
      break;
  }
  return out;
}

// A Responses SSE byte stream → an Anthropic-shaped SSE byte stream.
export function translateStream(source, reasoning = null) {
  const reader = source.getReader();
  const decoder = new TextDecoder(), encoder = new TextEncoder();
  const state = { calls: new Map(), called: false, thoughts: [], reasoning };
  let tail = "";
  const emit = (events) => events.map((e) => `data: ${JSON.stringify(e)}\n\n`).join("");
  const lines = (text) => {
    let chunk = "";
    for (const raw of text.split("\n")) {
      const line = raw.trim();
      if (!line.startsWith("data:")) continue;
      const payload = line.slice(5).trimStart();
      if (!payload || payload === "[DONE]") continue;
      try { chunk += emit(translateEvent(JSON.parse(payload), state)); } catch {}
    }
    return chunk;
  };
  return new ReadableStream({
    async pull(controller) {
      for (;;) {
        const { done, value } = await reader.read();
        if (done) {
          const rest = lines(tail);
          tail = "";
          if (rest) controller.enqueue(encoder.encode(rest));
          controller.close();
          return;
        }
        tail += decoder.decode(value, { stream: true });
        const cut = tail.lastIndexOf("\n");
        if (cut === -1) continue;
        const chunk = lines(tail.slice(0, cut));
        tail = tail.slice(cut + 1);
        if (chunk) { controller.enqueue(encoder.encode(chunk)); return; }
      }
    },
    cancel(reason) { return reader.cancel(reason); },
  });
}

// The seam: a fetch that takes the loop's Anthropic request, sends a
// Responses request with the person's key, and answers with an Anthropic
// stream. Refusals pass through untouched — OpenAI's {error:{message}} is the
// shape the loop already reads.
export function openaiFetch(baseFetch = globalThis.fetch.bind(globalThis), options = {}) {
  const reasoning = new Map();
  return async (url, init = {}) => {
    const request = JSON.parse(init.body);
    // Forget reasoning for calls no longer in the conversation (/new).
    const live = new Set((request.messages || []).flatMap((m) => Array.isArray(m.content) ? m.content.filter((b) => b.type === "tool_use").map((b) => b.id) : []));
    for (const id of reasoning.keys()) if (!live.has(id)) reasoning.delete(id);
    const body = toResponsesRequest(request, { ...options, reasoning });
    const authorization = init.headers?.Authorization || init.headers?.authorization;
    const response = await baseFetch(url, {
      ...init,
      headers: { "Content-Type": "application/json", Authorization: authorization },
      body: JSON.stringify(body),
    });
    if (!response.ok || !response.body) return response;
    return new Response(translateStream(response.body, reasoning), { status: response.status, headers: { "Content-Type": "text/event-stream" } });
  };
}
