// Preserve the conversation and tool provenance across workspace turns. Only
// bulky discovery output has a shorter wire representation. The original is
// already in engine.messages, so recovering a measurement never reruns a command.
const DISCOVERY = new Set(["bash", "read_file", "search", "lookup_file"]);
const KEEP_HEAD = 400, KEEP_TAIL = 400;
const MIN_SAVING = 64_000; // characters of actual savings before a cache break

export const READ_EVIDENCE = {
  name: "read_tool_result",
  description: "Read an excerpt of a previous workspace tool result by ID. Supply find to locate literal text, or offset to page through it.",
  input_schema: {type: "object", properties: {
    id: {type: "string"}, find: {type: "string"}, offset: {type: "integer", minimum: 0},
  }, required: ["id"]},
};

export function readToolResult(messages, {id, find, offset = 0}) {
  if (!id || !Number.isSafeInteger(offset) || offset < 0) throw new Error("Expected a tool result ID and a nonnegative offset.");
  for (const message of messages) {
    if (message.role !== "user" || !Array.isArray(message.content)) continue;
    const result = message.content.find(block => block.type === "tool_result" && block.tool_use_id === id);
    if (!result || typeof result.content !== "string") continue;
    const text = result.content;
    const start = find ? text.indexOf(find, offset) : Math.min(text.length, offset);
    if (start < 0) return JSON.stringify({id, length: text.length, found: false});
    const end = Math.min(text.length, start + 4000);
    return JSON.stringify({id, offset: start, next: end < text.length ? end : null, text: text.slice(start, end)});
  }
  throw new Error("No text result with that ID in this thread.");
}

function excerpt(block) {
  const text = block.content;
  if (typeof text !== "string" || text.length <= 1600 || block.is_error) return block;
  const omitted = text.length - KEEP_HEAD - KEEP_TAIL;
  return {...block, content: text.slice(0, KEEP_HEAD) +
    `\n[… ${omitted} characters; read_tool_result id=${block.tool_use_id} for the original observation …]\n` +
    text.slice(-KEEP_TAIL)};
}

// Called once as a human starts a turn, before adding the new prompt. Build
// checkpoints only after an assistant's closing answer. An interrupted turn,
// user attachments, tool arguments, edit receipts, structured surface data,
// and the assistant's unfinished-verification notes keep their original roles.
export function completedWorkspaceHandoff(messages) {
  const prefix = [];
  let committed = 0, savings = 0, turnStart = 0, turnSavings = 0;
  let discoveryCalls = new Set();
  for (const [index, message] of messages.entries()) {
    const blocks = Array.isArray(message.content) ? message.content : [];
    let projected = message;
    if (message.role === "assistant") {
      const calls = blocks.filter(b => b.type === "tool_use");
      discoveryCalls = new Set(calls.filter(b => DISCOVERY.has(b.name)).map(b => b.id));
      if (!calls.length && (typeof message.content === "string" || blocks.some(b => b.type === "text"))) {
        savings += turnSavings;
        turnSavings = 0;
        turnStart = index + 1;
        if (savings >= MIN_SAVING) {
          committed = index + 1;
          savings = 0;
        }
      }
    } else if (message.role === "user" && blocks.some(b => b.type === "tool_result")) {
      const content = blocks.map(block => {
        if (block.type !== "tool_result" || !discoveryCalls.has(block.tool_use_id)) return block;
        const packed = excerpt(block);
        if (packed !== block) turnSavings += block.content.length - packed.content.length;
        return packed;
      });
      projected = {...message, content};
    } else {
      // A new prompt before an answer means the previous turn was interrupted.
      if (turnSavings) for (let i = turnStart; i < index; i++) prefix[i] = messages[i];
      discoveryCalls.clear();
      turnSavings = 0;
      turnStart = index;
    }
    prefix.push(projected);
  }
  return prefix.slice(0, committed);
}
