// A stand-in for `claude` in headless stream-json mode: enough of the
// protocol to drive one turn that writes a file and asks to do it.
import { appendFileSync, writeFileSync } from "node:fs";
import { createInterface } from "node:readline";

const argv = process.argv.slice(2);
// One line per spawn, appended: a second launch must show up rather than
// overwrite the first.
if (process.env.FAKE_CLAUDE_ARGV) {
  appendFileSync(
    process.env.FAKE_CLAUDE_ARGV,
    `${JSON.stringify({ pid: process.pid, ppid: process.ppid, at: Date.now(), argv })}\n`,
  );
}

// A missing flag has no value. `argv.indexOf(name) + 1` reads argv[0] when the
// flag is absent, which quietly hands back "--print" instead of nothing.
function flag(name) {
  const index = argv.indexOf(name);
  return index < 0 ? "" : argv[index + 1] || "";
}

// The real CLI answers a resume it cannot find with an empty error result on
// stdout, then the reason on stderr, then exit 1 — in that order.
if(process.env.FAKE_CLAUDE_MISSING && flag("--resume")){
  process.stdout.write(JSON.stringify({type:"result",subtype:"error_during_execution",is_error:true,num_turns:0,session_id:flag("--resume"),usage:{},modelUsage:{}})+"\n");
  console.error("No conversation found with session ID: "+flag("--resume"));process.exit(1);
}

function send(message) {
  process.stdout.write(`${JSON.stringify(message)}\n`);
}

const file = "/tmp/piece.mjs";
let usageTurn = 0;
const toolUseId = "toolu_1";
// The real CLI honours --session-id and keeps a resumed id, and reports it
// back on every turn's init.
const sessionId = flag("--session-id") || flag("--resume") || "session-1";

createInterface({ input: process.stdin }).on("line", (line) => {
  const message = JSON.parse(line);

  if (message.type === "control_request" && message.request?.subtype === "initialize") {
    send({
      type: "control_response",
      response: { subtype: "success", request_id: message.request_id, response: { commands: [] } },
    });
    send({
      type: "system",
      subtype: "init",
      session_id: sessionId,
      model: "claude-fable-5-1",
      cwd: process.cwd(),
    });
    return;
  }

  if (message.type === "control_request" && message.request?.subtype === "interrupt") {
    send({
      type: "control_response",
      response: { subtype: "success", request_id: message.request_id, response: {} },
    });
    send({ type: "result", subtype: "error_during_execution", is_error: true, terminal_reason: "aborted_streaming" });
    return;
  }

  if (message.type === "user" && process.env.FAKE_CLAUDE_METER) {
    const n = ++usageTurn, model = "claude-fable-5-1", id = "message-" + n;
    const usage = {input_tokens:2,cache_read_input_tokens:40,cache_creation_input_tokens:10,output_tokens:0};
    send({type:"stream_event", event:{type:"message_start", message:{model,id,usage}}});
    if (process.env.FAKE_CLAUDE_METER === "crash") {
      process.exitCode = 1;
      process.stdin.destroy();
      return;
    }
    usage.output_tokens = 8;
    send({type:"stream_event", event:{type:"message_delta",usage:{output_tokens:8}}});
    send({type:"stream_event", event:{type:"message_stop"}});
    send({type:"assistant", message:{id,model,usage,content:[]}});
    send({type:"result",uuid:"r"+n,total_cost_usd:n*.25,usage,modelUsage:{[model]:{
      inputTokens:n*2,cacheReadInputTokens:n*40,cacheCreationInputTokens:n*10,outputTokens:n*8,costUSD:n*.25}}});
    return;
  }
  // A turn the API refuses outright: a usage cap or a rate limit arrives as a
  // synthetic assistant message with no stream behind it, then an aborted
  // result. This is the shape two parallel sessions hit.
  if (message.type === "user" && process.env.FAKE_CLAUDE_API_ERROR) {
    send({
      type: "assistant",
      is_api_error_message: true,
      message: { id: "msg_err", content: [{ type: "text", text: process.env.FAKE_CLAUDE_API_ERROR }] },
    });
    send({ type: "result", subtype: "error_during_execution", terminal_reason: "aborted_by_api" });
    return;
  }

  // A question, answered through the tool's input rather than approved.
  if (message.type === "user" && process.env.FAKE_CLAUDE_ASK) {
    send({
      type: "control_request",
      request_id: "ask-1",
      request: {
        subtype: "can_use_tool",
        tool_name: "AskUserQuestion",
        input: { questions: [{ question: "Which color?", header: "Color", multiSelect: false, options: [{ label: "Red", description: "warm" }, { label: "Blue" }] }] },
        tool_use_id: "toolu_ask",
      },
    });
    return;
  }
  if (message.type === "control_response" && message.response?.request_id === "ask-1") {
    writeFileSync(process.env.FAKE_CLAUDE_ASK, JSON.stringify(message.response.response));
    send({ type: "result", subtype: "success", result: "ok", usage: {}, modelUsage: {} });
    return;
  }

  // Every message is its own short reply: a second one written after the
  // first turn closed comes back as a turn nobody started.
  if (message.type === "user" && process.env.FAKE_CLAUDE_ECHO) {
    const text = message.message.content[0].text;
    send({ type: "stream_event", event: { type: "message_start", message: { id: `msg_${text}` } } });
    send({ type: "stream_event", event: { type: "content_block_start", index: 0, content_block: { type: "text", text: "" } } });
    send({ type: "stream_event", event: { type: "content_block_delta", index: 0, delta: { type: "text_delta", text: `re:${text}` } } });
    send({ type: "result", subtype: "success", result: `re:${text}`, usage: {}, modelUsage: {} });
    return;
  }

  if (message.type === "user") {
    send({ type: "stream_event", event: { type: "message_start", message: { id: "msg_1" } } });
    send({ type: "stream_event", event: { type: "content_block_start", index: 0, content_block: { type: "text", text: "" } } });
    for (const delta of ["Writing ", "the piece."]) {
      send({ type: "stream_event", event: { type: "content_block_delta", index: 0, delta: { type: "text_delta", text: delta } } });
    }
    for (const event of [
      {type:'content_block_delta',index:8,delta:{type:'thinking_delta',thinking:'private reasoning'}},
      {type:'content_block_start',index:1,content_block:{type:'tool_use',name:'Write'}},
      {type:'content_block_delta',index:1,delta:{type:'input_json_delta',partial_json:'{"content":"// hi"}'}},
      {type:'content_block_stop',index:1},
      {type:'content_block_delta',index:1,delta:{type:'input_json_delta',partial_json:'stale'}},
    ]) send({type:'stream_event',event});
    send({
      type: "assistant",
      message: {
        id: "msg_1",
        content: [{ type: "tool_use", id: toolUseId, name: "Write", input: { file_path: file, content: "// hi\n" } }],
      },
    });
    send({
      type: "control_request",
      request_id: "perm-1",
      request: {
        subtype: "can_use_tool",
        tool_name: "Write",
        input: { file_path: file, content: "// hi\n" },
        description: "piece.mjs",
        permission_suggestions: [
          { type: "addRules", rules: [{ toolName: "Write" }], behavior: "allow", destination: "localSettings" },
        ],
        tool_use_id: toolUseId,
      },
    });
    return;
  }

  if (message.type === "control_response" && message.response?.request_id === "perm-1") {
    if (process.env.FAKE_CLAUDE_DECISION) {
      writeFileSync(process.env.FAKE_CLAUDE_DECISION, JSON.stringify(message.response.response));
    }
    const allowed = message.response.response?.behavior === "allow";
    send({
      type: "user",
      message: {
        role: "user",
        content: [
          {
            type: "tool_result",
            tool_use_id: toolUseId,
            content: allowed ? `File created at ${file}` : "Denied.",
            is_error: !allowed,
          },
        ],
      },
    });
    // The real CLI closes a turn with what it spent, both totalled and keyed by
    // the model that actually ran.
    send({
      type: "result",
      subtype: "success",
      is_error: false,
      terminal_reason: "completed",
      result: "done",
      usage: { input_tokens: 1200, output_tokens: 300, cache_read_input_tokens: 18000, cache_creation_input_tokens: 0 },
      modelUsage: {
        "claude-fable-5-1": { inputTokens: 1200, outputTokens: 300, cacheReadInputTokens: 18000, cacheCreationInputTokens: 0 },
      },
    });
  }
});
