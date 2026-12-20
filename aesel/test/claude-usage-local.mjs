// Optional macOS integration check. The installed CLI only reaches a local
// messages fixture. Its home, credentials, MCP input and sessions are temporary.
// node aesel/test/claude-usage-local.mjs "$(command -v claude)"
import assert from "node:assert/strict";
import { once } from "node:events";
import { createServer } from "node:http";
import { mkdtemp, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { isAbsolute, join } from "node:path";
import { ClaudeServer } from "../src/claude-server.mjs";
import { usageBaseline } from "../src/usage-baseline.mjs";
import { sumUsage } from "../src/usage-receipt.mjs";

const cli = process.argv[2];
assert.ok(process.platform === "darwin" && cli && isAbsolute(cli), "Provide an absolute Claude CLI path on macOS.");
const dir = await mkdtemp(join(tmpdir(), "aesel-cli-usage-"));
const model = "claude-fable-5-2";
let calls = 0, sawSource = false;
const server = createServer(async (req, res) => {
  let body = "";
  for await (const chunk of req) body += chunk;
  if (!req.url.startsWith("/v1/messages") || req.url.includes("count_tokens")) {
    res.writeHead(200, {"content-type":"application/json"});
    return res.end("{}");
  }
  const request = JSON.parse(body);
  const call = ++calls;
  if (call === 2) {
    const evidence=JSON.stringify(request.messages.at(-1));
    sawSource=evidence.includes("needle42…") && evidence.includes("secondWindow") && !evidence.includes("fullTail");
  }
  const usage = {input_tokens:call*3, cache_creation_input_tokens:call*20, cache_read_input_tokens:call*1000, output_tokens:1};
  const message = {id:"msg_test"+call,type:"message",role:"assistant",model:request.model,content:[],stop_reason:null,stop_sequence:null,usage};
  res.writeHead(200, {"content-type":"text/event-stream", "request-id":"req_test"+call});
  const send = (type,data={}) => res.write("event: "+type+"\ndata: "+JSON.stringify({type,...data})+"\n\n");
  send("message_start", {message});
  if (call === 1) {
    send("content_block_start",{index:0,content_block:{type:"tool_use",id:"toolu_one",name:"mcp__ac__ac_source",input:{}}});
    const args={file:"sample.mjs",start:1,end:1,width:8,also:[{file:"extra.mjs",start:1,end:1,width:20}]};
    send("content_block_delta",{index:0,delta:{type:"input_json_delta",partial_json:JSON.stringify(args)}});
  } else {
    send("content_block_start", {index:0,content_block:{type:"text",text:""}});
    send("content_block_delta", {index:0,delta:{type:"text_delta",text:"ok"}});
  }
  send("content_block_stop",{index:0});
  send("message_delta",{delta:{stop_reason:call===1?"tool_use":"end_turn",stop_sequence:null},usage:{output_tokens:call*7}});
  send("message_stop");
  res.end();
});
server.listen(0, "127.0.0.1");
await once(server,"listening");
const {port} = server.address();
const env = {
  HOME:dir,TMPDIR:dir,TERM:"dumb",PATH:"/usr/bin:/bin:/usr/sbin:/sbin",LANG:"en_US.UTF-8",
  CLAUDE_CONFIG_DIR:join(dir,"config"),CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC:"1",CLAUDE_CODE_DISABLE_BACKGROUND_TASKS:"1",
  DISABLE_AUTOUPDATER:"1",DISABLE_TELEMETRY:"1",DISABLE_ERROR_REPORTING:"1",
  ANTHROPIC_API_KEY:"local-fixture",ANTHROPIC_BASE_URL:"http://127.0.0.1:"+port,
};
const profile = '(version 1)(allow default)(deny network*)(allow network-outbound (remote ip "localhost:'+port+'"))';
let thread = "", lastCounter = 0;
async function run(turns, saved) {
  const engine = new ClaudeServer({ cwd:dir, model, effort:"medium", command:"/usr/bin/sandbox-exec",
    args:["-p",profile,"/usr/bin/env","-i",...Object.entries(env).map(([k,v]) => k+"="+v),cli],
    environment:{AESEL_BROWSER:"off"}, resumeThreadId:thread, usageBaseline:saved ? usageBaseline({root:join(dir,"cache")}) : null });
  const timer = setTimeout(() => engine.child?.kill("SIGKILL"), 16000);
  const receipts = [], usage = [];
  engine.on("request", request => engine.respond(request.id, {decision:"decline"}));
  engine.on("notification", ({method,params}) => {
    if (method === "inference/receipt") receipts.push(params);
    if (method === "turn/usage") usage.push(params);
    if (method === "turn/completed") engine.emit("finished", params.turn);
  });
  engine.on("fatal", error => engine.emit("error",error));
  try {
    await engine.connect();
    thread = engine.threadId;
    for (const [scope, scale] of turns) {
      const done = once(engine,"finished");
      await engine.startTurn("Fixture.");
      const [result] = await done;
      assert.equal(result.status, "completed");
      assert.equal(result.counterScope,scope);
      assert.equal(sumUsage(receipts).totalTokens,scale*1030);
      assert.equal(sumUsage(usage.map(r=>r.usage)).totalTokens,scale*1030);
      assert.equal(usage.at(-1)?.lastInput, calls*1023);
      if (scope === "unknown") assert.equal(result.costUSD,undefined);
      else assert.ok(Math.abs(result.costUSD - (result.counterUSD-lastCounter)) < 1e-9);
      console.log(scope, receipts.length, "response(s),", scale*1030, "tokens", result.costUSD ?? "unpriced");
      lastCounter=result.counterUSD;
      receipts.length=usage.length=0;
    }
  } finally {
    const closed = engine.child && !engine.child.exited && once(engine.child,"close");
    engine.close();
    if (closed) await closed;
    clearTimeout(timer);
  }
}
try {
  await writeFile(join(dir,"sample.mjs"),"needle42 fullTail\n");
  await writeFile(join(dir,"extra.mjs"),"secondWindow\n");
  await run([["running",3],["running",3]],true);
  assert.ok(sawSource, "The CLI did not return ac_source evidence to the fixture.");
  await run([["continued",4]],true);
  await run([["unknown",5],["running",6]],false);
  assert.equal(calls,6);
} finally {
  server.close();
  server.closeAllConnections();
  await rm(dir,{recursive:true,force:true});
}
