import assert from "node:assert/strict";
import { mkdtemp, readFile, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import test from "node:test";
import { AcServer } from "../src/ac-server.mjs";
import { PIECE_REPLY } from "../src/piece-prompt.mjs";

import { existsSync } from 'node:fs';
const {wareControls} = existsSync(new URL('../../apple/whistlegraph/Resources/Web/wares.mjs', import.meta.url))
  ? await import('../../apple/whistlegraph/Resources/Web/wares.mjs') : {};

test('hosted brain advertises and dispatches ware controls without writing the piece',{skip: !wareControls},async t=>{
  const dir=await mkdtemp(join(tmpdir(),'ac-ware-'));t.after(()=>rm(dir,{recursive:true,force:true}));
  const file=join(dir,'piece.mjs'),source='// existing work\n';await writeFile(file,source);
  const controls=wareControls('piece'),requests=[];
  const serve=serving([
    {type:'content_block_start',index:0,content_block:{type:'tool_use',id:'ware-1',name:'whistlegraph_ware'}},
    {type:'content_block_delta',index:0,delta:{type:'input_json_delta',partial_json:JSON.stringify({action:'switch',ware:'roblox'})}},
    {type:'content_block_stop',index:0},
    {type:'message_delta',delta:{stop_reason:'tool_use'}},
  ],say('Opening your Roblox room.'));
  const engine=new AcServer({piece:{file},controls,token:async()=>'fixture',fetch:async(url,options)=>{requests.push(JSON.parse(options.body));return serve();}});
  await engine.startTurn('Let me work in my Roblox room');
  assert.ok(requests[0].tools.some(t=>t.name==='whistlegraph_ware'));
  assert.equal(controls.pending,'roblox');assert.equal(await readFile(file,'utf8'),source);
  assert.ok(JSON.stringify(requests[1].messages).includes('queued'));
});

// A stand-in for the endpoint: hands back whatever SSE the test wants, so the
// loop can be driven through paths a live server would be slow or costly to
// reproduce.
function serving(...turns) {
  let call = 0;
  return async () => {
    const events = turns[Math.min(call++, turns.length - 1)];
    return {
      ok: true,
      body: {
        getReader() {
          const lines = events.map((e) => `data: ${JSON.stringify(e)}\n`);
          let i = 0;
          return {
            read: async () =>
              i < lines.length
                ? { done: false, value: new TextEncoder().encode(lines[i++]) }
                : { done: true },
          };
        },
      },
    };
  };
}

const say = (text) => [
  { type: "content_block_delta", index: 0, delta: { type: "text_delta", text } },
  { type: "message_delta", delta: { stop_reason: "end_turn" } },
];

test('live surface questions use one installed tool and a workspace edit restores the coding tools', async t => {
  const {createSurfaceControls} = await import('../src/surface-controls.mjs');
  const controls = createSurfaceControls({session:{signedIn:false}});
  t.after(() => controls.close());
  let extensionsRead = 0;
  const requests = [];
  const reply = serving(say('ok'));
  const engine = new AcServer({
    workspace:true, controls, token:async () => 'fixture',
    developerInstructions:'Keep replies brief.',
    extensions:{async tools() { extensionsRead++; return []; }},
    fetch:async (_url, init) => { requests.push(JSON.parse(init.body)); return reply(); },
  });
  for (const ask of ['connect to my AC pane', 'what’s our FPS?', 'which renderer?']) {
    await engine.startTurn(ask);
    assert.deepEqual(requests.at(-1).tools.map(tool => tool.name), ['ac_surface'], ask);
    assert.match(requests.at(-1).system[0].text, /Keep replies brief/);
    assert.match(requests.at(-1).system[0].text, /use ac_surface first/);
  }
  assert.equal(extensionsRead, 0);
  await engine.startTurn('Connect to Rax and patch the renderer');
  assert.ok(requests.at(-1).tools.some(tool => tool.name === 'bash'));
  assert.equal(extensionsRead, 1);
  await engine.startTurn('Which renderer?');
  assert.ok(requests.at(-1).tools.some(tool => tool.name === 'bash'), 'an ambiguous follow-up keeps its workspace context');
});

test('Jev steers one following round, never persists its cue, and discards changed-source advice', async t => {
  const dir = await mkdtemp(join(tmpdir(), 'ac-jev-'));
  t.after(() => rm(dir, {recursive:true,force:true}));
  const file = join(dir, 'piece.mjs');
  for (const change of [false,true]) {
    await writeFile(file, '// start\n');
    let requestNumber=0, sent, adviceCalls=0;
    const serve=serving(writes('// next'),say('done'));
    const engine=new AcServer({piece:{file},token:async()=>'tok',
      jev:{beginTurn(){},async advise(){adviceCalls++;if(change)await writeFile(file,'// external edit\n');return {choice:'inspect_api',cue:'CHECK API NOW'};}},
      fetch:async(url,options)=>{if(++requestNumber===2)sent=JSON.parse(options.body);return serve();}});
    await engine.startTurn('edit');
    assert.equal(adviceCalls,1);
    assert.equal(JSON.stringify(sent.messages).includes('CHECK API NOW'),!change);
    assert.doesNotMatch(JSON.stringify(engine.messages),/CHECK API NOW/);
  }
});

test('interrupting Jev prevents another coding round',async t=>{
  const dir=await mkdtemp(join(tmpdir(),'ac-jev-stop-'));t.after(()=>rm(dir,{recursive:true,force:true}));
  const file=join(dir,'piece.mjs');await writeFile(file,'// start');
  let requests=0,completed;
  const engine=new AcServer({piece:{file},token:async()=>'tok',fetch:async()=>{requests++;return serving(writes('// next'))();},
    jev:{beginTurn(){},async advise(){await engine.interrupt();return {cue:'IGNORE',choice:'repair'};}}});
  engine.on('notification',({method,params})=>{if(method==='turn/completed')completed=params.turn;});
  await engine.startTurn('edit');assert.equal(requests,1);assert.equal(completed.status,'interrupted');
});

const writes = (source) => [
  { type: "content_block_start", index: 0, content_block: { type: "tool_use", id: "t1", name: "write_piece" } },
  {
    type: "content_block_delta",
    index: 0,
    delta: { type: "input_json_delta", partial_json: JSON.stringify({ source, note: "first draft" }) },
  },
  { type: "content_block_stop", index: 0 },
  { type: "message_delta", delta: { stop_reason: "tool_use" } },
];

test("streamed text reaches the interface as deltas and one completed message", async () => {
  const engine = new AcServer({ fetch: serving(say("hello there")), token: async () => "tok" });
  const deltas = [];
  let completed = null;
  engine.on("notification", ({ method, params }) => {
    if (method === "item/agentMessage/delta") deltas.push(params.delta);
    if (method === "item/completed") completed = params.item;
  });
  await engine.connect();
  await engine.startTurn("hi");
  assert.deepEqual(deltas, ["hello there"]);
  assert.equal(completed.text, "hello there");
});

test("a tool call writes the piece and the loop continues to a real answer", async () => {
  const dir = await mkdtemp(join(tmpdir(), "ac-server-"));
  const file = join(dir, "murafi.mjs");
  await writeFile(file, "// blank\n");

  const engine = new AcServer({
    fetch: serving(writes("// painted\nfunction paint({ wipe }) { wipe(0); }"), say("done")),
    token: async () => "tok",
    piece: { file },
  });
  await engine.connect();
  await engine.startTurn("paint it black");

  const written = await readFile(file, "utf8");
  assert.match(written, /function paint/, "the tool wrote the piece");
  assert.ok(written.endsWith("\n"), "a trailing newline is added when missing");
  await rm(dir, { recursive: true, force: true });
});

// The loop must end. A model that keeps calling tools is a model spending
// someone's daily allowance on a loop, and the bound is what stops that.
test("an endless tool caller is cut off rather than run forever", async () => {
  const engine = new AcServer({
    fetch: serving(writes("// again")),
    token: async () => "tok",
    piece: { file: join(tmpdir(), `loop-${Date.now()}.mjs`) },
  });
  let turn = null;
  engine.on("notification", ({ method, params }) => {
    if (method === "turn/completed") turn = params.turn;
  });
  await engine.connect();
  await engine.startTurn("loop");
  assert.equal(turn.status, "failed");
  assert.match(turn.error.message, /12 tool rounds/);
});

test("no handle means a clear refusal, not a confusing failure", async () => {
  const engine = new AcServer({ fetch: serving(say("x")), token: async () => null });
  let turn = null;
  engine.on("notification", ({ method, params }) => {
    if (method === "turn/completed") turn = params.turn;
  });
  await engine.connect();
  await engine.startTurn("hi");
  assert.equal(turn.status, "failed");
  assert.match(turn.error.message, /\/login/);
});

test("the guides travel in the prompt, because this bridge has no file tools", async () => {
  const engine = new AcServer({ developerInstructions: "INSTRUCTIONS" });
  let sent = null;
  engine.fetch = async (_url, options) => {
    sent = JSON.parse(options.body);
    return serving(say("ok"))();
  };
  engine.token = async () => "tok";
  await engine.connect();
  await engine.startTurn("hi");
  const guides = sent.system.find((block) => /pieces\.md/.test(block.text));
  const instructions = sent.system.find((block) => /INSTRUCTIONS/.test(block.text));
  assert.ok(guides, "the piece guide is inlined, not named");
  assert.ok(instructions, "the session's own instructions travel too");
  assert.ok(guides.text.length > 5000, "the bundle actually travels");
  assert.equal(sent.tools[0].name, "write_piece");

  // The bundle is ~6,000 tokens and is re-sent on every round of the tool loop.
  // Uncached it costs a whole day's allowance in three questions, so the
  // breakpoint is not an optimisation — it is what makes the free tier exist.
  assert.deepEqual(guides.cache_control, { type: "ephemeral" }, "the guides are cached");
  assert.equal(instructions.cache_control, undefined, "the changing half is not");
  assert.ok(
    sent.system.indexOf(guides) < sent.system.indexOf(instructions),
    "the stable prefix comes first, or the cache breaks on every session",
  );
});

test("direct GUI AC requests carry the shared reply contract without duplicating caller instructions", async () => {
  for (const developerInstructions of ["", PIECE_REPLY]) {
    let sent;
    const engine = new AcServer({ developerInstructions, token: async () => "tok", fetch: async (_url, options) => {
      sent = JSON.parse(options.body);
      return serving(say("Done."))();
    }});
    await engine.connect();
    await engine.startTurn("hi");
    const prompt = sent.system.map(block => block.text).join("\n");
    assert.equal(prompt.split(PIECE_REPLY).length - 1, 1);
  }
});

test("a completed piece checkpoint saves before the response ends", async (t) => {
  const dir = await mkdtemp(join(tmpdir(), "ac-checkpoint-"));
  t.after(() => rm(dir, { recursive: true, force: true }));
  const file = join(dir, "piece.mjs");
  await writeFile(file, "// before\n");
  let stream;
  const body = new ReadableStream({ start(c) { stream = c; } });
  let call = 0;
  const engine = new AcServer({ piece: { file }, token: async () => "tok", fetch: async () => call++ === 0 ? { ok: true, body } : serving(say("done"))() });
  await engine.connect();
  const saved = new Promise((resolve) => engine.on("notification", ({ method, params }) => {
    if (method === "item/completed" && params.item?.type === "fileChange") resolve();
  }));
  const turn = engine.startTurn("make a piece in steps");
  const source = "export function paint({wipe}) { wipe(40); }\n";
  for (const event of writes(source).slice(0, -1)) stream.enqueue(new TextEncoder().encode(`data: ${JSON.stringify(event)}\n\n`));
  await saved;
  assert.equal(await readFile(file, "utf8"), source, "saved while the network response is still open");
  stream.enqueue(new TextEncoder().encode('data: {"type":"message_delta","delta":{"stop_reason":"tool_use"}}\n\n'));
  stream.close();
  await turn;
});

test("incomplete tool source is rejected and previous working file is preserved", async (t) => {
  const dir = await mkdtemp(join(tmpdir(), "ac-invalid-"));
  t.after(() => rm(dir, { recursive: true, force: true }));
  const file = join(dir, "piece.mjs");
  await writeFile(file, "// working\n");
  const engine = new AcServer({ piece: { file }, token: async () => "tok", fetch: serving(writes("export function paint("), say("I will fix that")) });
  await engine.connect();
  await engine.startTurn("edit");
  assert.equal(await readFile(file, "utf8"), "// working\n");
  const result = engine.messages.find((m) => Array.isArray(m.content) && m.content[0]?.type === "tool_result");
  assert.equal(result.content[0].is_error, true);
});

test("a disconnected response reports failure instead of successful completion", async () => {
  const engine = new AcServer({ token: async () => "tok", fetch: serving(say("unfinished").slice(0, 1)) });
  let completed;
  engine.on("notification", ({ method, params }) => { if (method === "turn/completed") completed = params.turn; });
  await engine.connect();
  await engine.startTurn("hi");
  assert.equal(completed.status, "failed");
  assert.match(completed.error.message, /stream ended/);
});

test("hosted engine reads the current piece on every round, including after rollback", async (t) => {
  const dir = await mkdtemp(join(tmpdir(), "ac-context-"));
  t.after(() => rm(dir, { recursive: true, force: true }));
  const file = join(dir, "piece.mjs");
  let sent;
  const engine = new AcServer({ piece: { file }, developerInstructions: "Recent conversation: keep the dots purple", token: async () => "tok", fetch: async (_url, options) => { sent = JSON.parse(options.body); return serving(say("ok"))(); } });
  await writeFile(file, "// source from another engine\n");
  await engine.connect();
  await engine.startTurn("continue");
  // The source rides at the end of the request, after the conversation, so a
  // save never moves the start of what the provider has cached.
  const state = () => sent.messages.at(-1).content.at(-1).text;
  assert.match(state(), /^\[Aesel: the work as it stands now[\s\S]*source from another engine/);
  assert.ok(!JSON.stringify(sent.system).includes("source from another engine"));
  assert.ok(sent.system.some((block) => block.text.includes("keep the dots purple")));
  const system = JSON.stringify(sent.system);
  await writeFile(file, "// restored old source\n");
  await engine.startTurn("continue from rollback");
  assert.match(state(), /restored old source/);
  assert.ok(!JSON.stringify(sent).includes("source from another engine"));
  assert.equal(JSON.stringify(sent.system), system, "a changed piece leaves the cached prefix alone");
});

test("interrupting a checkpoint during validation cannot write or start another round", async (t) => {
  const dir = await mkdtemp(join(tmpdir(), "ac-interrupt-"));
  t.after(() => rm(dir, { recursive: true, force: true }));
  const file = join(dir, "piece.mjs");
  await writeFile(file, "// working\n");
  let calls = 0, completed;
  const serve = serving(writes("export function paint() {}"), say("done"));
  const engine = new AcServer({ piece: { file }, token: async () => "tok", fetch: (...args) => { calls++; return serve(...args); } });
  engine.on("notification", ({ method, params }) => {
    if (method === "turn/progress" && params.phase === "writing") engine.interrupt();
    if (method === "turn/completed") completed = params.turn;
  });
  await engine.connect();
  await engine.startTurn("edit");
  assert.equal(await readFile(file, "utf8"), "// working\n");
  assert.equal(calls, 1);
  assert.equal(completed.status, "interrupted");
});
// A turn that called a tool paid for two responses. The meter has to see both,
// or the readout understates exactly the turns that cost the most.
test("each round reports what it spent, per round rather than per turn", async () => {
  const dir = await mkdtemp(join(tmpdir(), "ac-energy-"));
  const file = join(dir, "vopuzi.mjs");
  await writeFile(file, "// blank\n");

  const metered = (events, output) => [
    { type: "message_start", message: { usage: { input_tokens: 6000, cache_read_input_tokens: 24000 } } },
    ...events,
    { type: "message_delta", delta: { stop_reason: events === none ? "end_turn" : "tool_use" }, usage: { output_tokens: output } },
  ];
  const none = [];

  const engine = new AcServer({
    fetch: serving(
      metered([
        { type: "content_block_start", index: 0, content_block: { type: "tool_use", id: "t1", name: "write_piece" } },
        { type: "content_block_delta", index: 0, delta: { type: "input_json_delta", partial_json: JSON.stringify({ source: "function paint({ wipe }) { wipe(0); }" }) } },
        { type: "content_block_stop", index: 0 },
      ], 700),
      metered(none, 40),
    ),
    token: async () => "tok",
    piece: { file },
    model: "glm",
  });

  const spent = [];
  engine.on("notification", ({ method, params }) => {
    if (method === "turn/usage") spent.push(params);
  });
  await engine.connect();
  await engine.startTurn("paint it black");

  assert.equal(spent.length, 2, "one report per round");
  assert.equal(spent[0].model, "z-ai/glm-5.3-flash", "reported under the id that ran, not the alias");
  assert.equal(spent[0].usage.output_tokens, 700);
  assert.equal(spent[0].usage.cache_read_input_tokens, 24000, "prompt counts from message_start survive the round");
  assert.equal(spent[1].usage.output_tokens, 40);
  await rm(dir, { recursive: true, force: true });
});

test("upstream reported model stays distinct from the requested model", async () => {
  const engine = new AcServer({
    model: "requested/model",
    fetch: serving([{type:"message_start",message:{model:"reported/model"}}, ...say("hello")]),
    token: async () => "test-token",
  });
  let reported;
  engine.on("notification", ({method, params}) => {
    if (method === "model/reported") reported = params;
  });
  await engine.startTurn("hi");
  assert.deepEqual(reported, {requested:"requested/model", reported:"reported/model"});
  assert.equal(engine.model, "requested/model");
});


test('code grass gets generated write arguments, never thinking or tool results', async t => {
  const dir=await mkdtemp(join(tmpdir(),'ac-grass-'));t.after(()=>rm(dir,{recursive:true,force:true}));
  const file=join(dir,'piece.mjs');await writeFile(file,'// start');
  const output=[], code='// rolling wheels';
  const engine=new AcServer({piece:{file},jev:null,token:async()=>'tok',fetch:serving([
    {type:'content_block_delta',index:8,delta:{type:'thinking_delta',thinking:'private reasoning'}},
    ...writes(code)
  ],say('Ready'))});
  engine.on('notification',({method,params})=>{if(method==='item/modelCode/delta')output.push(params.delta)});
  await engine.startTurn('roll');
  assert.deepEqual(output,[JSON.stringify({source:code,note:'first draft'})]);
});

test('hosted settings tool returns its result without writing the piece or interrupting its own reply',async t=>{
 const dir=await mkdtemp(join(tmpdir(),'ac-settings-'));t.after(()=>rm(dir,{recursive:true,force:true}));
 const file=join(dir,'piece.mjs'),source='export function paint({wipe}) { wipe(0); }\n';await writeFile(file,source);
 const calls=[],sent=[],events=[];
 const tool=[{type:'content_block_start',index:0,content_block:{type:'tool_use',id:'settings-one',name:'aesel_settings'}},{type:'content_block_delta',index:0,delta:{type:'input_json_delta',partial_json:JSON.stringify({action:'update',provider:'codex'})}},{type:'content_block_stop',index:0},{type:'message_delta',delta:{stop_reason:'tool_use'}}];
 const respond=serving(tool,say('I queued Codex for the next reply.'));
 const engine=new AcServer({piece:{file},token:async()=>'fixture',jev:null,settings:async args=>{calls.push(args);return {status:'queued',provider:'claude',pending:{provider:'codex'}};},fetch:async(_url,options)=>{sent.push(JSON.parse(options.body));return respond();}});
 engine.on('notification',event=>events.push(event));await engine.startTurn('switch to Codex');
 assert.deepEqual(calls,[{action:'update',provider:'codex'}]);assert(sent[0].tools.some(tool=>tool.name==='aesel_settings'));
 assert.match(JSON.stringify(sent[1].messages),/queued/);assert.equal((await readFile(file,'utf8')),source);
 assert.equal(events.findLast(event=>event.method==='turn/completed').params.turn.status,'completed');
 assert(!events.some(event=>event.params?.item?.type==='fileChange'));
});

test('stalled AC headers and streams time out without replaying paid requests', async () => {
  for (const stage of ['headers','stream']) {
    let requests=0,signal,completed;
    const engine=new AcServer({token:async()=>'test',jev:null,networkTimeouts:{connect:10,idle:10},fetch:async(_,options)=>{
      requests++;signal=options.signal;
      if(stage==='headers')return new Promise(()=>{});
      return {ok:true,body:{getReader:()=>({read:()=>new Promise(()=>{}),cancel:async()=>{}})}};
    }});
    engine.on('notification',({method,params})=>{if(method==='turn/completed')completed=params.turn;});
    await engine.startTurn('continue');
    assert.equal(requests,1);assert.equal(signal.aborted,true);
    assert.equal(completed.status,'failed');assert.equal(completed.error.network,true);
  }
});

test('runtime model identity is grounded and bundled stream progress is coalesced', async () => {
  const notifications = [];
  let request;
  const events = [
    {type:'content_block_start', index:0, content_block:{type:'text',text:''}},
    ...['one ', 'two ', 'three'].map(text=>({type:'content_block_delta',index:0,delta:{type:'text_delta',text}})),
    {type:'content_block_stop',index:0},
    {type:'message_delta',delta:{stop_reason:'end_turn'}},
  ];
  const engine = new AcServer({model:'openai/gpt-5.6-luna',token:async()=>'test',fetch:async(_, options)=>{
    request=JSON.parse(options.body);
    return new Response(events.map(event=>`data: ${JSON.stringify(event)}\n`).join(''));
  }});
  engine.on('notification', event=>notifications.push(event));
  await engine.connect();await engine.startTurn('what model are you?');
  assert.match(request.system.map(block=>block.text).join('\n'),/configured provider model identifier for this request is openai\/gpt-5\.6-luna/);
  assert.equal(notifications.filter(e=>e.method==='turn/progress'&&e.params.phase==='generating').length,1);
  assert.equal(notifications.filter(e=>e.method==='item/agentMessage/delta').map(e=>e.params.delta).join(''),'one two three');
});

test('embedded preview can retain runtime feedback without offering desktop frame capture',async t=>{
 const dir=await mkdtemp(join(tmpdir(),'ac-embedded-'));t.after(()=>rm(dir,{recursive:true,force:true}));
 const file=join(dir,'piece.mjs');await writeFile(file,'export function paint(){}');
 for(const frameCapture of [false,true]){
  let sent;const engine=new AcServer({cwd:dir,piece:{file},preview:true,frameCapture,jev:null,token:()=> 'test',fetch:async(url,options)=>{sent=JSON.parse(options.body);return serving(say('done'))();}});
  await engine.startTurn('test');assert(sent.tools.some(t=>t.name==='ac_preview'));assert.equal(sent.tools.some(t=>t.name==='ac_frame'),frameCapture);
 }
});

test('thinking deltas surface as reasoning notifications and never enter the answer',async t=>{
 const dir=await mkdtemp(join(tmpdir(),'ac-thinking-'));t.after(()=>rm(dir,{recursive:true,force:true}));
 const file=join(dir,'piece.mjs');await writeFile(file,'export function paint(){}');
 const reasoning=[],answers=[];
 const engine=new AcServer({cwd:dir,piece:{file},jev:null,token:()=> 'test',fetch:async()=>serving([
  {type:'content_block_start',index:0,content_block:{type:'thinking',thinking:''}},
  {type:'content_block_delta',index:0,delta:{type:'thinking_delta',thinking:'the berries should vanish one at a time'}},
  {type:'content_block_stop',index:0},
  {type:'content_block_delta',index:1,delta:{type:'text_delta',text:'done'}},
  {type:'message_delta',delta:{stop_reason:'end_turn'}},
 ])()});
 engine.on('notification',({method,params})=>{if(method==='item/reasoning/delta')reasoning.push(params.delta);if(method==='item/agentMessage/delta')answers.push(params.delta);});
 await engine.startTurn('eat them');
 assert.deepEqual(reasoning,['the berries should vanish one at a time']);
 assert.deepEqual(answers,['done']);
 assert.ok(!JSON.stringify(engine.messages).includes('vanish one at a time'),'thinking is not kept in the conversation');
});

test('a reasoning object is forwarded as given, and absent by default',async t=>{
 const dir=await mkdtemp(join(tmpdir(),'ac-reasoning-'));t.after(()=>rm(dir,{recursive:true,force:true}));
 const file=join(dir,'piece.mjs');await writeFile(file,'export function paint(){}');
 for(const reasoning of [undefined,{effort:'none'},'none']){
  let sent;const engine=new AcServer({cwd:dir,piece:{file},reasoning,thinking:reasoning&&typeof reasoning==='object'?{type:'disabled'}:undefined,jev:null,token:()=> 'test',fetch:async(url,options)=>{sent=JSON.parse(options.body);return serving(say('done'))();}});
  await engine.startTurn('test');
  if(reasoning&&typeof reasoning==='object'){assert.deepEqual(sent.reasoning,reasoning);assert.deepEqual(sent.thinking,{type:'disabled'});}else{assert.equal('reasoning' in sent,false);assert.equal('thinking' in sent,false);}
 }
});

test('layered edits reject stale/ambiguous/broken changes and apply small valid replacements',async t=>{
 const dir=await mkdtemp(join(tmpdir(),'ac-layer-'));t.after(()=>rm(dir,{recursive:true,force:true}));
 const file=join(dir,'piece.mjs');const original='export function paint({wipe}) { wipe("pink"); }\n';
 for(const kind of ['valid','stale','ambiguous','broken']){
  await writeFile(file,original);let calls=0,engine;
  engine=new AcServer({cwd:dir,piece:{file},layeredEdits:true,frameCapture:false,preview:false,jev:null,token:()=> 'test',fetch:async(url,options)=>{
   const sent=JSON.parse(options.body);assert(sent.tools.some(t=>t.name==='edit_piece'));
   if(calls++)return serving(say('done'))();
   const input={revision:kind==='stale'?'stale':engine.revisionForSource(original),edits:[{search:kind==='ambiguous'?'i':'"pink"',replace:kind==='broken'?'(': '"blue"'}]};
   return serving([{type:'content_block_start',index:0,content_block:{type:'tool_use',id:'edit',name:'edit_piece'}},{type:'content_block_delta',index:0,delta:{type:'input_json_delta',partial_json:JSON.stringify(input)}},{type:'content_block_stop',index:0},{type:'message_delta',delta:{stop_reason:'tool_use'}}])();
  }});
  await engine.startTurn('make it blue');assert.equal(await readFile(file,'utf8'),kind==='valid'?original.replace('pink','blue'):original);
 }
});

test("pro offers a selected medium's artifact tools, so an edit becomes a new version instead of a file write", async (t) => {
  const { Artifacts } = await import("../src/artifacts.mjs");
  const dir = await mkdtemp(join(tmpdir(), "ac-pro-artifact-"));
  t.after(() => rm(dir, { recursive: true, force: true }));
  const artifacts = new Artifacts(dir);
  await artifacts.create("nes", "Cart");
  const source = (await readFile(new URL("../media/nes/starter.asm", import.meta.url), "utf8")).replace("lda #124", "lda #40");
  const requests = [];
  const answer = serving([
    { type: "content_block_start", index: 0, content_block: { type: "tool_use", id: "t1", name: "artifact_write_source" } },
    { type: "content_block_delta", index: 0, delta: { type: "input_json_delta", partial_json: JSON.stringify({ source }) } },
    { type: "content_block_stop", index: 0 },
    { type: "message_delta", delta: { stop_reason: "tool_use" } },
  ], say("moved"));
  const engine = new AcServer({
    fetch: async (url, options) => { requests.push(JSON.parse(options.body)); return answer(); },
    token: async () => "tok", workspace: true, cwd: dir, artifacts,
  });
  await engine.connect();
  await engine.startTurn("start further left");
  const offered = requests[0].tools.map((tool) => tool.name);
  for (const name of ["artifact_write_source", "artifact_build", "bash"]) assert(offered.includes(name), name);
  const state = (request) => request.messages.at(-1).content.at(-1).text;
  assert.match(state(requests[0]), /Current nes: Cart, v1[\s\S]*main\.asm:/);
  assert.equal((await artifacts.selected()).version, 2);
  assert.match(state(requests[1]), /Current nes: Cart, v2/);
  assert.deepEqual(requests[1].system, requests[0].system, "a new version leaves the cached prefix alone");
  assert.ok(!JSON.stringify(requests[1].messages.slice(0, -1)).includes("Current nes"), "only the last message carries the work");
  // From a blank workspace, creation is available before any editing tools.
  await artifacts.select("piece");
  await engine.startTurn("hello");
  assert.deepEqual(requests.at(-1).tools.map(tool => tool.name).filter(name => name.startsWith("artifact_")), ["artifact_create"]);
});

test("a tool receipt and a partial response retain the same hosted ledger ID", async () => {
  const id = "66810e49-245d-416c-960a-d27c3d3fe944";
  const events = [
    {type:"message_start", message:{id:"message-id",model:"served",usage:{input_tokens:7,cache_read_input_tokens:24}}},
    {type:"content_block_start",index:0,content_block:{type:"tool_use",id:"settings-1",name:"aesel_settings"}},
    {type:"content_block_delta",index:0,delta:{type:"input_json_delta",partial_json:'{"action":"read"}'}},
    {type:"content_block_stop",index:0},
    {type:"error",error:{message:"stream interrupted"}},
  ];
  const engine = new AcServer({workspace:true,model:"requested",token:async()=>"test",settings:async()=>({}),fetch:async()=>({
    ...await serving(events)(), headers:new Headers({"x-aesel-response-id":id}),
  })});
  const receipts = [];
  engine.on("notification", e => { if (["workspace/toolReceipt", "inference/receipt"].includes(e.method)) receipts.push(e.params); });
  await engine.startTurn("read settings");
  assert.equal(receipts.length, 2);
  const [tool, response] = receipts;
  assert.equal(tool.origin, "aesel");
  assert.equal(tool.tool, "aesel_settings");
  assert.equal(tool.roundId, id);
  assert.equal(response.responseId, id);
  assert.equal(response.providerResponseId, "message-id");
  assert.equal(response.totalTokens, 31);
  assert.equal(response.roundId, id);
  assert.equal(response.complete, false);
  assert.equal(response.cacheRead, 24);
  assert.equal(response.output, null);
  assert.equal(response.costUSD, null);
});

test("opted-in packed lookup receipts distinguish repeated calls from failures", async t=>{
  const dir=await mkdtemp(join(tmpdir(),"aesel-lookup-"));
  t.after(()=>rm(dir,{recursive:true,force:true}));
  await writeFile(join(dir,"source.txt"),"first\nneedles\nlast\n");
  const call=(id,path)=>[
    {type:"content_block_start",index:0,content_block:{type:"tool_use",id,name:"lookup_file"}},
    {type:"content_block_delta",index:0,delta:{type:"input_json_delta",partial_json:JSON.stringify({path,text:"needle"})}},
    {type:"content_block_stop",index:0},
    {type:"message_delta",delta:{stop_reason:"tool_use"}},
  ];
  const serve=serving(call("a","source.txt"),call("b","source.txt"),call("c","missing"),say("done"));
  const engine=new AcServer({workspace:true,toolMetrics:true,cwd:dir,token:async()=>"fixture",fetch:serve});
  const receipts=[];
  engine.on("notification",({method,params})=>{if(method==="workspace/toolReceipt") receipts.push(params);});
  await engine.startTurn("inspect");
  assert.deepEqual(receipts.map(r=>[r.tool,r.origin,r.repeated,r.outcome]),[
    ["lookup_file","aesel",false,"ok"],["lookup_file","aesel",true,"ok"],["lookup_file","aesel",false,"failed"],
  ]);
  const page = engine.messages.flatMap(message=>Array.isArray(message.content)?message.content:[]).find(block=>block.tool_use_id==="a");
  assert.match(page.content,/^1\tfirst\n2\tneedles\n3\tlast\nrev [a-f0-9]{16}$/);
  assert.equal(receipts[0].resultBytes,Buffer.byteLength(page.content));
  assert.doesNotMatch(JSON.stringify(receipts),/source\.txt|needles/);
});

test("a Claude conversation is marked where it is kept, before the notes a round adds", async (t) => {
  const { markConversation } = await import("../src/ac-server.mjs");
  const kept = [
    { role: "user", content: "draw a cat" },
    { role: "assistant", content: [{ type: "tool_use", id: "a", name: "write_piece", input: {} }] },
    { role: "user", content: [{ type: "tool_result", tool_use_id: "a", content: "saved" }] },
  ];
  const marked = markConversation("anthropic/claude-sonnet-5.5", kept);
  assert.deepEqual(marked[0].content, [{ type: "text", text: "draw a cat", cache_control: { type: "ephemeral" } }]);
  assert.deepEqual(marked[2].content.at(-1).cache_control, { type: "ephemeral" });
  assert.equal(kept[2].content[0].cache_control, undefined, "the kept conversation is not rewritten");
  assert.equal(markConversation("deepseek/deepseek-v4", kept), kept);
  assert.equal(markConversation("anthropic/claude-sonnet-5.5", kept, { automatic: true }), kept);
  assert.equal(markConversation("anthropic/claude-sonnet-5.5", kept.slice(0, 1)).length, 1);

  // End to end: the saved piece changes between rounds; everything the first
  // request sent up to its last mark is the start of the second, byte for byte.
  const dir = await mkdtemp(join(tmpdir(), "ac-cache-"));
  t.after(() => rm(dir, { recursive: true, force: true }));
  const file = join(dir, "piece.mjs");
  await writeFile(file, "export function paint({ wipe }) { wipe('red'); }\n");
  const requests = [];
  const write = [
    { type: "content_block_start", index: 0, content_block: { type: "tool_use", id: "w1", name: "write_piece" } },
    { type: "content_block_delta", index: 0, delta: { type: "input_json_delta", partial_json: JSON.stringify({ source: "export function paint({ wipe }) { wipe('blue'); }\n" }) } },
    { type: "content_block_stop", index: 0 },
    { type: "message_delta", delta: { stop_reason: "tool_use" } },
  ];
  const replies = serving(write, say("done"));
  const engine = new AcServer({ piece: { file }, model: "anthropic/claude-sonnet-5.5", endpoint: "https://openrouter.ai/api/v1/messages", apiKey: "k",
    token: async () => "tok", fetch: async (_url, options) => { requests.push(JSON.parse(options.body)); return replies(); } });
  await engine.connect();
  await engine.startTurn("make it blue");
  assert.equal(requests.length, 2);
  const upToMark = (request) => {
    const text = JSON.stringify({ tools: request.tools, system: request.system, messages: request.messages });
    return text.slice(0, text.lastIndexOf('"cache_control"'));
  };
  assert.match(requests[0].messages.at(-1).content.at(-1).text, /wipe\('red'\)/);
  assert.match(requests[1].messages.at(-1).content.at(-1).text, /wipe\('blue'\)/);
  assert.equal(requests[1].messages.at(-1).content.at(-1).cache_control, undefined, "the moving state is never marked");
  // Round one has a single message and its system marks; round two marks the conversation.
  const first = JSON.stringify({ tools: requests[0].tools, system: requests[0].system });
  assert.ok(JSON.stringify({ tools: requests[1].tools, system: requests[1].system }) === first, "tools and system hold still across a save");
  assert.ok(upToMark(requests[1]).includes('"tool_result"'), "the second round marks the end of the kept conversation");
  const whole = JSON.stringify({ tools: requests[1].tools, system: requests[1].system, messages: requests[1].messages });
  assert.match(whole.slice(upToMark(requests[1]).length), /the work as it stands now/, "the new source sits after the last mark");
  assert.ok(!upToMark(requests[1]).includes("the work as it stands now"), "earlier rounds do not keep their copy of the work");
});
