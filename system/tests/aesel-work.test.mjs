import assert from "node:assert/strict";
import test from "node:test";
import {setImmediate} from "node:timers/promises";
import {aeselDesk,aeselLine,paintWork,why} from "../public/aesthetic.computer/lib/aesel-work.mjs";
import {createPack} from "../public/aesthetic.computer/lib/hud-pack.mjs";

const ask = {project:"ac",id:"abcdef1234567890",status:"working",prox:"bifo",updated:0};
const reply = (status="working")=>Response.json({board:{online:1,active:Number(status==="working"),
  waiting:0,asks:[{...ask,status}]}});
function setup(t) {
  let now = 100, painted = 0;
  t.mock.method(Date,"now",()=>now);
  const notices = [];
  const input={text:"",clearUserText(){},blank(){this.text="";}};
  const $ = {user:{sub:"owner"},handle:()=>"ada",authorize:async()=>"fixture",notice:m=>notices.push(m),
    system:{prompt:{input}},needsPaint(){painted++;}};
  const desk = aeselDesk();
  t.after(()=>desk.leave());
  return {$,input,notices,desk,painted:()=>painted,tick:async(ms=0)=>{now+=ms;desk.tick($);await setImmediate();}};
}

test("only explicit requests are captured and the TUI and bare name keep their old behavior",()=>{
  for (const text of ["aesel","aesel~tui","aesel:hd","aesel  ","raesel words"]) assert.equal(aeselLine(text),undefined);
  assert.equal(aeselLine(" Aesel~rax~move~this "),"rax move this");
  assert.equal(aeselLine("aesel fix ~ space"),"fix ~ space");
});

test("a missing receipt survives an intervening status command without allocating another request",async t=>{
  const {desk,$,notices,input} = setup(t);
  const calls = [];
  t.mock.method(globalThis,"fetch",async(_,init)=>{
    calls.push(JSON.parse(init.body));
    if (calls.length===1) throw Error("Lost response");
    return reply();
  });
  input.text="aesel fix this";
  await desk.submit($,"fix this");
  assert.equal(input.text,"aesel fix this");
  assert.match(notices[0],/receipt/);
  await desk.submit($,"status");
  await desk.submit($,"fix this");
  assert.deepEqual(calls[0],calls[2]);
  await desk.submit($,"fix this");
  assert.notEqual(calls[3].request,calls[0].request);
});

test("a late receipt cannot cross a sign-out, account or handle change",async t=>{
  const {desk,$,tick} = setup(t);
  const pending = Promise.withResolvers();
  let signal;
  t.mock.method(globalThis,"fetch",async(_,init)=>{
    if (signal) return Response.json({board:{asks:[],waiting:0,active:0}});
    signal = init.signal;
    return pending.promise;
  });
  const work = desk.submit($,"fix this");
  await setImmediate();
  $.user.sub="different";
  await tick();
  assert(signal.aborted);
  pending.resolve(reply());
  await work;
  assert.deepEqual(desk.current($)?.asks,[]);
  $.handle=()=>"other";
  assert.equal(desk.current($),undefined);
  $.user=null;
  await tick();
  assert.equal(desk.current($),undefined);
  desk.leave();
  $.user={sub:"owner"};
  await tick();
  assert.equal(fetch.mock.callCount(),2);
});

test("rapid AC and RAX submissions keep both receipts and preserve the next draft",async t=>{
  const {desk,$,input,tick} = setup(t);
  const second = {...ask,id:"745961be045a8672",project:"rax",prox:"mipa"};
  const requests=[];
  t.mock.method(globalThis,"fetch",async(_,init)=>{
    if (!init.body) return Response.json({board:{active:2,waiting:0,asks:[ask,second]}});
    const {line,request} = JSON.parse(init.body);
    const response = Promise.withResolvers();
    requests.push({line,request,signal:init.signal,response});
    return response.promise;
  });
  input.text="aesel ac align cursor";
  const first = desk.submit($,"ac align cursor");
  await setImmediate();
  input.text="aesel rax align HUD";
  const next = desk.submit($,"rax align HUD");
  await setImmediate();
  assert.deepEqual(requests.map(r=>r.line),["ac align cursor","rax align HUD"]);
  assert.notEqual(requests[0].request,requests[1].request);
  assert.ok(requests.every(r=>!r.signal.aborted));
  input.text="new draft";
  requests[1].response.resolve(Response.json({ask:second,board:{active:1,waiting:0,asks:[second]}}));
  await next;
  requests[0].response.resolve(reply());
  await first;
  assert.equal(input.text,"new draft");
  assert.equal(desk.current($).asks[0].id,second.id);
  await tick();
  assert.equal(desk.current($).active,2);
});

test("a wrong ticket ID cannot disable progress updates for other jobs",async t=>{
  const {desk,$,tick} = setup(t);
  t.mock.method(globalThis,"fetch",async(_,init)=>init.body ? Response.json({error:"Unknown ID"},{status:404}) : reply());
  await tick();
  await desk.submit($,"status ffffff");
  assert.equal(desk.current($).active,1);
  await tick(2500);
  assert.equal(fetch.mock.callCount(),3);
});

test("active work polls quickly, terminal rows fade, and disabled accounts stop polling",async t=>{
  const {desk,$,tick} = setup(t);
  let answer="working";
  t.mock.method(globalThis,"fetch",async()=>answer==="disabled"
    ? Response.json({disabled:true},{status:503}) : reply(answer));
  await tick();
  assert.equal(desk.current($).asks[0].status,"working");
  await tick(2499);
  assert.equal(fetch.mock.callCount(),1);
  answer="ready";
  await tick(1);
  assert.equal(desk.current($).asks[0].status,"ready");
  await tick(30000);
  await tick(15000);
  assert.equal(desk.current($),undefined);
  await tick(15000);
  assert.equal(desk.current($),undefined);
  answer="disabled";
  await tick(30000);
  const n=fetch.mock.callCount();
  await tick(99999);
  assert.equal(fetch.mock.callCount(),n);
  await desk.submit($,"status");
  assert.equal(fetch.mock.callCount(),n+1);
});

test("an ask seen running says once why it failed, in plain words, and an older failure stays quiet",async t=>{
  const {desk,$,notices,tick} = setup(t);
  let asks=[{...ask,status:"failed",reason:"scope"}];
  t.mock.method(globalThis,"fetch",async()=>Response.json({board:{online:1,waiting:0,
    active:asks.filter(a=>a.status==="working").length,asks}}));
  await tick();
  assert.deepEqual(notices,[]);
  asks=[{...ask,id:"fedcba0987654321",status:"working",updated:1}];
  await tick(30000);
  asks=[{...asks[0],status:"failed",reason:"scope",updated:2}];
  await tick(2500);
  assert.deepEqual(notices,["fedcba out of reach"]);
  await tick(30000);
  await desk.submit($,"status");
  assert.equal(notices.length,1);
  assert.equal(why({reason:"regression"}),"test failed");
  assert.equal(why({reason:"constructor"}),"failed");
  assert.equal(why({}),"failed");
  // The longest reason still leaves a row on the narrowest screen that shows the strip.
  const p={box(){return p;},wipe(){},ink(){return p;}};
  const view={...p,screen:{width:76,height:174},system:{prompt:{input:{text:""}}},layer(){},paste(){},
    painting(w,h,draw){draw(p);return {width:w,height:h,pixels:[]};}};
  const box=paintWork(view,{asks:[{...ask,status:"failed",reason:"model"}]});
  assert(box && box.w<=64);
});

test("Prompt reserves space for parallel threads and never paints over the prompt or edge controls",()=>{
  const p={box(){return p;},wipe(){},ink(){return p;}};
  const $={...p,system:{prompt:{input:{text:""}}},painting(w,h,draw){draw(p);return {width:w,height:h,pixels:[]};},layer(){},paste(){}};
  const board = {asks:[ask,{...ask,id:"1234567890123456",project:"rax",prox:"diba",status:"reviewing"}]};
  for (const width of [118,200,360]) {
    $.screen={width,height:174};
    const pack=createPack(width,174);
    pack.claim("prompt",{x:0,y:0,w:width,h:19});
    pack.claim("controls",{x:width-32,y:19,w:30,h:17});
    const box=paintWork($,board,pack);
    assert(box && box.h===25 && box.x>=0 && box.x+box.w<=width);
    assert.deepEqual(pack.overlaps(),[]);
  }
});
