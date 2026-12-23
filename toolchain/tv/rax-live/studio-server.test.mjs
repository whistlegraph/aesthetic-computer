import test from "node:test";
import assert from "node:assert/strict";
import { PassThrough } from "node:stream";
import { requests,respond } from "./studio-bridge.mjs";
import { eventReads,permit,recoveryPermit,reportStatus,ownInstagram,closeShow } from "./studio-seat.mjs";
import { serverArgs } from "./studio-server.mjs";
import { singleInput } from "./studio-youtube.mjs";

test("only a bounded, explicit publish command authorizes a GPU",()=>{
  assert.deepEqual(serverArgs(["check","--gpu"]),{minutes:0,instagram:false,words:["check","--gpu"]});
  assert.equal(serverArgs(["--publish","45m","--rent-gpu","--instagram"]).minutes,45);
  assert.equal(serverArgs(["check","--gpu","--instagram-seat"]).seatMode,"api");
  assert.equal(serverArgs(["--publish","45m","--rent-gpu","--instagram-producer"]).seatMode,"producer");
  for(const a of [["--publish","until-cut","--rent-gpu"],["--publish","121m","--rent-gpu"],
    ["--publish","2m","--rent-gpu"],["--publish","5m"],["--publish","45m","--rent-gpu","--instagram","--instagram-producer"],
    ["check","--gpu;true"]])assert.throws(()=>serverArgs(a));
});

function fixture(minutes=45,instagram) {
  const calls=[],event={id:"testvideo01",channelId:"channel",streamId:"stream"};
  const session="f".repeat(20);
  let now=9000;
  const stop=new AbortController();
  const handle=permit({minutes,...(instagram && {instagram:true,seatMode:"producer"})},{
    instagram,
    signal:stop.signal,now:()=>now,channel:async()=>"channel",plan:()=>1,
    reserve:async id=>assert.equal(id,session),record:async()=>{},
    rent:async(id,until)=>{
      assert.equal(id,session);
      assert.equal(until,9000+minutes*60000);
      calls.push("rent");
      return {waitReady:async()=>{},activate:async()=>calls.push("activate")};
    },
    input:channel=>{assert.equal(channel,event.channelId);return {streamId:event.streamId,input:["server","private"]};},
    create:(c,s)=>{assert.equal(c,event.channelId);assert.equal(s,event.streamId);calls.push("create");return event;},
    live:async()=>{calls.push("live");return "live";},
    reads:()=>async()=>({items:[]}),
    publicSession:async()=>"a".repeat(64),
    center:action=>calls.push("center-"+action),
    release:()=>calls.push("release"),end:()=>calls.push("end"),finish:()=>{}
  });
  return {handle,calls,session,event,stop,advance:()=>{now+=minutes*60000;}};
}

test("preflight cannot rent, publish, read chat or use a dashboard",async()=>{
  const s=fixture(0);
  await s.handle("setup");await s.handle("channel");
  assert.equal(await s.handle("plan"),1);
  for (const op of ["reserve","acquire","event","input","activate","live","read","center-publish","center-stop","command","ig-create","ig-end"])
    await assert.rejects(()=>s.handle(op,s.session));
  assert.deepEqual(s.calls,[]);
});

test("Instagram is bound to one seat preview, after publication and before cutoff",async()=>{
  const stored=[],actions=[];
  const client={
    async create(state,save,validate){
      validate();
      actions.push("create");
      Object.assign(state,{account:"11111",id:"22222"});
      await save();
      return ["server","test-key"];
    },
    ready:async()=>true,
    start:async(state,validate)=>{validate();actions.push("start");},
    sample:async()=>({status:"STARTED"}),
    comments:async()=>({kind:"api",rows:[]}),
    end:async state=>{assert.equal(state.id,"22222");actions.push("end");}
  };
  const ig=ownInstagram(client,{mode:"producer",title:"raX"},{save:row=>stored.push(structuredClone(row))});
  const {handle,session,event,advance}=fixture(10,ig);
  for(const op of ["setup","channel","reserve","acquire","input","event","ready","activate"]) {
    await assert.rejects(()=>handle("ig-create"));
    await handle(op,session);
  }
  await assert.rejects(()=>handle("ig-create"));
  await handle("live",event.id);
  await assert.rejects(()=>handle("ig-create",{title:"other"}));
  await assert.rejects(()=>handle("ig-start"));
  assert.deepEqual(await handle("ig-create"),["server","test-key"]);
  await assert.rejects(()=>handle("ig-create"));
  await assert.rejects(()=>handle("ig-start"));
  assert.equal(await handle("ig-ready"),true);
  await handle("ig-start");
  await assert.rejects(()=>handle("ig-start"));
  assert.equal((await handle("ig-sample")).status,"STARTED");
  assert.deepEqual((await handle("ig-comments")).rows,[]);
  advance();
  await assert.rejects(()=>handle("ig-sample"));
  await handle("release");
  await handle("ig-end");
  await handle("ig-end");
  assert.deepEqual(actions,["create","start","end"]);
  assert.equal(stored[0].id,"22222");
  assert.equal(stored.at(-1),null);
  assert.doesNotMatch(JSON.stringify(stored),/test-key/);
});

test("private, single-use program control, in order, with a fixed cutoff",async()=>{
  const s=fixture();
  const toSeat=new PassThrough(),toServer=new PassThrough();
  const seat=requests(toServer,toSeat);
  const done=respond(toSeat,toServer,s.handle,()=>s.stop.abort());
  const gpu=seat.camera(s.session);
  try {
    await seat.ask("setup");
    await seat.ask("channel");
    await assert.rejects(()=>seat.ask("acquire","wrong"));
    await assert.rejects(()=>seat.ask("input"));
    await assert.rejects(()=>gpu.acquire());
    await seat.ask("reserve",s.session);
    await assert.rejects(()=>seat.ask("reserve",s.session));
    await assert.rejects(()=>seat.ask("acquire","a".repeat(20)));
    await gpu.acquire();
    await assert.rejects(()=>gpu.acquire());
    await assert.rejects(()=>gpu.waitReady());
    const {streamId}=await seat.ask("input");
    assert.equal(streamId,s.event.streamId);
    await assert.rejects(()=>seat.ask("input"));
    await seat.ask("event");
    await assert.rejects(()=>seat.ask("event"));
    await assert.rejects(()=>gpu.activate());
    await gpu.waitReady();
    await gpu.activate();
    await seat.ask("room","a".repeat(64));
    await assert.rejects(()=>seat.ask("live","other"));
    assert.equal(await seat.ask("live",s.event.id),"live");
    await assert.rejects(()=>seat.ask("center-stop","b".repeat(64)));
    s.advance();
    await assert.rejects(()=>seat.ask("live",s.event.id));
    await assert.rejects(()=>seat.ask("center-publish"));
    await Promise.all([gpu.release(),seat.ask("end",s.event.id),seat.ask("center-stop","a".repeat(64))]);
    assert.deepEqual(s.calls,["rent","create","activate","live","release","end","center-stop"]);
  } finally {toSeat.end();await done;seat.close();}
});

test("lost SSH aborts the show and discards pending requests",async()=>{
  const replies=new PassThrough(),requestsOut=new PassThrough();
  const client=requests(replies,requestsOut);
  const job=client.ask("ready");
  replies.end();
  await assert.rejects(job);
  assert.ok(client.signal.aborted);
  await assert.rejects(()=>client.ask("activate"));
});

test("YouTube reads are pinned to this event and the chat it returned",async()=>{
  const event={id:"testvideo01",channelId:"channel"};
  const calls=[];
  const read=eventReads(async (name,params)=>{
    calls.push({name,params});
    return {items:[{id:event.id,snippet:{channelId:"channel"},liveStreamingDetails:{activeLiveChatId:"room"}}]};
  },event);
  for (const request of [{resource:"liveStreams",params:{}},{resource:"liveBroadcasts",params:{id:"wrong"}},
    {resource:"liveChat/messages",params:{liveChatId:"room"}}])await assert.rejects(()=>read(request));
  await read({resource:"videos",params:{id:event.id}});
  await assert.rejects(()=>read({resource:"liveChat/messages",params:{liveChatId:"other"}}));
  await read({resource:"liveChat/messages",params:{liveChatId:"room",pageToken:"next"}});
  assert.deepEqual(calls.map(c=>c.name),["videos","liveChat/messages"]);
});

test("quota exhaustion stops optional reads and is distinguishable from an offline show",async()=>{
  const event={id:"testvideo01",channelId:"channel"};
  let calls=0;
  const api=async()=>{calls++;throw Object.assign(Error(),{code:"YOUTUBE_QUOTA"});};
  const read=eventReads(api,event);
  for(const resource of ["liveBroadcasts","videos","channels"])
    await assert.rejects(read({resource,params:{id:event.id}}));
  assert.equal(calls,1);
  const status={active:true,links:{youtube:"https://www.youtube.com/watch?v="+event.id}};
  assert.deepEqual(await reportStatus(status,event,api),{...status,youtube:null,youtubeError:"quota-exceeded"});
  assert.equal(calls,2);
});

test("one-time YouTube destinations reject busy, reused or misdirected inputs",async()=>{
  const response={id:"input",snippet:{channelId:"channel"},contentDetails:{isReusable:false},
    status:{streamStatus:"ready"},cdn:{ingestionInfo:{rtmpsIngestionAddress:"rtmps://a.rtmps.youtube.com/live2",streamName:"test-input-key"}}};
  let busy=false,posts=0;
  const api=async(name,params,method,body)=>{
    if(name==="channels")return {items:[{id:"channel",snippet:{customUrl:"@whistlegraph"}}]};
    if(name==="liveBroadcasts")return {items:busy?[{}]:[]};
    assert.equal(name,"liveStreams");
    assert.equal(method,"POST");
    posts++;
    assert.equal(body.contentDetails.isReusable,false);
    return response;
  };
  const input=()=>singleInput(api,"channel","raX");
  assert.equal((await input()).streamId,"input");
  busy=true;
  await assert.rejects(input);assert.equal(posts,1);
  busy=false;
  response.contentDetails.isReusable=true;
  await assert.rejects(input);
  response.contentDetails.isReusable=false;
  response.cdn.ingestionInfo.rtmpsIngestionAddress="rtmps://a.rtmps.youtube.com.example/live2";
  await assert.rejects(input);
});

test("a recovery connection is restricted to the recorded show",async()=>{
  const job={studio:"f".repeat(20),room:"e".repeat(64),ended:"testvideo01"};
  let done=false,stops=0;
  const handle=recoveryPermit(job,{finish:()=>{done=true;},stop:()=>stops++,publicSession:async()=>job.room});
  await assert.rejects(()=>handle("end",job.ended));
  assert.equal(await handle("recovery"),job.studio);
  for(const op of ["setup","channel","reserve","acquire","ready","input","event","activate","read","live","center-publish"])
    await assert.rejects(()=>handle(op,job.studio));
  await assert.rejects(()=>handle("center-stop","b".repeat(64)));
  await assert.rejects(()=>handle("end","testvideo02"));
  await handle("center-stop",job.room);
  await assert.rejects(()=>handle("center-stop",job.room));
  await handle("end",job.ended);
  await handle("finished");
  assert.equal(stops,1);assert.ok(done);
});

test("the seat checks YouTube only for the current relay link and binding", async()=>{
  const event={id:"testvideo01",streamId:"testinput",channelId:"channel"};
  let reads=0;
  const api=async()=>{reads++;return {items:[{id:event.id,contentDetails:{boundStreamId:"testinput"},
    snippet:{channelId:"channel"},status:{lifeCycleStatus:"live",privacyStatus:"public"}}]};};
  const status={youtube:null,links:{youtube:"https://www.youtube.com/watch?v=testvideo02"}};
  assert.equal((await reportStatus(status,event,api)).youtube,null);
  assert.equal(reads,0);
  status.links.youtube="https://www.youtube.com/watch?v=testvideo01";
  assert.equal((await reportStatus(status,event,api)).youtube,"live");
  assert.equal((await reportStatus(status,{...event,streamId:"elsewhere"},api)).youtube,null);
});

function closing(job,fail={}) {
  const calls=[],event={id:"testvideo01",streamId:"testinput",channelId:"channel",title:"raX"};
  const step=name=>async(...args)=>{
    calls.push(name);
    if(fail[name])throw fail[name];
    if(name==="closeRelay")calls.push("relay:"+args[1]);
  };
  const ops={event:async()=>fail.noEvent ? undefined : event};
  for(const name of ["endYoutube","endInstagram","saveJob","dropEvent","closeRelay","recover","park","dropJob"])
    ops[name]=step(name);
  return {calls,event,run:()=>closeShow(job,ops)};
}
const quota=()=>Object.assign(Error("YouTube channels 403 quotaExceeded"),{code:"YOUTUBE_QUOTA"});

test("an exhausted YouTube quota parks only the event, after the rental and relay are closed",async()=>{
  const job={studio:"f".repeat(20),room:"e".repeat(64)};
  const show=closing(job,{endYoutube:quota()});
  assert.equal(await show.run(),true);
  assert.equal(job.ended,undefined);
  assert.ok(show.calls.includes("recover") && show.calls.includes("relay:"+show.event.id));
  // Nothing is parked or dropped until every other part has closed.
  assert.deepEqual(show.calls.slice(-3),["park","dropEvent","dropJob"]);
  assert.ok(show.calls.indexOf("closeRelay")<show.calls.indexOf("park"));
  // The relay may finish with the parked event and no other.
  const handle=recoveryPermit(job,{finish(){},stop(){},publicSession:async()=>null,parked:show.event.id});
  await handle("recovery");
  await assert.rejects(()=>handle("end","testvideo02"));
  await handle("end",show.event.id);
  const strict=recoveryPermit(job,{finish(){},stop(){},publicSession:async()=>null});
  await strict("recovery");
  await assert.rejects(()=>strict("end",show.event.id));
});

test("a rental, relay, Instagram or other YouTube failure keeps the whole journal",async()=>{
  const job=()=>({studio:"f".repeat(20),room:"e".repeat(64)});
  for(const fail of [{endYoutube:quota(),recover:Error("rental")},{endYoutube:quota(),closeRelay:Error("relay")},
      {endYoutube:quota(),endInstagram:Error("instagram")},{endYoutube:Error("YouTube liveBroadcasts 500 ")},
      {endYoutube:Object.assign(Error(),{code:"OTHER"})}]) {
    const show=closing(job(),fail);
    await assert.rejects(show.run);
    assert.ok(!show.calls.includes("park") && !show.calls.includes("dropJob") && !show.calls.includes("dropEvent"));
  }
  // A normal end and a show with no event park nothing.
  for(const fail of [{},{noEvent:true}]) {
    const show=closing(job(),fail);
    assert.equal(await show.run(),false);
    assert.ok(!show.calls.includes("park") && show.calls.at(-1)==="dropJob" && show.calls.includes("relay:undefined"));
  }
});

test("a parked YouTube event blocks every show with YouTube and leaves the TikTok camera free",async()=>{
  const {readFile}=await import("node:fs/promises");
  const seat=await readFile(new URL("./studio-seat.mjs",import.meta.url),"utf8");
  assert.match(seat,/for\(const name of \[[^\]]*"youtube-pending"\]\)\s*requireThat\(!await exists/);
  const control=await readFile(new URL("./studio-control.mjs",import.meta.url),"utf8");
  assert.match(control,/if \(!skip && await exists\(pendingFile\)\) throw Error\("An earlier YouTube event is still open"\)/);
  const {liveState}=await import("./studio-switch.mjs");
  assert.equal(liveState({active:false,youtubePending:1},false).state,"recovery-pending");
  const launcher=await readFile(new URL("./rax-tv",import.meta.url),"utf8");
  const guard=/require_no_remote\(\) \{[\s\S]*?\n\}/.exec(launcher)[0];
  assert.match(guard,/server-job\.json/);
  assert.doesNotMatch(guard,/youtube-pending/);
});
