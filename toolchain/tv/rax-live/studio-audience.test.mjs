import assert from "node:assert/strict";
import { EventEmitter } from "node:events";
import test from "node:test";
import { setImmediate as settle } from "node:timers/promises";
import { roomAudience } from "./live-status.mjs";
import { studioAudience, audienceState, twitchAudience, youtubeAudience } from "./studio-audience.mjs";

const event={id:"testvideo01",channelId:"owner",streamId:"input"};
const broadcast={id:event.id,snippet:{channelId:event.channelId},
  contentDetails:{boundStreamId:event.streamId},statistics:{concurrentViewers:"0",totalChatCount:"40"},
  status:{lifeCycleStatus:"live",privacyStatus:"public"}};
const api=async()=>({items:[broadcast]});

test("TikTok uses the current room population, excluding total entrants",()=>{
  const user={uniqueId:"whistlegraph",id:"6747493538319287301"};
  const liveRoom={status:2,streamId:"123",liveRoomStats:{enterCount:326,userCount:7}};
  const html=()=>'<script id="SIGI_STATE">'+JSON.stringify({LiveRoom:{liveRoomUserInfo:{user,liveRoom}}})+'</script>';
  const sample=roomAudience(html());
  assert.equal(sample.viewers,7);
  delete liveRoom.liveRoomStats.userCount;
  assert.equal(roomAudience(html()).viewers,undefined);
  liveRoom.streamId="456";
  assert.notEqual(roomAudience(html()).session,sample.session);
  liveRoom.status=4;
  assert.equal(roomAudience(html()),null);
});

test("YouTube requires the same live public broadcast, channel and input",async()=>{
  assert.deepEqual(await youtubeAudience(api,event),{viewers:0});
  for(const key of Object.keys(event)) assert.equal(await youtubeAudience(api,{...event,[key]:"other"}),null);
  for(const status of [{privacyStatus:"unlisted"},{lifeCycleStatus:"complete"}]) {
    const value={...broadcast,status:{...broadcast.status,...status}};
    assert.equal(await youtubeAudience(async()=>({items:[value]}),event),null);
  }
  const hidden={...broadcast,statistics:{totalChatCount:"400"}};
  assert.deepEqual(await youtubeAudience(async()=>({items:[hidden]}),event),{viewers:null});
});

test("Twitch skips other channels and partial responses",()=>{
  const row={login:"whistlegraph",stream:{__typename:"Stream",viewersCount:0}};
  const partial={login:row.login,stream:{__typename:"Stream"}};
  const other={...row,login:"another"};
  assert.equal(twitchAudience([other,partial]),undefined);
  assert.deepEqual(twitchAudience([{data:{user:other}},{data:{user:partial}},{data:{user:row}}]),{viewers:0});
  assert.equal(twitchAudience({...row,stream:null}),null);
});

test("a missed refresh expires each count independently before hiding a channel",()=>{
  let now=0;
  const {read,update}=audienceState(()=>now);
  update("tiktok",{viewers:1});
  update("youtube",{viewers:"0"});
  update("twitch",{viewers:-10});
  update("other",{viewers:4});
  assert.deepEqual(read(),{tiktok:1,youtube:0,twitch:null});
  now=23000;
  update("tiktok",undefined);
  update("twitch",null);
  assert.deepEqual(read(),{tiktok:null,youtube:0});
  now=47000;
  assert.deepEqual(read(),{youtube:null});
  now=90000;
  assert.deepEqual(read(),{});
});

test("operator reports only matching sessions, tolerates a failed reader and closes with the show",async()=>{
  for (const matched of [true,false]) {
    let receive,closed=false;
    const ctrl=new AbortController();
    const job=studioAudience({show:{event,tiktok:"current"},api,signal:ctrl.signal,
      tiktok:async()=>({session:matched?"current":"other",viewers:12}),
      twitch:async()=>{throw Error("Unavailable");},chat:()=>"incoming",
      connect:station=>{
        receive=station.receive;
        const socket=new EventEmitter();
        socket.terminate=()=>{closed=true;socket.emit("close");};
        return socket;
      }});
    await settle();
    const report=receive({type:"tv-mode",enabled:false});
    ctrl.abort();
    await job;
    assert.ok(closed);
    assert.deepEqual(report,matched ? {phase:"live",chat:"incoming",studio:{youtube:0,tiktok:12}} :
      {phase:"unknown",chat:"off",studio:{youtube:0}});
  }
});
