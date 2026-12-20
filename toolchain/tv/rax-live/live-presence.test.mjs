import assert from "node:assert/strict";
import { EventEmitter } from "node:events";
import test from "node:test";
import { setImmediate as settle } from "node:timers/promises";
import { followStation } from "./follow.mjs";
import { followPlay } from "./live-presence.mjs";
import { signChallenge } from "./live-sign.mjs";
import { isPublic, roomAudience } from "./live-status.mjs";

test("public LIVE needs the expected account, an active room and a real stream ID", () => {
  const room = (status, streamId, uniqueId = "whistlegraph", id = "6747493538319287301") => {
    const liveRoomUserInfo = { user:{uniqueId,id}, liveRoom:{status,streamId} };
    return '<script id="SIGI_STATE">' + JSON.stringify({LiveRoom:{liveRoomUserInfo}}) + '</script>';
  };
  assert.equal(isPublic(room(4,"0")),false);
  assert.equal(isPublic(room(2,"123")),true);
  for (const html of ["Sign in", room(2),room(2,0),room(1,1),room(2,"abc"),
    room(4,"0","different"),room(2,"1","whistlegraph","other")])
    assert.throws(() => isPublic(html));
});

test("malformed challenges never go to SSH", async () => {
  for (const args of [["a".repeat(48),"other"],["'".repeat(48)],["b".repeat(47)],[null],[["a".repeat(48)]]])
    await assert.rejects(signChallenge(...args),/Invalid camera/);
});

test("continuous play starts once, tolerates a brief absence and stops on loss of data", () => {
  const demand = followPlay();
  const sample = (now, playing = true) => { demand.sample(playing,now); return demand.step(now); };
  assert.equal(sample(0),null);
  assert.equal(sample(4000),null); // missed heartbeats restart the warmup
  assert.equal(sample(6000),null);
  assert.equal(sample(8999),null);
  assert.equal(sample(9000),"start");
  assert.equal(sample(9500),null);
  assert.equal(sample(10000,false),null);
  assert.equal(demand.present(10000),false);
  assert.equal(demand.step(24999),null);
  assert.equal(sample(24999),null);
  assert.equal(demand.present(28500),false);
  assert.equal(demand.step(39999),"stop");
  assert.equal(demand.step(50000),null);
  assert.equal(demand.active,false);
});

test("a hard limit needs a fresh play session and a manual pause survives inactivity", () => {
  const demand = followPlay({startMs:0, limitMs:6000});
  const sample = (now, playing = true) => { demand.sample(playing,now); return demand.step(now); };
  assert.equal(sample(0),"start");
  assert.equal(sample(3000),null);
  assert.equal(sample(6000),"stop");
  assert.equal(demand.phase,"limit");
  assert.equal(sample(30000),null);
  for (let at=31000; at<=46000; at+=1000) sample(at,false);
  assert.equal(sample(47000),"start");
  demand.mode(false,47500);
  assert.equal(demand.step(47500),"stop");
  sample(48000,false);
  sample(80000,false);
  assert.equal(sample(81000),null);
  assert.equal(demand.phase,"paused");
  demand.mode(true,81000);
  assert.equal(sample(82000),"start");
});

// All processes, public checks, timers and markers are simulated here.
function rig(options = {}) {
  let now = 0;
  const state = { visible:false, preflights:0, checks:0, cameras:[], stopped:[], marks:[], leases:[] };
  const station = followStation({
    publish:true, clock:() => now,
    preflight:async () => { state.preflights++; },
    check:async () => {
      state.checks++;
      if (state.visible === null) throw Error("unavailable");
      return state.visible;
    },
    mark:async value => { state.marks.push(value); },
    launch:() => {
      const child = Object.assign(new EventEmitter(),{connected:true,send:lease => state.leases.push(lease)});
      state.cameras.push(child);
      return child;
    },
    stop:child => state.stopped.push(child), ...options,
  });
  const play = (playing = true) => station.receive({type:"tv-presence",playing});
  const mode = enabled => station.receive({type:"tv-mode",enabled});
  const tick = async (seconds,playing = true) => {
    for (let i=0;i<seconds;i++) {
      now+=1000;
      if (playing === null) station.update(); else play(playing);
      await settle();
    }
    return station.update();
  };
  play();
  return {state, station, tick, mode};
}

test("the default dry run never checks TikTok, calls a relay, launches or writes markers", async () => {
  const {state,station,tick,mode} = rig({publish:false});
  assert.equal((await tick(4)).phase,"test");
  assert.equal((await tick(1)).phase,"test-playing");
  assert.equal(mode(false).phase,"paused");
  assert.equal((await tick(100)).phase,"paused");
  mode(true);
  assert.equal((await tick(5)).phase,"test-playing");
  assert.equal((await tick(16,false)).phase,"test");
  station.close();
  assert.deepEqual(state,{visible:false,preflights:0,checks:0,cameras:[],stopped:[],marks:[],leases:[]});
});

test("preview, confirmed LIVE, chat, unverified, and manual end remain distinct", async () => {
  const {state,station,tick} = rig();
  assert.equal((await tick(5)).phase,"starting");
  const child = state.cameras[0];
  assert.equal(state.leases.at(-1).live,false);
  child.emit("message",{type:"feeding"});
  child.emit("message",{type:"chat",state:"incoming"});
  assert.deepEqual(await tick(1),{phase:"center",chat:"off"});
  state.visible = true;
  assert.deepEqual(await tick(15),{phase:"live",chat:"incoming"});
  assert.equal(state.leases.at(-1).live,true);
  child.emit("message",{type:"chat",state:"lost"});
  assert.equal(station.update().chat,"lost");
  child.emit("message",{type:"chat",state:"both"});
  assert.equal(station.update().chat,"both");
  child.emit("message",{type:"quality",fps:30,audio:"ok",notes:"discard"});
  assert.deepEqual(station.update().quality,{fps:30,audio:"ok"});
  state.visible = null;
  assert.equal((await tick(8)).quality,undefined);
  assert.deepEqual(await tick(7),{phase:"unknown",chat:"off"});
  assert.equal(state.leases.at(-1).live,false);
  assert.equal(state.marks.at(-1),false);
  state.visible = false;
  assert.equal((await tick(15)).phase,"ended");
  assert.equal((await tick(60)).phase,"ended");
  station.close();
  assert.deepEqual(state.stopped,[child]);
  assert.equal(state.cameras.length,1);
});

test("pausing stops just this camera and reports a room left on air until closure is confirmed", async () => {
  const {state,station,tick,mode} = rig();
  await tick(5);
  state.visible = true;
  const child = state.cameras[0];
  child.emit("message",{type:"feeding"});
  assert.equal((await tick(1)).phase,"live");
  assert.equal(mode(false).phase,"checking-end");
  assert.deepEqual(state.stopped,[child]);
  assert.equal((await tick(3)).phase,"still-live");
  state.visible = null;
  assert.equal((await tick(15)).phase,"check-end");
  state.visible = false;
  assert.equal((await tick(15)).phase,"paused");
  station.close();
  assert.deepEqual(state.stopped,[child]);
});

test("silent or idle hosts lose chat and end the camera, even during startup", async () => {
  for (const signal of [null,false]) {
    const {state,tick} = rig();
    await tick(5);
    assert.equal((await tick(4,signal)).phase,"ending");
    assert.equal(state.leases.at(-1).present,false);
    assert.equal((await tick(12,signal)).phase,"armed");
    assert.equal(state.stopped.length,1);
  }
});

test("an unknown or occupied room and failed preflight cannot launch or stop a camera", async () => {
  for (const visible of [true,null,"busy"]) {
    const {state,tick} = rig(visible === "busy" ? {preflight:async () => {throw Error("relay busy");}} : {});
    state.visible = visible;
    assert.equal((await tick(10)).phase,visible === true ? "busy" : "error");
    assert.equal(state.cameras.length + state.stopped.length,0);
    assert.equal(state.checks,visible === "busy" ? 0 : 1);
  }
});

test("pausing while checking the relay or the room cancels the pending start", async () => {
  for (const task of ["preflight","check"]) {
    const {promise,resolve} = Promise.withResolvers();
    const {state,tick,mode} = rig({[task]:() => promise});
    await tick(5);
    assert.equal(mode(false).phase,"paused");
    resolve(false);
    await tick(1);
    assert.equal(state.cameras.length,0);
  }
});

test("a preview with no confirmation times out and a crashed camera does not loop", async () => {
  for (const crash of [false,true]) {
    const {state,tick} = rig();
    await tick(5);
    const child = state.cameras[0];
    child.emit("message",{type:"feeding"});
    if (crash) child.emit("exit",1);
    assert.equal((await tick(130)).phase,"error");
    assert.equal(state.cameras.length,1);
    assert.deepEqual(state.stopped,[child]);
  }
});

function cold(options = {}) {
  const counts = {orders:0,releases:0,stops:0,launches:0};
  const startup = Promise.withResolvers(), shutdown = Promise.withResolvers();
  const child = Object.assign(new EventEmitter(),{
    connected:true,send:()=>{},stop:()=>{ counts.stops++; },
  });
  const gpu = {
    async acquire({signal,stage}) {
      counts.orders++;
      counts.signal = signal;
      stage("ordering");
      stage("booting");
      // This represents a POST that may complete after a Cancel click.
      await startup.promise;
      stage("preparing");
    },
    launch() { counts.launches++; return child; },
    release() { counts.releases++; return shutdown.promise; },
  };
  return {...rig({gpu,...options}),counts,startup,shutdown,child};
}

test("five seconds to cancel for free, followed by metered boot and a fresh preview window", async () => {
  const {counts,station,tick,state,startup,shutdown,child} = cold();
  assert.deepEqual(station.update(),{phase:"arming",chat:"off",gpu:{elapsed:0,remaining:5}});
  assert.equal((await tick(4)).gpu.remaining,1);
  assert.equal(counts.orders,0);
  assert.deepEqual(await tick(1),{phase:"booting",chat:"off",gpu:{elapsed:0,billed:0}});
  assert.equal((await tick(188)).gpu.billed,188);
  assert.equal(counts.orders,1);
  assert.equal(counts.launches,0);
  startup.resolve();
  await settle();
  assert.equal(station.update().phase,"camera");
  assert.equal(state.preflights,2);
  assert.equal(state.checks,2);
  child.emit("message",{type:"encoding"});
  assert.equal((await tick(8)).phase,"encoding");
  child.emit("message",{type:"feeding"});
  assert.equal(station.update().phase,"checking");
  await settle();
  assert.equal(station.update().gpu.remaining,120);
  assert.deepEqual(await tick(119),{phase:"center",chat:"off",gpu:{elapsed:315,billed:315,remaining:1}});
  assert.equal((await tick(1)).phase,"releasing");
  assert.equal(counts.stops,1);
  assert.equal(counts.releases,1);
  shutdown.resolve();
  assert.equal((await tick(4)).phase,"error");
  assert.equal(counts.orders,1);
  await station.close();
});

test("Cancel before ordering sends no cloud requests and survives leaving the game",async()=>{
  const {counts,tick,mode,station} = cold();
  await tick(4);
  assert.equal(mode(false).phase,"paused");
  await tick(25,false);
  assert.equal((await tick(15)).phase,"paused");
  assert.equal(counts.orders,0);
  assert.equal(counts.releases,0);
  await station.close();
});

test("Cancel during creation waits for the in-flight request and deletion before allowing a restart",async()=>{
  const {counts,tick,mode,startup,shutdown,station} = cold();
  await tick(7);
  assert.equal(mode(false).phase,"releasing");
  assert.equal(counts.signal.aborted,true);
  await tick(5);
  assert.equal(counts.releases,0);
  startup.resolve();
  assert.equal((await tick(3)).phase,"releasing");
  assert.equal(counts.releases,1);
  assert.equal(counts.launches,0);
  assert.equal(counts.orders,1);
  assert.equal(station.update().gpu.billed,10);
  shutdown.resolve();
  assert.equal((await tick(1)).phase,"paused");
  await station.close();
});

test("no second order on a slow boot, operator exit, or lost presence",async () => {
  for (const reason of ["timeout","offline","close"]) {
    const {counts,tick,station,startup,shutdown} = cold();
    await tick(5);
    if (reason === "timeout") assert.equal((await tick(360)).phase,"releasing");
    if (reason === "offline") {
      assert.equal((await tick(8,null)).gpu.remaining,7);
      assert.equal((await tick(7,null)).phase,"releasing");
    }
    const closing = station.close();
    assert.equal(counts.signal.aborted,true);
    assert.equal(counts.releases,0);
    startup.resolve();
    shutdown.resolve();
    await closing;
    assert.equal(counts.releases,1);
    assert.equal(counts.launches,0);
    assert.equal(counts.orders,1);
  }
});

test("a manual room that starts during boot is left alone, and the GPU is returned",async () => {
  const {counts,state,tick,startup,shutdown,station} = cold();
  await tick(12);
  state.visible = true;
  startup.resolve();
  shutdown.resolve();
  assert.equal((await tick(4)).phase,"busy");
  assert.equal(counts.releases,1);
  assert.equal(counts.launches+counts.stops,0);
  assert.deepEqual(state.marks,[]);
  await station.close();
});

test("unconfirmed deletion retains the warning and prevents more rentals",async () => {
  const {counts,tick,mode,startup,shutdown,station} = cold();
  await tick(7);
  startup.resolve();
  await settle();
  mode(false);
  await settle();
  shutdown.reject(Error("provider timeout"));
  assert.equal((await tick(1)).phase,"cleanup");
  mode(true);
  assert.equal((await tick(25)).phase,"cleanup");
  assert.equal(counts.orders,1);
  assert.equal(counts.releases,1);
  await assert.rejects(station.close(),/cleanup/);
});

test("an unavailable plan stays idle and never falls back to a different camera",async () => {
  const {state,tick,station} = rig({gpu:{
    acquire:async()=>{throw Object.assign(Error("sold out"),{code:"GPU_UNAVAILABLE"});},
    release:async()=>{},
  }});
  assert.equal((await tick(9)).phase,"unavailable");
  assert.equal(state.cameras.length,0);
  await station.close();
});

test("the room address answer reads like the page", () => {
  const user = {uniqueId:"whistlegraph",id:"6747493538319287301"};
  const answer = (status,streamId,statusCode=0) => JSON.stringify({statusCode,data:{user,liveRoom:{status,streamId}}});
  assert.equal(isPublic(answer(4,"0")),false);
  assert.equal(isPublic(answer(2,"123")),true);
  assert.throws(() => isPublic(answer(2,"123",10000)),/No room data/);
  assert.throws(() => isPublic("<html>Please wait...</html>"),/No room data/);
  assert.throws(() => isPublic(JSON.stringify({statusCode:0,data:{user:{...user,id:"1"},liveRoom:{status:2,streamId:"123"}}})),/Unknown channel/);
});
test("a reduced room answer still names the LIVE by its room id", () => {
  const user = {uniqueId:"whistlegraph",id:"6747493538319287301",roomId:"7585000000000000001"};
  const answer = (liveRoom, who = user) => JSON.stringify({statusCode:0,data:{user:who,liveRoom}});
  const reduced = {status:2,startTime:0,liveRoomStats:{enterCount:0,userCount:0}};
  assert.equal(isPublic(answer(reduced)),true);
  const sample = roomAudience(answer(reduced));
  assert.equal(sample.viewers,undefined);
  // The full answer for the same LIVE keeps the same session and its count.
  const full = roomAudience(answer({status:2,streamId:"123",liveRoomStats:{userCount:7}}));
  assert.equal(full.session,sample.session);
  assert.equal(full.viewers,7);
  assert.notEqual(roomAudience(answer(reduced,{...user,roomId:"7585000000000000002"})).session,sample.session);
  assert.throws(() => isPublic(answer(reduced,{...user,roomId:""})),/Unknown room state/);
  assert.equal(isPublic(answer({status:4})),false);
});
