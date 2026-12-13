import test from "node:test";
import assert from "node:assert/strict";
import {merryFrame, nextMerryJoin} from "../public/aesthetic.computer/lib/merry-order.mjs";
import {boot as bootMo} from "../public/aesthetic.computer/disks/mo.mjs";
import { boot, leave } from "../public/aesthetic.computer/disks/split.mjs";

test("two shuffled merrys wait for both panes and start on a network-clock bar", async () => {
  let handler, markup, rewrite;
  const messages = [];
  const previousChannel = globalThis.BroadcastChannel, previousLocation = globalThis.location;
  globalThis.BroadcastChannel = class {
    set onmessage(fn) { handler = fn; }
    postMessage(data) { messages.push(data); }
    close() {}
  };
  globalThis.location = new URL("https://aesthetic.computer/split?density=2");
  try {
    boot({
      params:["vertical","mo*:bpm120","^kit","|","mo*","^keys"],
      clock:{resync:async () => true, networkTime:() => 1000900},
      dom:{html:(parts,...args) => { markup = String.raw({raw:parts},...args); }},
      send:msg => { rewrite = msg.content.path; }
    });
    assert.match(markup, /flex-direction:row/);
    assert.match(markup, /mo\*:bpm120~%5Ekit/);
    assert.match(markup, /mo\*:bpm120~%5Ekeys/);
    await handler({data:{type:"ready",pane:1}});
    assert.equal(messages.length, 0);
    await handler({data:{type:"ready",pane:2}});
    assert.equal(messages[0].utc, 1002000);
    assert.equal(messages[0].authority, "NET UTC");
    await handler({data:{type:"set-tempo",bpm:90}});
    assert.equal(messages[1].bpm, 90);
    assert.match(decodeURIComponent(rewrite), /mo\*:bpm90~\^kit~\|~mo\*:bpm90~\^keys/);
    await handler({data:{type:"lane-state", pane:2, bpm:64, free:true}});
    await handler({data:{type:"set-tempo", bpm:100}});
    assert.match(decodeURIComponent(rewrite), /mo\*:bpm100~\^kit~\|~mo\*:bpm64:free~\^keys/);
    await handler({data:{type:"join", pane:2}});
    assert.equal(messages.at(-1).type, "grid");
    assert.equal(messages.at(-1).bpm, 100);
  } finally {
    leave();
    globalThis.BroadcastChannel = previousChannel;
    if (previousLocation) globalThis.location = previousLocation;
    else delete globalThis.location;
  }
});


test("lane frame and free-tempo options survive a trip through the mo URL", () => {
  const token = "mo*:bpm110:border2:inset4:colorff3366:free";
  assert.deepEqual(merryFrame(token), {border:2, inset:4, color:"#ff3366",
    params:["border2","inset4","colorff3366"]});
  let target;
  bootMo({params:["*:bpm110:border2:inset4:colorff3366:free","^bass"], colon:[], jump:s => {target=s;}});
  assert.equal(target, "prompt~" + token + " ^bass~!autorun");
});

test("relocking chooses the next tape onset on the conductor even after a full cycle", () => {
  const lane = [{duration:1},{duration:2},{duration:1}];
  const grid = {at:1000, beat:4, bpm:120};
  assert.deepEqual(nextMerryJoin(lane,120,grid,1100),{at:2000,beat:6,index:2,bpm:120});
  assert.deepEqual(nextMerryJoin(lane,120,grid,2500),{at:3000,beat:8,index:0,bpm:120});
});

test("clock panes inherit the conductor even when their private request finishes later", async () => {
  const {createNetworkClock} = await import("../public/aesthetic.computer/lib/network-clock.mjs");
  let local = 1000;
  const conductor = createNetworkClock(() => local);
  conductor.observe(1000, 1800, 1750); // Boot congestion skews the midpoint.
  conductor.observe(1900, 1910, 1930);
  conductor.observe(2000, 2100, 2120);
  const clockPane = createNetworkClock(() => local);
  clockPane.inherit(conductor.now() - local);
  clockPane.observe(3050, 3060, 3198);
  clockPane.inherit(NaN);
  local += 6250;
  assert.equal(conductor.now(), local + 25);
  assert.equal(clockPane.now(), conductor.now());
  assert.equal(clockPane.localTime(conductor.now()), local);
});

test("mixed tapes and *clock codes use one output group with only the tapes in deck mode", async () => {
  const previous = globalThis.location;
  globalThis.location = new URL("https://aesthetic.computer/");
  let html;
  try {
    await boot({params:["*p6b6", "!tto"],clock:{resync:async()=>true,networkTime:Date.now},
      send:()=>{},dom:{html:(parts,...values)=>{html=String.raw({raw:parts},...values);}}});
    const urls = [...html.matchAll(/src="([^"]+)"/g)].map(m=>new URL(m[1].replaceAll("&amp;","&"), location));
    assert.deepEqual(urls.map(u=>u.pathname), ["/*p6b6","/!tto"]);
    assert.deepEqual(urls.map(u=>u.searchParams.get("deck")), [null,"1"]);
    assert.ok(urls[0].searchParams.get("splitmix"));
    assert.equal(urls[0].searchParams.get("splitmix"), urls[1].searchParams.get("splitmix"));
  } finally {leave(); if(previous) globalThis.location=previous; else delete globalThis.location;}
});

test("a late-loading chord voice enters the same inversion as its siblings", async () => {
  const {nextClockOnset, releasedClockBend} = await import("../public/aesthetic.computer/lib/clock-performance.mjs");
  const notes = [4,4,4,4].map(duration=>({duration}));
  assert.deepEqual(nextClockOnset(notes,500,8000), {index:0,at:8000});
  assert.deepEqual(nextClockOnset(notes,500,9501), {index:1,at:10000});
  assert.deepEqual(nextClockOnset(notes,500,9999), {index:1,at:10000});
  assert.deepEqual(nextClockOnset(notes,500,15999), {index:0,at:16000});
  assert.equal(releasedClockBend(7,0), 7);
  assert.ok(releasedClockBend(7,.2) < 0);
  assert.equal(releasedClockBend(7,1), 0);
});

test("a tempo pull returns symmetrically and rejoins the written note on the UTC chord grid", async () => {
  const {releasedClockDivisor, nextClockOnset} = await import("../public/aesthetic.computer/lib/clock-performance.mjs");
  const notes = [4,4,4,4].map(duration=>({duration}));
  for (const home of [.5, 1, 2]) {
    let previous = home/2;
    for (let ms=0; ms<=550; ms+=10) {
      const faster = releasedClockDivisor(home/2, home, ms/1000);
      const slower = releasedClockDivisor(home*2, home, ms/1000);
      assert.ok(faster >= previous && faster <= home);
      assert.ok(Math.abs(faster*slower-home*home)<1e-9);
      previous = faster;
    }
    assert.equal(previous, home);
    const utc = 9173;
    const rejoined = nextClockOnset(notes, 500*previous, utc);
    assert.deepEqual(rejoined, nextClockOnset(notes, 500*home, utc));
    assert.ok(rejoined.at >= utc);
  }
});

test("the clock and tape string pin both ends and bend at the grabbed column", async () => {
  const {paintPitchString} = await import("../public/aesthetic.computer/lib/pitch-string.mjs");
  for (const semitones of [0, 6, -6]) {
    const segments = [];
    const ink = r => ({line:(...coords)=>{if (r === 255) segments.push(coords);}});
    paintPitchString(ink, 101, 100, .25, semitones);
    if (!semitones) assert.deepEqual(segments, [[0,50,100,50]]);
    else {
      assert.deepEqual(segments[0].slice(0,2), [0,50]);
      assert.deepEqual(segments[12].slice(0,2), [100,50]);
      assert.deepEqual(segments.at(-1).slice(2), [25,50-22*Math.sign(semitones)]);
    }
  }
});

test("a shuffled split cues the next section on the same device and keeps its drummer", async t => {
  const {readFile} = await import("node:fs/promises");
  const {merrySlot, shuffledMerry} = await import("../public/aesthetic.computer/lib/merry-order.mjs");
  const catalog = JSON.parse(await readFile(new URL("../public/aesthetic.computer/bags.json", import.meta.url)));
  globalThis.location = new URL("https://aesthetic.computer/mo8*~%5Epaper-band");
  t.after(() => { leave(); delete globalThis.location; });
  for (const name of ["slipstream","paper-band"]) {
    const pipeline = catalog.bags[name].items.map(item => merrySlot("8-"+item.code));
    assert.deepEqual(pipeline.map(p=>p.piece),catalog.bags[name].items.map(p=>p.code));
    assert.ok(pipeline.every(p=>p.duration===8));
    const nextOrder = shuffledMerry(pipeline,()=>.5);
    assert.equal(nextOrder[0],pipeline[0]); assert.equal(nextOrder.at(-1),pipeline.at(-1));
    const tour = {running:true,loop:true,pipeline,nextOrder,currentIndex:0};
    const messages = [];
    const [split,...params] = pipeline[0].piece.split("~");
    let html;
    await boot({params,colon:split.split(":").slice(1),system:{merry:tour},
      clock:{resync:async()=>true,networkTime:Date.now},send:msg=>messages.push(msg),
      dom:{html:(parts,...vars)=>{html=String.raw({raw:parts},...vars);}}});
    const initial = [...html.matchAll(/src="([^"]+)"/g)].map(m=>new URL(m[1].replaceAll("&amp;","&"), location));
    for (let i=1; i<=pipeline.length; i++) {
      tour.currentIndex=i%pipeline.length;
      if (i === pipeline.length) tour.pipeline = nextOrder;
      assert.ok(tour.cutSplit(tour.pipeline[tour.currentIndex].piece));
      const {sources,upcoming,id} = messages.at(-1).content;
      assert.equal(id,initial[0].searchParams.get("splitmix"));
      assert.equal(new URL(sources[2],location).href,initial[2].href);
      assert.equal(sources.length,3);
      assert.equal(upcoming.length,3);
    }
    assert.equal(tour.cutSplit("clock"),false);
    leave();
    assert.equal(tour.cutSplit,undefined);
  }
});

test("numeric merry slots preserve pane flags, TAPEs and clock parameters", async () => {
  const {merrySlot} = await import("../public/aesthetic.computer/lib/merry-order.mjs");
  const split = "split:quad:edge~clock~3d~|~!s-latch-4-60~|~*p6b6~|~!tto";
  assert.deepEqual(merrySlot(split), {piece:split});
  for (const token of ["8-"+split, split+":8"]) assert.deepEqual(merrySlot(token), {piece:split,duration:8});
  assert.deepEqual(merrySlot(".5-^paper-band"), {piece:"^paper-band",duration:.5});
});

test("the two tape strings meet at the displacement of the finger in every quadrant", async () => {
  const {paintTapeStrings, releasedTimeString} = await import("../public/aesthetic.computer/lib/pitch-string.mjs");
  for (const dx of [-.2, .2]) for (const dy of [-.15, .15]) {
    const ends = {};
    const ink = r => ({line:(x,y,toX,toY)=>{ends[r] = [toX,toY];}});
    paintTapeStrings(ink, 100, 100, .5, .5, dx, dy);
    assert.deepEqual(ends[101], [Math.round((.5+dx)*100), Math.round((.5+dy)*99)]);
    assert.deepEqual(ends[255], [Math.round((.5+dx)*99), Math.round((.5+dy)*100)]);
  }
  const release = {at:100};
  assert.equal(releasedTimeString(release,100,null),1);
  assert.equal(releasedTimeString(release,120,.95),.95);
  assert.equal(releasedTimeString(release,150,.35),.35);
  assert.equal(releasedTimeString(release,240,-.11),-.11);
  assert.equal(releasedTimeString(release,1200,0),0);
});

test("two pads play diagonal bends independently and switching seats releases the previous part", async t => {
  const {connectSplitGamepads} = await import("../public/aesthetic.computer/lib/split-gamepads.mjs");
  const frames=Array.from({length:3},()=>({parentElement:{dataset:{},removeAttribute(){}},contentWindow:{},moves:[]}));
  for (const f of frames) f.contentWindow.acSplitStick=(x,y)=>f.moves.push([x,y]);
  const pads=[0,1].map(index=>({index,axes:[index ? -.7 : .7,-.6],buttons:[]}));
  const host=new EventTarget(); let tick;
  Object.defineProperty(globalThis.navigator,"getGamepads",{configurable:true,value:()=>pads});
  t.after(()=>{delete globalThis.navigator.getGamepads;});
  Object.assign(globalThis,{window:host,document:host,requestAnimationFrame:fn=>{tick=fn;return 1;},cancelAnimationFrame:()=>{}});
  t.after(()=>{for (const k of ["window","document","requestAnimationFrame","cancelAnimationFrame"]) delete globalThis[k];});
  const stop=connectSplitGamepads({frames});
  tick();
  assert.ok(frames[0].moves.at(-1)[0]>0 && frames[0].moves.at(-1)[1]<0);
  assert.ok(frames[1].moves.at(-1)[0]<0 && frames[1].moves.at(-1)[1]<0);
  pads[1].buttons[5]={pressed:true};
  tick(); tick();
  assert.deepEqual(frames[1].moves.at(-1),[0,0]);
  assert.ok(frames[2].moves.at(-1)[0]<0);
  // The connected 8BitDo reports its D-pad as two hat axes in raw mode.
  pads[1].buttons=[]; pads[1].id="8BitDo Ultimate 2 Wireless"; pads[1].mapping="";
  pads[1].axes[6]=0; pads[1].axes[7]=0;
  tick();
  pads[1].axes[6]=-1; tick();
  assert.deepEqual(frames[2].moves.at(-1),[0,0]);
  assert.ok(frames[1].moves.at(-1)[0]<0);
  stop();
  assert.deepEqual(frames[0].moves.at(-1),[0,0]);
  assert.deepEqual(frames[2].moves.at(-1),[0,0]);
});

test("Flock stages nine eight-second tape voices in a 3 by 3 score", async t=>{
  const {readFile}=await import("node:fs/promises");
  const {bags}=JSON.parse(await readFile(new URL("../public/aesthetic.computer/bags.json",import.meta.url)));
  const {synthSpec}=await import("../public/aesthetic.computer/lib/synth-tape-format.mjs");
  const {sliceScore}=await import("../public/aesthetic.computer/lib/synth-slices.mjs");
  globalThis.location=new URL("https://aesthetic.computer/mo8*~%5Eflock");
  t.after(()=>{leave();delete globalThis.location;});
  for(const {code} of bags.flock.items){
    const [disk,...params]=code.split("~");
    const voices=params.filter(word=>word!=="|").map(word=>synthSpec(word.slice(3).split("-")));
    assert.equal(voices.length,9);
    assert.ok(voices.every(v=>v.duration===8));
    assert.equal(new Set(voices.map(v=>sliceScore[v.style].figure)).size,9);
    let html;
    await boot({params,colon:disk.split(":").slice(1),clock:{resync:async()=>true,networkTime:Date.now},send:()=>{},
      dom:{html:(parts,...vars)=>{html=String.raw({raw:parts},...vars);}}});
    assert.match(html,/repeat\(3,minmax\(0,1fr\)\) \/ repeat\(3/);
    assert.equal((html.match(/<iframe data-split-pane=/g)||[]).length,9);
    leave();
  }
});

test("Night Ferry cues three eight-second stems per harbor scene with a distinct bass part", async () => {
  const {readFile}=await import("node:fs/promises");
  const {bags}=JSON.parse(await readFile(new URL("../public/aesthetic.computer/bags.json",import.meta.url)));
  const {synthSpec}=await import("../public/aesthetic.computer/lib/synth-tape-format.mjs");
  const {sliceScore,renderSlice}=await import("../public/aesthetic.computer/lib/synth-slices.mjs");
  assert.deepEqual(bags.ferry.items.map(i=>i.name),["Cast Off","Channel","Squall","Home"]);
  const attacks=[];
  for(const [shot,{code}] of bags.ferry.items.entries()) {
    const specs=code.split("~").filter(word=>word.startsWith("!s-")).map(word=>synthSpec(word.slice(3).split("-")));
    assert.match(code,/^split:edge~vertical~/);
    assert.deepEqual(specs.map(s=>s.duration),[8,8,8]);
    const stems=specs.map(s=>sliceScore[s.style]);
    assert.deepEqual(stems.map(s=>s.figure),["tug","buoy","horn"]);
    assert.ok(stems.every(s=>s.scenery==="harbor" && s.shot===shot && s.notes.length===64));
    attacks.push(stems.reduce((n,s)=>n+s.notes.filter(v=>v>0).length,0));
    const rate=16000, tracks=stems.map(s=>{
      const pcm=new Int16Array(rate*8);
      renderSlice(s,pcm,rate);
      return pcm;
    });
    let low=0,upperLow=0,energy=0,upperEnergy=0,peak=0;
    const smoothing=1-Math.exp(-2*Math.PI*85/rate);
    for(let i=0;i<tracks[0].length;i++) {
      const upper=(tracks[1][i]+tracks[2][i])/(3*32768);
      const mix=upper+tracks[0][i]/(3*32768);
      peak=Math.max(peak,Math.abs(mix));
      low+=smoothing*(mix-low); upperLow+=smoothing*(upper-upperLow);
      energy+=low*low; upperEnergy+=upperLow*upperLow;
    }
    assert.ok(energy>4*upperEnergy && peak<.9);
  }
  assert.ok(attacks[0]<attacks[1] && attacks[1]<attacks[2] && attacks[2]>attacks[3]);
});

test("Night Line cuts on six-bar boundaries at 180 BPM with a playable break, bass and lead", async () => {
  const {readFile}=await import("node:fs/promises");
  const {bags}=JSON.parse(await readFile(new URL("../public/aesthetic.computer/bags.json",import.meta.url)));
  const {sliceScore,renderSlice,scoreStepTime}=await import("../public/aesthetic.computer/lib/synth-slices.mjs");
  const {synthSpec}=await import("../public/aesthetic.computer/lib/synth-tape-format.mjs");
  assert.deepEqual(bags.city.items.map(i=>i.name),["Platform","Flyover","Blackout","Daybreak"]);
  for(const [shot,{code}] of bags.city.items.entries()) {
    const styles=Array.from(code.matchAll(/!s-([a-z]+)-8-60/g),m=>m[1]);
    const parts=styles.map(s=>sliceScore[s]);
    assert.deepEqual(parts.map(p=>p.part),["kit","bass","top"]);
    for(const [i,part] of parts.entries()) {
      assert.equal(part.shot,shot);
      assert.equal(part.notes.length,96);
      assert.equal(scoreStepTime(part,96),8);
      assert.equal(synthSpec([styles[i]]).duration,8);
      assert.equal(synthSpec([styles[i],"bar"]).duration,4/3);
    }
    for(let bar=0;bar<6;bar++) {
      assert.ok(parts[0].notes[bar*16]&1,"kick on downbeat");
      assert.ok(parts[0].notes[bar*16+4]&2,"beat two snare");
      assert.ok(parts[0].notes[bar*16+12]&2,"beat four snare");
    }
    const sampleRate=16000;
    const tracks=parts.map(part=>{
      const samples=new Int16Array(8*sampleRate);
      renderSlice(part,samples,sampleRate);
      return samples;
    });
    let peak=0,energy=0;
    for(let i=0;i<tracks[0].length;i++) {
      const mix=(tracks[0][i]+tracks[1][i]+tracks[2][i])/(3*32768);
      peak=Math.max(peak,Math.abs(mix));
      energy+=mix*mix;
    }
    assert.ok(peak<.95 && energy/tracks[0].length>.008);
  }
});
