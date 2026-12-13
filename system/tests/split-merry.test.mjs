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
