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
