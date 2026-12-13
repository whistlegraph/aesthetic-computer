import test from "node:test";
import assert from "node:assert/strict";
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
  } finally {
    leave();
    globalThis.BroadcastChannel = previousChannel;
    if (previousLocation) globalThis.location = previousLocation;
    else delete globalThis.location;
  }
});
