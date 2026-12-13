import test from "node:test";
import assert from "node:assert/strict";
import {padCursor} from "../public/aesthetic.computer/lib/pad-cursor.mjs";

test("a deck claims the physical sticks before any virtual mouse or wheel events", t => {
  const win = new EventTarget(), doc = new EventTarget();
  const classes = new Set(), events = [], bends = [];
  const surface = {dispatchEvent(e) { events.push(e.type); }};
  const canvas = {
    width: 100, height: 100,
    getBoundingClientRect: () => ({x:0, y:0, width:100, height:100, right:100, bottom:100}),
  };
  Object.assign(doc, {
    documentElement: {classList: {add: k => classes.add(k), remove: k => classes.delete(k)}},
    head: {append() {}}, body: {append() {}}, hidden: false, hasFocus: () => true,
    createElement: () => ({style:{}, getContext: () => ({clearRect() {}, fillRect() {}})}),
    elementFromPoint: () => surface,
  });
  // The AC machine reports the Linux Ultimate 2 raw layout, including a
  // separate hat and unordered trigger axes.
  const pad = {id:"8BitDo Ultimate 2 Wireless (Vendor: 2dc8 Product: 6012)", index:0,
    connected:true, mapping:"", buttons:Array.from({length:24},()=>({pressed:false,value:0})),
    axes:[.8,-.7,1,1,-1,-1,0,0]};
  let tick, mode = "solo", pads = [pad];
  Object.defineProperty(globalThis.navigator, "getGamepads", {configurable:true,value:() => pads});
  t.after(() => delete globalThis.navigator.getGamepads);
  const globals = {window:win, document:doc, PointerEvent:Event, WheelEvent:Event,
    innerWidth:100, innerHeight:100, requestAnimationFrame:fn => {tick=fn; return 1;}};
  for (const [key,value] of Object.entries(globals)) {
    const prior = Object.getOwnPropertyDescriptor(globalThis,key);
    Object.defineProperty(globalThis,key,{configurable:true,writable:true,value});
    t.after(() => prior ? Object.defineProperty(globalThis,key,prior) : delete globalThis[key]);
  }
  padCursor({canvas, piece:() => "video", performanceMode:() => mode, playStick:(x,y) => bends.push([x,y])});
  tick(100); tick(110);
  assert.equal(bends.length,1);
  assert.ok(bends[0][0] > 0 && bends[0][1] < 0);
  pad.axes[1] = 0;
  tick(120);
  assert.deepEqual(bends[1], [bends[0][0],0]);
  win.dispatchEvent(new Event("blur"));
  assert.deepEqual(bends.at(-1), [0,0]);
  tick(130);
  pads = [];
  tick(140);
  assert.deepEqual(bends.at(-1), [0,0]);

  // The split host routes its own seats. A local cursor handler cannot
  // compete with it, even when both sticks are pushed.
  mode = "split"; pads = [pad];
  win.dispatchEvent(new Event("gamepadconnected")); tick(150);
  assert.equal(bends.length,5);
  assert.deepEqual(events,[]);
  assert.equal(classes.has("pad-cursor"),false);

  // Leaving the performance restores the ordinary piece's two cursor sticks.
  mode = undefined;
  tick(166);
  assert.ok(events.includes("pointermove"));
  assert.ok(events.includes("wheel"));
});
