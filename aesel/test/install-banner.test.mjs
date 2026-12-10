import test from "node:test";
import assert from "node:assert/strict";
import {reloadFrame, renderFrame, headerAction, textWidth} from "../src/render.mjs";

test("update progress occupies one header row and only a ready reload can be clicked", () => {
  const state = {entries:[], update:{kind:"installing",progress:0.5,version:"1"}, profile:{name:"pro"}};
  assert.match(renderFrame(state, 40, 12, false).split("\n")[0], /Updating 50%/);
  assert.equal(headerAction(state,40,12,3,1),"");
  state.update.kind="release";
  assert.match(renderFrame(state,40,12,false).split("\n")[0], /Reload 1/);
  assert.equal(headerAction(state,40,12,3,1),"update");
});

test("reload shifts scanlines while preserving terminal dimensions and the saved buffer", () => {
  const lines=["aaaaaa","bbbbbb","cccccc","dddddd","eeeeee","ffffff"];
  const output=reloadFrame(lines,6,0,false).split("\n");
  assert.equal(output.length,lines.length);
  assert.ok(output.every(line=>textWidth(line)===6));
  assert.equal(output[2],lines[2]);
  assert.notEqual(output[0],lines[0]);
  assert.equal(lines[0],"aaaaaa");
});
