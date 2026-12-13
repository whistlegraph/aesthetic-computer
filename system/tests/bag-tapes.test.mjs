import test from "node:test";
import assert from "node:assert/strict";
import {readFile} from "node:fs/promises";
import {bagItemAddress, generatedTapeRecipe} from "../public/aesthetic.computer/lib/bag-address.mjs";
import {synthSpec} from "../public/aesthetic.computer/lib/synth-tape-format.mjs";
import * as video from "../public/aesthetic.computer/disks/video.mjs";
import * as split from "../public/aesthetic.computer/disks/split.mjs";

const catalog = JSON.parse(await readFile(new URL("../public/aesthetic.computer/bags.json", import.meta.url)));

test("every generated tape in a bag replays the original score from its HUD address", () => {
  for (const {items} of Object.values(catalog.bags)) {
    for (const item of items.filter(item => item.code.startsWith("video~scrub"))) {
      const address = bagItemAddress(item);
      assert.match(address, /^!s-/);
      assert.deepEqual(synthSpec(generatedTapeRecipe(address).split("~").slice(2)), synthSpec(item.code.split("~").slice(2)));
    }
  }
  assert.equal(bagItemAddress(catalog.bags.butterfly.items[0]), "!tto");
  assert.equal(generatedTapeRecipe("!tto"), undefined);
});

test("opening a bag tape sets its replayable corner label before playback", t => {
  globalThis.location = new URL("https://aesthetic.computer/");
  t.after(() => { delete globalThis.location; });
  t.mock.method(globalThis, "fetch", () => new Promise(() => {}));
  const messages = [], labels = [];
  const api = {rec:{}, gizmo:{EllipsisTicker:class {}}, send:m=>messages.push(m), hud:{label:s=>labels.push(s)}, wipe:()=>{}};
  for (const [params, address] of [[["scrub","quill","16","60"],"!s-quill-16-60"],[["!s-quill-16-60"],"!s-quill-16-60"],[["!tto"],"!tto"]]) {
    try {
      video.boot({...api, params});
      assert.equal(labels.at(-1), address);
      if (address.startsWith("!s-")) {
        const {duration, fps, style} = messages.findLast(m=>m.type==="tape:play-synth").content;
        assert.deepEqual({duration, fps, style}, {duration:16, fps:60, style:"quill"});
      }
    } finally { video.leave(api); }
  }
});

test("split ^bag opens each catalog tape once on the same clock in a quad", async t => {
  globalThis.location = new URL("https://aesthetic.computer/");
  t.after(() => { delete globalThis.location; });
  t.mock.method(globalThis, "fetch", async () => Response.json(catalog));
  for (const name of ["ground-glass", "butterfly"]) {
    let html;
    try {
      await split.boot({params:["^"+name], clock:{resync:async()=>true, networkTime:Date.now},
        send:()=>{}, dom:{html:(parts,...values)=>{html=String.raw({raw:parts},...values);}}});
      const urls = [...html.matchAll(/src="([^"]+)"/g)].map(m=>new URL(m[1].replaceAll("&amp;","&"),location));
      assert.deepEqual(urls.map(u=>u.pathname), catalog.bags[name].items.map(item=>"/"+bagItemAddress(item)));
      assert.match(html, /display:grid/);
      assert.ok(urls.every(u=>u.searchParams.get("deck")==="1" && u.searchParams.get("splitmix")));
      assert.equal(new Set(urls.map(u=>u.searchParams.get("splitmix"))).size, 1);
    } finally {split.leave();}
  }
});
