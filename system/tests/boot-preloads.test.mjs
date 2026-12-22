import assert from "node:assert/strict";
import { readFile } from "node:fs/promises";
import test from "node:test";
import vm from "node:vm";
import { bootPreloads, pieceImports } from "../backend/boot-preloads.mjs";
import { fontDrawingsSource } from "../scripts/build-font-drawings.mjs";
import { Typeface } from "../public/aesthetic.computer/lib/type.mjs";
import { font_1 } from "../public/aesthetic.computer/disks/common/fonts.mjs";

test("the shell preloads exact versioned import URLs and their static dependencies", async () => {
  const paths = await bootPreloads();
  assert.equal(new Set(paths).size, paths.length);
  for (const path of ["lib/sheet-pointer.mjs", "lib/rollout-overlay.mjs", "lib/release-badge.mjs"]) {
    assert.ok(paths.some(entry => entry.startsWith(path + "?v=")), path);
    assert.ok(!paths.includes(path), path);
  }
  assert.ok(paths.includes("lib/hud-pack.mjs"));
  for (const path of ["lib/disk.mjs", "module-loader.mjs", "disks/chat.mjs"]) {
    assert.ok(!paths.includes(path), path);
  }
});

test("only clock entries start the room graph in the worker, without a second evaluator", async () => {
  const paths = await pieceImports("laklok");
  assert.deepEqual(await pieceImports("laer-klokken"), paths);
  assert.equal(new Set(paths).size, paths.length);
  assert.ok(paths.length <= 64, "stay within the worker's import limit");
  for (const path of ["lib/chat.mjs", "disks/chat.mjs", "disks/common/emoji-atlas/data.mjs"]) {
    assert.ok(paths.includes(path), path);
  }
  for (const path of ["disks/laklok.mjs", "lib/kidlisp.mjs", "lib/chat-highlighting.mjs", "lib/disk.mjs"]) {
    assert.ok(!paths.includes(path), path);
  }
  for (const name of ["prompt", "chat", "lairk", "@person/laklok", "../laklok", "$code", null]) {
    assert.deepEqual(await pieceImports(name), []);
  }
});

test("the worker font contains the editable drawings and every Danish letter before a fetch", async () => {
  const file = new URL("../public/aesthetic.computer/disks/common/font-1-drawings.mjs", import.meta.url);
  assert.equal(await readFile(file, "utf8"), await fontDrawingsSource(),
    "rerun node system/scripts/build-font-drawings.mjs and rebuild the worker");
  const requests = [];
  const load = async file => { requests.push(file); };
  const a = new Typeface();
  const b = new Typeface();
  await Promise.all([a.load(load), b.load(load)]);
  assert.deepEqual(requests, []);
  for (const char of Object.keys(font_1).filter(key => [...key].length === 1)) {
    assert.ok(Object.hasOwn(a.glyphs, char), char);
    assert.notEqual(a.glyphs[char], b.glyphs[char], char);
  }
  for (const char of "æøåÆØÅ") {
    assert.ok(Object.hasOwn(a.glyphs, char), char);
    assert.deepEqual(a.glyphs[char].resolution, [6, 10]);
    assert.ok(a.glyphs[char].commands.length > 0);
  }
});

test("a first clock visit installs the module cache once after paint, with a timeout fallback", async () => {
  const boot = await readFile(new URL("../public/aesthetic.computer/boot.mjs", import.meta.url), "utf8");
  const registration = boot.slice(boot.indexOf("const acIsMenuBand ="), boot.indexOf("// Track boot timing"));
  function visit(slug, controlled = false) {
    const window = Object.assign(new EventTarget(), { acPIECE_SOURCE: { slug } });
    window.top = window;
    const requests = [];
    const serviceWorker = Object.assign(new EventTarget(), {
      controller: controlled ? {} : null,
      async register(path) { requests.push(path); return new EventTarget(); },
    });
    let fallback;
    vm.runInNewContext(registration, {
      window, navigator: { serviceWorker }, location: { search: "" }, document: { readyState: "loading" },
      URLSearchParams, setInterval() {},
      setTimeout(fn) { fallback = fn; return 1; },
      clearTimeout() { fallback = null; },
    });
    return { requests, paint: () => window.dispatchEvent(new Event("ac:booted")), timeout: () => fallback?.() };
  }
  for (const first of ["paint", "timeout"]) {
    const room = visit("laklok");
    assert.deepEqual(room.requests, []);
    room[first]();
    room.paint();
    room.timeout();
    assert.deepEqual(room.requests, ["/sw.js"]);
  }
  assert.deepEqual(visit("laer-klokken").requests, []);
  assert.deepEqual(visit("laklok", true).requests, ["/sw.js"]);
  assert.deepEqual(visit("prompt").requests, ["/sw.js"]);
});
