import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import test from "node:test";
import vm from "node:vm";
import { createPack, placeMarker } from "../public/aesthetic.computer/lib/hud-pack.mjs";
import { glyphs as badgeGlyphs } from "../public/aesthetic.computer/lib/chunky-font.mjs";
import { badgeHeight, badgeWidth } from "../public/aesthetic.computer/lib/release-badge.mjs";
import * as aesel from "../public/aesthetic.computer/lib/aesel-guide.mjs";

const prompt = readFileSync(new URL("../public/aesthetic.computer/disks/prompt.mjs", import.meta.url), "utf8");
function cut(from, to) {
  const start = prompt.indexOf(from);
  assert.ok(start > 0, from);
  return prompt.slice(start, prompt.indexOf(to, start) + to.length);
}
const paintSource = cut("    if (MacOS && Website && mouseSeen && !macAppTaken", "      macAppBtn.btn.disabled = true;\n    }");
const mouseSource = cut('  if (e.device === "mouse" && !mouseSeen) {', "  }");
const pushSource = cut("  if (macAppBtn && !macAppBtn.btn.disabled) {", "    });\n  }");

// MatrixChunky8 metrics, as ui.TextButtonSmall has them.
class TextButtonSmall {
  constructor(txt) { this.txt = txt; this.btn = { box: { x: 0, y: 0, w: txt.length * 4 + 4, h: 11 }, disabled: false }; }
}

function paint({ width = 640, height = 400, claims = [], ...over } = {}) {
  const curtain = createPack(width, height);
  for (const [id, rect] of claims) curtain.claim(id, rect);
  const $ = {
    ui: { TextButtonSmall }, ink() { return this; },
    box(x, y, w, h) { (this.rects ??= []).push({ x, y, w, h }); return this; },
  };
  const context = vm.createContext({
    MacOS: true, Website: true, mouseSeen: true, macAppTaken: false, showLoginCurtain: true, flairEnabled: true,
    net: {}, screen: { width, height }, safeTop: 0, darkPaper: true, macAppBtn: undefined, commitBtn: null,
    placeMarker, curtain, badgeGlyphs, badgeWidth, $, ...over,
  });
  vm.runInContext(paintSource, context);
  return { $, curtain, btn: context.macAppBtn, claim: curtain.taken.find(r => r.id === "mac-app") };
}

test("only a Mac browser with a mouse, on the idle curtain, shows the apps link", () => {
  const shown = paint();
  assert.ok(shown.claim && shown.$.rects);
  assert.equal(shown.btn.txt, "get apps");
  assert.equal(shown.claim.piece, "apps");
  for (const off of [{ MacOS: false }, { Website: false }, { mouseSeen: false }, { macAppTaken: true },
    { showLoginCurtain: false }, { flairEnabled: false }, { net: { iframe: true } }]) {
    const hidden = paint(off);
    assert.equal(hidden.claim, undefined, JSON.stringify(off));
    assert.equal(hidden.$.rects, undefined, JSON.stringify(off));
    assert.equal(hidden.btn, undefined, JSON.stringify(off));
  }
  // One that was showing is switched off, not left as a live hit area.
  const live = paint().btn;
  assert.equal(paint({ macAppBtn: live, macAppTaken: true }).btn.btn.disabled, true);
});

test("apps sits immediately left of the release ticker and yields when crowded", () => {
  for (const [width, height] of [[150, 125], [200, 160], [320, 200], [640, 400], [1440, 900]]) {
    const badge = { x: width - 46, y: 6, w: 40, h: badgeHeight };
    const claims = [["commit", badge], ["rax", { x: width - 32, y: height - 32, w: 32, h: 32 }],
      ["login", { x: width / 2 - 20, y: height / 2 - 8, w: 40, h: 16 }]];
    const commitBtn = { btn: { box: badge } };
    const { claim, curtain, $ } = paint({ width, height, claims, commitBtn });
    assert.deepEqual([claim.x + claim.w, claim.y], [badge.x - 3, badge.y], `${width}x${height}`);
    assert.deepEqual(curtain.overlaps(), []);
    assert.equal(claim.h, badge.h);
    assert.ok($.rects.some(r => r.x >= claim.x + claim.w - 6), "letters extend to the end of the label");
    for (const r of $.rects) {
      assert.ok(r.x >= claim.x && r.y >= claim.y && r.x+r.w <= claim.x+claim.w && r.y+r.h <= claim.y+claim.h);
    }
    const blocked = paint({ width, height, commitBtn, claims: [...claims, ["other", claim]] });
    assert.equal(blocked.claim, undefined);
    assert.equal(blocked.btn.btn.disabled, true);
    // A frame chart under the badge: the link moves clear of it and stays on the screen.
    const crowded = paint({ width, height, commitBtn, claims: [...claims, ["performance", { x: width - 54, y: 20, w: 50, h: 53 }]] });
    assert.deepEqual(crowded.curtain.overlaps(), [], `${width}x${height} crowded`);
    const c = crowded.claim;
    assert.ok(c.x >= 0 && c.y >= 0 && c.x + c.w <= width && c.y + c.h <= height);
  }
  // With no badge up, the link takes the badge's corner.
  const alone = paint().claim;
  assert.deepEqual([alone.x + alone.w, alone.y], [640 - 6, 6]);
  const cramped = paint({ width: 30, height: 20 });
  assert.equal(cramped.claim, undefined);
  assert.equal(cramped.btn.btn.disabled, true);
});

test("the apple clears the badge outline and the label, even while pressed", () => {
  const btn = new TextButtonSmall("get apps");
  for (const state of [{}, { over: true }, { down: true }]) {
    Object.assign(btn.btn, state);
    const { $, claim } = paint({ macAppBtn: btn });
    const apple = $.rects.filter(r => r.w === 1 && r.h === 1 && r.x < claim.x + 11);
    const xs = apple.map(r => r.x - claim.x);
    const ys = apple.map(r => r.y - claim.y);
    assert.deepEqual([Math.min(...xs), Math.max(...xs)], [3, 8]);
    assert.deepEqual([Math.min(...ys), Math.max(...ys)], [2, claim.h - 3]);
  }
});

test("a mouse proves a desktop; a finger, a pencil or a wheel does not", () => {
  const seen = (device) => {
    let repaints = 0;
    const context = vm.createContext({ e: { device }, mouseSeen: false, needsPaint: () => repaints++ });
    vm.runInContext(mouseSource, context);
    return [context.mouseSeen, repaints];
  };
  assert.deepEqual(seen("mouse"), [true, 1]);
  for (const device of ["touch", "pen", "robot", "n/a", undefined]) assert.deepEqual(seen(device), [false, 0], String(device));
});

test("taking the link opens the download page and puts the link away for good", () => {
  const jumps = [], persisted = [], store = { persist: key => persisted.push(key) };
  const context = vm.createContext({
    e: {}, store, macAppTaken: false, jump: to => jumps.push(to),
    downSound() {}, pushSound() {}, cancelSound() {},
    macAppBtn: { btn: { disabled: false, act: (e, { push }) => push() } },
  });
  vm.runInContext(pushSource, context);
  assert.deepEqual(jumps, ["apps"]);
  assert.deepEqual(persisted, ["prompt:mac-app"]);
  assert.equal(store["prompt:mac-app"], true);
  assert.equal(context.macAppTaken, true);
  assert.match(prompt, /store\.retrieve\?\.\("prompt:mac-app"\)\.then\(\(taken\) => \{ macAppTaken = !!taken; \}\)/);
});

test("Aesel names the apps piece at the link", t => {
  let now = 0;
  t.mock.method(performance, "now", () => now);
  const width = 320, height = 200, home = { x: 6, y: 18, w: 7, h: 9 };
  const pack = createPack(width, height);
  pack.claim("mac-app", { x: width - 93, y: 6, w: 44, h: 11 }, "want me in your dock?", "apps");
  let text = "", colored = "", ink;
  const pen = { box() { return pen; }, write(ch) { text += ch; if (ink === "140,230,110") colored += ch; return pen; } };
  const api = { screen: { width, height }, box() {}, send() {}, paste() {}, text: { box: () => ({ box: { width: 4 } }) },
    ink(...color) { ink = color.join(); return pen; } };
  const frame = () => { text = ""; colored = ""; aesel.socket(api, home); return aesel.paint(api, pack.taken, home); };
  aesel.rest(api);
  let landed = false;
  for (let step = 0; step < 80 && !landed; step++) { now += 50; landed = frame() === "mac-app"; }
  assert.ok(landed, "it reaches the link");
  for (let step = 0; step < 40; step++) { now += 50; frame(); }
  assert.equal(text, [..."appstofindadownload."].map(ch => ch + ch).join(""));
  assert.equal(colored, "apps");
  aesel.rest(api);
});

test("the ticker opens changes and old commits links still run the same feed", async () => {
  const feed = await import("../public/aesthetic.computer/disks/changes.mjs");
  const old = await import("../public/aesthetic.computer/disks/commits.mjs");
  assert.equal(feed.meta().title, "Changes");
  for (const name of ["boot", "paint", "act", "sim", "leave"]) assert.equal(old[name], feed[name]);
  assert.match(prompt, /jump\("changes"\)/);
  assert.match(prompt, /code: "changes"/);
});
