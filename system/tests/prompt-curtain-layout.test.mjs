import assert from "node:assert/strict";
import test from "node:test";
import { createPack, placeMarker } from "../public/aesthetic.computer/lib/hud-pack.mjs";
import { Autocomplete } from "../public/aesthetic.computer/lib/autocomplete.mjs";
import * as angel from "../public/aesthetic.computer/lib/december-baby.mjs";
import * as aesel from "../public/aesthetic.computer/lib/aesel-guide.mjs";

test("the angel follows current guide tags and keeps its moving letters and shadows clear", t => {
  let now = 0;
  t.mock.method(performance, "now", () => now);
  for (const [width, height] of [[108, 120], [248, 207], [192, 360], [640, 560]]) {
    const pack = createPack(width, height);
    const badge = { x: width - 42, y: 6, w: 36, h: 11 };
    pack.claim("badge", badge, "release notes");
    pack.claim("meter", { x: width - 54, y: 20, w: 50, h: 53 });
    pack.claim("fold", { x: width - 32, y: height - 32, w: 32, h: 32 });
    pack.claim("profile", { x: 4, y: height - 22, w: 62, h: 16 }, "your handle");
    let text = "", bubble;
    const pen = {
      box() { return pen; },
      write(ch, { x, y }) {
        assert.ok(x >= 0 && y >= 0 && x + 4 <= width && y + 7 <= height);
        for (const r of pack.taken) {
          assert.ok(x + 4 <= r.x || x >= r.x + r.w || y + 7 <= r.y || y >= r.y + r.h, r.id);
        }
        text += ch;
      },
    };
    let paper;
    const api = { screen: { width, height }, send() {},
      ink(...color) {
        paper = !bubble && color.join() === "22,25,46,247";
        return pen;
      },
      // The rounded body is painted in horizontal strips before the tail.
      box(x, y, w, h) {
        if (!paper) return;
        bubble ??= { x, y, w, h };
        bubble.x = Math.min(x, bubble.x);
        bubble.w = Math.max(w, bubble.w);
        bubble.h = y + h - bubble.y;
      },
      text: { box: () => ({ box: { width: 4 } }) } };
    function frame() {
      text = ""; bubble = null;
      angel.paint(api, pack.taken, badge);
      if (text) {
        assert.ok(bubble, "spoken text has a bubble");
        for (const r of pack.taken) {
          // Its reserved tail adds three pixels outside the body and the HUD gap adds five.
          assert.ok(bubble.x + bubble.w + 8 <= r.x || r.x + r.w + 8 <= bubble.x ||
            bubble.y + bubble.h + 8 <= r.y || r.y + r.h + 8 <= bubble.y, r.id);
        }
      }
    }
    angel.rest(api);
    frame();
    for (let step = 0; step < 25; step++) { now += 100; frame(); }
    assert.equal(text, "rreelleeaasseennootteess"); // Each glyph and its shadow.
    pack.taken.shift(); // The badge disappeared; the meter is only an obstacle.
    frame();
    now += 2400;
    frame();
    assert.equal(text, "yyoouurrhhaannddllee");
    assert.ok(placeMarker(width, height, { ...badge, y: height - 12 }, pack.taken));
  }
});

test("refocusing interrupts a hop at its painted position and docks at a moving caret", t => {
  let now = 0;
  t.mock.method(performance, "now", () => now);
  const glows = [], fills = [];
  const pen = { box() { return pen; } };
  const api = { screen: { width: 240, height: 200 }, box() {},
    ink(...color) { return { box(...box) { fills.push({ color, box }); return pen; } }; },
    send({ content }) { glows.push(content); } };
  const home = { x: 6, y: 6, w: 7, h: 11 };
  const target = { id: "fold", x: 200, y: 160, w: 24, h: 24, guide: "enter rax" };
  angel.rest(api);
  angel.paint(api, [target], home);
  now = 380;
  angel.paint(api, [target], home);
  const midHop = glows.at(-1).slice(0, 2);
  now += 5000; // A suspended window resumes with the last rendered pose.
  assert.ok(angel.recall(api, home));
  assert.deepEqual(glows.at(-1).slice(0, 2), midHop);
  assert.ok(fills.some(({ color, box }) => color.join() === "9,10,24" && box.join() === "6,6,7,11"));
  now += 160;
  const liveCaret = { ...home, x: 30, y: 22 };
  fills.length = 0;
  assert.ok(angel.recall(api, liveCaret, true));
  assert.ok(fills.every(({ color }) => color.join() !== "9,10,24"));
  const dock = [(liveCaret.x + home.w / 2) / 240, (liveCaret.y + home.h / 2) / 200];
  for (let axis = 0; axis < 2; axis++) {
    assert.ok(Math.abs(glows.at(-1)[axis] - (dock[axis] + midHop[axis]) / 2) < 0.01);
  }
  now += 158;
  angel.recall(api, liveCaret);
  assert.deepEqual(glows.at(-1).slice(0, 2), dock);
  now += 2;
  assert.equal(angel.recall(api, liveCaret), false);
  assert.equal(angel.isAway(), false);
  assert.equal(glows.at(-1), null);
  angel.paint(api, [target], home);
  assert.ok(angel.isAway());
  angel.rest(api);
});

test("Aesel comes up a hole in the caret, stands clear of what it names, and goes back down", t => {
  let now = 0;
  t.mock.method(performance, "now", () => now);
  const width = 320, height = 200, home = { x: 6, y: 18, w: 7, h: 9 };
  const pack = createPack(width, height);
  pack.claim("prompt", home, "type here", "laklok");
  pack.claim("login", { x: 120, y: 90, w: 40, h: 14 }, "log in to your handle");
  let text = "", colored = "", ink, sprite = null, holes = 0;
  const pen = {
    box() { return pen; },
    write(ch, { x, y }) {
      for (const r of pack.taken) assert.ok(x + 4 <= r.x || x >= r.x + r.w || y + 7 <= r.y || y >= r.y + r.h, r.id);
      text += ch;
      if (ink === "140,230,110") colored += ch;
      return pen;
    },
  };
  const api = { screen: { width, height }, box() {}, send() {}, text: { box: () => ({ box: { width: 4 } }) },
    ink(...color) { ink = color.join(); if (ink === "4,4,12") holes++; return pen; },
    paste(b, x, y) { sprite = { x, y, w: b.width, h: b.height, image: b }; } };
  const frame = () => { sprite = null; text = ""; colored = ""; aesel.socket(api, home); return aesel.paint(api, pack.taken, home); };
  aesel.rest(api);
  frame();
  now = 120; frame();
  assert.equal(sprite, null, "the hole opens before anyone comes up it");
  assert.ok(holes > 0);
  now = 300; frame();
  assert.ok(sprite && aesel.isAway(), "Aesel is in the hole");
  let landedAt = null;
  for (let step = 0; step < 60 && !landedAt; step++) { now += 50; if (frame() === "prompt") landedAt = now; }
  assert.ok(landedAt, "it reaches its first stop");
  for (let step = 0; step < 30; step++) { now += 50; frame(); }
  assert.equal(text, [..."Entercommanduphere!Suchas."].map(ch => ch + ch).join(""));
  assert.equal(colored, "", "the examples start after Aesel leaves the corner");
  const heldFrames = new Set(), positions = new Set();
  for (let step = 0; step < 22; step++) {
    now += 50; frame();
    heldFrames.add(sprite.image);
    positions.add(sprite.x + "," + sprite.y);
  }
  assert.ok(heldFrames.size >= 2, "a standing mood keeps animating");
  assert.equal(positions.size, 1, "the idle variation stays planted");
  assert.equal(text, [..."Entercommanduphere!Suchas..."].map(ch => ch + ch).join(""));
  now += 4000; frame(); now += 1200; frame(); // on to the next stop
  assert.ok(sprite);
  assert.ok(aesel.recall(api, home));
  for (let step = 0; step < 20; step++) { now += 50; if (!aesel.recall(api, home)) break; }
  assert.equal(aesel.recall(api, home), false);
  assert.equal(aesel.isAway(), false);
});

test("Aesel teaches Enter once at the caret, then runs the whole tour unaided", t => {
  let now = 0, ink, text, command, handle = "@pixel.fox";
  t.mock.method(performance, "now", () => now);
  const home = { x: 6, y: 18, w: 7, h: 9 };
  const pack = createPack(192, 320);
  pack.claim("mimes", { x: 80, y: 290, w: 32, h: 20 }, "browse", "mime");
  pack.claim("prompt", home, "type here", "laklok");
  pack.claim("rax", { x: 160, y: 288, w: 32, h: 32 }, "downstairs", "rax");
  pack.claim("profile", { x: 6, y: 298, w: 64, h: 16 }, "your handle", "me");
  const pen = { box() { return pen; }, write(ch, { x, y }) {
    assert.ok(x >= 0 && x + 4 <= 192 && y >= 0 && y + 7 <= 320);
    if (ink !== "9,13,23") text += ch;
    if (ink === "140,230,110") command += ch;
  } };
  const api = { screen: { width: 192, height: 320 }, box() {}, paste() {},
    text: { box: () => ({ box: { width: 4 } }) }, handle: () => handle,
    ink(...rgb) { ink = rgb.join(); return pen; } };
  function frame() {
    text = command = "";
    return aesel.paint(api, pack.taken, home);
  }
  aesel.rest();
  t.after(() => aesel.rest());
  const stops = [];
  let last;
  for (now = 0; now <= 20000; now += 100) {
    const stop = frame();
    if (!stop || stop === last) continue;
    last = stop;
    now += 2600; // Let the letters and the opening dots land.
    assert.equal(frame(), stop);
    stops.push([stop, command, text]);
    if (stop === "profile") {
      handle = null;
      frame();
      assert.equal(text, "meforyourprofile.");
    }
  }
  assert.deepEqual(stops, [
    ["prompt", "", "Entercommanduphere!Suchas..."],
    ["rax", "", "raxforRandomAccessXYZ"],
    ["profile", "me", "meforyourprofile.Also@aesthetic.computer/@pixel.fox!"],
    ["mimes", "mime", "mimetobrowsemedia."],
    ["prompt", "laklok", "lakloktochat."],
  ]);
});

test("Aesel trots through several complete strides on a long crossing", t => {
  let now = 0;
  t.mock.method(performance, "now", () => now);
  const home = { x: 6, y: 10, w: 6, h: 9 };
  const targets = [{ id: "rax", piece: "rax", x: 444, y: 210, w: 32, h: 32 }];
  const frames = [], positions = [];
  const pen = { box() { return pen; } };
  const api = { screen: { width: 480, height: 248 }, ink: () => pen,
    paste(sprite, x) { frames.push(sprite); positions.push(x); } };
  aesel.rest();
  t.after(() => aesel.rest());
  aesel.paint(api, targets, home);
  for (now = 600; now < 1500; now += 75) {
    assert.equal(aesel.paint(api, targets, home), null);
  }
  assert.equal(new Set(frames.slice(0, 4)).size, 4);
  for (let i = 4; i < 12; i++) {
    assert.equal(frames[i], frames[i - 4]);
    assert.ok(positions[i] > positions[i - 1]);
  }
});

test("Aesel matches rax to its initials and colors each axis across wrapped lines", t => {
  let now = 0, ink;
  t.mock.method(performance, "now", () => now);
  const rows = new Set(), accents = [], letters = [];
  const pen = { box() { return pen; }, write(ch, { y }) {
    if (ink === "9,13,23") return;
    rows.add(y);
    letters.push(ch);
    if (ink !== "248,248,235") accents.push([ch, ink]);
  } };
  const api = { screen: { width: 104, height: 160 }, box() {}, paste() {},
    ink(...rgb) { ink = rgb.join(); return pen; }, text: { box: () => ({ box: { width: 4 } }) } };
  const target = { id: "rax", piece: "rax", x: 80, y: 135, w: 16, h: 16 };
  const frame = () => aesel.paint(api, [target], { x: 6, y: 18, w: 7, h: 9 });
  aesel.rest();
  frame();
  now = 600; frame();
  now = 2600;
  assert.equal(frame(), "rax");
  assert.ok(rows.size > 1);
  assert.equal(letters.join(""), "raxforRandomAccessXYZ");
  const pink = "255,95,240", yellow = "255,230,0", red = "255,58,58";
  assert.deepEqual(accents, [["r", pink], ["a", yellow], ["x", red], ["R", pink],
    ["A", yellow], ["X", red], ["Y", "70,255,70"], ["Z", "91,140,255"]]);
  aesel.rest();
});

test("on a narrow prompt Aesel wraps the address at the slash", t => {
  let now = 0, shadow;
  t.mock.method(performance, "now", () => now);
  const home = { x: 6, y: 10, w: 6, h: 9 };
  const targets = [{ id: "profile", piece: "me", x: 6, y: 180, w: 80, h: 14 }];
  const lines = new Map();
  const pen = { box() { return pen; }, write(ch, { y }) {
    if (!shadow) lines.set(y, (lines.get(y) || "") + ch);
  } };
  const api = { screen: { width: 128, height: 200 }, box() {}, paste() {},
    handle: () => "@abcdefghijklmnop", text: { box: () => ({ box: { width: 4 } }) },
    ink(...rgb) { shadow = rgb.join() === "9,13,23"; return pen; } };
  aesel.rest();
  t.after(() => aesel.rest());
  aesel.paint(api, targets, home);
  now = 600; aesel.paint(api, targets, home);
  now = 3200; aesel.paint(api, targets, home);
  assert.deepEqual([...lines.values()], ["meforyourprofile.", "aesthetic.computer/", "@abcdefghijklmnop!"]);
});

test("the docked fairy marks only the selected autocomplete result and follows navigation", () => {
  const ac = new Autocomplete();
  ac.visible = true;
  ac.items = [{ text: "rax" }, { text: "rain" }];
  const marks = [];
  const pen = { box() { return pen; }, write() { return pen; } };
  const api = { screen: { width: 240, height: 200 }, ink: () => pen };
  const placement = { inline: true, x: 6, y: 20, paintSelectedIcon(ink, x, y) {
    marks.push([x, y]);
    angel.paintSelection(ink, x, y);
  } };
  ac.paint(api, placement);
  ac.act({ is: name => name === "keyboard:down:arrowdown" });
  ac.paint(api, placement);
  assert.deepEqual(marks, [[6, 22], [6, 34]]);
  assert.equal(ac.selected.text, "rain");
  ac.hide();
  ac.paint(api, placement);
  assert.equal(marks.length, 2);
});
