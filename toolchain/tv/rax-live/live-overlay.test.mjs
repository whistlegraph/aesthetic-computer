import assert from "node:assert/strict";
import test from "node:test";
import { readFileSync } from "node:fs";
import { runInNewContext } from "node:vm";
import { model, skinOf } from "../../../rax/paint.mjs";
import { liveChannels } from "../../../rax/live-channels.mjs";
import { bend } from "../../../rax/spine.mjs";
import { backPatch, installOverlay, patchView } from "./live-overlay.mjs";
import QRCode from "qrcode";

test("the broadcast initializes the QR texture without a screen overlay", () => {
  const qr = { modules: [1, 0, 0, 1], size: 2 };
  const camera = { qr };
  runInNewContext(`(${installOverlay})(qr)`, camera);
  assert.equal(camera.liveQR.modules, qr.modules);
  assert.equal(camera.liveQR.size, qr.size);
});

// A page with just enough of a document for the sign, and a clock to move.
function fakePage(extra = {}) {
  const drawn = [], ticks = [], clock = { now: 0 };
  const root = { children: [], append(el) { this.children.push(el); } };
  const pen = { clearRect() {}, fillRect(...box) { drawn.push([this.fillStyle, ...box]); } };
  const page = {
    innerWidth: 720, innerHeight: 1280, addEventListener() {},
    performance: { now: () => clock.now }, setInterval: (fn) => ticks.push(fn),
    document: { readyState: "complete", documentElement: root,
      createElement: () => ({ style: {}, getContext: () => pen }) },
    ...extra,
  };
  return { page, root, drawn, clock, tick: () => ticks.forEach(fn => fn()) };
}
// One dot on the baseline, three dots to the next letter; a one-dot mark and tiny mark.
const art = {
  glyphs: { "?": [1, 1, 0, 1, 3, [0x80]] },
  mark: { w: 1, h: 1, pixels: [{ x: 0, y: 0, color: "#102030" }] },
  tiny: { w: 1, h: 1, pixels: [{ x: 0, y: 0, color: "#a45bff" }] },
};

test("the sign is type across the frame: inked words, the framed code, the mark, once", async () => {
  const { page, root, drawn } = fakePage();
  const qr = { modules: [1, 0, 0, 1], size: 2, badge: true, art };
  runInNewContext(`(${installOverlay})(qr); (${installOverlay})(qr)`, { ...page, qr });
  await new Promise(setImmediate);
  assert.equal(root.children.length, 1);
  const [sign] = root.children;
  // The widest row is "scan to enter", 13 letters at four times the size, inside an edge of 4.
  assert.equal(sign.width, 4 + (13 * 3 - 1) * 4 + 4);
  // 16 + 6, 32 + 10, the frame's 30 + 10 (the code's 2 + 4 clear cells, three dots each, in a rim of 6), 16.
  assert.equal(sign.height, 4 + 22 + 42 + 40 + 16 + 4);
  const at = (...box) => drawn.filter(d => d.slice(1).join() === box.join()).map(d => d[0]);
  // Each letter of the first row is inked a dot to each side and shadowed, then given its face.
  for (const [dx, dy] of [[-1, 0], [1, 0], [0, 1], [0, -1], [1, 2]]) assert.deepEqual(at(33 + dx, 16 + dy, 2, 2), ["#210c22"]);
  assert.deepEqual(at(33, 16, 2, 2), ["#bde9ff"]);
  // "scan to enter" takes a lamp colour a letter.
  assert.deepEqual([0, 1, 2].map(i => at(4 + i * 12, 4 + 22 + 24, 4, 4).at(-1)), ["#ff4679", "#ffad37", "#ffeb61"]);
  // The frame, centred with the mark beside it, throws a hard shadow.
  assert.deepEqual(at(46, 71, 30, 30), ["#210c22"]);
  assert.deepEqual(at(43, 68, 30, 30), ["#e62268"]);
  // The code's two dark modules, in the title's dark shades, inside two clear cells.
  for (const [x, y] of [[55, 80], [58, 83]]) assert.match(at(x, y, 3, 3)[0], /^#(09051a|280d37|151329|2d0738)$/);
  assert.match(at(58, 80, 3, 3)[0], /^#(fffdf2|fffaa8|ffecfa|d6fffa)$/);
  assert.equal(at(52, 77, 3, 3)[0], "#fffdf5");
  // Three lamps to a side at this size, on the rim outside the code, every fourth one lit.
  const lamps = drawn.filter(d => d[3] === 3 && d[4] === 3 && (d[1] < 49 || d[1] >= 67 || d[2] < 74 || d[2] >= 92));
  assert.equal(lamps.length, 12);
  assert.equal(lamps.filter(d => d[0] === "#fffaca").length, 3);
  // The mark keeps its own colour where the glint is elsewhere; the tiny mark stands on the last row's foot.
  assert.deepEqual(at(81, 80, 5, 5), ["#102030"]);
  assert.deepEqual(at(55 + 40 + 6, 108 + 16 - 4, 4, 4), ["#a45bff"]);
  // Three screen pixels to a dot at 720 wide, centred, 13% down, and up at once where no tour runs.
  assert.equal(sign.style.width, sign.width * 3 + "px");
  assert.equal(sign.style.left, Math.floor((720 - sign.width * 3) / 2) + "px");
  assert.equal(sign.style.top, "166px");
  assert.equal(sign.style.display, "block");
});

test("the sign is up only while the camera tours an empty bowl, and its lamps step on", async () => {
  const toured = [];
  const { page, root, drawn, clock, tick } = fakePage({ liveTour: (...shot) => (toured.push(shot), "pose") });
  const context = { ...page, qr: { modules: [1], size: 1, badge: true, art } };
  runInNewContext(`(${installOverlay})(qr)`, context);
  await new Promise(setImmediate);
  const [sign] = root.children;
  assert.equal(sign.style.display, "none");
  const frame = (at) => { clock.now = at; assert.equal(context.liveTour(at, "half"), "pose"); tick(); };
  frame(1000); frame(2500);
  assert.equal(sign.style.display, "none");
  frame(2800); frame(3100); frame(3400); frame(3700);
  const lit = () => drawn.findLast(d => d[0] === "#fffaca").slice(1, 3).join();
  frame(4000);
  assert.equal(sign.style.display, "block");
  assert.deepEqual(toured.at(-1), [4000, "half"]);
  const before = lit();
  frame(4125);
  assert.notEqual(lit(), before);
  // The camera finds a player: no tour frames, and the sign is down within half a second.
  const painted = drawn.length;
  clock.now = 4600; tick();
  assert.equal(sign.style.display, "none");
  assert.equal(drawn.length, painted);
});

// Two sky-coloured dots side by side: a letter two dots wide, which only the test's "c" is.
const wideLetter = (drawn) => drawn.some(a => a[0] === "#bde9ff" && a[3] === 2 &&
  drawn.some(b => b[0] === "#bde9ff" && b[3] === 2 && b[2] === a[2] && b[1] === a[1] + 2));

test("with a call the sign comes up over a player every so often, and the camera sings", async () => {
  let sung = 0;
  const { page, root, drawn, clock, tick } = fakePage({ liveTour: () => "pose", liveCall: () => { sung++; } });
  // A letter is known by its own dot, so a row can be read back: "c" for "come and play".
  const glyphs = { ...art.glyphs, c: [2, 1, 0, 1, 3, [0xc0]] };
  const context = { ...page, qr: { modules: [1], size: 1, badge: true, art: { ...art, glyphs }, call: { every: 60000, show: 8000, first: 20000 } } };
  runInNewContext(`(${installOverlay})(qr)`, context);
  await new Promise(setImmediate);
  const [sign] = root.children;
  const at = (ms) => { clock.now = ms; tick(); };
  // A player is on camera the whole time: no tour frames.
  at(1000); at(19900);
  assert.equal(sign.style.display, "none");
  assert.equal(sung, 0);
  const before = drawn.length;
  at(20000);
  assert.equal(sign.style.display, "block");
  assert.equal(sung, 1);
  // The first row is "come and play": its "c" is two dots side by side in the sky colour.
  assert.ok(wideLetter(drawn.slice(before)));
  at(27900);
  assert.equal(sign.style.display, "block");
  at(28000);
  assert.equal(sign.style.display, "none");
  assert.equal(sung, 1);
  at(79000);
  assert.equal(sign.style.display, "none");
  at(80000);
  assert.equal(sign.style.display, "block");
  assert.equal(sung, 2);
});

test("a call follows the public channels without moving the scan code or extending its clock", async () => {
  let live;
  const { page, root, drawn, clock, tick } = fakePage({ liveTour: () => "pose", raxLiveSign: () => live?.row });
  const qr = { modules: [1], size: 1, badge: true, art, call: { every: 60000, first: 1000, show: 8000 } };
  runInNewContext(`(${installOverlay})(qr)`, { ...page, qr });
  await new Promise(setImmediate);
  const [sign] = root.children;
  const bounds = () => [sign.width,sign.style.left,sign.style.top];
  const initial = bounds(), height = sign.height;
  const frame = now => {
    drawn.length = 0;
    clock.now = now;
    tick();
    return drawn.find(([ink]) => ink === "#e62268");
  };
  const code = frame(1000);
  live = liveChannels(["youtube","tiktok","twitch"]);
  assert.deepEqual(frame(2000),code);
  assert.deepEqual(bounds(),initial);
  assert.ok(sign.height > height);
  assert.ok(drawn.some(([ink]) => ink === "#bd1747"));
  live = liveChannels(["twitch"]);
  assert.deepEqual(frame(3000),code);
  assert.ok(drawn.some(([ink]) => ink === "#d9beff"));
  assert.ok(!drawn.some(([ink]) => ink === "#ffb9c6"));
  live = null;
  assert.deepEqual(frame(4000),code);
  assert.equal(sign.height,height);
  assert.ok(!drawn.some(([ink]) => ink === "#bd1747"));
  assert.equal(sign.style.display,"block");
  frame(9000);
  assert.equal(sign.style.display,"none");
});

test("an empty bowl keeps its sign and its words, and is sung to on the same clock", async () => {
  let sung = 0;
  const { page, root, drawn, clock, tick } = fakePage({ liveTour: () => "pose", liveCall: () => { sung++; } });
  const glyphs = { ...art.glyphs, c: [2, 1, 0, 1, 3, [0xc0]] };
  const context = { ...page, qr: { modules: [1], size: 1, badge: true, art: { ...art, glyphs }, call: { every: 60000, show: 8000, first: 5000 } } };
  runInNewContext(`(${installOverlay})(qr)`, context);
  await new Promise(setImmediate);
  const [sign] = root.children;
  const frame = (ms) => { clock.now = ms; context.liveTour(); tick(); };
  for (let ms = 1000; ms <= 4900; ms += 300) frame(ms);
  assert.equal(sign.style.display, "block");
  assert.equal(sung, 0);
  const before = drawn.length;
  frame(5000);
  assert.equal(sung, 1);
  // "bowl is empty" has no "c": the row is not the call's.
  assert.ok(!wideLetter(drawn.slice(before)));
  for (let ms = 5300; ms <= 20000; ms += 300) frame(ms);
  assert.equal(sign.style.display, "block", "the sign stays after the call's own time");
  assert.equal(sung, 1);
  // A player is followed from here: the tour stops, and the next call comes over them.
  clock.now = 64900; tick();
  assert.equal(sign.style.display, "none");
  clock.now = 65000; tick();
  assert.equal(sung, 2);
  assert.equal(sign.style.display, "block");
  // A call that comes due while the bowl is still being judged empty waits for the answer.
  frame(124000); frame(124300); frame(125000); frame(125300);
  assert.equal(sung, 2);
  for (let ms = 125600; ms <= 127100; ms += 300) frame(ms);
  assert.equal(sung, 3);
});

test("without the game's font the framed code goes up alone", async () => {
  const { page, root } = fakePage();
  runInNewContext(`(${installOverlay})(qr)`, { ...page, qr: { modules: [1], size: 1, badge: true, from: "nowhere:" } });
  await new Promise(r => setTimeout(r, 30));
  // One module in two clear cells a side, three dots each, in a rim of 6, inside an edge of 4.
  assert.equal(root.children[0].width, 4 + 27 + 4);
  assert.equal(root.children[0].height, 4 + 27 + 4);
});

test("compact speech gets portrait sizing and unknown layouts stay native", () => {
  const hooks = "const MATERIAL = Object.fromEntries([]); fleshBreathe(flesh, rig, base, now, t);";
  const compact = `
    const u = hud.unit, x = Math.round(point.x * W / 2);
    const y = 4 * u;
    const columns = Math.max(3, Math.floor((W * .45 / u - 4) / 6));
    const rows = speechRows(speech.text, columns);
    if (rows.length > 2) { rows.length = 2; }
    const w = (Math.max(...rows.map(smallWidth)) + 4) * u;
    const h = (rows.length * 9 + 2) * u;`;
  const patched = patchView(hooks + compact);
  assert.match(patched, /const u = 2, rawX/);
  assert.match(patched, /speechRows\(speech.text, columns\)/);
  assert.doesNotMatch(patched, /rows.length = 2/);
  assert.match(patchView(hooks + "nativeSpeech();"), /nativeSpeech\(\);/);
});

test("the TV texture follows the host's torso in world space", () => {
  const source = readFileSync(
    new URL("../../../rax/view.mjs", import.meta.url),
    "utf8",
  );
  assert.match(
    patchView(source),
    /i === globalThis.station\?\.host\) livePatch/,
  );
  assert.throws(() => patchView(""), /torso/);
  const { data: modules, size } = QRCode.create("https://rax.ac", {
    errorCorrectionLevel: "M",
  }).modules;
  let paint;
  const patch = backPatch(
    { size, modules },
    {
      register: (name, p) => {
        paint = p;
      },
    },
    () => 37,
    model,
    (m) => m,
  );
  const width = (size + 8) * 8;
  const pixels = new Uint8ClampedArray(width * width * 4);
  paint(pixels, width, width);
  for (let y = -4; y < size + 4; y++)
    for (let x = -4; x < size + 4; x++) {
      const dark =
        x >= 0 && x < size && y >= 0 && y < size && modules[y * size + x];
      assert.equal(
        pixels[((y + 4) * 8 * width + (x + 4) * 8) * 4],
        dark ? 0 : 255,
      );
    }
  const flesh = { ox: 3, oy: 2, oz: 1, yaw: 1.1, cp: 1, sp: 0, sr: 0, cr: 1 };
  patch(flesh, bend, (mesh, ...pose) => {
    assert.deepEqual(pose, [3, 2, 1, 1.1, 0, 1, 0]);
    const skin = skinOf(mesh);
    for (let i = 0; i < mesh.length; i += 6) {
      assert.ok(mesh[i + 2] < -0.1);
      const tri = Math.floor(i / 18) * 7;
      assert.equal(skin[tri], 37);
      const u = skin[tri + 1 + ((i / 6) % 3) * 2];
      assert.ok(Math.abs(mesh[i] - (0.5 - u) * 0.46) < 1e-6);
    }
  });
});
