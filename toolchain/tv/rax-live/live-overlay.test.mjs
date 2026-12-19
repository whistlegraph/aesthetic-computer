import assert from "node:assert/strict";
import test from "node:test";
import { readFileSync } from "node:fs";
import { runInNewContext } from "node:vm";
import { model, skinOf } from "../../../rax/paint.mjs";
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
