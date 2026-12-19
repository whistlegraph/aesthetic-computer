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
