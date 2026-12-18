// Use a local AC static server and a fresh browser. No account or upload.
// AC_TEST_URL=http://127.0.0.1:8888 node tests/browser/painting-line.test.mjs
import assert from "node:assert/strict";
import { PNG } from "pngjs";
import { ACSession, CONFIG } from "./ac-harness.mjs";

const origin = new URL(CONFIG.baseURL);
assert.ok(["localhost", "127.0.0.1", "[::1]"].includes(origin.hostname),
  "Run against a local AC test server");
const ac = await ACSession.open();
const { page } = ac;
const failures = [];
const input = "#software-keyboard-input";
const meter = "canvas[data-type=reel-meter]";
const flags = "?noauth=1&nogap=true&workerbundle=" + (process.env.AC_TEST_BUNDLE === "1" ? "1" : "0");

async function snapshot() {
  return page.evaluate(async () => {
    const { get } = await import("/aesthetic.computer/lib/store.mjs");
    const [painting, record, transform] = await Promise.all(
      ["painting", "painting:record", "painting:transform"].map(key => get(key)));
    if (!painting) return null;
    const { width, height, pixels } = painting;
    let hash = 0;
    for (const byte of pixels) hash = (Math.imul(31, hash) + byte) | 0;
    const sample = (x, y) => Array.from(pixels.slice((x + y * width) * 4, (x + y * width + 1) * 4));
    return { hash, width, height, paper: sample(2, 2), red: sample(60, 40),
      cross: sample(80, 40), tap: sample(45, 85), label: record?.at(-1)?.label,
      steps: record?.length, translation: transform?.translation, zoom: transform?.zoom };
  });
}

async function saved(steps, label) {
  let state;
  for (let i = 0; i < 70; i++) {
    state = await snapshot();
    if (state?.steps === steps && (!label || state.label === label)) {
      await ac.wait(80);
      return snapshot();
    }
    await ac.wait(100);
  }
  assert.fail(JSON.stringify({ expected: { steps, label }, path: page.url(), state, failures }));
}

async function enter(text) {
  await page.focus(input);
  await page.keyboard.type(text, { delay: 32 });
  await page.waitForFunction((selector, value) => document.querySelector(selector)?.value === value,
    { timeout: 4000 }, input, text);
  await page.keyboard.press("Enter");
  await ac.wait(400);
}

async function checkMeter() {
  await page.waitForSelector(meter, { visible: true, timeout: 5000 });
  assert.ok(await page.$eval(meter, c => {
    const r = c.getBoundingClientRect();
    return r.right <= innerWidth + 1 && r.right > innerWidth * 0.8 && r.top >= 0 && r.top < innerHeight / 4 &&
      getComputedStyle(c).pointerEvents === "none" && c.width > 0;
  }), "the meter is in the upper right and cannot intercept strokes");
}

try {
  page.on("pageerror", e => failures.push(e.message));
  await page.setViewport({ width: 960, height: 616 });
  const network = await page.createCDPSession();
  await network.send("Network.enable");
  await network.send("Network.setBlockedURLs", { urls: ["https://*", "wss://*"] });
  const backend = process.env.AC_TEST_BACKEND;
  await page.evaluateOnNewDocument(backend => {
    localStorage.setItem("ac:fps-hud", "1");
    if (backend) window.acGpuFrameBackend = backend;
  }, backend);
  await ac.boot("line:5~hotpink~128" + flags);
  await page.waitForFunction(s => document.querySelector(s)?.value === "new", { timeout: 8000 }, input);
  await checkMeter();
  await page.focus(input);
  await page.keyboard.press("End");
  await page.keyboard.type(" 160 128", { delay: 45 });
  assert.equal(await page.$eval(input, el => el.value), "new 160 128");
  await page.keyboard.press("Enter");
  await page.waitForFunction(() => location.pathname.startsWith("/line"), { timeout: 8000 });
  await ac.wait(700);
  const blank = await saved(1);
  assert.deepEqual([blank.width, blank.height], [160, 128]);
  const { x, y } = blank.translation;
  const grid = await page.evaluate(() => window.acFrameGrid);
  const pos = (u, v) => [
    Math.floor(grid.left + grid.pixel * (u + x + 0.5)),
    Math.floor(grid.top + grid.pixel * (v + y + 0.5)),
  ];
  assert.equal(await page.$('canvas[title="rax is loading"]'), null,
    "an offstage Rax loader cannot intercept the brush");
  const samplePreview = async () => {
    await ac.wait(140);
    const [x, y] = pos(60, 40);
    const png = await page.screenshot({ clip: { x, y, width: 1, height: 1 } });
    return Array.from(PNG.sync.read(png).data.slice(0, 4));
  };
  const drag = async (a, b, check) => {
    await page.mouse.move(...pos(...a));
    await page.mouse.down();
    await page.mouse.move(...pos(...b), { steps: 14 });
    const result = await check?.();
    await page.mouse.up();
    return result;
  };
  const preview = await drag([15, 40], [145, 40], samplePreview);
  const first = await saved(2);
  assert.deepEqual(preview, first.red, "the translucent preview matches the baked color exactly");
  assert.notDeepEqual(first.red, blank.paper);
  assert.deepEqual(first.red, first.cross);
  await drag([80, 16], [80, 109]);
  const second = await saved(3);
  assert.notDeepEqual(second.cross, first.cross, "alpha builds up between strokes");
  assert.deepEqual(second.red, first.red, "unrelated pixels do not change at lift");
  await checkMeter();
  await page.keyboard.press("BracketLeft");
  await page.waitForFunction(() => location.pathname.endsWith("~102"));
  await page.keyboard.press("BracketRight");
  await page.waitForFunction(() => location.pathname.endsWith("~128"));
  await page.mouse.wheel({ deltaY: -120 });
  await page.waitForFunction(() => location.pathname.startsWith("/line:6"));
  await page.mouse.click(...pos(45, 85), { button: "middle" });
  await page.waitForFunction(() => location.pathname === "/line:6~red");
  assert.equal((await snapshot()).steps, 3, "a palette click does not paint");
  await page.mouse.click(...pos(45, 85));
  const stamp = await saved(4, "line:6~red");
  assert.deepEqual(stamp.tap, [255, 0, 0, 255]);
  await page.keyboard.press("Escape");
  await ac.wait(900);
  await checkMeter();
  await enter("no");
  assert.equal((await saved(5, "no")).hash, second.hash);
  await enter("yes");
  assert.equal((await saved(6, "yes")).hash, stamp.hash);
  await enter("right");
  const turned = await saved(7, "right");
  assert.deepEqual([turned.width, turned.height], [128, 160]);
  await enter("left");
  assert.equal((await saved(8, "left")).hash, stamp.hash);
  await ac.boot("line~blue" + flags);
  assert.equal((await saved(8)).hash, stamp.hash);
  await checkMeter();
  await page.mouse.move(...pos(60, 60));
  await page.keyboard.down("Shift");
  await drag([60, 60], [92, 76]);
  await page.keyboard.up("Shift");
  await ac.wait(250);
  const panned = await snapshot();
  assert.equal(panned.steps, 8, "Shift-drag pans without leaving ink");
  assert.deepEqual(panned.translation, { x: x + 32, y: y + 16 });
  await page.keyboard.press("ArrowUp");
  await ac.wait(200);
  const zoomed = await snapshot();
  assert.equal(zoomed.zoom, 2);
  assert.deepEqual(zoomed.translation, { x: x - 28, y: y - 44 });
  await page.keyboard.press("ArrowDown");
  await ac.wait(200);
  assert.deepEqual((await snapshot()).translation, panned.translation);
  await page.keyboard.down("Shift");
  await page.keyboard.press("Alt");
  await page.keyboard.up("Shift");
  await ac.wait(250);
  assert.deepEqual((await snapshot()).translation, blank.translation);

  // A pen may only emit down and up before the next display frame.
  await page.evaluate(([start, end]) => {
    const target = document.getElementById("aesthetic-computer");
    for (const [type, [clientX, clientY]] of [["pointerdown", start], ["pointerup", end]]) {
      target.dispatchEvent(new PointerEvent(type, {
        pointerType: "pen", pointerId: 19, isPrimary: true, button: 0,
        buttons: type === "pointerup" ? 0 : 1, clientX, clientY, bubbles: true, cancelable: true,
      }));
    }
  }, [pos(25, 85), pos(60, 85)]);
  const quick = await saved(9);
  assert.deepEqual(quick.tap, [0, 0, 255, 255], "a quick release still paints the full segment");
  await ac.boot("box~blue" + flags);
  await drag([40, 25], [70, 57], async () => {
    if (backend !== "webgl2") return;
    await ac.wait(120);
    const gpu = "canvas[data-type=gpu-frame]";
    await page.waitForSelector(gpu, { visible: true, timeout: 4000 });
    await page.$eval(gpu, canvas => {
      canvas.getContext("webgl2").getExtension("WEBGL_lose_context").loseContext();
    });
    await page.waitForSelector(gpu, { hidden: true, timeout: 4000 });
    assert.deepEqual(await samplePreview(), [0, 0, 255, 255],
      "losing the GPU mid-stroke keeps the CPU preview visible");
  });
  const box = await saved(10);
  assert.deepEqual(box.red, [0, 0, 255, 255]);
  await checkMeter();
  await page.keyboard.press("Backquote");
  await page.waitForSelector(meter, { hidden: true, timeout: 4000 });
  await page.keyboard.press("Backquote");
  await checkMeter();

  await page.keyboard.press("Escape");
  await ac.wait(900);
  await enter("no");
  assert.equal((await saved(11, "no")).hash, quick.hash);
  await ac.boot("prompt" + flags);
  await saved(11);
  await enter("yes");
  assert.equal((await saved(12, "yes")).hash, box.hash, "redo survives a reload after undo");
  await enter("no");
  assert.equal((await saved(13, "no")).hash, quick.hash);
  const keys = await page.evaluate(async () =>
    (await import("/aesthetic.computer/lib/store.mjs")).keys());
  assert.ok(keys.includes("painting:record") && keys.every(k => typeof k === "string"));
  await enter("new 144 105");
  const fresh = await saved(1, "new~144~105");
  assert.deepEqual([fresh.width, fresh.height], [144, 105]);
  await enter("line:9 255,164,0,175");
  await page.waitForFunction(() => location.pathname.startsWith("/line:"), { timeout: 8000 });
  await ac.wait(650);
  const tap = [
    Math.floor(grid.left + grid.pixel * (fresh.translation.x + 45.5)),
    Math.floor(grid.top + grid.pixel * (fresh.translation.y + 85.5))];
  await page.mouse.click(...tap);
  const comma = await saved(2, "line:9~255~164~0~175");
  const expected = [255, 164, 0].map((value, i) => (176 * value + 80 * fresh.paper[i]) >> 8);
  assert.deepEqual(comma.tap, [...expected, 255], "comma-separated RGBA reached Line");
  await ac.boot("line:5~erase" + flags);
  await saved(2);
  await page.mouse.click(...tap);
  assert.deepEqual((await saved(3, "line:5~erase")).tap, [0, 0, 0, 0]);
  await page.keyboard.press("Escape");
  await ac.wait(900);
  await enter("no");
  assert.equal((await saved(4, "no")).hash, comma.hash, "undo restores the original RGBA after erasing");
  await enter("yes");
  assert.deepEqual((await saved(5, "yes")).tap, [0, 0, 0, 0]);
  await ac.boot("line:5~hotpink~128" + flags);
  await saved(5);
  await page.mouse.click(...tap);
  assert.deepEqual((await saved(6)).tap, [255, 105, 180, 128]);
  await page.mouse.click(...tap);
  assert.deepEqual((await saved(7)).tap, [255, 105, 180, 192]);
  assert.deepEqual(failures, []);
  console.log("PASS  line → new → draw → shortcuts → no yes right left → reload → pan → zoom → box, with FPS");
} finally {
  await ac.close();
}
