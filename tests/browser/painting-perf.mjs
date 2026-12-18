// Local AC painting benchmark. The browser is disposable and never signs in.
// AC_TEST_URL=http://127.0.0.1:8888 AC_TEST_BACKEND=webgpu node tests/browser/painting-perf.mjs
// Set AC_TEST_GRADIENT=1 for the long, maximum-width gradient or
// AC_TEST_STROKES=1 to check recording traffic over 130 short strokes.
import assert from "node:assert/strict";
import { ACSession, CONFIG } from "./ac-harness.mjs";

const url = new URL(CONFIG.baseURL);
assert.ok(["localhost", "127.0.0.1", "[::1]"].includes(url.hostname), "Use the local AC test server");
const backend = process.env.AC_TEST_BACKEND || "webgpu";
assert.ok(["webgpu", "webgl2", "cpu"].includes(backend));
const gradient = process.env.AC_TEST_GRADIENT === "1";
const history = process.env.AC_TEST_STROKES === "1";
const piece = history ? "line:5~hotpink~128" : gradient ? "line:50~fade:red-blue~128" : "line:9~hotpink~128";

// Count actual drawing responses. A requestAnimationFrame callback or a
// cached screen alone says nothing about how many updates the brush made.
function instrument(requested) {
  localStorage.setItem("ac:fps-hud", "1");
  window.acGpuFrameBackend = requested;
  const sample = window.paintBench = { backend: "cpu", replies: [], moves: [], appends: [], resets: 0 };
  const send = Worker.prototype.postMessage;
  const queues = new WeakMap();
  Worker.prototype.postMessage = function (message, ...args) {
    if (message?.type === "gpu-frame-ready") sample.backend = message.content.backend;
    if (message?.type === "gpu-frame-unavailable") sample.backend = "cpu";
    if (message?.type === "frame") {
      let pending = queues.get(this);
      if (!pending) {
        // A GPU frame that missed a display tick can immediately request its
        // successor inside AC's handler, before this listener sees the reply.
        queues.set(this, pending = []);
        this.addEventListener("message", ({ data }) => {
          const c = data.content;
          if (sample.active && data.type === "painting:append") {
            sample.appends.push({ time: performance.now(), index: c.index, bytes: c.step.painting.pixels.byteLength });
          }
          if (sample.active && data.type === "store:persist" && c.key === "painting:record") sample.resets++;
          if (pending[0] && data.type === "gpu-frame") {
            pending[0].gpuBytes += c.buffer.byteLength + (c.atlas?.pixels.byteLength || 0) +
              (c.big?.pixels.byteLength || 0);
          }
          if (data.type !== "render" && data.type !== "update") return;
          const frame = pending.shift();
          if (!frame) return;
          frame.end = performance.now();
          frame.changed = !!(c?.gpuFrame || c?.paintChanged);
          frame.pixels = c?.pixels?.byteLength || 0;
        }, true);
      }
      if (sample.active) {
        const moves = message.content.pen?.events?.filter(e => e.name === "draw")
          .map(({ x, y }) => [x, y]) || [];
        const frame = { begin: performance.now(), moves, gpuBytes: 0 };
        sample.replies.push(frame);
        pending.push(frame);
      } else pending.push(null);
    }
    return send.call(this, message, ...args);
  };
}

async function exercise(turns) {
  const sample = window.paintBench;
  const grid = window.acFrameGrid;
  const canvas = document.getElementById("aesthetic-computer");
  const wait = ms => new Promise(resolve => setTimeout(resolve, ms));
  const duration = 1240 * turns;
  function pointer(type, t, buttons) {
    const angle = t * 2 * Math.PI * turns;
    const x = Math.floor(grid.width / 2 + Math.sin(angle) * Math.floor(grid.width * .35));
    const y = Math.floor(grid.height / 2 + Math.sin(2 * angle) * Math.floor(grid.height * .28));
    if (sample.active && type === "pointermove") sample.moves.push({ x, y, time: performance.now() });
    canvas.dispatchEvent(new PointerEvent(type, {
      clientX: Math.floor(grid.left + grid.pixel * (x + .5)),
      clientY: Math.floor(grid.top + grid.pixel * (y + .5)),
      pointerId: 1, pointerType: "mouse", button: type === "pointermove" ? -1 : 0,
      isPrimary: true, pressure: buttons ? .6 : 0, buttons, bubbles: true, cancelable: true,
    }));
  }
  pointer("pointermove", 0, 0);
  await wait(180);
  sample.active = true;
  const start = performance.now();
  pointer("pointerdown", 0, 1);
  let last = 0;
  await new Promise(resolve => {
    const tick = () => {
      const t = (performance.now() - start) / duration;
      if (t > 1) return resolve();
      pointer("pointermove", last = t, 1);
      setTimeout(tick, 1000 / 120);
    };
    // An rAF at t=0 can send the same pixel as pointerdown. Start one
    // sample interval into the path so every move is a distinct pixel.
    setTimeout(tick, 1000 / 120);
  });
  const stop = performance.now();
  pointer("pointerup", last, 0);
  await wait(750);
  sample.active = false;
  const during = sample.replies.filter(f => f.begin < stop && f.end);
  const paints = during.filter(f => f.changed);
  const gaps = paints.slice(1).map((f, i) => f.end - paints[i].end);
  const lags = [];
  let count = 0;
  for (const frame of sample.replies) {
    if (!frame.end) continue;
    for (const [x, y] of frame.moves) {
      const move = sample.moves[count++];
      if (!move || x !== move.x || y !== move.y) {
        throw new Error(`Move ${count}: expected (${move?.x},${move?.y}), got (${x},${y})`);
      }
      lags.push(frame.end - move.time);
    }
  }
  function p95(values) {
    values.sort((a, b) => a - b);
    return Number(values[Math.ceil(values.length * .95) - 1]?.toFixed(1));
  }
  // Drawing traffic excludes the diagnostics overlay, storage and network.
  const bytes = during.reduce((sum, f) => sum + f.pixels + f.gpuBytes, 0);
  const workerMs = during.reduce((sum, f) => sum + f.end - f.begin, 0) / during.length;
  const record = await (await import("/aesthetic.computer/lib/store.mjs")).get("painting:record");
  // Match the recording too. Counting messages cannot detect a bend that
  // went missing inside the brush or a dropped point on the release frame.
  const gesture = record?.at(-1)?.gesture;
  const saved = gesture?.filter(e => e[1] === "draw:1") || [];
  if (gesture?.[0]?.[1] !== "touch:1" || gesture.at(-1)[1] !== "lift:1" ||
      saved.length !== sample.moves.length || saved.some((e, i) =>
        e[2] !== sample.moves[i].x || e[3] !== sample.moves[i].y)) {
    throw new Error(`Gesture mismatch, saved ${saved.length} of ${sample.moves.length} moves`);
  }
  return { backend: sample.backend, size: [grid.width, grid.height], steps: record?.length, saved: saved.length,
    durationMs: Math.round(stop - start), moves: sample.moves.length, processed: count,
    fps: Number((paints.length * 1000 / (stop - start)).toFixed(1)),
    frameP95Ms: p95(gaps), inputP95Ms: p95(lags),
    meanWorkerMs: Number(workerMs.toFixed(2)), drawingBytes: bytes };
}

// Repeated releases exercise undo, IndexedDB and worker traffic that one
// continuous stroke cannot cover. Keep the drawing the size of the native run.
async function exerciseHistory() {
  const { get } = await import("/aesthetic.computer/lib/store.mjs");
  const { translation } = await get("painting:transform");
  const sample = window.paintBench;
  const canvas = document.getElementById("aesthetic-computer");
  const grid = window.acFrameGrid;
  const count = 130;
  const wait = ms => new Promise(resolve => setTimeout(resolve, ms));
  const lifted = [];
  function point(type, x, y) {
    canvas.dispatchEvent(new PointerEvent(type, {
      clientX: Math.floor(grid.left + grid.pixel * (translation.x + x + .5)),
      clientY: Math.floor(grid.top + grid.pixel * (translation.y + y + .5)),
      pointerId: 1, pointerType: "mouse", button: type === "pointermove" ? -1 : 0,
      isPrimary: true, buttons: type === "pointerup" ? 0 : 1, bubbles: true, cancelable: true,
    }));
  }
  sample.active = true;
  const start = performance.now();
  for (let i = 0; i < count; i++) {
    const x = 6 + (i % 13) * 15, y = 9 + Math.floor(i / 13) * 16;
    point("pointerdown", x, y);
    for (let j = 1; j <= 8; j++) {
      await wait(1000 / 120);
      point("pointermove", x + j, y - Math.min(j, 8 - j));
    }
    lifted.push(performance.now());
    point("pointerup", x + 8, y);
  }
  const stop = performance.now();
  await wait(650);
  sample.active = false;
  const record = await get("painting:record");
  const { appends } = sample;
  if (record.length !== count + 1 || appends.length !== count || sample.resets ||
      appends.some((entry, i) => entry.index !== i + 1 || entry.bytes !== 200 * 160 * 4)) {
    throw new Error(`Recording writes: ${record.length} steps, ${appends.length} appends, ${sample.resets} resets`);
  }
  for (let i = 0; i < count; i++) {
    const gesture = record[i + 1].gesture;
    const x = 6 + (i % 13) * 15, y = 9 + Math.floor(i / 13) * 16;
    if (gesture?.length !== 10 || gesture.some((event, j) =>
      event[1] !== (j === 0 ? "touch:1" : j === 9 ? "lift:1" : "draw:1") ||
      event[2] !== x + Math.min(8, j) || event[3] !== y - Math.min(j, Math.max(0, 8 - j)))) {
      throw new Error("Gesture mismatch on stroke " + (i + 1));
    }
  }
  const latency = appends.map((a, i) => a.time - lifted[i]);
  const p95 = arr => Number(arr.sort((a, b) => a - b)[Math.ceil(arr.length * .95) - 1].toFixed(1));
  const paints = sample.replies.filter(f => f.changed && f.begin < stop);
  return { backend: sample.backend, size: [200, 160], steps: record.length,
    moves: count * 8, processed: sample.replies.reduce((n, f) => n + f.moves.length, 0),
    durationMs: Math.round(stop - start), fps: Number((paints.length * 1000 / (stop - start)).toFixed(1)),
    appendP95Ms: p95(latency.slice()), first30P95Ms: p95(latency.slice(0, 30)),
    last30P95Ms: p95(latency.slice(-30)), snapshots: appends.length,
    recordedPixelBytes: appends.reduce((n, entry) => n + entry.bytes, 0) };
}

const ac = await ACSession.open();
const { page } = ac;
try {
  await page.setViewport({ width: 960, height: 616 });
  const network = await page.createCDPSession();
  await network.send("Network.enable");
  await network.send("Network.setBlockedURLs", { urls: ["https://*", "wss://*"] });
  await page.evaluateOnNewDocument(instrument, backend);
  const bundle = process.env.AC_TEST_BUNDLE === "0" ? 0 : 1;
  await ac.boot(piece + "?noauth=1&nogap=true&workerbundle=" + bundle);
  const input = "#software-keyboard-input";
  await page.waitForFunction(s => document.querySelector(s)?.value === "new", { timeout: 8000 }, input);
  const { width, height } = await page.evaluate(() => window.acFrameGrid);
  await page.focus(input);
  await page.keyboard.press("End");
  await page.keyboard.type(history ? " 200 160" : " " + width + " " + height, { delay: 40 });
  await page.keyboard.press("Enter");
  await page.waitForFunction(() => location.pathname.startsWith("/line"), { timeout: 8000 });
  await ac.wait(1200);
  const result = history ? await page.evaluate(exerciseHistory) : await page.evaluate(exercise, gradient ? 20 : 5);
  console.log(JSON.stringify({ piece, requested: backend, ...result }));
  assert.equal(result.steps, history ? 131 : 2, "one step saved per drag");
  if (process.env.AC_TEST_BACKEND) assert.equal(result.backend, backend, "requested renderer available");
  assert.ok(result.moves && result.fps > 0);
  assert.equal(result.processed, result.moves);
} finally {
  await ac.close();
}
