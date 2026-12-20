// Loaded only in a fresh localhost test page. Keep the actual KidLisp clock,
// ink, randomness, texture scheduler, cover, cloth and projector in the loop.
import { createView } from "/view.mjs";
import { STAGE, STAGE_HALF, slabOf } from "/world.mjs";
import { Trampoline, BOWL_TRAMPOLINE } from "/trampoline.mjs";
import { LensScene3D, TEXTURE_SIZE, TEXTURE_LAYERS } from "/lens-host.mjs";
import { loaders } from "/texture-loaders.mjs";
import { tableDigest } from "/roz-kernel.mjs";
import * as graph from "/ac/lib/graph.mjs";
import { prepareRozAssets, renderRozCPU } from "../../graph/roz-assets.mjs";
import { side } from "./tables.mjs";

const verify = window.mode === "verify", cpu = window.mode === "cpu";
const check = (condition, why) => { if (!condition) throw new Error(why); };
const times = [], work = [], errors = [], pictures = new WeakSet();
let host, engine, uploads = 0, checked = 0, passes = 0, frame = 0, controlBytes = 0;
let deferred = 0;
const allocate = LensScene3D.prototype.allocateCamera;
LensScene3D.prototype.allocateCamera = function () {
  host = this;
  const device = host.device, make = device.createTexture;
  // Only the verification page needs to read Rax's pictures back.
  if (verify) device.createTexture = function (spec) {
    if (spec.size[2] === TEXTURE_LAYERS && spec.size[0] === TEXTURE_SIZE && spec.format === "rgba8unorm") {
      spec = { ...spec, usage: spec.usage | GPUTextureUsage.COPY_SRC };
    }
    return make.call(this, spec);
  };
  try { return allocate.call(this); }
  finally { if (verify) device.createTexture = make; }
};

// Use the shipping loader, renderer and scheduler. Only this disposable page
// times them and compares the live texture against the software rasterizer.
const makeGPU = loaders.videotramp;
if (cpu) loaders.videotramp = undefined;
else loaders.videotramp = async lens => {
  try {
    const gpu = engine = await makeGPU(lens);
    const initial = verify ? prepareRozAssets(side, side).initial : null;
    const image = () => ({ width: side, height: side, pixels: new Uint8ClampedArray(initial.slice().buffer) });
    const buffer = verify && image(), display = verify && image();
    const step = gpu.step;
    const pending = Object.getOwnPropertyDescriptor(gpu, "pending").get;
    Object.defineProperty(gpu, "pending", { get() {
      const n = pending();
      if (n >= 2) deferred++;
      return n;
    } });
    gpu.step = layer => {
      const start = performance.now();
      const { nodes, submitted } = step(layer);
      times.push(performance.now() - start);
      work.push(submitted.then(result => {
        passes += result.passes;
        controlBytes += result.controlBytes;
      }).catch(e => errors.push(e)));
      if (verify) {
        renderRozCPU(buffer, nodes);
        display.pixels.set(new Uint8Array(initial.buffer));
        graph.setBuffer(display);
        graph.paste(buffer, 0, 0);
        work.push(checkTexture(layer, display.pixels.slice(), times.length).catch(e => errors.push(e)));
      }
    };
    return gpu;
  } catch (error) {
    errors.push(error);
    throw error;
  }
};

const load = loaders.kidlisp;
loaders.kidlisp = async (code, request) => {
  const runner = await load(code, request);
  if (code !== "roz" || request.width !== side || request.height !== side) return runner;
  const step = runner.step;
  runner.step = () => {
    if (!cpu) errors.push(engine?.failure || Error("Unexpected CPU fallback"));
    const start = performance.now(), pixels = step();
    times.push(performance.now() - start);
    pictures.add(pixels);
    return pixels;
  };
  return runner;
};

async function checkTexture(layer, expected, index) {
  const { device } = host;
  const read = device.createBuffer({ size: expected.length, usage: GPUBufferUsage.MAP_READ | GPUBufferUsage.COPY_DST });
  try {
    const encoder = device.createCommandEncoder();
    encoder.copyTextureToBuffer({ texture: host.pictures, origin: [0, 0, layer] },
      { buffer: read, bytesPerRow: side * 4 }, [side, side, 1]);
    device.queue.submit([encoder.finish()]);
    await read.mapAsync(GPUMapMode.READ);
    const actual = new Uint8Array(read.getMappedRange());
    const i = actual.findIndex((v, j) => v !== expected[j]);
    check(i < 0, `Bowl update ${index} byte ${i}, expected ${expected[i]}, got ${actual[i]}`);
    checked++;
  } finally { read.destroy(); }
}

const upload = LensScene3D.prototype.texture;
LensScene3D.prototype.texture = function (layer, picture) {
  if (!pictures.has(picture?.pixels)) return upload.call(this, layer, picture);
  const start = performance.now();
  const bytes = upload.call(this, layer, picture);
  times[times.length - 1] += performance.now() - start;
  uploads += bytes;
  return bytes;
};

const canvas = document.querySelector("#game");
const view = await createView(canvas);
const bed = new Trampoline([], BOWL_TRAMPOLINE);
const slab = { ...slabOf(STAGE_HALF), round: STAGE_HALF, ship: true };
const source = () => view.textures.sources().find(s => s.name === "$roz:128");
async function draw(count, covered = false) {
  for (let i = 0; i < count; i++) {
    view.render({
      windSeconds: Date.UTC(2026, 11, 13) / 1000 + (covered ? 16 : 85) + (frame++ % 1800) / 60,
      camera: { x: 0, y: 5.9, z: -4.2, yaw: 0, pitch: -54 }, roomKey: STAGE, half: STAGE_HALF,
      seat: -1, me: null, players: [], items: [], shotSlab: slab, roof: true, bare: true,
      trampoline: bed, stageScheme: "practice", shadows: false, sunAt: .43,
    });
    await new Promise(requestAnimationFrame);
    if (errors.length) throw errors[0];
    if (source()?.state === "failed") throw new Error(view.textures.stats().failed.join(", "));
    check(canvas.raxStats?.backend === "webgpu", "Bowl requires WebGPU");
  }
}

window.bowlTest = {
  async bounce() {
    const supplied = await (await fetch("/fused.bin")).arrayBuffer();
    const digest = await crypto.subtle.digest("SHA-256", supplied);
    const hash = Array.from(new Uint8Array(digest), b => b.toString(16).padStart(2,"0")).join("");
    check(hash === tableDigest, "The shipped table digest differs from the supplied bytes");
    const end = performance.now() + 120000;
    while (times.length < (verify ? 600 : 200)) {
      check(performance.now() < end, "Timed out waiting for the videotramp");
      await draw(1);
    }
    bed.press(.1, -.15, -400);
    for (let i = 0; i < 5; i++) bed.step([], 1 / 60);
    await draw(3);
  },
  async finish() {
    for (let i = 0; i < 11; i++) bed.step([], 1 / 60);
    await draw(3);
    const layer = source().layer;
    await draw(8, true);
    const paused = times.length;
    await draw(8, true);
    check(times.length === paused, "Covered mat kept stepping");
    await draw(16);
    check(times.length > paused && source().layer === layer, "Feedback did not resume on the same layer");
    await Promise.all(work);
    await host.device.queue.onSubmittedWorkDone();
    if (engine?.failure) throw engine.failure;
    check(cpu || source().backend === "webgpu", "The shipping GPU path is inactive");
    view.destroy();
    if (errors.length) throw errors[0];
    check(!verify || checked === times.length, "Missing texture comparisons");
    check(!cpu || uploads === times.length * side * side * 4, "Unexpected CPU upload size");
    check(cpu || (passes === times.length && controlBytes === 48 * passes), "Expected one dispatch per update");
    const samples = times.slice(15).sort((a, b) => a - b);
    return {
      updates: times.length, checked, layer, paused, passes, pixelUploadBytes: uploads, controlBytes, deferred,
      ...(verify ? {} : { mainThreadMs: {
        median: samples[Math.floor(samples.length / 2)], p95: samples[Math.floor(samples.length * .95)],
      } }),
    };
  },
};
