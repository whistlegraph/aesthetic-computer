// Compare feedback separately from the final pixels pasted over the gradient.
import * as graph from "../../../system/public/aesthetic.computer/lib/graph.mjs";
import { prepareRozAssets, renderRozCPU } from "../../graph/roz-assets.mjs";
import { createRozPlan } from "../../graph/roz-plan.mjs";
import { createRozGPU, createRozTextureGPU } from "../../graph/roz-gpu.mjs";
import { frameMaps, side, spins } from "./tables.mjs";
import { timeFrames } from "./timing.mjs";

function compare(expected, actual, label) {
  if (expected.length !== actual.length) throw new Error(label + " length mismatch");
  const i = expected.findIndex((value, j) => value !== actual[j]);
  if (i >= 0) throw new Error(`${label} at ${i}, expected ${expected[i]}, got ${actual[i]}`);
}

window.probe = async encoded => {
  const assets = prepareRozAssets(side, side);
  const packet = Uint8Array.from(atob(encoded), c => c.charCodeAt(0));
  const maps = frameMaps(packet.buffer);
  const canvas = document.createElement("canvas");
  canvas.width = canvas.height = side;
  document.body.appendChild(canvas);
  const adapter = await navigator.gpu?.requestAdapter();
  if (!adapter || adapter.info?.isFallbackAdapter) throw new Error("Hardware WebGPU required");
  const timed = adapter.features.has("timestamp-query");
  const device = await adapter.requestDevice({ requiredFeatures: timed ? ["timestamp-query"] : [] });
  device.pushErrorScope("validation");
  let original, fused;
  try {
    original = await createRozGPU(assets, canvas, ROZ_GRAPH_SHADER, ROZ_DISPLAY_SHADER);
    fused = await createRozTextureGPU(assets, device, ROZ_GRAPH_SHADER, ROZ_DISPLAY_SHADER, maps);
    const fresh = () => ({ width: side, height: side, pixels: new Uint8ClampedArray(assets.initial.slice().buffer) });
    const cpu = fresh(), display = fresh();
    const gradient = new Uint8Array(assets.initial.buffer);
    const stats = { adapter: original.info, frames: 0, before: 0, after: 0, textureChecks: 0 };
    const plan = createRozPlan({ width: side, height: side, seed: 42 });
    const sequence = [], seen = new Set();
    const target = testTarget(device);
    const first = plan.next().nodes;
    await fused.render(first, { texture: target.texture, layer: -1 }).then(
      () => { throw new Error("Accepted an invalid texture layer"); },
      err => { if (!(err instanceof RangeError)) throw err; });
    for (let frame = 0; frame < 600; frame++) {
      const nodes = frame ? plan.next().nodes : first, layer = frame < 300 ? 7 : 8;
      const a = await original.render(nodes, { readback: true });
      const b = await fused.render(nodes, { readback: true, texture: target.texture, layer });
      if (b.passes !== 1 || b.controlBytes !== 48) throw new Error("Expected one feedback pass");
      compare(renderRozCPU(cpu, nodes), a.rgba, "original frame " + frame);
      compare(a.rgba, b.rgba, "fused frame " + frame);
      display.pixels.set(gradient);
      graph.setBuffer(display);
      graph.paste(cpu, 0, 0);
      await target.check(layer, display.pixels, frame);
      stats.textureChecks++;
      stats.frames++;
      stats.before += a.passes;
      stats.after += b.passes;
      sequence.push(nodes);
      for (const node of nodes) if (node.op === "spin") seen.add(node.value);
    }
    if (!spins.every(n => seen.has(n))) throw new Error("Incomplete spin coverage");
    await target.checkGuards();
    stats.combinations = await checkCombinations(fused, target.texture, fresh());
    if (timed) {
      const baseline = await createRozTextureGPU(assets, device, ROZ_GRAPH_SHADER, ROZ_DISPLAY_SHADER);
      try {
        stats.gpuMicrosecondsPerUpdate = await timeFrames(device, target.texture, sequence, baseline, fused);
      } finally { baseline.dispose(); }
    }
    fused.dispose();
    fused = null;
    // The graph's disposal must leave the texture and device usable.
    await target.checkGuards();
    stats.blendCases = await checkBlend(device);
    const error = await device.popErrorScope();
    if (error) throw new Error(error.message);
    return stats;
  } finally {
    original?.dispose();
    fused?.dispose();
    device.destroy();
  }
};

// Exercise combinations the random walk may miss, including scroll across
// every image boundary and the absence of spin. Use a separate test layer.
async function checkCombinations(engine, texture, cpu) {
  engine.reset();
  let count = 0;
  for (const value of [0, ...spins]) for (const radius of [2,4,8]) for (const contrast of [false,true]) {
    for (const x of [-1,0,1]) for (const y of [-1,0,1]) {
      const nodes = [{ op: "line", color: [255, 64, 0, count % 2 ? 24 : 64] }];
      if (value) nodes.push({ op: "spin", value });
      nodes.push({ op: "zoom", value: 1.1 });
      if (contrast) nodes.push({ op: "contrast", value: 1.05 });
      if (x || y) nodes.push({ op: "scroll", x, y });
      nodes.push({ op: "circle", radius, color: [0,255,255,8] });
      const { rgba } = await engine.render(nodes, { readback: true, texture, layer: 10 });
      compare(renderRozCPU(cpu, nodes), rgba, "combination " + count++);
    }
  }
  return count;
}

// Same size, usage and format as Rax pictures plus COPY_SRC for this test.
function testTarget(device) {
  const size = 256;
  const texture = device.createTexture({
    size: [size, size, 64], format: "rgba8unorm",
    usage: GPUTextureUsage.TEXTURE_BINDING | GPUTextureUsage.COPY_DST |
      GPUTextureUsage.RENDER_ATTACHMENT | GPUTextureUsage.COPY_SRC,
  });
  const expected = new Uint8Array(size * size * 4 * 4).fill(0xa5);
  device.queue.writeTexture({ texture, origin: [0, 0, 6] }, expected,
    { bytesPerRow: size * 4, rowsPerImage: size }, [size, size, 4]);
  const read = device.createBuffer({ size: expected.byteLength, usage: GPUBufferUsage.COPY_DST | GPUBufferUsage.MAP_READ });
  async function checkRegion(layer, width, count, bytes, label) {
    const encoder = device.createCommandEncoder();
    encoder.copyTextureToBuffer({ texture, origin: [0, 0, layer] },
      { buffer: read, bytesPerRow: width * 4, rowsPerImage: width }, [width, width, count]);
    device.queue.submit([encoder.finish()]);
    await read.mapAsync(GPUMapMode.READ, 0, bytes.length);
    compare(bytes, new Uint8Array(read.getMappedRange(0, bytes.length)), label);
    read.unmap();
  }
  return {
    texture,
    check(layer, pixels, frame) {
      for (let y = 0; y < side; y++) expected.set(pixels.subarray(y * side * 4, (y + 1) * side * 4),
        ((layer - 6) * size + y) * size * 4);
      return checkRegion(layer, side, 1, pixels, "texture frame " + frame);
    },
    checkGuards: () => checkRegion(6, size, 4, expected, "layer or padding"),
  };
}

// Each 256² block spans all (foreground, background) byte pairs at one
// alpha. Compare the texture shader itself with graph.paste for all 2^24.
async function checkBlend(device) {
  const side = 512, count = side * side;
  const module = device.createShaderModule({ code: ROZ_DISPLAY_SHADER });
  const pipeline = await device.createRenderPipelineAsync({
    layout: "auto", vertex: { module, entryPoint: "vertex" },
    fragment: { module, entryPoint: "paste", targets: [{ format: "rgba8unorm" }] },
  });
  const texture = device.createTexture({ size: [side, side], format: "rgba8unorm",
    usage: GPUTextureUsage.RENDER_ATTACHMENT | GPUTextureUsage.COPY_SRC });
  const buffer = (size, usage) => device.createBuffer({ size, usage: usage | GPUBufferUsage.COPY_DST });
  const view = buffer(16, GPUBufferUsage.UNIFORM);
  const src = buffer(count * 4, GPUBufferUsage.STORAGE), dst = buffer(count * 4, GPUBufferUsage.STORAGE);
  const read = buffer(count * 4, GPUBufferUsage.MAP_READ);
  const group = device.createBindGroup({ layout: pipeline.getBindGroupLayout(0),
    entries: [view, src, dst].map((buffer, binding) => ({ binding, resource: { buffer } })) });
  const backdrop = Uint32Array.from({ length: count }, (_, i) => 0xff000000 | ((i >> 8) & 255) * 0x10101);
  const expected = backdrop.slice(), pixels = new Uint32Array(count);
  const image = words => ({ width: side, height: side, pixels: new Uint8ClampedArray(words.buffer) });
  graph.setBuffer(image(expected));
  device.queue.writeBuffer(view, 0, new Uint32Array([side, side, 0, 0]));
  device.queue.writeBuffer(dst, 0, backdrop);
  for (let base = 0; base < 256; base += 4) {
    for (let i = 0; i < count; i++) pixels[i] = ((base + (i >> 16)) << 24) | ((i & 255) * 0x10101);
    expected.set(backdrop);
    graph.paste(image(pixels), 0, 0);
    device.queue.writeBuffer(src, 0, pixels);
    const encoder = device.createCommandEncoder();
    const pass = encoder.beginRenderPass({ colorAttachments: [{
      view: texture.createView(), loadOp: "clear", storeOp: "store",
    }] });
    pass.setPipeline(pipeline);
    pass.setBindGroup(0, group);
    pass.draw(3);
    pass.end();
    encoder.copyTextureToBuffer({ texture }, { buffer: read, bytesPerRow: side * 4 }, [side, side]);
    device.queue.submit([encoder.finish()]);
    await read.mapAsync(GPUMapMode.READ);
    compare(expected, new Uint32Array(read.getMappedRange()), "blend alpha block " + base);
    read.unmap();
  }
  return count * 64;
}
