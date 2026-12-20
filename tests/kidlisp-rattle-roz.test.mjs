import { test } from "node:test";
import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import { fileURLToPath } from "node:url";
import { prepareRozAssets } from "../kidlisp/graph/roz-assets.mjs";
import { createRozPlan, ROZ_SOURCE } from "../kidlisp/graph/roz-plan.mjs";
import { resolveRozFrame, validateRozFrameMaps } from "../kidlisp/graph/roz-nodes.mjs";
import { checkTables, encodeTables, frameMaps, requestSize, responseSize, side, spins } from "../kidlisp/rattle/roz/tables.mjs";
import { ROZ_SOURCE as wallpaper } from "../rax/roz-wallpaper.mjs";

test("a single set of controls retains every choice in the trampoline profile", () => {
  assert.equal(ROZ_SOURCE, wallpaper);
  const plan = createRozPlan({ width: side, height: side, seed: 42 });
  const seen = new Set();
  let before = 0;
  for (let frame = 0; frame < 600; frame++) {
    const { nodes } = plan.next();
    const { table, line, circle, x, y, contrast } = resolveRozFrame(nodes);
    const [map, radius] = table.split("/");
    const expanded = [{ op: "line", color: line }];
    if (map !== "zoom") {
      const value = Number(map.slice(5));
      seen.add(value);
      expanded.push({ op: "spin", value });
    }
    expanded.push({ op: "zoom", value: 1.1 });
    if (contrast) expanded.push({ op: "contrast", value: 1.05 });
    if (x || y) expanded.push({ op: "scroll", x, y });
    expanded.push({ op: "circle", radius: Number(radius), color: circle });
    assert.deepEqual(expanded, nodes);
    before += nodes.length;
  }
  assert.deepEqual([...seen].sort((a, b) => a - b), spins);
  assert.equal(before, 2424);
});

test("the single pass requires line, zoom and circle in the pinned order", () => {
  const line = { op: "line", color: [255,255,255,24] };
  const spin = { op: "spin", value: 2 }, zoom = { op: "zoom", value: 1.1 };
  const circle = { op: "circle", radius: 4, color: [0,255,255,8] };
  const tone = { op: "contrast", value: 1.05 }, scroll = { op: "scroll", x: 1, y: -1 };
  assert.equal(resolveRozFrame([line,zoom,circle]).table, "zoom/4");
  assert.equal(resolveRozFrame([line,spin,zoom,tone,scroll,circle]).table, "spin:2/4");
  for (const bad of [
    [zoom], [line,spin,circle], [line,spin,zoom,zoom,circle], [line,spin,tone,zoom,circle],
    [line,zoom,scroll,tone,circle], [line,zoom,circle,scroll], [{ ...line, color: [0,0,0,0] },zoom,circle],
  ]) assert.throws(() => resolveRozFrame(bad), /pinned/);
  assert.throws(() => resolveRozFrame([line, { op: "zoom", value: 2 }, circle]), /Unsupported/);
});

test("two-pass address labels detect reversed gathers, transposed tables and corrupt data", () => {
  const assets = prepareRozAssets(side, side), { maps } = assets;
  const input = encodeTables(maps);
  const expected = Buffer.alloc(responseSize), reversed = Buffer.alloc(responseSize);
  assert.equal(input.length, requestSize);
  for (const [slot, n] of spins.entries()) {
    const spin = maps["spin:" + n];
    for (let i = 0; i < side * side; i++) {
      const offset = (slot * side * side + i) * 4;
      expected.writeUInt32LE(spin[maps.zoom[i]], offset);
      reversed.writeUInt32LE(maps.zoom[spin[i]], offset);
    }
  }
  const checked = checkTables(input, expected);
  const packet = expected.buffer.slice(expected.byteOffset, expected.byteOffset + expected.length);
  const browser = frameMaps(packet);
  assert.deepEqual(validateRozFrameMaps(assets, browser), { ...checked.maps, zoom: maps.zoom });
  assert.throws(() => validateRozFrameMaps({ ...assets, width: 256 }, browser), /128/);
  browser["spin:1"][23] = side * side;
  assert.throws(() => validateRozFrameMaps(assets, browser), /Invalid composed/);
  assert.throws(() => frameMaps(packet.slice(1)), /packet size/);
  for (const n of spins) {
    assert.ok(checked.reversedDifferences[n] > 0);
    assert.equal(checked.maps["spin:" + n].length, side * side);
  }
  assert.throws(() => checkTables(input, reversed), /Wrong source/);
  assert.throws(() => checkTables(input, expected.subarray(4)), /packet size/);
  expected.copy(expected, 0, side * side * 4, side * side * 8);
  assert.throws(() => checkTables(input, expected), /Wrong source/);
  maps.zoom[1] = side * side;
  assert.throws(() => encodeTables(maps), /outside/);
  assert.throws(() => encodeTables({}), /Invalid table/);
});

test("the builder rejects incomplete or oversized packets before compiling", () => {
  const cli = fileURLToPath(new URL("../kidlisp/rattle/run.mjs", import.meta.url));
  for (const length of [requestSize - 1, requestSize + 1]) {
    const result = spawnSync(process.execPath, [cli, "--roz"], { input: Buffer.alloc(length) });
    assert.equal(result.status, 1);
    assert.equal(result.stdout.length, 0);
    assert.match(result.stderr.toString(), length < requestSize ? /five complete/ : /Extra lookup/);
  }
});

test("drain releases both GPU slots and disposal leaves the host device alive", async t => {
  const { createRozTextureGPU } = await import("../kidlisp/graph/roz-gpu.mjs");
  const constants = { GPUTextureUsage: { RENDER_ATTACHMENT: 1 },
    GPUBufferUsage: { STORAGE: 1, UNIFORM: 2, COPY_DST: 4, COPY_SRC: 8 } };
  for (const [key, value] of Object.entries(constants)) {
    const prior = Object.getOwnPropertyDescriptor(globalThis, key);
    Object.defineProperty(globalThis, key, { value, configurable: true });
    t.after(() => { if (prior) Object.defineProperty(globalThis, key, prior); else delete globalThis[key]; });
  }
  const fences = [], writes = [], layers = [];
  let allocated = 0;
  const noop = () => {};
  const pipeline = { getBindGroupLayout: noop };
  const pass = { setBindGroup: noop, setPipeline: noop, draw: noop, end: noop,
    setViewport(...coords) { writes.push(coords); } };
  const device = {
    queue: { writeBuffer: noop, submit: noop,
      onSubmittedWorkDone: () => new Promise(resolve => fences.push(resolve)) },
    createShaderModule: () => ({ getCompilationInfo: () => ({ messages: [] }) }),
    createComputePipelineAsync: () => pipeline, createRenderPipelineAsync: () => pipeline,
    createBindGroup: noop, createBuffer() { allocated++; return { destroy() { allocated--; } }; },
    createCommandEncoder: () => ({ beginRenderPass: () => pass, finish: noop }),
    destroy: () => assert.fail("shared device destroyed"),
  };
  const texture = {
    width: 256, height: 256, depthOrArrayLayers: 64, format: "rgba8unorm",
    dimension: "2d", usage: 1, sampleCount: 1,
    createView(spec) { layers.push(spec.baseArrayLayer); },
  };
  const graph = await createRozTextureGPU(prepareRozAssets(128, 128), device, "", "");
  const draw = layer => graph.render([], { texture, layer, waitForCompletion: false });
  await assert.rejects(draw(64), /Invalid.*layer/);
  await draw(4);
  await draw(8);
  await assert.rejects(draw(10), /budget exceeded/);
  const drained = graph.drain();
  for (const resolve of fences) resolve();
  await drained;
  assert.equal(graph.pending, 0);
  assert.deepEqual(layers, [4, 8]);
  assert.deepEqual(writes, [[0, 0, 128, 128, 0, 1], [0, 0, 128, 128, 0, 1]]);
  graph.dispose();
  assert.equal(allocated, 0);
  await assert.rejects(draw(4), /disposed/);
});
