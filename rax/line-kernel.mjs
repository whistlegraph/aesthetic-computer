// The two opaque, bare-line scores share a stamp pass. A second dispatch
// reads the stamped page, writes the next page and leaves the old one free.
import { TRAMP_SIDE as side } from './videotramp.mjs';

// At 128 square, the 1.05 zoom keeps every sample inside the image, even
// after the one-pixel spin. Round between effects as graph.mjs does.
// The test compares every entry to spin(1) then zoom(1.05) on index pixels.
export function berzMap() {
  const center = side / 2;
  return Uint32Array.from({ length: side * side }, (_, i) => {
    const x = Math.round((i % side - center) / 1.05);
    const y = Math.round((Math.floor(i / side) - center) / 1.05);
    const angle = 1 / (Math.hypot(x, y) || 1);
    const c = Math.cos(angle), s = Math.sin(angle);
    return Math.round(center + x*c + y*s) + side * Math.round(center + y*c - x*s);
  });
}

// blur 5 uses three samples per axis. These integer weights give exactly
// the same rounded bytes as the Gaussian for all 1,021 neighbour deltas.
export const BLUR_SIDE = 89, BLUR_SCALE = 8192;
const shader = `
const side = ${side}u;
@group(0) @binding(0) var<storage, read> lines: array<u32>;
@group(0) @binding(1) var<storage, read_write> page: array<atomic<u32>>;
@group(0) @binding(2) var<storage, read_write> result: array<u32>;
@group(0) @binding(3) var<storage, read> lookup: array<u32>;

// graph.lineFast, including the direction of ties. All strokes in one
// update have the same opaque ink, so intersecting stores commute.
@compute @workgroup_size(128)
fn stamp(@builtin(global_invocation_id) id: vec3u) {
  let n = id.x + 1u;
  if (n >= arrayLength(&lines)) { return; }
  let p = lines[n];
  var x = i32(p & 255u);
  var y = i32((p >> 8u) & 255u);
  let x1 = i32((p >> 16u) & 255u);
  let y1 = i32(p >> 24u);
  // The horizontal fast path rejects an out-of-bounds first x.
  if (y == y1 && x >= i32(side)) { return; }
  let dx = abs(x1 - x);
  let dy = -abs(y1 - y);
  let sx = select(-1, 1, x < x1);
  let sy = select(-1, 1, y < y1);
  var err = dx + dy;
  for (var i = 0u; i <= side; i++) {
    if (u32(x) < side && u32(y) < side) {
      atomicStore(&page[u32(y)*side + u32(x)], lines[0]);
    }
    if (x == x1 && y == y1) { break; }
    let e = 2 * err;
    if (e >= dy) { err += dy; x += sx; }
    if (e <= dx) { err += dx; y += sy; }
  }
}

@compute @workgroup_size(256)
fn berz(@builtin(global_invocation_id) id: vec3u) {
  result[id.x] = atomicLoad(&page[lookup[id.x]]);
}

fn rgb(i: u32) -> vec3u {
  let p = atomicLoad(&page[i]);
  return vec3u(p & 255u, (p >> 8u) & 255u, (p >> 16u) & 255u);
}

fn blur(a: vec3u, b: vec3u, c: vec3u) -> vec3u {
  let sum = ${BLUR_SIDE}u * (a + c) + ${BLUR_SCALE - BLUR_SIDE * 2}u * b;
  return (sum + vec3u(${BLUR_SCALE / 2}u)) / ${BLUR_SCALE}u;
}

fn row(x: u32, y: u32) -> vec3u {
  let i = x + y * side;
  return blur(rgb(i - min(x, 1u)), rgb(i), rgb(i + min(side - 1u - x, 1u)));
}

@compute @workgroup_size(256)
fn bop(@builtin(global_invocation_id) id: vec3u) {
  let x = id.x % side;
  let y = id.x / side;
  let v = blur(row(x, max(y, 1u) - 1u), row(x, y), row(x, min(y + 1u, side - 1u)));
  result[id.x] = v.x | (v.y << 8u) | (v.z << 16u) | 0xff000000u;
}
`;

export async function createLineEngine(device, code, controls, background) {
  const module = device.createShaderModule({ code: shader });
  const pipeline = entryPoint => device.createComputePipelineAsync({ layout: 'auto', compute: { module, entryPoint } });
  const [stamp, effect] = await Promise.all([pipeline('stamp'), pipeline(code)]);
  const owned = [];
  const dispose = () => { for (const buffer of owned.splice(0)) buffer.destroy(); };
  const make = (size, usage, data) => {
    const buffer = device.createBuffer({ size, usage: GPUBufferUsage.STORAGE | usage, mappedAtCreation: !!data });
    owned.push(buffer);
    if (data) {
      new Uint32Array(buffer.getMappedRange()).set(data);
      buffer.unmap();
    }
    return buffer;
  };
  try {
    const size = side * side * 4;
    const ink = make(controls.byteLength, GPUBufferUsage.COPY_DST);
    const lookup = code === 'berz' && make(size, 0, berzMap());
    const pages = [make(size, GPUBufferUsage.COPY_SRC, new Uint32Array(side * side).fill(background)),
      make(size, GPUBufferUsage.COPY_SRC)];
    const bind = (pipe, start, buffers) => device.createBindGroup({
      layout: pipe.getBindGroupLayout(0),
      entries: buffers.map((buffer, i) => ({ binding: start + i, resource: { buffer } })),
    });
    const groups = pages.map((page, i) => [
      bind(stamp, 0, [ink, page]),
      bind(effect, 1, [page, pages[1-i], ...(lookup ? [lookup] : [])]),
    ]);
    let active = 0, pending = 0;
    return {
      get pending() { return pending; },
      async render(lines, { texture, layer }) {
        const encoder = device.createCommandEncoder();
        const pass = encoder.beginComputePass();
        pass.setPipeline(stamp);
        pass.setBindGroup(0, groups[active][0]);
        pass.dispatchWorkgroups(1);
        pass.setPipeline(effect);
        pass.setBindGroup(0, groups[active][1]);
        pass.dispatchWorkgroups(side * side / 256);
        pass.end();
        const next = 1 - active;
        encoder.copyBufferToTexture({ buffer: pages[next], bytesPerRow: side * 4 },
          { texture, origin: [0, 0, layer] }, [side, side, 1]);
        device.queue.writeBuffer(ink, 0, lines);
        device.queue.submit([encoder.finish()]);
        active = next;
        pending++;
        try { await device.queue.onSubmittedWorkDone(); }
        finally { pending--; }
      },
      dispose,
    };
  } catch (error) { dispose(); throw error; }
}
