// Browser entry for bake.mjs. Load once per page, then make a graph per view.
import { createRozTextureGPU } from "../../graph/roz-gpu.mjs";
import { side, spins } from "./tables.mjs";

export const program = ROZ_PROGRAM;
export const tableDigest = ROZ_TABLE_DIGEST;

let decoded;
async function unpack() {
  const bytes = Uint8Array.from(atob(ROZ_DATA), c => c.charCodeAt(0));
  const stream = new Blob([bytes]).stream().pipeThrough(new DecompressionStream("gzip"));
  const data = new Uint32Array(await new Response(stream).arrayBuffer());
  const count = side * side;
  if (data.length !== 13 * count + 256 + 65536) throw Error("Invalid $roz data");
  for (let i = 1; i < data.length; i++) data[i] += data[i - 1];
  let offset = 0;
  function take(n = count) {
    const result = data.subarray(offset, offset + n);
    offset += n;
    return result;
  }
  const initial = take(), maps = { zoom: take() }, combined = {};
  for (const group of [maps, combined]) for (const n of spins) group["spin:" + n] = take();
  const masks = { 2: take(), 4: take(), 8: take() };
  const assets = { width: side, height: side, initial, maps, masks, contrast: take(256), circleLUT: take(65536) };
  return { assets, combined };
}

export async function createEngine(device) {
  const { assets, combined } = await (decoded ??= unpack());
  return createRozTextureGPU(assets, device, ROZ_GRAPH_SHADER, ROZ_DISPLAY_SHADER, combined);
}
