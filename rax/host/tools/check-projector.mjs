#!/usr/bin/env node
// Lays one recorded frame out with the game's own Projector (rax/project.mjs,
// as the card host drives it: `card` on, no resident shapes) and writes the
// triangle stream it hands the card, for raxhost's own to be held against:
//
//   node rax/host/tools/check-projector.mjs <take.raxrec> <frame> js.f32 [--planet R] [--size WxH] [--rax dir]
//   raxhost <take.raxrec> --frames <frame>..<frame> --dump rs.f32 [--try-planet R] --size WxH --out /tmp/x%d.png
//   node rax/host/tools/check-projector.mjs --compare js.f32 rs.f32
//
// 18 floats a triangle (x y depth r g b a corner). The sky's dome is laid out
// too (sky-dome.mjs), so the port of the sky is checked with it.
import { readFile, writeFile } from 'node:fs/promises';
import { join, resolve } from 'node:path';
import { pathToFileURL } from 'node:url';

const argv = process.argv.slice(2);
const opt = (name) => (argv.includes(name) ? argv.splice(argv.indexOf(name), 2)[1] : null);
if (argv[0] === '--compare') {
  const [a, b] = await Promise.all([argv[1], argv[2]].map(async (f) => { const d = await readFile(f); return new Float32Array(d.buffer, d.byteOffset, d.length / 4); }));
  console.log(`${argv[1]}: ${a.length / 18} triangles · ${argv[2]}: ${b.length / 18} triangles`);
  if (a.length !== b.length) { console.log('DIFFERENT: the counts differ'); process.exit(1); }
  let position = 0, depth = 0, colour = 0;
  for (let i = 0; i < a.length; i++) {
    const d = Math.abs(a[i] - b[i]), k = i % 6;
    if (k < 2) position = Math.max(position, d); else if (k === 2) depth = Math.max(depth, d); else colour = Math.max(colour, d);
  }
  console.log(`largest difference: position ${position.toExponential(2)} (of a picture 2 wide) · depth ${depth.toExponential(2)} · colour ${colour.toExponential(2)}`);
  process.exit(position < 1e-4 && depth < 1e-6 && colour < 1e-5 ? 0 : 1);
}
const planet = opt('--planet'), size = (opt('--size') || '1080x1920').split('x').map(Number), raxDir = resolve(opt('--rax') || new URL('../../', import.meta.url).pathname);
const [take, frameArg, out] = argv;
if (!take || !out) { console.error('usage: check-projector.mjs <take.raxrec> <frame> out.f32 [--planet R] [--size WxH] [--rax dir] | --compare a.f32 b.f32'); process.exit(2); }
const from = (name) => import(pathToFileURL(join(raxDir, name)).href);
const { Projector, SKY_SCALE } = await from('project.mjs');
const { lensWide } = await from('planet.mjs');
const { skyDome } = await from('sky-dome.mjs');
const { stepOf } = await from('sky.mjs');
const frames = (await readFile(join(take, 'frames.jsonl'), 'utf8')).trim().split('\n').map((l) => JSON.parse(l)).sort((a, b) => a.n - b.n);
const at = frames.findIndex((f) => f.n === Number(frameArg));
if (at < 0) throw Error(`no frame ${frameArg}`);
const meshes = new Map();
const mesh = async (id) => {
  if (!meshes.has(id)) { const d = await readFile(join(take, 'meshes', `${id}.bin`)); meshes.set(id, new Float32Array(d.buffer.slice(d.byteOffset, d.byteOffset + d.length))); }
  return meshes.get(id);
};
const max = 1 << 20;
const scene = { vertices: new Float32Array(max * 18), uvs: new Float32Array(max * 12), triangleCount: 0, maxTriangles: max };
const p = new Projector(scene);
// (raxhost's own settings: main.rs.)
const fovea = 0.5, far = [Math.round(size[0] * 0.5), Math.round(size[1] * 0.5)], middle = [Math.round(size[0] * fovea), Math.round(size[1] * fovea)];
p.fine = 0.16;
p.thin = { least: 1.2, facing: 0.45, fx: 2 / far[0], fy: 2 / far[1], fovea, mx: 2 * fovea / middle[0], my: 2 * fovea / middle[1], cx: 0, cy: 0 };
for (const frame of at > 0 ? [frames[at - 1], frames[at]] : [frames[at]]) {
  const { eye, forward: f, up: u, sx, sy, lens } = frame.camera, aspect = size[0] / size[1];
  p.eye = eye; p.forward = f; p.up = u;
  p.right = [f[1] * u[2] - f[2] * u[1], f[2] * u[0] - f[0] * u[2], f[0] * u[1] - f[1] * u[0]];
  p.sy = sy; p.sx = Math.abs(sy / sx - aspect) < 1e-6 ? sx : sy / aspect;
  p.lens = lens ?? 0; p.card = true; p.stretch = lensWide(p.sx, p.sy, p.lens);
  p.planet = planet != null ? Number(planet) : frame.planet; p.ground = frame.ground;
  scene.triangleCount = 0;
  p.frame();
  // (On the card the sky's layers are resident and share out no one's depth: so `nearest` is put back after them.)
  const nearest = p.nearest;
  p.bends = false;
  for (const [index, layer] of skyDome(stepOf(frame.sky.phase)).entries()) {
    const first = scene.triangleCount;
    p.draw(layer, eye.x, eye.y, eye.z, 0, 0, SKY_SCALE);
    for (let k = first * 18 + 2; k < scene.triangleCount * 18; k += 6) scene.vertices[k] = 1 - (index + 1) / 0x400000;
  }
  p.bends = true;
  p.nearest = nearest;
  for (const [id, ...pose] of frame.draws) p.draw(await mesh(id), ...pose);
}
await writeFile(out, Buffer.from(scene.vertices.buffer, 0, scene.triangleCount * 72));
console.log(`${out}: ${scene.triangleCount} triangles${p.overflow ? ' (OVERFLOW)' : ''}`);
