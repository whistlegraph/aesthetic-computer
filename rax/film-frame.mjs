// 🍞 One frame of a film's recording (film/bake.mjs, export/recorder.mjs),
// drawn by rax's own software renderer as the oven draws a death reel
// (demo-camera.mjs): the recorded camera as a replay's shot, then every draw.
// Staged flat beside the renderer for the oven (oven/stage-rax-replay.mjs);
// `bakeTake` draws a whole take to an mp4 (film/bake.mjs here, oven/rax-film-worker.mjs there).
import { createReadStream } from 'node:fs';
import { readFile } from 'node:fs/promises';
import { join } from 'node:path';
import { createInterface } from 'node:readline';
import { spawn } from 'node:child_process';
import { once } from 'node:events';
import { CanvasScene } from './scene-canvas.mjs';
import { Projector } from './project.mjs';
import { paintOverlay, pixelRect } from './film/overlay.mjs';

const rgb = (c) => [((c >> 16) & 255) / 255, ((c >> 8) & 255) / 255, (c & 255) / 255];

// → render(frame, mesh) where `frame` is one line of frames.jsonl and `mesh(id)` its models' floats.
export function filmFrame(canvas, width, height) {
  const renderer = new CanvasScene(canvas, { maxTriangles: 1 << 18 });
  renderer.resize(width, height);
  const camera = new Projector(renderer.scene);
  return function render({ camera: c, planet = 0, ground = 0, sky, draws }, mesh) {
    renderer.beginFrame();
    camera.planet = planet;
    camera.ground = ground;
    const e = c.eye, f = c.forward;
    // (The recorded camera as a replay's shot: the eye, a point straight ahead, and the lens's scale and bend.)
    const lens = camera.replayCamera({ eye: { x: e.x, y: e.y, z: e.z }, aim: { x: e.x + f[0], y: e.y + f[1], z: e.z + f[2] },
      look: { scale: Math.max(c.sx, c.sy), bend: c.lens || 0 } }, width / height, 1, false);
    for (const [id, x, y, z, yaw, pitch, scale, roll] of draws) {
      const v = mesh(id);
      if (v) camera.draw(v, x, y, z, yaw, pitch, scale, roll);
    }
    renderer.present({ clear: rgb(sky?.mid ?? 0x9fc6e6), lens });
    return canvas;
  };
}

// A canvas that hands back the RGBA the software renderer puts into it.
export function pixelCanvas(width, height) {
  const canvas = { width, height, pixels: null, getContext: () => ({
    createImageData: (w, h) => ({ width: w, height: h, data: new Uint8ClampedArray(w * h * 4) }),
    putImageData: (image) => { canvas.pixels = image.data; },
  }) };
  return canvas;
}

// The take's frames, read line by line (a long take is hundreds of megabytes of draws).
export async function readFrames(take) {
  const frames = [];
  const lines = createInterface({ input: createReadStream(join(take, 'frames.jsonl')), crlfDelay: Infinity });
  for await (const line of lines) if (line.trim()) frames.push(JSON.parse(line));
  return frames;
}

// For each output frame at `fps`, the recorded frame up at its moment.
export function schedule(frames, fps) {
  if (!frames.length) return [];
  const t0 = frames[0].t, length = (frames.at(-1).t - t0) / 1000, out = [];
  for (let i = 0, k = 0; i < Math.max(1, Math.round(length * fps)); i++) {
    const at = t0 + (i * 1000) / fps;
    while (k + 1 < frames.length && frames[k + 1].t <= at) k++;
    out.push(k);
  }
  return out;
}

export async function bakeTake(take, { fps = 30, size = [1280, 720], out = take.replace(/\.raxrec\/?$/, '') + '-baked.mp4', log = console.log } = {}) {
  const [width, height] = size, frames = await readFrames(take), order = schedule(frames, fps);
  const meshes = new Map();
  const mesh = (id) => {
    if (!meshes.has(id)) meshes.set(id, null); // (filled below, before drawing: readFile is async)
    return meshes.get(id);
  };
  for (const f of frames) for (const [id] of f.draws) if (!meshes.has(id)) {
    const bytes = await readFile(join(take, 'meshes', `${id}.bin`)).catch(() => null);
    meshes.set(id, bytes && bytes.length >= 4 ? new Float32Array(bytes.buffer, bytes.byteOffset, bytes.length >> 2) : null);
  }
  const canvas = pixelCanvas(width, height), render = filmFrame(canvas, width, height);
  const ff = spawn('ffmpeg', ['-hide_banner', '-loglevel', 'error', '-y', '-f', 'rawvideo', '-pix_fmt', 'rgba', '-s', `${width}x${height}`,
    '-r', String(fps), '-i', 'pipe:0', '-c:v', 'libx264', '-preset', 'medium', '-crf', '16', '-pix_fmt', 'yuv420p', '-movflags', '+faststart', out],
    { stdio: ['pipe', 'ignore', 'inherit'] });
  const finished = once(ff, 'close');
  ff.stdin.on('error', () => {});
  const started = Date.now();
  try {
    for (let i = 0; i < order.length; i++) {
      render(frames[order[i]], mesh);
      if (frames[order[i]].overlay) paintOverlay(pixelRect(canvas.pixels, width, height), width, height, frames[order[i]].overlay); // (🎬 the fade, card and caption the page laid over it: film/overlay.mjs)
      await new Promise((resolve, reject) => ff.stdin.write(canvas.pixels, (err) => (err ? reject(err) : resolve())));
      if (i % (fps * 2) === 0) log(`baking ${i + 1}/${order.length} (from recorded frame ${order[i] + 1}/${frames.length})`);
    }
    ff.stdin.end();
    const [code] = await finished;
    if (code !== 0) throw Error(`ffmpeg exited with ${code}`);
  } finally { if (ff.exitCode === null) ff.kill(); }
  log(`baked ${order.length} frames at ${fps} fps from ${frames.length} recorded, in ${((Date.now() - started) / 1000).toFixed(1)} s → ${out}`);
  return { out, frames: order.length, recorded: frames.length };
}
