// Run one uploaded, data-only replay in a separate process so Oven stays responsive.
import { readFile, writeFile } from 'node:fs/promises';
import { join } from 'node:path';
import { spawn } from 'node:child_process';
import { once } from 'node:events';
import { demoCamera } from './rax-replay/demo-camera.mjs';
import { FILM_WIDTH, FILM_HEIGHT, REEL_WIDTH, REEL_HEIGHT, REEL_FPS, reelSoundtrack } from './rax-replay/reel-format.mjs';

const dir = process.argv[2];
const demo = JSON.parse(await readFile(join(dir, 'rax-demo.json'), 'utf8'));
const data = await readFile(join(dir, 'rax-models.bin'));
const audio = await readFile(join(dir, 'rax-audio.pcm'));
const finite = Number.isFinite;
const bounded = (v, max) => Number.isInteger(v) && v >= 0 && v <= max;
if (demo.version !== 1 || !(finite(demo.duration) && demo.duration > 0 && demo.duration <= 12) ||
    !bounded(demo.sampleRate, 192000) || demo.sampleRate < 8000 ||
    !Array.isArray(demo.frames) || demo.frames.length !== Math.ceil(demo.duration * REEL_FPS) ||
    !Array.isArray(demo.sizes) || demo.sizes.length > 65536 || !Array.isArray(demo.cuts) ||
    demo.cuts.length !== 2 || !demo.cuts.every(c => finite(c.at) && finite(c.offset) && c.rate > 0 && c.rate <= 4) ||
    !demo.sizes.every(n => bounded(n, 4000000) && n % 18 === 0) ||
    demo.sizes.reduce((n, size) => n + size * 4, 0) !== data.length ||
    audio.length % 4 || audio.length > demo.sampleRate * 4 * 12) throw Error('Invalid Rax replay');
const pcm = new Int16Array(audio.buffer, audio.byteOffset, audio.length / 2);
await writeFile(join(dir, 'mix.wav'), reelSoundtrack(demo, pcm));
const meshes = [];
let offset = data.byteOffset;
for (const size of demo.sizes) {
  meshes.push([meshes.length, new Float32Array(data.buffer, offset, size)]);
  offset += size * 4;
}
const commandsValid = list => Array.isArray(list) && list.length <= 32768 &&
  list.every(c => Array.isArray(c) && c.length <= 8 && bounded(c[0], meshes.length - 1) && c.every(finite));
const between = (x, min, max) => finite(x) && x >= min && x <= max;
const unit = x => x == null || between(x, 0, 1);
const lookValid = l => l == null || (typeof l === 'object' && between(l.scale, .001, 1000) &&
  between(l.time, 0, Number.MAX_SAFE_INTEGER) && between(l.focus, 0, 1e8) &&
  [l.bend, l.dof, l.glaze, l.scan, l.flight, l.idle, l.dither, l.radio?.delay, l.radio?.uneven].every(unit) &&
  (l.blur == null || (Array.isArray(l.blur) && l.blur.length === 2 && l.blur.every(x => between(x, -1, 1)))));
const pointValid = p => p && [p.x, p.y, p.z].every(finite);
if ((demo.dome != null && !(Array.isArray(demo.dome) && demo.dome.length <= 3 && demo.dome.every(id => bounded(id, meshes.length - 1)))) ||
    !commandsValid(demo.scenery) || !Array.isArray(demo.sky) || !demo.sky.every(finite) ||
    !demo.frames.every(f => commandsValid(f.actors) && pointValid(f.shot?.eye) && pointValid(f.shot?.aim) && lookValid(f.shot?.look) &&
      finite(f.zoom) && f.zoom > 0 && f.zoom <= 4)) throw Error('Invalid replay camera or mesh');
let pixels;
// CanvasScene writes the same RGBA image into a browser canvas or FFmpeg's pipe.
const canvas = { getContext: () => ({
  createImageData: (width, height) => ({ width, height, data: new Uint8ClampedArray(width * height * 4) }),
  putImageData: image => { pixels = image.data; },
}) };
const render = demoCamera(canvas);
const ff = spawn('ffmpeg', ['-hide_banner', '-loglevel', 'error', '-y', '-f', 'rawvideo', '-pix_fmt', 'rgba',
  '-s', FILM_WIDTH + 'x' + FILM_HEIGHT, '-r', String(REEL_FPS), '-i', 'pipe:0', '-i', join(dir, 'mix.wav'),
  '-vf', `scale=${REEL_WIDTH}:${REEL_HEIGHT}:flags=neighbor`,
  '-c:v', 'libx264', '-threads', '2', '-preset', 'veryfast', '-crf', '18', '-g', '15', '-pix_fmt', 'yuv420p',
  '-c:a', 'aac', '-b:a', '160k', '-movflags', '+faststart', join(dir, 'output.mp4')],
  { stdio: ['pipe', 'ignore', 'inherit'] });
const finished = once(ff, 'close');
ff.stdin.on('error', () => {}); // The write callback reports pipe failures.
try {
  for (let i = 0; i < demo.frames.length; i++) {
    render({ ...demo.frames[i], models: i ? [] : meshes, scenery: i ? null : demo.scenery, dome: i ? null : demo.dome, background: demo.sky });
    await new Promise((resolve, reject) => ff.stdin.write(pixels, err => err ? reject(err) : resolve()));
  }
  ff.stdin.end();
  const [code] = await finished;
  if (code !== 0) throw Error('FFmpeg exited with ' + code);
} finally { if (ff.exitCode === null) ff.kill(); }
