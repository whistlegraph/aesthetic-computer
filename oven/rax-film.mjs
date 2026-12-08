// 🎞️ Rax film bakes: a take recorded by `rax/film/shoot.mjs --record` (a
// `.raxrec`: frames.jsonl and meshes/), uploaded as a gzipped tar, drawn
// again here frame by frame by rax's own software renderer at a steady rate
// (rax-film-worker.mjs → rax-replay/film-frame.mjs), and handed back as an
// mp4. Whatever rate the machine that shot it managed, the film comes out
// the same. One bake at a time; a job and its mp4 are kept a day.
// Client: `node rax/film/oven-bake.mjs <take.raxrec>`.
import { spawn, execFile } from 'node:child_process';
import { createWriteStream } from 'node:fs';
import fs from 'node:fs/promises';
import { tmpdir } from 'node:os';
import path from 'node:path';
import { Readable, Transform } from 'node:stream';
import { pipeline } from 'node:stream/promises';
import { fileURLToPath } from 'node:url';
import zlib from 'node:zlib';
import { randomBytes } from 'node:crypto';

const MAX_BUNDLE_BYTES = 256 * 1024 * 1024; // compressed upload
const MAX_EXTRACT_BYTES = 2 * 1024 * 1024 * 1024; // the take, unpacked
const BAKE_TIMEOUT_MS = 2 * 60 * 60 * 1000;
const JOB_TTL_MS = 24 * 60 * 60 * 1000;
const MAX_LOG_LINES = 1000;
const WORKER = fileURLToPath(new URL('./rax-film-worker.mjs', import.meta.url));
const jobs = new Map();
let active = null;

const log = (job, line) => {
  job.logs.push(`${new Date().toISOString().slice(11, 19)} ${line}`);
  if (job.logs.length > MAX_LOG_LINES) job.logs.splice(0, job.logs.length - MAX_LOG_LINES);
};
const tar = (args) => new Promise((resolve, reject) =>
  execFile('tar', args, { timeout: 120_000, maxBuffer: 64 * 1024 * 1024 }, (err, out) => (err ? reject(err) : resolve(out))));

// A take is frames.jsonl, meta.json and meshes/<n>.bin, under one top folder or none: nothing else is unpacked.
const allowed = (name) => /^(?:[\w.-]+\/)?(?:frames\.jsonl|meta\.json|meshes\/?|meshes\/\d+\.bin)$/.test(name.replace(/^\.\//, '')) || /^(?:\.\/)?[\w.-]+\/?$/.test(name);

async function unpack(job, bundle) {
  const tarPath = path.join(job.dir, 'take.tar');
  let seen = 0;
  const ceiling = new Transform({ transform(chunk, _e, cb) { seen += chunk.length; cb(seen > MAX_EXTRACT_BYTES ? Error('take unpacks past the limit') : null, chunk); } });
  await pipeline(Readable.from(bundle), zlib.createGunzip(), ceiling, createWriteStream(tarPath));
  const names = (await tar(['-tf', tarPath])).split('\n').filter(Boolean);
  for (const name of names) if (name.startsWith('/') || name.split('/').includes('..') || !allowed(name)) throw Error(`refusing take entry: ${name}`);
  for (const line of (await tar(['-tvf', tarPath])).split('\n')) if (line[0] === 'l' || line[0] === 'h') throw Error('refusing a link in the take');
  const take = path.join(job.dir, 'take');
  await fs.mkdir(take);
  await tar(['-xf', tarPath, '-C', take, '--no-same-owner']);
  await fs.rm(tarPath, { force: true });
  // (Under one top folder, the take is that folder.)
  const top = await fs.readdir(take);
  const root = top.includes('frames.jsonl') ? take : top.length === 1 ? path.join(take, top[0]) : take;
  await fs.access(path.join(root, 'frames.jsonl')).catch(() => { throw Error('no frames.jsonl in the take'); });
  log(job, `unpacked ${names.length} entries`);
  return root;
}

async function run(job, bundle) {
  active = job.id;
  try {
    job.status = 'unpacking';
    const take = await unpack(job, bundle);
    job.status = 'baking';
    const out = path.join(job.dir, `${job.name}.mp4`);
    const proc = spawn(process.execPath, [WORKER, take, out, String(job.fps), `${job.size[0]}x${job.size[1]}`], { stdio: ['ignore', 'pipe', 'pipe'] });
    job.proc = proc;
    for (const stream of [proc.stdout, proc.stderr]) {
      let rest = '';
      stream.on('data', (d) => {
        const lines = (rest + d).split('\n');
        rest = lines.pop();
        for (const l of lines) {
          if (!l.trim()) continue;
          log(job, l);
          const m = l.match(/baking (\d+)\/(\d+)/);
          if (m) job.percent = Math.round((100 * Number(m[1])) / Number(m[2]));
        }
      });
    }
    const alarm = setTimeout(() => proc.kill('SIGKILL'), BAKE_TIMEOUT_MS);
    const [code, signal] = await new Promise((resolve) => proc.on('close', (c, s) => resolve([c, s])));
    clearTimeout(alarm);
    job.proc = null;
    if (job.status === 'cancelled') return;
    if (code !== 0) throw Error(signal ? `the bake was stopped (${signal})` : `the bake exited ${code}`);
    job.mp4 = out;
    job.bytes = (await fs.stat(out)).size;
    job.status = 'success';
    job.percent = 100;
    await fs.rm(path.join(job.dir, 'take'), { recursive: true, force: true });
  } catch (error) {
    if (job.status !== 'cancelled') { job.status = 'failed'; job.error = error.message; log(job, `failed: ${error.message}`); }
  } finally {
    job.finished = Date.now();
    active = null;
  }
}

async function reap() {
  for (const [id, job] of jobs) if (job.finished && Date.now() - job.finished > JOB_TTL_MS) {
    jobs.delete(id);
    await fs.rm(job.dir, { recursive: true, force: true }).catch(() => {});
  }
}
setInterval(() => reap().catch(() => {}), 10 * 60 * 1000).unref();

export async function startRaxFilmBake(bundle, { name, fps, size } = {}) {
  const bad = (message, code = 'FILM_BAD_TAKE') => Object.assign(Error(message), { code });
  if (!bundle?.length) throw bad('empty upload: POST a gzipped tar of the .raxrec');
  if (active) throw Object.assign(bad(`a bake is already running (${active})`, 'FILM_BUSY'), { activeJobId: active });
  const f = Number(fps) || 30, [w, h] = String(size || '1280x720').split('x').map(Number);
  if (![24, 25, 30, 48, 50, 60].includes(f)) throw bad('fps must be 24, 25, 30, 48, 50 or 60');
  if (!(w >= 64 && h >= 64 && w <= 3840 && h <= 2160 && w % 2 === 0 && h % 2 === 0)) throw bad('size must be even, 64×64 to 3840×2160');
  const id = randomBytes(5).toString('hex');
  const job = { id, name: String(name || 'take').replace(/[^\w.-]/g, '').slice(0, 64) || 'take', fps: f, size: [w, h],
    status: 'queued', percent: 0, started: Date.now(), finished: null, logs: [], error: null, mp4: null, bytes: 0,
    dir: path.join(tmpdir(), `rax-film-${id}`) };
  await fs.mkdir(job.dir, { recursive: true });
  jobs.set(id, job);
  run(job, bundle);
  return summary(job);
}

const summary = (job, { logs = false } = {}) => ({ id: job.id, name: job.name, fps: job.fps, size: job.size, status: job.status,
  percent: job.percent, started: job.started, finished: job.finished, error: job.error, bytes: job.bytes, ...(logs ? { logs: job.logs } : {}) });
export const getRaxFilmBake = (id, opts) => (jobs.has(id) ? summary(jobs.get(id), opts) : null);
export const getRaxFilmBakes = () => ({ active, jobs: [...jobs.values()].map((j) => summary(j)) });
export const getRaxFilmMp4 = (id) => { const j = jobs.get(id); return j?.mp4 ? { path: j.mp4, name: `${j.name}.mp4` } : null; };
export function cancelRaxFilmBake(id) {
  const job = jobs.get(id);
  if (!job) return { ok: false, error: 'no such bake' };
  if (!['queued', 'unpacking', 'baking'].includes(job.status)) return { ok: false, error: `bake is ${job.status}` };
  job.status = 'cancelled';
  job.proc?.kill('SIGKILL');
  return { ok: true };
}
export const FILM_LIMITS = { MAX_BUNDLE_BYTES, MAX_EXTRACT_BYTES, BAKE_TIMEOUT_MS, JOB_TTL_MS };
