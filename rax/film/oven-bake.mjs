// 🍞 Bake a take on the oven: a film's recording (`shoot.mjs --record`, a
// .raxrec) sent to oven.aesthetic.computer/rax-film, drawn there frame by
// frame at a steady rate by rax's software renderer (oven/rax-film.mjs), and
// the mp4 brought back beside the take. `bake.mjs` does the same here.
//
//   node rax/film/oven-bake.mjs <take.raxrec> [--fps 30] [--size 1280x720] [--out take.mp4]
//
// OVEN_URL (default https://oven.aesthetic.computer); OS_BUILD_ADMIN_KEY, else
// the vault's oven/os-build-admin-key.txt (plain, then GPG). The key is never printed.
import { execFileSync } from 'node:child_process';
import { existsSync, readFileSync } from 'node:fs';
import { writeFile } from 'node:fs/promises';
import { basename, join } from 'node:path';
import { fileURLToPath } from 'node:url';

const REPO = fileURLToPath(new URL('../..', import.meta.url));
const OVEN = (process.env.OVEN_URL || 'https://oven.aesthetic.computer').replace(/\/$/, '');
const die = (message) => { console.error(`✕ ${message}`); process.exit(1); };

function adminKey() {
  if ((process.env.OS_BUILD_ADMIN_KEY || '').trim()) return process.env.OS_BUILD_ADMIN_KEY.trim();
  const plain = join(REPO, 'aesthetic-computer-vault', 'oven', 'os-build-admin-key.txt');
  if (existsSync(plain)) return readFileSync(plain, 'utf8').trim();
  if (existsSync(`${plain}.gpg`)) {
    try { return execFileSync('gpg', ['--pinentry-mode', 'loopback', '-d', `${plain}.gpg`], { stdio: ['inherit', 'pipe', 'ignore'], encoding: 'utf8' }).trim(); } catch {}
  }
  die('no oven admin key: set OS_BUILD_ADMIN_KEY, or unlock the vault (oven/os-build-admin-key.txt)');
}

const [given, ...flags] = process.argv.slice(2);
if (!given) die('usage: oven-bake.mjs <take.raxrec> [--fps 30] [--size 1280x720] [--out take.mp4]');
const opt = (name) => { const i = flags.indexOf(name); return i >= 0 ? flags[i + 1] : undefined; };
const take = given.replace(/\/$/, ''), name = basename(take).replace(/\.raxrec$/, '');
if (!existsSync(join(take, 'frames.jsonl'))) die(`${take} has no frames.jsonl: is it a .raxrec?`);
const out = opt('--out') || `${take.replace(/\.raxrec$/, '')}-oven.mp4`;
const headers = { Authorization: `Bearer ${adminKey()}` };
const ask = async (path, init = {}) => {
  const res = await fetch(`${OVEN}${path}`, { ...init, headers: { ...headers, ...(init.headers || {}) } });
  if (!res.ok) die(`${path}: ${res.status} ${(await res.text()).slice(0, 300)}`);
  return res;
};

const bundle = execFileSync('tar', ['-czf', '-', '-C', take, 'frames.jsonl', 'meshes', ...(existsSync(join(take, 'meta.json')) ? ['meta.json'] : [])], { maxBuffer: 512 * 1024 * 1024 });
console.log(`→ ${OVEN}/rax-film: ${name} (${(bundle.length / 1048576).toFixed(1)} MB)`);
const job = await (await ask('/rax-film', { method: 'POST', body: bundle, headers: { 'Content-Type': 'application/gzip',
  'x-film-name': name, 'x-film-fps': opt('--fps') || '30', 'x-film-size': opt('--size') || '1280x720' } })).json();
let last = '';
for (;;) {
  await new Promise((r) => setTimeout(r, 2000));
  const state = await (await ask(`/rax-film/${job.id}`)).json();
  const line = `${state.status} ${state.percent}%`;
  if (line !== last) { console.log(`· ${line}`); last = line; }
  if (state.status === 'success') break;
  if (['failed', 'cancelled'].includes(state.status)) die(`bake ${job.id} ${state.status}: ${state.error || ''}`);
}
await writeFile(out, Buffer.from(await (await ask(`/rax-film/${job.id}/mp4`)).arrayBuffer()));
console.log(`✓ ${out}`);
