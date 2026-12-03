// 🪪 Does a release need lith's process restarted? (lith/release.sh)
//
// Caddy serves system/public straight from disk, so a commit that changes only
// files the server never loaded is live the moment it is checked out: a restart
// would only put the site into its start-up (~5 s, every request held) for
// nothing. lith has to start again when something it runs changed: a file in
// its import graph (lith/server.mjs and every function it loads at start-up,
// followed import by import, as rax-build.mjs does for rax), anything under
// the folders it is made of, or the list of site folders it reads once.
// (2026-12-03, @jeffrey: shorten the deploy.)
//
//   node lith/lith-build.mjs restart-reason <from> <to>
//     prints why lith must restart and exits 0, or prints nothing and exits 3.
import { execFileSync } from 'node:child_process';
import { readdirSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import { dirname, join, relative, resolve } from 'node:path';
import { serverFiles } from './rax-build.mjs';

const ROOT = resolve(dirname(fileURLToPath(import.meta.url)), '..');
// Folders lith (and its mail door and the rax builder beside it) are made of: any change is a restart.
const RUNS = /^(lith|shared|system\/backend|system\/netlify|system\/scripts)\/|^(system\/)?(package\.json|package-lock\.json|pnpm-lock\.yaml|pnpm-workspace\.yaml|\.npmrc)$|^private-products\.json$|^toolchain\/(private-products|pnpm-install)\.mjs$/;

export function lithFiles(root = ROOT) {
  const fnDir = join(root, 'system/netlify/functions');
  const entries = [join(root, 'lith/server.mjs'),
    ...readdirSync(fnDir).filter((f) => /\.(mjs|js)$/.test(f)).map((f) => join(fnDir, f))];
  const files = new Set();
  for (const entry of entries) for (const f of serverFiles(entry)) files.add(relative(root, f));
  return files;
}

export function restartReason(from, to, root = ROOT) {
  const git = (...a) => execFileSync('git', ['-C', root, ...a], { encoding: 'utf8', maxBuffer: 64 << 20 });
  const changed = git('diff', '--name-status', '--no-renames', from, to).split('\n').filter(Boolean).map((l) => l.split('\t'));
  if (!changed.length) return null;
  // (lith's own deploy scripts and notes run on the deploying Mac or in a shell, never in lith's process;
  // its Caddyfile and unit files are compared and reloaded by release.sh.)
  const run = changed.find(([, f]) => RUNS.test(f) &&
    f !== 'lith/lith-build.mjs' && !/^lith\/[^/]*\.(fish|sh|md)$/.test(f));
  if (run) return `${run[1]} is part of lith`;
  // (lith lists system/public's host-named folders once, at start-up (site-folders.mjs): one appearing or going needs it.)
  const folderOf = (f) => { const p = f.split('/'); return p.length >= 4 && p[0] === 'system' && p[1] === 'public' && /^[a-z0-9-]+(\.[a-z0-9-]+)+$/i.test(p[2]) ? p.slice(0, 3).join('/') : null; };
  const site = changed.find(([status, f]) => status !== 'M' && folderOf(f) &&
    !git('ls-tree', '--name-only', status === 'D' ? to : from, folderOf(f)).trim());
  if (site) return `${site[1].split('/').slice(0, 3).join('/')} is a ${site[0] === 'D' ? 'removed' : 'new'} site folder`;
  // (rax's own files are left to rax: in production it runs as its own process, which release.sh restarts alone when its build changed.)
  const graph = lithFiles(root);
  const loaded = changed.find(([, f]) => graph.has(f) && !f.startsWith('rax/'));
  if (loaded) return `${loaded[1]} is loaded by lith`;
  return null;
}

if (process.argv[1] === fileURLToPath(import.meta.url) && process.argv[2] === 'restart-reason') {
  const reason = restartReason(process.argv[3], process.argv[4]);
  if (reason) { console.log(reason); process.exit(0); }
  process.exit(3);
}
