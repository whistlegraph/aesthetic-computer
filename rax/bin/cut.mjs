#!/usr/bin/env node
// ✂️ Cut a box out of a running rax room, or put one back (cuts.mjs).
//   node rax/bin/cut.mjs                          the cuts standing in origin
//   node rax/bin/cut.mjs 0 4 -32 16 2 16          a box: its middle x y z, then its size w h d (metres)
//   node rax/bin/cut.mjs --warn 3 0 4 -32 16 2 16  warned for 3 seconds (10 unless said)
//   node rax/bin/cut.mjs --undo c1                 put cut c1 back (--undo all: every one)
//   --room <key>  another room · --at <url>  another server (http://localhost:8891/rax)
// The room is warned and sees the box cordoned off; then what is inside is
// gone for everyone, with no restart. The key is the keeper's AC session
// (~/.ac-token or AC_TOKEN); it is sent to the rax server only.
import { existsSync, readFileSync } from 'node:fs';
import { homedir } from 'node:os';
import { dirname, join } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const REPO = join(dirname(fileURLToPath(import.meta.url)), '..', '..');
const args = process.argv.slice(2), ask = {}, numbers = [];
let at = process.env.RAX_URL || 'https://aesthetic.computer/rax';
for (let i = 0; i < args.length; i++) {
  if (args[i] === '--warn') ask.warn = Number(args[++i]);
  else if (args[i] === '--undo') ask.undo = args[++i];
  else if (args[i] === '--room') ask.room = args[++i];
  else if (args[i] === '--at') at = args[++i];
  else numbers.push(Number(args[i]));
}
if (numbers.length && (numbers.length !== 6 || numbers.some((n) => !Number.isFinite(n)))) { console.error('cut.mjs [--warn s] [--room key] x y z w h d  |  --undo <id|all>'); process.exit(1); }
if (numbers.length) { const [x, y, z, w, h, d] = numbers; ask.box = { x, y, z, w, h, d }; }

async function acToken() {
  if (process.env.AC_TOKEN) return process.env.AC_TOKEN;
  const file = join(homedir(), '.ac-token');
  if (!existsSync(file)) return null;
  const record = JSON.parse(readFileSync(file, 'utf8'));
  if (!record.expires_at || Date.now() < record.expires_at - 60_000) return record.access_token;
  const { freshSession } = await import(pathToFileURL(join(REPO, 'shared', 'ac-token.mjs')).href);
  return (await freshSession({ file })).access_token;
}
const token = await acToken();
if (!token) { console.error('no AC session (~/.ac-token): sign in with ac-login'); process.exit(1); }
const acting = ask.box || ask.undo !== undefined;
const r = await fetch(at.replace(/\/$/, '') + '/cut', { method: acting ? 'POST' : 'GET', headers: { authorization: `Bearer ${token}`, ...(acting ? { 'content-type': 'application/json' } : {}) },
  ...(acting ? { body: JSON.stringify(ask) } : {}), signal: AbortSignal.timeout(15000) });
const out = await r.json().catch(() => ({ error: `the server answered ${r.status}` }));
if (!r.ok) { console.error(`✗ ${out.error || r.status}`); process.exit(1); }
if (out.made) console.log(`✂️  ${out.made.id}: gone in ${((out.made.at - out.tick) / out.hz).toFixed(1)} s from ${out.room}`);
if (out.removed) console.log(`↩︎  ${out.removed} put back`);
for (const c of out.cuts) console.log(`${c.id}  x ${c.xMin}…${c.xMax}  y ${c.yMin}…${c.yMax}  z ${c.zMin}…${c.zMax}  ${c.at <= out.tick ? 'cut' : `in ${((c.at - out.tick) / out.hz).toFixed(1)} s`}`);
if (!out.cuts.length) console.log(`no cuts stand in ${out.room}`);
