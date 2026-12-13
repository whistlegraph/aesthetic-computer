#!/usr/bin/env node
// ✂️🧱 Cut a box out of a running rax room, put a box into it, or undo either (cuts.mjs).
//   node rax/bin/cut.mjs                          the cuts standing in origin
//   node rax/bin/cut.mjs 0 4 -32 16 2 16          a box: its middle x y z, then its size w h d (metres)
//   node rax/bin/cut.mjs --warn 3 0 4 -32 16 2 16  warned for 3 seconds (10 unless said)
//   node rax/bin/cut.mjs --add 0 4 -20 6 0.4 6     put a box in (--color 8d9098: its colour, hex)
//   node rax/bin/cut.mjs --undo c1                 put cut c1 back, or take addition a2 out (--undo all: every one)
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
let adding = false, color;
let at = process.env.RAX_URL || 'https://aesthetic.computer/rax';
for (let i = 0; i < args.length; i++) {
  if (args[i] === '--warn') ask.warn = Number(args[++i]);
  else if (args[i] === '--undo') ask.undo = args[++i];
  else if (args[i] === '--add') adding = true;
  else if (args[i] === '--color') color = parseInt(args[++i], 16);
  else if (args[i] === '--room') ask.room = args[++i];
  else if (args[i] === '--at') at = args[++i];
  else numbers.push(Number(args[i]));
}
if (numbers.length && (numbers.length !== 6 || numbers.some((n) => !Number.isFinite(n)))) { console.error('cut.mjs [--warn s] [--room key] x y z w h d  |  --undo <id|all>'); process.exit(1); }
if (numbers.length) { const [x, y, z, w, h, d] = numbers; if (adding) ask.add = { x, y, z, w, h, d, ...(Number.isInteger(color) ? { color } : {}) }; else ask.box = { x, y, z, w, h, d }; }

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
const acting = ask.box || ask.add || ask.undo !== undefined;
const r = await fetch(at.replace(/\/$/, '') + '/cut', { method: acting ? 'POST' : 'GET', headers: { authorization: `Bearer ${token}`, ...(acting ? { 'content-type': 'application/json' } : {}) },
  ...(acting ? { body: JSON.stringify(ask) } : {}), signal: AbortSignal.timeout(15000) });
const out = await r.json().catch(() => ({ error: `the server answered ${r.status}` }));
if (!r.ok) { console.error(`✗ ${out.error || r.status}`); process.exit(1); }
if (out.made) console.log(`${ask.add ? '🧱' : '✂️'}  ${out.made.id}: ${ask.add ? 'stands' : 'gone'} in ${((out.made.at - out.tick) / out.hz).toFixed(1)} s from ${out.room}`);
if (out.removed) console.log(`↩︎  ${out.removed} put back`);
for (const c of out.cuts) console.log(`${c.id}  x ${c.xMin}…${c.xMax}  y ${c.yMin}…${c.yMax}  z ${c.zMin}…${c.zMax}  ${c.at <= out.tick ? 'cut' : `in ${((c.at - out.tick) / out.hz).toFixed(1)} s`}`);
for (const c of out.adds || []) console.log(`${c.id}  x ${c.xMin}…${c.xMax}  y ${c.yMin}…${c.yMax}  z ${c.zMin}…${c.zMax}  ${c.at <= out.tick ? 'added' : `in ${((c.at - out.tick) / out.hz).toFixed(1)} s`}`);
if (!out.cuts.length && !out.adds?.length) console.log(`no cuts or additions stand in ${out.room}`);
