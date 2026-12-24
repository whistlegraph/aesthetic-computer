#!/usr/bin/env node
// 👥 Name the box a shadow bowl runs on, and read how the two bowls compare (tape.mjs, shadow-box.mjs).
//   node rax/bin/bowl-shadow.mjs                                   the tape from the server, and the shadow's report
//   node rax/bin/bowl-shadow.mjs wss://kc.rax.ac/rax/shadow/tape   name the box: used from Origin's next birth
//   node rax/bin/bowl-shadow.mjs off                               no shadow: the tape ends now
//   --json  as said · --at <url>  another server (http://localhost:8891/rax)
// A bowl is taped from its birth or not at all: a box named while Origin is
// running is sent the next bowl, born when Origin has stood empty or the
// server starts. The key is the keeper's AC session (~/.ac-token or
// AC_TOKEN); it is sent to the rax server only, never to the box.
import { existsSync, readFileSync } from 'node:fs';
import { homedir } from 'node:os';
import { dirname, join } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const REPO = join(dirname(fileURLToPath(import.meta.url)), '..', '..');
const args = process.argv.slice(2);
let at = process.env.RAX_URL || 'https://aesthetic.computer/rax';
const i = args.indexOf('--at');
if (i >= 0) at = args.splice(i, 2)[1];
const json = args.includes('--json'), to = args.find((a) => a === 'off' || /^wss?:\/\//.test(a));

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
if (!token) { console.error('bowl-shadow: no AC session (~/.ac-token); sign in with ac-login'); process.exit(1); }
const res = await fetch(`${at}/bowl-shadow${to ? `?to=${encodeURIComponent(to)}` : ''}`, { headers: { authorization: `Bearer ${token}`, 'cache-control': 'no-store' } });
const said = await res.json().catch(() => ({}));
if (!res.ok) { console.error(`bowl-shadow: ${res.status} ${said.error || ''}`); process.exit(1); }
// The box's own report, from the box (it is open: numbers only).
let box = null;
if (said.to) try { box = await (await fetch(said.to.replace(/^ws/, 'http').replace(/\/tape$/, ''), { signal: AbortSignal.timeout(8000) })).json(); } catch (error) { box = { error: String(error.message || error) }; }
if (json) { console.log(JSON.stringify({ ...said, box }, null, 1)); process.exit(0); }
if (!said.to) { console.log(`👥 no shadow named · Origin ${said.born ? `running, ${said.seated} seated` : 'not running'}`); process.exit(0); }
console.log(`👥 shadow at ${said.to} · Origin ${said.born ? `running, ${said.seated} seated` : 'not running'}`);
const t = said.tape, l = said.link;
if (!t) console.log(said.born ? 'this bowl is not on tape: it was born before the box was named. The next one will be.' : 'Origin is not running: its next bowl will be on tape.');
else {
  console.log(`tape   ${t.ticks} ticks · ${t.calls} calls, ${t.writes} sets, ${t.asks} askings · ${Math.round(t.bytes / Math.max(1, t.ticks))} B a tick · recorder ${t.msATick} ms a tick (worst ${t.worstMs})${t.ended ? ` · ENDED: ${t.ended}` : ''}`);
  if (t.unfed.length) console.log(`       not sent (too large, or holding sockets): ${t.unfed.map(([k, n]) => `${k} ×${n}`).join(', ')}`);
  if (t.unsaid.length) console.log(`       could not be said: ${t.unsaid.map(([k, n]) => `${k} ×${n}`).join(', ')}`);
  console.log(`       the bowl asked: ${t.asked.map(([k, n]) => `${k} ×${n}`).join(', ') || 'nothing'}`);
}
if (l) console.log(`link   ${l.linked ? 'up' : 'DOWN'} · ${l.lines} lines made, the box has ${l.have}, ${l.held} held here (${Math.round(l.heldBytes / 1024)} KB) · ${l.connects} connection(s)${l.lost ? ` · LOST: ${l.lost}` : ''}`);
if (box?.error) console.log(`box    not reached: ${box.error}`);
else if (box) {
  console.log(`box    ${box.box} · ${box.born === l?.born ? 'this bowl' : `another bowl (${box.born})`} · tick ${box.tick ?? '–'} · ${box.msATick} ms a tick · last line ${box.agoMs == null ? 'never' : box.agoMs + ' ms ago'}`);
  console.log(`same   ${box.same ?? 0} of ${box.checks ?? 0} checks (one a second)${box.parted ? ` · FIRST PARTED at tick ${box.parted.tick}: ${box.parted.what.join(', ')}` : ''} · bodies apart now ${box.apartNowCm ?? 0} cm, worst ${box.worstCm ?? 0} cm`);
  for (const [name, map] of [['errors', box.errors], ['asked here and not there', box.strays], ['asked there and not here', box.missed]]) if (map && Object.keys(map).length) console.log(`       ${name}: ${Object.entries(map).map(([k, n]) => `${k} ×${n}`).join(', ')}`);
  if (box.unfed?.length) console.log(`       went without: ${box.unfed.join(', ')}`);
}
