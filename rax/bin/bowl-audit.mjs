#!/usr/bin/env node
// 🔎 Have the running bowl audited for a while, and read what was seen (bowl-audit.mjs).
//   node rax/bin/bowl-audit.mjs               what the last audit saw
//   node rax/bin/bowl-audit.mjs 600           audit for 600 seconds (900 at the most), from now
//   node rax/bin/bowl-audit.mjs 0             end it
//   --json  as the server said it · --at <url>  another server (http://localhost:8891/rax)
// The audit only reads the bowl: which of its methods the server calls and
// how often, and which places in it the server writes straight into. The key
// is the keeper's AC session (~/.ac-token or AC_TOKEN); it is sent to the rax
// server only.
import { existsSync, readFileSync } from 'node:fs';
import { homedir } from 'node:os';
import { dirname, join } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const REPO = join(dirname(fileURLToPath(import.meta.url)), '..', '..');
const args = process.argv.slice(2);
let at = process.env.RAX_URL || 'https://aesthetic.computer/rax';
const i = args.indexOf('--at');
if (i >= 0) at = args.splice(i, 2)[1];
const json = args.includes('--json'), seconds = args.find((a) => /^\d+$/.test(a));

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
if (!token) { console.error('bowl-audit: no AC session (~/.ac-token); sign in with ac-login'); process.exit(1); }
const res = await fetch(`${at}/bowl-audit${seconds !== undefined ? `?seconds=${seconds}` : ''}`, { headers: { authorization: `Bearer ${token}`, 'cache-control': 'no-store' } });
const said = await res.json().catch(() => ({}));
if (!res.ok) { console.error(`bowl-audit: ${res.status} ${said.error || ''}`); process.exit(1); }
if (json) { console.log(JSON.stringify(said, null, 1)); process.exit(0); }
console.log(`🔎 bowl audit: ${said.running ? 'running' : 'not running'}${said.left ? `, ${said.left} s left` : ''} · ${said.seated} seated`);
const r = said.seen;
if (!r) { console.log('nothing seen yet (a report comes within five seconds of the start)'); process.exit(0); }
console.log(`seen ${r.ticks} ticks (${r.seconds} s), ${r.watched} of them watched for writes · a noting ${r.walkMs} ms (worst ${r.worstMs}), ${r.walksATick} a tick${r.tripped ? ` · ENDED ITSELF: ${r.tripped}` : ''}\n`);
console.log('called from outside the bowl         times   a tick   bytes (most)');
for (const [name, c] of Object.entries(r.calls)) console.log(`  ${name.padEnd(32)} ${String(c.times).padStart(7)} ${String(c.aTick).padStart(8)}   ${c.bytes} (${c.most})`);
console.log('\nwritten straight in                              watched ticks   times  (the same thing again)   an example');
for (const [path, w] of Object.entries(r.writes)) console.log(`  ${path.padEnd(46)} ${(Math.round(w.share * 1000) / 10 + '%').padStart(9)} ${String(w.times).padStart(8)}  ${String(w.same).padStart(8)}   ${w.example.path}: ${JSON.stringify(w.example.from)} → ${JSON.stringify(w.example.to)}`.slice(0, 230));
if (Object.keys(r.outside).length) { console.log('\nhangs on the bowl, the server\'s own'); for (const [key, o] of Object.entries(r.outside)) console.log(`  ${key.padEnd(24)} ${o.is}, ${o.why}`); }
console.log(`\nthe bowl calls out through: ${r.hooks.join(' ')}`);
