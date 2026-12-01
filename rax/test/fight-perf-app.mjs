// 🎞️ A fight, measured, in the AC Mac app: the Rax there is driven to the
// stage's pistol, picks it up (which starts the count, then the heads), and
// its frames are read every few seconds from window.raxFrames (stalls.mjs).
// No one has to respawn, find the gun and watch the counter by hand.
//   node rax/test/fight-perf-app.mjs [seconds=40] [--machine blueberry]
// Needs the app open on a Rax page (acin_app's door: toolchain/mcp/acin-app.mjs).
import { execFileSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';

const args = process.argv.slice(2);
const seconds = Number(args.find((a) => /^\d+$/.test(a))) || 40;
const machine = args.includes('--machine') ? args[args.indexOf('--machine') + 1] : null;
const door = fileURLToPath(new URL('../../toolchain/mcp/acin-app.mjs', import.meta.url));

// One short call into the page (a long one is cut off by the door), its `return` given back.
function page(js) {
  const out = execFileSync('node', [door, ...(machine ? ['--machine', machine] : []), 'eval', js], { encoding: 'utf8', timeout: 30000 });
  const reply = JSON.parse(out.slice(out.indexOf('{')));
  if (!reply.ok) throw new Error(reply.error || out);
  return reply.value;
}
// The Rax frame: the page itself, or the one under the prompt.
const RAX = `const w = window.rax ? window : [...document.querySelectorAll('iframe')].map((f) => { try { return f.contentWindow; } catch { return null; } }).find((x) => x?.rax);
if (!w) throw new Error('no rax on this page');`;

const start = page(`${RAX} const s = w.rax.state(); return { place: s.place, alive: s.you?.health > 0, holding: s.you?.holding, measuring: typeof w.raxFrames === 'function' };`);
console.log('start', start);
if (!start.measuring) throw new Error('this Rax has no raxFrames yet: reload it after the deploy');

if (!start.holding) {
  const got = page(`${RAX} const r = await Promise.race([w.rax.walkTo('Pistol'), new Promise((d) => setTimeout(() => d({ ok: false, error: 'took too long' }), 15000))]);
    if (!r.ok) return r; w.rax.look('Pistol'); await new Promise((d) => setTimeout(d, 400)); w.rax.use(); await new Promise((d) => setTimeout(d, 600)); return { ok: true, holding: w.rax.state().you?.holding };`);
  console.log('gun', got);
}

const rows = [];
for (let t = 0; t < seconds; t += 5) {
  const row = page(`${RAX} await new Promise((d) => setTimeout(d, 5000));
    const f = w.raxFrames(300, 25), s = w.rax.state(), parts = w.raxSections ? w.raxSections() : null;
    return { fps: f.fps, slow: f.slow, gap: f.gap, work: f.work, render: f.render, message: f.message, causes: f.causes, parts, holding: s.you?.holding || null, alive: s.you?.health > 0 };`);
  rows.push(row);
  console.log(`${String(t + 5).padStart(3)}s  fps ${String(row.fps).padStart(5)}  slow ${String(row.slow).padStart(3)}  gap p95 ${row.gap.p95} max ${row.gap.max}  work p50 ${row.work.p50} p95 ${row.work.p95}  render p95 ${row.render.p95}  msg max ${row.message.max}  ${row.holding ? 'armed' : ''}${row.alive ? '' : ' down'}  ${JSON.stringify(row.causes)}`);
  if (row.parts) console.log('      parts ms (eased / longest): ' + Object.entries(row.parts).map(([k, v]) => `${k} ${v.ms}/${v.longest}`).join('  '));
}
const worst = rows.reduce((a, b) => (b.fps < a.fps ? b : a), rows[0]);
console.log('\nworst window', JSON.stringify(worst));
