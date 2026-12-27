// 📼 A game taped and made into a video, end to end: a real page plays the
// Foundry loop on a private rax, the room tapes it (tapes.mjs), and
// film/game.mjs cuts the tape into an mp4, which is then looked at.
// RAX_CAPTURE=dir keeps the tape and the video. Needs Chrome on the card and ffmpeg.
import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import { once } from 'node:events';
import { copyFile, mkdir, mkdtemp, readdir, readFile, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { gunzipSync } from 'node:zlib';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const dir = await mkdtemp(join(tmpdir(), 'film-game-')), keep = process.env.RAX_CAPTURE, ROOM = 'foundry-zombies', W = 640, H = 360;
const wait = ms => new Promise(r => setTimeout(r, ms));
const app = createRaxServer({ stateDir: dir, defaultBowlMode: 'ice', listHandles: async () => ['moss'],
  verifyIdentity: async token => ({ handle: token, sub: 'test:' + token }), resolveHandleColors: async () => null });
let browser, killed = 0;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({ channel: 'chrome', headless: true, args: ['--enable-unsafe-webgpu', '--mute-audio'] });
  const page = await (await browser.newContext({ viewport: { width: W, height: H } })).newPage(), errors = [];
  page.on('pageerror', e => errors.push(e.message));
  await page.addInitScript(() => { window.acTOKEN = 'moss'; });
  await page.goto(`http://127.0.0.1:${app.server.address().port}/?room=${ROOM}`);
  await page.waitForFunction(() => window.rax?.state()?.you?.seated, null, { timeout: 60000 });
  await page.mouse.click(W / 2, H / 2);
  let m; for (let same = 0; same < 20; await wait(100)) { const now = app.rooms.get(ROOM)?.match; same = now && now === m ? same + 1 : 0; m = now; }
  const w = m.survival, seat = m.seats.findIndex(Boolean), body = () => m.seats[seat].player;
  m.damage = () => {};
  const look = (yaw, pitch = 0) => page.evaluate(at => window.rax.look(at), { yaw, pitch });
  // A zombie burst as a rocket of this player's would burst it: off the wave, and said to the room.
  const burst = z => { if (w.hit(z, { power: 99 })) { killed++; m.emit('gib', { seat: 0, zombie: true, attacker: seat, kind: 'shot', zone: 'torso', at: { x: z.x, y: z.y, z: z.z }, hit: { x: z.x, y: z.y, z: z.z }, dir: { x: 0, y: 0, z: 1 } }); } };

  for (let wave = 1; wave <= 5; wave++) {
    for (let i = 0; i < 200 && w.phase !== 'fight'; i++) await wait(100);
    assert.equal(w.phase, 'fight', 'wave ' + wave + ' began');
    // A turn and a walk, so there is a look and a path on the tape.
    const yaw = body().yaw;
    await page.keyboard.down('KeyW');
    for (let k = 1; k <= 6; k++) { await look(yaw + k * 25, -4); await wait(160); }
    await page.keyboard.up('KeyW');
    for (const z of w.foes.slice(0, 2)) burst(z); // two in one tick
    await wait(900);
    for (const z of [...w.foes]) { burst(z); await wait(250); }
    const gate = w.field.gates.find(g => g.wave === wave + 1);
    if (!gate) break;
    for (let i = 0; i < 100 && !w.field.open; i++) await wait(100);
    Object.assign(body(), { x: gate.x - gate.dx * 5, z: gate.z - gate.dz * 5, y: 1.7, vx: 0, vy: 0, vz: 0, onGround: true });
    await look(Math.atan2(gate.dx, gate.dz) * 180 / Math.PI); await wait(400);
    await page.keyboard.down('KeyW'); for (let i = 0; i < 240 && w.field.open; i++) await wait(50); await page.keyboard.up('KeyW');
    assert.ok(!w.field.open, 'through the door after wave ' + wave);
  }
  for (let i = 0; i < 100 && w.phase !== 'won'; i++) await wait(100);
  assert.equal(w.phase, 'won');
  await wait(1500);
  assert.deepEqual(errors, []);
  await browser.close(); browser = null;
  await app.close();

  // 📼 The tape: how the origin stood, and a body on the ticks between its frames.
  const name = (await readdir(join(dir, 'tapes'))).find(f => f.endsWith('.jsonl.gz')), tape = join(dir, 'tapes', name);
  const lines = gunzipSync(await readFile(tape)).toString().trim().split('\n').map(l => JSON.parse(l));
  assert.equal(lines[0].origin, 'ice');
  const frames = lines.slice(1), mids = frames.filter(f => f.mid?.[seat]?.length === 5).length;
  assert.ok(mids > frames.length * .9, `${mids} of ${frames.length} frames carry the tick between`);

  // 🎞️ The video.
  const out = join(dir, 'game.mp4');
  const said = execFileSync('node', [fileURLToPath(new URL('../film/game.mjs', import.meta.url)), tape, out, '--size', `${W}x${H}`, '--handle', 'moss', '--seat', String(seat)], { stdio: ['ignore', 'pipe', 'inherit'], timeout: 600000 }).toString().trim().split('\n').at(-1);
  const made = JSON.parse(said);
  console.log(said);
  assert.deepEqual(made.errors, []);
  assert.ok(made.sound, 'it has its sound');
  assert.deepEqual(made.rooms, ['FOUNDRY', 'FORGE', 'DEPOT', 'MILL', 'PRESS']);
  assert.ok(made.won && made.card.title === 'FOUNDRY CLEARED');
  assert.equal(made.kills, killed);
  assert.ok(made.card.lines[1].startsWith(killed + ' kills   0 deaths'), made.card.lines[1]);
  assert.ok(made.behind.shots >= 4 && made.behind.taken, 'the view stepped back for each room');
  assert.ok(made.slow, 'the last kill is slowed');
  assert.ok(made.lookOff.n > 20 && made.lookOff.median <= 2, 'the view is where the tape has it: ' + JSON.stringify(made.lookOff));
  assert.ok(made.topSpeed.shown <= made.topSpeed.taped + .01 && made.topSpeed.shown < 40, 'a door is a cut, not a dash: ' + JSON.stringify(made.topSpeed));
  const probe = JSON.parse(execFileSync('ffprobe', ['-v', 'error', '-show_entries', 'format=duration:stream=codec_type,width,height', '-of', 'json', out]).toString());
  assert.ok(Math.abs(probe.format.duration - made.seconds) < 1, `${probe.format.duration} s for ${made.seconds}`);
  assert.deepEqual(probe.streams.map(s => s.codec_type).sort(), ['audio', 'video']);
  assert.equal(probe.streams.find(s => s.width).width, W);
  // Its last second is the card: darker than the game, with the handle in lime on it.
  const frame = at => execFileSync('ffmpeg', ['-v', 'error', '-ss', String(at), '-i', out, '-frames:v', '1', '-f', 'rawvideo', '-pix_fmt', 'rgb24', '-'], { maxBuffer: 1 << 26 });
  const light = px => px.reduce((a, v) => a + v, 0) / px.length, lime = px => { let n = 0; for (let i = 0; i < px.length; i += 3) if (px[i] > 120 && px[i] < 200 && px[i + 1] > 215 && px[i + 2] < 110) n++; return n; };
  const game = frame(made.seconds - 9), card = frame(made.seconds - 1);
  assert.ok(light(card) < light(game) * .75, `the card ${light(card).toFixed(0)} is darker than the game ${light(game).toFixed(0)}`);
  assert.ok(lime(card) > 15 && lime(card) > lime(game) * 3, `the handle's lime on the card ${lime(card)}, in the game ${lime(game)}`);
  if (keep) { await mkdir(keep, { recursive: true }); await copyFile(tape, join(keep, name)); await copyFile(out, join(keep, 'game.mp4')); }
  console.log('A game taped and made into a video passed');
} finally {
  await browser?.close().catch(() => {});
  await app.close().catch(() => {});
  await rm(dir, { recursive: true, force: true });
}
process.exit(0);
