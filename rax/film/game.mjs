// 📼 A co-op game back from its tape as an mp4, through the eyes of who played it.
//
//   node rax/film/game.mjs <tape.jsonl[.gz]> <out.mp4> [--from s] [--seconds s] [--size 1280x720] [--seat n] [--handle name]
//
// The production page plays the tape: a private rax seats the player by name,
// and the room's snapshots are the tape's instead of the match's. So the gun,
// the wave card, the calls and the zombies are drawn and heard as in the game.
// Runs in real time. The sound goes to the recording and never to a speaker.
import { once } from 'node:events';
import { execFileSync } from 'node:child_process';
import { existsSync, createWriteStream } from 'node:fs';
import { mkdtemp, readFile, rm } from 'node:fs/promises';
import http from 'node:http';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { pipeline } from 'node:stream/promises';
import { setTimeout as delay } from 'node:timers/promises';
import { gunzipSync } from 'node:zlib';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { handleColors } from '../handle-style.mjs';

const HZ = 60, LEAD = 1, TAIL = .8;
const [file, out, ...flags] = process.argv.slice(2);
if (!file || !out) { console.error('game.mjs <tape.jsonl[.gz]> <out.mp4> [--from s] [--seconds s] [--size WxH] [--seat n]'); process.exit(2); }
const flag = (name, or) => flags.includes('--' + name) ? flags[flags.indexOf('--' + name) + 1] : or;
const [W, H] = flag('size', '1280x720').split('x').map(Number);
const seat = Number(flag('seat', 0)), handle = flag('handle', 'jeffrey').replace(/^@/, '');

const raw = await readFile(file);
const lines = (raw[0] === 0x1f ? gunzipSync(raw) : raw).toString('utf8').trim().split('\n').map(l => JSON.parse(l));
const { room } = lines.shift();
const all = lines.filter(f => f.type === 'snapshot' && f.players?.[seat]);
const from = all[0].tick + Number(flag('from', 0)) * HZ;
const upTo = from + Number(flag('seconds', Infinity)) * HZ;
const tape = all.filter(f => f.tick >= from && f.tick <= upTo);
const first = tape[0].tick, last = tape.at(-1).tick;

// The tape has every other tick. Between two of its frames bodies are put
// halfway; the page does the rest.
const turn = (a, b, k) => a + ((b - a + 540) % 360 - 180) * k;
const between = (a, b, k) => {
  if (!a || !b || a.life !== b.life || a.alive !== b.alive || Math.hypot(b.x - a.x, b.z - a.z) > 2) return a;
  const v = { ...a };
  for (const at of ['x', 'y', 'z', 'vx', 'vy', 'vz', 'pitch']) if (Number.isFinite(a[at]) && Number.isFinite(b[at])) v[at] = a[at] + (b[at] - a[at]) * k;
  if (Number.isFinite(a.yaw) && Number.isFinite(b.yaw)) v.yaw = turn(a.yaw, b.yaw, k);
  return v;
};
let cursor = 0;
function frameAt(tick, live) { // the tape at `tick`, its clocks moved to the room's
  while (cursor < tape.length - 1 && tape[cursor + 1].tick <= tick) cursor++;
  const a = tape[cursor], b = tape[cursor + 1], shift = live - tick;
  const k = b && tick > a.tick ? (tick - a.tick) / (b.tick - a.tick) : 0;
  const later = o => o && { ...o, ...(o.born && { born: o.born + shift }) };
  const mixed = (list, other) => list.map(o => k ? between(o, other?.find(n => n.id === o.id), k) : o);
  return { ...a, tick: live, epoch: Date.now(),
    players: a.players.map((p, i) => k ? between(p, b.players[i], k) : p),
    rockets: mixed(a.rockets, b?.rockets).map(later),
    items: a.items.map(i => i.shotAt ? { ...i, shotAt: i.shotAt + shift } : i),
    events: a.events.map(e => ({ ...e, id: e.id + 1e6, tick: e.tick + shift, ...(e.rocket && { rocket: later(e.rocket) }) })),
    ...(a.survival && { survival: { ...a.survival, until: a.survival.until && a.survival.until + shift,
      foes: mixed(a.survival.foes, b?.survival.foes).map(z => z.wind ? { ...z, wind: { ...z.wind, start: z.wind.start + shift, end: z.wind.end + shift } } : z) } }) };
}

const dir = await mkdtemp(join(tmpdir(), 'rax-game-')), webm = join(dir, 'take.webm');
const app = createRaxServer({ stateDir: dir, listHandles: async () => [handle],
  verifyIdentity: async token => ({ handle: token, sub: `game-${token}` }), resolveHandleColors: handleColors });
await app.ready;
app.server.listen(0, '127.0.0.1');
await once(app.server, 'listening');
let landed; const taken = new Promise(ok => { landed = ok; });
const sink = http.createServer(async (req, res) => {
  res.setHeader('Access-Control-Allow-Origin', '*');
  if (req.method === 'POST') { await pipeline(req, createWriteStream(webm)); landed(); }
  res.end('ok');
}).listen(0, '127.0.0.1');
await once(sink, 'listening');

const browser = await chromium.launch({ ...(existsSync('/Applications/Google Chrome.app') && { channel: 'chrome' }), headless: true,
  args: ['--enable-unsafe-webgpu', '--mute-audio', '--autoplay-policy=no-user-gesture-required'] });
let failed = null;
try {
  const page = await (await browser.newContext({ viewport: { width: W, height: H }, bypassCSP: true })).newPage();
  const errors = new Set();
  page.on('pageerror', e => errors.add(e.message));
  await page.addInitScript(({ handle, look }) => {
    window.acTOKEN = handle;
    // 🔇 Whatever would reach a speaker goes to the recorder.
    const connect = AudioNode.prototype.connect;
    AudioNode.prototype.connect = function (to, ...rest) {
      if (!(to instanceof AudioDestinationNode)) return connect.call(this, to, ...rest);
      const c = this.context, tap = c.raxTap ??= c.createMediaStreamDestination?.();
      if (tap) (window.raxTaps ??= new Set()).add(tap);
      connect.call(this, tap || to, ...rest);
      return to;
    };
    // The look is the page's own, so it is turned by hand to the tape's.
    const heard = { tick: 0, at: 0 };
    window.WebSocket = class extends WebSocket {
      constructor(...a) {
        super(...a);
        this.addEventListener('message', e => {
          const t = typeof e.data === 'string' && e.data.startsWith('{"type":"snapshot"') && /"tick":(\d+)/.exec(e.data);
          if (t) { heard.tick = +t[1]; heard.at = performance.now(); }
        });
      }
    };
    const aim = () => {
      requestAnimationFrame(aim);
      if (!window.rax || !heard.tick || window.raxTapeShift === undefined) return;
      const i = Math.max(0, Math.min(look.length - 1.001, (heard.tick + Math.min(2, (performance.now() - heard.at) * .06) - window.raxTapeShift) / 2));
      const a = look[Math.floor(i)], b = look[Math.floor(i) + 1], k = i % 1;
      window.rax.look({ yaw: a[0] + ((b[0] - a[0] + 540) % 360 - 180) * k, pitch: a[1] + (b[1] - a[1]) * k });
    };
    requestAnimationFrame(aim);
  }, { handle, look: tape.map(f => [f.players[seat].yaw, f.players[seat].pitch]) });
  await page.goto(`http://127.0.0.1:${app.server.address().port}/?room=${room}`);
  const state = () => page.evaluate(() => window.rax?.state());
  let s; for (const end = Date.now() + 30000; Date.now() < end; await delay(100)) { s = await state(); if (s?.connected && s.you.seated && s.you.x !== null) break; }
  if (!s?.you.seated) throw Error('the page never took its seat');
  await page.mouse.click(W / 2, H / 2);

  // The page reconnects once as it loads, and an empty room is made anew: take the one it stays in.
  let match; for (let same = 0; same < 40; await delay(100)) { const now = app.rooms.get(room)?.match; same = now && now === match ? same + 1 : 0; match = now; }
  let start = Infinity;
  match.step = () => { match.tick++; };
  const real = match.snapshot.bind(match);
  match.snapshot = () => {
    const f = frameAt(match.tick < start ? first : Math.min(last, first + match.tick - start), match.tick);
    if (match.tick < start) f.events = [];
    f.acks = real().acks;
    return f;
  };
  await delay(3000); // (the first picture settles)
  start = match.tick + Math.round((LEAD + .3) * HZ);
  await page.evaluate(({ shift, size, sink }) => {
    window.raxTapeShift = shift;
    const canvas = [...document.querySelectorAll('canvas')].sort((a, b) => b.width * b.height - a.width * a.height)[0];
    const stream = canvas.captureStream(60);
    for (const tap of window.raxTaps || []) for (const t of tap.stream.getAudioTracks()) stream.addTrack(t);
    const type = ['video/mp4;codecs=avc1.640028,mp4a.40.2', 'video/webm;codecs=vp9,opus', 'video/webm'].find(t => MediaRecorder.isTypeSupported(t));
    const rec = new MediaRecorder(stream, { mimeType: type, videoBitsPerSecond: 16e6, audioBitsPerSecond: 192e3 }), parts = [];
    rec.ondataavailable = e => e.data.size && parts.push(e.data);
    rec.onstop = () => fetch(sink, { method: 'POST', body: new Blob(parts) });
    rec.start(1000);
    window.raxCut = () => rec.stop();
    let n = 0; const count = () => { n++; requestAnimationFrame(count); }; count();
    window.raxDrew = () => n;
    return console.log(type, canvas.width, canvas.height, stream.getTracks().length);
  }, { shift: start - first, sink: `http://127.0.0.1:${sink.address().port}/` });
  console.log('recording', { seconds: (last - first) / HZ, canvas: await page.evaluate(() => [...document.querySelectorAll('canvas')].map(c => [c.width, c.height])), taps: await page.evaluate(() => window.raxTaps?.size ?? 0) });
  const began = Date.now();
  while (match.tick < start + last - first + TAIL * HZ) {
    if (app.rooms.get(room)?.match !== match) throw Error('the page lost its room');
    await delay(50);
  }
  if (process.env.SHOT) await page.screenshot({ path: process.env.SHOT });
  const seconds = (Date.now() - began) / 1000, drew = await page.evaluate(() => window.raxDrew());
  await page.evaluate(() => window.raxCut());
  await Promise.race([taken, delay(60000).then(() => { throw Error('the recording never came back'); })]);
  console.log({ seconds, fps: +(drew / seconds).toFixed(1), errors: [...errors].slice(0, 5) });
  execFileSync('ffmpeg', ['-y', '-loglevel', 'error', '-i', webm, '-vf', `fps=60,scale=${W}:${H}:force_original_aspect_ratio=increase:flags=neighbor,crop=${W}:${H},fade=in:0:d=0.4,format=yuv420p`,
    '-c:v', 'libx264', '-preset', 'medium', '-crf', '18', '-c:a', 'aac', '-b:a', '192k', '-movflags', '+faststart', out], { stdio: 'inherit' });
} catch (e) { failed = e; }
await browser.close();
sink.close();
await app.close();
await rm(dir, { recursive: true, force: true });
if (failed) { console.error(failed); process.exit(1); }
process.exit(0);
