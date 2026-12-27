// 📼 A co-op game back from its tape as an mp4, through the eyes of who played it.
//
//   node rax/film/game.mjs <tape.jsonl[.gz]> <out.mp4> [--from s] [--seconds s] [--size 1280x720] [--seat n] [--handle name] [--raw] [--quick]
//
// The production page plays the tape: a private rax seats the player by name,
// and the room's snapshots are the tape's instead of the match's. So the gun,
// the wave card, the calls and the zombies are drawn and heard as in the game.
// Runs in real time. The sound goes to the recording and never to a speaker.
//
// It is cut as it is made (game-cut.mjs): it starts as the player first moves,
// shows the game and none of the machine's readings, evens out the body where
// its inputs came in clumps, steps back behind the body as each room is entered
// (with the room's name) and on a kill of two or more, slows the last kill, and
// ends on a card that says how it went. `--raw` is the take as it was played.
// Its last line out is what it made, as JSON.
import { once } from 'node:events';
import { execFileSync } from 'node:child_process';
import { existsSync, createWriteStream } from 'node:fs';
import { mkdtemp, readFile, rm, writeFile } from 'node:fs/promises';
import http from 'node:http';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { pipeline } from 'node:stream/promises';
import { setTimeout as delay } from 'node:timers/promises';
import { gunzipSync } from 'node:zlib';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { handleColors } from '../handle-style.mjs';
import { ownBody, evened, topSpeed, cutOf, titlePNG, cardPNG } from './game-cut.mjs';

const HZ = 60, LEAD = 1, TAIL = .8, IN = .3, SLOW = .5, CARD = 4; // (IN: s of the room standing still before the tape runs; SLOW: the last kill's speed; CARD: s the end card is up)
const [file, out, ...flags] = process.argv.slice(2);
if (!file || !out) { console.error('game.mjs <tape.jsonl[.gz]> <out.mp4> [--from s] [--seconds s] [--size WxH] [--seat n] [--handle name] [--raw]'); process.exit(2); }
const flag = (name, or) => flags.includes('--' + name) ? flags[flags.indexOf('--' + name) + 1] : or;
const [W, H] = flag('size', '1280x720').split('x').map(Number);
const seat = Number(flag('seat', 0)), handle = flag('handle', 'jeffrey').replace(/^@/, ''), plain = !flags.includes('--raw');

const raw = await readFile(file);
const lines = (raw[0] === 0x1f ? gunzipSync(raw) : raw).toString('utf8').trim().split('\n').map(l => JSON.parse(l));
const { room, origin = 'ice' } = lines.shift(); // (a tape from before `origin` was kept is from the empty ice)
const all = lines.filter(f => f.type === 'snapshot' && f.players?.[seat]);
const whole = plain ? cutOf(all, seat, { handle, room }) : null;
const from = all[0].tick + (flags.includes('--from') ? Number(flag('from')) * HZ : whole?.start ?? 0);
const upTo = from + Number(flag('seconds', Infinity)) * HZ;
const tape = all.filter(f => f.tick >= from && f.tick <= upTo);
const first = tape[0].tick, last = tape.at(-1).tick;
// (The cut is of what is shown: a part of a tape has its own first kill, its own end.)
const cut = plain ? { ...cutOf(tape, seat, { handle, room }), start: 0 } : null;
const taped = ownBody(tape, seat), own = plain ? evened(taped) : taped;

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
    players: a.players.map((p, i) => { const v = k ? between(p, b.players[i], k) : p, o = i === seat && own[Math.round(tick - first)]; return o ? { ...v, x: o.x, y: o.y, z: o.z, yaw: o.yaw, pitch: o.pitch } : v; }),
    rockets: mixed(a.rockets, b?.rockets).map(later),
    items: a.items.map(i => i.shotAt ? { ...i, shotAt: i.shotAt + shift } : i),
    events: a.events.map(e => ({ ...e, id: e.id + 1e6, tick: e.tick + shift, ...(e.rocket && { rocket: later(e.rocket) }) })),
    ...(a.survival && { survival: { ...a.survival, until: a.survival.until && a.survival.until + shift,
      foes: mixed(a.survival.foes, b?.survival.foes).map(z => z.wind ? { ...z, wind: { ...z.wind, start: z.wind.start + shift, end: z.wind.end + shift } } : z) } }) };
}

const dir = await mkdtemp(join(tmpdir(), 'rax-game-'));
const app = createRaxServer({ stateDir: dir, defaultBowlMode: origin, debugClock: 'film', // (a film's clock: the room can run slow, and a page that is busy drawing is not dropped)
  listHandles: async () => [handle],
  verifyIdentity: async token => ({ handle: token, sub: `game-${token}` }), resolveHandleColors: handleColors });
await app.ready;
app.server.listen(0, '127.0.0.1');
await once(app.server, 'listening');
const shot = { file: null, landed: null }; // the take being recorded: where it is written, and that it has come
const sink = http.createServer(async (req, res) => {
  res.setHeader('Access-Control-Allow-Origin', '*');
  if (req.method === 'POST') { await pipeline(req, createWriteStream(shot.file)); shot.landed(); }
  res.end('ok');
}).listen(0, '127.0.0.1');
await once(sink, 'listening');

const browser = await chromium.launch({ ...(existsSync('/Applications/Google Chrome.app') && { channel: 'chrome' }), headless: true,
  args: ['--enable-unsafe-webgpu', '--mute-audio', '--autoplay-policy=no-user-gesture-required'] });
let failed = null;
// 🎞️ One take of the tape, the room at `rate` of its speed, into `file`. A page draws what it can in real time: at half speed it has twice as long for every frame.
async function take(rate, file) {
// (A page that reconnects mid-take is given an empty room and the take is lost: it is taken again, three times at most.)
for (let go = 1; ; go++) { cursor = 0; shot.file = file; const taken = new Promise(ok => { shot.landed = ok; }); const context = await browser.newContext({ viewport: { width: W, height: H }, bypassCSP: true }); try {
  const page = await context.newPage();
  const errors = new Set();
  page.on('pageerror', e => errors.add(e.message));
  await page.addInitScript(({ handle, look, shots, plain }) => {
    window.acTOKEN = handle;
    window.raxForTape = plain;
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
          if (t) { heard.tick = +t[1]; heard.at = performance.now(); window.raxSocket = this; }
        });
      }
    };
    // ⏱️ The room's tick now, kept by this page's own clock and drawn gently to what it last heard: a snapshot that comes late does not hold the look still.
    let clock = null, was = 0, at = 0, back = 0;
    // 〰️ The look between two of the tape's: a curve through them that never swings past either (`look` is [tick, yaw, pitch]).
    const eased = (i, k, t) => {
      const p = n => look[Math.max(0, Math.min(look.length - 1, n))], [a, b] = [p(i), p(i + 1)], span = b[0] - a[0] || 1, u = (t - a[0]) / span;
      const slope = (m, n) => (p(n)[k] - p(m)[k]) / (p(n)[0] - p(m)[0] || 1), lean = (d, e) => d * e <= 0 ? 0 : 2 * d * e / (d + e);
      const d = slope(i, i + 1), m0 = lean(slope(i - 1, i), d) * span, m1 = lean(d, slope(i + 1, i + 2)) * span;
      return (2 * u ** 3 - 3 * u ** 2 + 1) * a[k] + (u ** 3 - 2 * u ** 2 + u) * m0 + (3 * u ** 2 - 2 * u ** 3) * b[k] + (u ** 3 - u ** 2) * m1;
    };
    const aim = () => {
      requestAnimationFrame(aim);
      if (!window.rax || !heard.tick || window.raxTapeShift === undefined) return;
      const now = performance.now(), per = .06 * (window.raxRate || 1), said = heard.tick + Math.min(6, (now - heard.at) * per);
      clock = clock === null || Math.abs(said - clock) > 8 ? said : clock + (now - was) * per + (said - clock - (now - was) * per) * .08;
      was = now;
      const t = Math.max(0, Math.min(look.at(-1)[0], clock - window.raxTapeShift));
      while (at < look.length - 2 && look[at + 1][0] <= t) at++;
      while (at > 0 && look[at][0] > t) at--;
      window.rax.look({ yaw: plain ? eased(at, 1, t) : look[at][1] + (look[at + 1][1] - look[at][1]) * (t - look[at][0]) / (look[at + 1][0] - look[at][0] || 1), pitch: eased(at, 2, t) });
      // 🎥 Behind the body for a shot, and through its eyes again after.
      const want = shots.find(s => t >= s[0] && t < s[1])?.[2] || 0;
      if (want !== back) { back = want; window.raxBehind = window.rax.camera(want); }
    };
    requestAnimationFrame(aim);
  }, { handle, plain, shots: cut?.shots || [], look: taped.map((p, t) => p.real && [t, p.yaw, p.pitch]).filter(Boolean) });
  await page.goto(`http://127.0.0.1:${app.server.address().port}/?room=${room}`);
  const state = () => page.evaluate(() => window.rax?.state());
  let s; for (const end = Date.now() + 30000; Date.now() < end; await delay(100)) { s = await state(); if (s?.connected && s.you.seated && s.you.x !== null) break; }
  if (!s?.you.seated) throw Error('the page never took its seat');
  await page.mouse.click(W / 2, H / 2);

  // The page reconnects once as it loads, and an empty room is made anew: take the one it stays in.
  let match; for (let same = 0; same < 40; await delay(100)) { const now = app.rooms.get(room)?.match; same = now && now === match ? same + 1 : 0; match = now; }
  if (rate !== 1) await page.evaluate(rate => { window.raxRate = rate; window.raxSocket.send(JSON.stringify({ type: 'debug-rate', rate })); }, rate);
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
    window.raxTapeShift = shift; // (the room's tick at which the tape's first frame is sent)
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
  }, { shift: start, sink: `http://127.0.0.1:${sink.address().port}/` });
  const rolled = match.tick; // (the take's second 0, near enough)
  console.error('recording', { seconds: (last - first) / HZ, canvas: await page.evaluate(() => [...document.querySelectorAll('canvas')].map(c => [c.width, c.height])), taps: await page.evaluate(() => window.raxTaps?.size ?? 0) });
  const began = Date.now(), off = [];
  while (match.tick < start + last - first + TAIL * HZ) {
    if (app.rooms.get(room)?.match !== match) throw Error('the page lost its room');
    // 🎯 Is the view where the tape has it? Its yaw beside the tape's at this tick, a few times a second.
    const t = match.tick - start;
    if (t > 0 && t < own.length) {
      const seen = await page.evaluate(() => window.rax.state().you.yaw);
      let least = 360; // (the nearest the tape's look comes to it over the ticks the asking took)
      for (let k = t - 4; k <= match.tick - start + 1; k++) if (own[k]) least = Math.min(least, Math.abs((seen - own[k].yaw + 540) % 360 - 180));
      off.push(least);
    }
    await delay(250);
  }
  if (process.env.SHOT) await page.screenshot({ path: process.env.SHOT });
  const seconds = (Date.now() - began) / 1000, drew = await page.evaluate(() => window.raxDrew());
  await page.evaluate(() => window.raxCut());
  await Promise.race([taken, delay(60000).then(() => { throw Error('the recording never came back'); })]);
  const behind = await page.evaluate(() => window.raxBehind ?? null);
  await context.close();
  // (`lead`: the second of the take at which the tape's first frame is sent.)
  return { file, rate, lead: (start - rolled) / HZ / rate, seconds, drew, off, behind, errors: [...errors].slice(0, 5) };
} catch (e) { await context.close(); if (go < 3 && /lost its room/.test(e.message)) { console.error('the page lost its room: taking it again'); continue; } throw e; } }
}
try {
  // 🔊 The sound is taken at the game's own speed. The picture is taken again at half of it and played back at twice that, so every sixtieth of a second has a frame of its own. `--quick` keeps the first take's picture.
  const heard = await take(1, join(dir, 'sound.webm')), seen = flags.includes('--quick') ? heard : await take(.5, join(dir, 'picture.webm'));
  const { off, behind } = seen, errors = [...new Set([...heard.errors, ...seen.errors])], seconds = seen.seconds * seen.rate, drew = seen.drew;
  // ✂️ The takes, cut. `tapeAt` is a tick's second in what is kept.
  const sound = execFileSync('ffprobe', ['-v', 'error', '-select_streams', 'a', '-show_entries', 'stream=index', '-of', 'csv=p=0', heard.file]).toString().trim() !== '';
  const tapeAt = tick => tick / HZ + IN, long = (last - first) / HZ + IN + TAIL;
  const inputs = ['-i', seen.file, '-i', heard.file], graph = [], say = n => n.toFixed(3);
  graph.push(`[0:v]trim=start=${say(Math.max(0, seen.lead - IN / seen.rate))},setpts=(PTS-STARTPTS)*${seen.rate},fps=60,scale=${W}:${H}:force_original_aspect_ratio=increase:flags=neighbor,crop=${W}:${H},fade=in:0:d=0.4[v0]`);
  if (sound) graph.push(`[1:a]atrim=start=${say(Math.max(0, heard.lead - IN))},asetpts=PTS-STARTPTS,aresample=48000[a0]`);
  let v = 'v0', a = 'a0', total = long;
  const lay = async (png, at, up, name) => { // words over the picture from `at` for `up` seconds, fading in and out
    const file = join(dir, name + '.png');
    await writeFile(file, png);
    inputs.push('-loop', '1', '-framerate', '60', '-t', say(up), '-i', file);
    const n = inputs.filter(f => f === '-i').length - 1;
    graph.push(`[${n}:v]format=rgba,fade=in:st=0:d=0.3:alpha=1,fade=out:st=${say(up - .4)}:d=0.4:alpha=1,setpts=PTS+${say(at)}/TB[w${n}]`, `[${v}][w${n}]overlay=eof_action=pass:enable='gte(t,${say(at)})'[o${n}]`);
    v = 'o' + n;
  };
  if (cut) {
    for (const [i, t] of cut.titles.entries()) if (tapeAt(t.at) + 2.6 < long) await lay(titlePNG(W, H, t), tapeAt(t.at), 2.6, 'title' + i);
    if (cut.slow) { // 🐢 the last kill at half speed, and its sound an octave down
      const [from, to] = cut.slow.map(tapeAt);
      graph.push(`[${v}]split=3[s1][s2][s3]`, `[s1]trim=end=${say(from)},setpts=PTS-STARTPTS[t1]`, `[s2]trim=${say(from)}:${say(to)},setpts=(PTS-STARTPTS)/${SLOW}[t2]`, `[s3]trim=start=${say(to)},setpts=PTS-STARTPTS[t3]`, '[t1][t2][t3]concat=n=3:v=1:a=0,fps=60[vs]');
      if (sound) graph.push(`[${a}]asplit=3[b1][b2][b3]`, `[b1]atrim=end=${say(from)},asetpts=PTS-STARTPTS[c1]`, `[b2]atrim=${say(from)}:${say(to)},asetpts=PTS-STARTPTS,asetrate=${48000 * SLOW},aresample=48000[c2]`, `[b3]atrim=start=${say(to)},asetpts=PTS-STARTPTS[c3]`, '[c1][c2][c3]concat=n=3:v=0:a=1[as]');
      v = 'vs'; a = 'as'; total += (to - from) * (1 / SLOW - 1);
    }
    graph.push(`[${v}]tpad=stop_mode=clone:stop_duration=${CARD}[vp]`); v = 'vp';
    await lay(cardPNG(W, H, cut.card), total - .3, CARD + .3, 'card');
    if (sound) { graph.push(`[${a}]apad=pad_dur=${CARD},afade=t=out:st=${say(total - .3)}:d=1.5[ap]`); a = 'ap'; }
    total += CARD;
  }
  graph.push(`[${v}]format=yuv420p[out]`);
  execFileSync('ffmpeg', ['-y', '-loglevel', 'error', ...inputs, '-filter_complex', graph.join(';'), '-map', '[out]', ...(sound ? ['-map', `[${a}]`, '-c:a', 'aac', '-b:a', '192k'] : []),
    '-t', say(total), '-c:v', 'libx264', '-preset', 'medium', '-crf', '18', '-movflags', '+faststart', out], { stdio: ['ignore', 'inherit', 'inherit'] });
  console.log(JSON.stringify({ out, seconds: +total.toFixed(2), played: +seconds.toFixed(1), fps: +Math.min(60, drew / seconds).toFixed(1), sound, errors, origin, takes: heard === seen ? 1 : 2,
    lookOff: off.length ? { median: +off.sort((a, b) => a - b)[off.length >> 1].toFixed(1), worst: +off.at(-1).toFixed(1), n: off.length } : null, // ° between the view and the tape's look
    ...(cut && { from: +((first - all[0].tick) / HZ).toFixed(1), rooms: cut.titles.map(t => t.title), behind: { shots: cut.shots.length, taken: behind?.ok ?? null }, slow: cut.slow?.map(t => +tapeAt(t).toFixed(2)) ?? null,
      card: cut.card, kills: cut.kills, won: cut.won, topSpeed: { taped: +topSpeed(taped).toFixed(1), shown: +topSpeed(own).toFixed(1) } }) }));
} catch (e) { failed = e; }
await browser.close();
sink.close();
await app.close();
await rm(dir, { recursive: true, force: true });
if (failed) { console.error(failed); process.exit(1); }
process.exit(0);
