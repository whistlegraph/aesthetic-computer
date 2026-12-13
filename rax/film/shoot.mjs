#!/usr/bin/env node
// 🎬 Shoot a film in rax.
//
//   node rax/film/shoot.mjs tower            a take of films/tower.mjs
//   node rax/film/shoot.mjs tower --open     …and open the camera page in Chrome
//
// It starts a private rax of its own (fresh state, a cast that signs in by
// name, no production data touched), waits for one camera page, runs the
// screenplay — actors here, camera and titles in the page — and writes
// out/<film>-<time>.mp4 beside the recording the page sends back.
import http from 'node:http';
import { once } from 'node:events';
import { mkdtemp, mkdir, readFile, writeFile, stat } from 'node:fs/promises';
import { existsSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve, dirname, basename } from 'node:path';
import { fileURLToPath } from 'node:url';
import { execFile, spawn } from 'node:child_process';
import { WebSocketServer } from 'ws';
import './regions.mjs'; // (🗺️ before the server: the film's hidden regions are up)
import { createRaxServer } from '../server.mjs';
import { handleColors } from '../handle-style.mjs';
import { attachSocketRoute } from '../../lith/socket-routing.mjs';
import { Actor } from './actor.mjs';
import { spoken } from './voices.mjs';
import { mixTake, stationURL } from './sound.mjs';
import { clock } from './clock.mjs';

const here = dirname(fileURLToPath(import.meta.url));
const sleep = (ms) => clock.sleep(ms); // (real, or the film's virtual clock when shot --offline)
const PAGE_MODULES = ['stage.mjs', 'camera.mjs', 'overlay.mjs', 'tape.mjs'];

// A film's own rax, with the routes the camera page needs.
export async function studio(film, { port = 0, out = resolve(here, 'out') } = {}) {
  const stateDir = await mkdtemp(join(tmpdir(), `rax-film-${film.name}-`));
  const app = createRaxServer({
    stateDir,
    listHandles: async () => film.handles || [],
    // The cast signs in by name: a token is the handle it plays.
    verifyIdentity: async (token) => ({ handle: token, sub: `film-${token}` }),
    debugClock: 'film', // ⏱️ (the director can slow the room's clock: ramp())
    // 🎨 A handle's colours are its own on aesthetic.computer; a film's `colors: { handle: [{ r, g, b }, …] }` (one more than the handle has letters) dresses one of its own.
    resolveHandleColors: async (handle) => film.colors?.[String(handle).toLowerCase()] ?? (film.offline ? null : handleColors(handle)),
  });
  await app.ready;
  await app.tower.change((t) => t.admit(film.handles || []));
  const takes = new Map(); // name → resolve(path)
  const server = http.createServer(async (req, res) => {
    const url = new URL(req.url, 'http://localhost');
    const module = /^\/film\/([a-z-]+\.mjs)$/.exec(url.pathname)?.[1];
    // 🎞️ The draw recorder (export/recorder.mjs), for a take with --record: served here, never by rax itself.
    if (req.method === 'GET' && url.pathname === '/film/recorder.mjs') {
      res.writeHead(200, { 'Content-Type': 'text/javascript', 'Cache-Control': 'no-store' }).end(await readFile(join(here, '../export/recorder.mjs')));
      return;
    }
    if (req.method === 'GET' && PAGE_MODULES.includes(module)) {
      res.writeHead(200, { 'Content-Type': 'text/javascript', 'Cache-Control': 'no-store' })
        .end(await readFile(join(here, module)));
      return;
    }
    if (req.method === 'POST' && url.pathname === '/film/take') {
      const name = (url.searchParams.get('name') || 'take').replace(/[^a-z0-9-]/gi, '');
      const parts = [];
      for await (const chunk of req) parts.push(chunk);
      await mkdir(out, { recursive: true });
      const path = join(out, `${name}.webm`);
      await writeFile(path, Buffer.concat(parts));
      res.writeHead(200).end('ok');
      takes.get(name)?.(path);
      return;
    }
    // 🔊 Where the camera and everyone stood, each frame of the take (stage.mjs): sound.mjs hears the take from it.
    if (req.method === 'POST' && url.pathname === '/film/blocking') {
      const name = (url.searchParams.get('name') || 'take').replace(/[^a-z0-9-]/gi, '');
      const parts = [];
      for await (const chunk of req) parts.push(chunk);
      await mkdir(out, { recursive: true });
      await writeFile(join(out, `${name}.blocking.json`), Buffer.concat(parts));
      res.writeHead(200).end('ok');
      return;
    }
    return app.handle(req, res);
  });
  app.attach(server);
  // The control line to the camera page: one page at a time.
  const wss = new WebSocketServer({ noServer: true });
  let page = null, state = { room: null, here: [], connected: false }, drewAt = 0, stalled = 0;
  const listeners = new Set();
  let frames = [], frameWaiter = null; // 🎞️ (offline: the stage sends each composed frame's pixels up this line)
  let synced = 0; // (sync: the count of questions to the page)
  attachSocketRoute(server, ['/film/control'], (req, socket, head) =>
    wss.handleUpgrade(req, socket, head, (ws) => {
      page?.close();
      page = ws;
      ws.on('message', (raw, isBinary) => {
        if (isBinary) { frames.push(Buffer.isBuffer(raw) ? raw : Buffer.from(raw)); frameWaiter?.(); return; }
        const d = JSON.parse(raw);
        if (d.op === 'state') {
          // A browser stops drawing a tab it thinks nobody can see; a take
          // with a hole in it is no take. Remember the longest stall.
          const now = Date.now();
          if (d.frames !== state.frames) drewAt = now;
          else if (drewAt) stalled = Math.max(stalled, now - drewAt);
          state = d;
        }
        if (d.op === 'note') console.log(`stage: ${d.text}`);
        for (const l of [...listeners]) if (l.test(d)) { listeners.delete(l); l.resolve(d); }
      });
      ws.on('close', () => { if (page === ws) page = null; });
    }));
  const heard = (test, ms, what) => new Promise((ok, fail) => {
    const l = { test, resolve: ok };
    listeners.add(l);
    setTimeout(() => listeners.delete(l) && fail(Error(`the camera page did not answer: ${what}`)), ms).unref?.();
  });
  const tell = (message) => {
    if (!page) throw Error('no camera page is connected');
    page.send(JSON.stringify(message));
  };
  server.listen(port, '127.0.0.1');
  await once(server, 'listening');
  const base = `http://127.0.0.1:${server.address().port}`;
  return {
    app, server, base, out, takes, tell, heard,
    state: () => state,
    stalled: () => stalled,
    watchStalls() { stalled = 0; drewAt = Date.now(); },
    pageURL: (room = 'lobby') => `${base}/?film=${film.name}&room=${room}`,
    // 🔒 Offline: the page is asked what tick it holds, and asked again until it holds `tick` (the room's, after a step), so a frame
    // is drawn of the room as stepped and not of the snapshot before: what the director told the page is in by then too (the line is ordered).
    // 🎞️ The stage sends its next composed frame (offline): answered once it knows, so a frame drawn after this is the one sent.
    async wantFrame(ms = 5000) {
      const n = ++synced, answer = heard((d) => d.op === 'framing' && d.n === n, ms, 'the camera page');
      tell({ op: 'frame', n });
      await answer;
    },
    async sync(tick, ms = 5000, want = null) {
      const started = Date.now();
      for (let n = ++synced; ; n = ++synced) {
        const answer = heard((d) => d.op === 'synced' && d.n === n, ms, 'the camera page');
        tell({ op: 'sync', n, ...(want ? { want } : {}) });
        const got = await answer;
        if (tick === null || got.tick === null || got.tick >= tick) return got.tick;
        if (Date.now() - started > ms) throw Error(`the camera page holds tick ${got.tick}, the room is at ${tick}`);
        await new Promise((r) => setTimeout(r, 2));
      }
    },
    // The latest frame the stage has sent since the last call (waits up to `ms` for one): offline, one is asked for a frame drawn.
    async nextFrame(ms = 10000) {
      if (!frames.length) await new Promise((ok, fail) => { frameWaiter = ok; setTimeout(() => fail(Error('no frame came from the camera page')), ms).unref?.(); });
      frameWaiter = null;
      const last = frames[frames.length - 1], extra = frames.length - 1;
      frames = [];
      return { frame: last, extra };
    },
    // 🎞️ Every frame's pixels the stage has sent since the last call, in order (waits up to `ms` for one): the fast take sends each frame it is asked for.
    async framesIn(ms = 10000) {
      if (!frames.length) await new Promise((ok, fail) => { frameWaiter = ok; setTimeout(() => fail(Error('no pixels came from the camera page')), ms).unref?.(); });
      frameWaiter = null;
      const all = frames;
      frames = [];
      return all;
    },
    connected: () => !!page,
    async close() { page?.close(); wss.close(); await app.close(); server.close(); },
  };
}

// What a screenplay's `direct` is handed: the cast, the camera, the titles.
export function director(film, set) {
  const actors = [];
  // 🔊 What the take hears, by the second from the roll: each line spoken and each cue (sound.mjs mixes them).
  const sound = { rolledAt: 0, rolledWall: 0, cues: [] }; // (rolledAt on the film's clock; rolledWall for the radio, recorded in wall time)
  let clockRate = 1; // ⏱️ (the room's clock as the director last set it: ramp())
  const since = () => (sound.rolledWall ? (clock.now() - sound.rolledAt) / 1000 : 0);
  // 🎨 Each speaker's handle colours, a letter each as AC keeps them (a film's own `colors` first, then aesthetic.computer's),
  // asked for once at the top so a line never waits on them: the subtitles are in them.
  const inks = new Map();
  const inksOf = (handle) => {
    const h = String(handle).toLowerCase();
    if (!inks.has(h)) inks.set(h, Promise.resolve(film.colors?.[h] ?? (film.offline ? null : handleColors(h)))
      .then((colors) => colors?.map(({ r, g, b }) => [r, g, b]) ?? null, () => null));
    return inks.get(h);
  };
  for (const h of film.handles || []) inksOf(h);
  const until = async (test, ms, what) => {
    const end = clock.now() + ms;
    while (!test()) {
      if (clock.now() > end) throw Error(`timed out waiting for ${what} (the camera page says ${JSON.stringify(set.state())})`);
      await sleep(50);
    }
  };
  const camera = {
    // Call a shot (camera.mjs lists them). The camera keeps it until the next.
    // (A film's `hand` lies under every shot: `{ shake, float }` for a camera held by hand all through.)
    shot: (shot, { cut = true } = {}) => set.tell({ op: 'shot', shot: { within: 7.6, ...film.hand, ...shot }, cut }),
    // Go to black, and (given a room) move the camera page there and wait for it.
    async cut(room, { seconds = 0.25 } = {}) {
      set.tell({ op: 'fade', to: 1, seconds });
      await sleep(seconds * 1000 + 60);
      if (room && set.state().room !== room) {
        set.tell({ op: 'room', room });
        await until(() => set.state().room === room && set.state().connected, 8000, `the camera in ${room}`);
      }
    },
    open: (seconds = 0.35) => set.tell({ op: 'fade', to: 0, seconds }),
    // Wait until the camera's room shows this handle.
    sees: (handle) => until(() => set.state().here.includes(handle.toLowerCase()), 8000, `@${handle} in view`),
  };
  return {
    camera,
    // Bring a handle on: in `room`, standing at [x, z], facing a bearing.
    async cast(handle, { room = 'lobby', at = null, facing = null } = {}) {
      const actor = new Actor({ base: set.base, handle });
      actors.push(actor);
      // 🐇 Every jump is heard (sound.mjs: a "hup" from the mouth and the push off the ground from the feet), as rax plays one for a body leaving the ground.
      const jump = actor.jump.bind(actor);
      actor.jump = () => { sound.cues.push({ t: since(), kind: 'jump', who: actor.handle }); jump(); };
      await actor.enter(room);
      if (at || facing !== null) {
        // The director sets a mark by hand: the stage is ours.
        const body = set.app.rooms.get(room).match.seats[actor.seat].player;
        if (at) Object.assign(body, { x: at[0], z: at[1] });
        if (facing !== null) body.yaw = actor.control.yaw = facing;
        await sleep(120);
      }
      actor.body = () => set.app.rooms.get(room).match.seats[actor.seat].player;
      return actor;
    },
    // 🛗 An actor rides and the camera rides with them: the page travels the
    // same distance in the same car. Resolves when the car has stopped.
    async ride(actor, to) {
      const trip = await actor.ride(to);
      set.tell({ op: 'room', room: actor.room, ride: trip });
      await until(() => set.state().room === actor.room && set.state().connected, 8000, 'the camera in the car');
      await sleep(300);
      await until(() => !set.state().riding, 15000, 'the car to stop');
      return trip;
    },
    wait: (seconds) => sleep(seconds * 1000),
    // ⏱️ Slow motion, in the world itself: the room's clock (server.mjs, debugClock 'film') eased from where it
    // is to `to` (1 is real time, 0.25 a quarter speed) over `seconds`, stepped twenty times a second. Every
    // body and splash slows; the camera, whose hands are real, keeps its own time. sound.mjs plays the room's
    // sounds on the room's clock.
    async ramp(to, seconds = 0.4) {
      const from = clockRate, steps = Math.max(1, Math.round(seconds * 20)), say = actors.find((a) => a.ws);
      for (let i = 1; i <= steps; i++) {
        const k = i / steps, e = k * k * (3 - 2 * k), r = Math.round((from + (to - from) * e) * 1000) / 1000;
        say?.send({ type: 'debug-rate', rate: r });
        sound.cues.push({ t: since(), kind: 'rate', rate: r });
        if (i < steps) await sleep((seconds * 1000) / steps);
      }
      clockRate = to;
    },
    fade: async (to, seconds = 0.4) => { set.tell({ op: 'fade', to, seconds }); await sleep(seconds * 1000); },
    async card(title, sub = '', seconds = 2.5) { set.tell({ op: 'card', title, sub, seconds }); await sleep(seconds * 1000); },
    // 🟥🟩🟦 The rax mark, typed on as the game draws it (overlay.mjs paintMark), with a line under it.
    async mark(sub = '', seconds = 3) { set.tell({ op: 'card', title: 'rax', mark: true, titleMark: film.titleMark, sub, seconds }); await sleep(seconds * 1000); },
    caption: (text, seconds = 0) => set.tell({ op: 'caption', text, seconds }),
    // 🗣️ An actor says one of the film's lines (voices.mjs made it before the shoot): the words go up as a
    // subtitle, their mouth moves with the voice, the voice plays from where they stand (sound.mjs), and
    // the director waits it out.
    async line(actor, text, caption = text) {
      const colors = await inksOf(actor.handle);
      const clip = spoken(film, actor.handle, text);
      sound.cues.push({ t: since(), kind: 'line', who: actor.handle, text, key: clip.key, seconds: clip.seconds });
      // (💬 the stage puts the words where the voice is, under that face, in that handle's colours, each letter lighting as the mouth says it)
      if (caption) set.tell({ op: 'caption', text: caption, seconds: clip.seconds + 0.25, who: actor.handle, colors, mouth: clip.mouth, words: clip.words });
      set.tell({ op: 'speak', who: actor.handle, mouth: clip.mouth }); // 👄 (their jaw moves with it on the camera page)
      await sleep(clip.seconds * 1000);
    },
    // 💥 A sound the world makes, here and now, at an actor (sound.mjs knows 'splash', and 'scream': rax's
    // own fall scream from their mouth, held until their next splash). A scream opens their mouth wide.
    wristOpen(actor, open = true) {
      set.tell({ op: 'wrist', who: actor.handle, action: open ? 'open' : 'close', metadata: sound.radioNow?.() });
      if (open && !sound.cues.some(c => c.who === actor.handle && c.kind === 'radio-level'))
        sound.cues.push({ t: since(), kind: 'radio-level', who: actor.handle, level: 0 });
    },
    async wristTap(actor, button, seconds = .48) {
      const who = actor.handle;
      const send = (action, extra) => set.tell({ op: 'wrist', who, action, ...extra });
      send('aim', { button, ms: seconds * 1000 });
      await sleep((seconds + .12) * 1000);
      send('touch');
      await sleep(180);
      const pressed = set.heard(d => d.op === 'wrist-pressed' && d.who === who, 2500, button);
      send('lift');
      const hit = await pressed;
      if (hit.button !== button) throw Error('Wrist hit ' + hit.button + ' while tapping ' + button);
      sound.cues.push({ t: hit.contact, kind: 'tap', who, button, volume: hit.volume, level: hit.level });
      sound.cues.push({ t: hit.released, kind: 'radio-level', who, level: hit.level });
      await sleep(150);
    },
    cue(kind, actor = null) {
      sound.cues.push({ t: since(), kind, who: actor?.handle ?? null });
      if (actor && (kind === 'scream' || kind === 'underwaterCry')) set.tell({ op: 'speak', who: actor.handle, mouth: '3444444344444443'.repeat(8) });
      if (actor && (kind === 'splash' || kind === 'breath')) set.tell({ op: 'speak', who: actor.handle, mouth: '0' });
    },
    // 👁️ The fall screen: `hud({ crosshair })` puts a body's crosshair in the middle of the frame;
    // `flash(seconds)` whites the frame out and lets it go (a hit).
    hud: ({ crosshair = false } = {}) => set.tell({ op: 'hud', crosshair }),
    flash: (seconds = 0.35) => set.tell({ op: 'flash', seconds }),
    // `unseen(actor)` stops drawing an actor while the camera looks out of their eyes; `unseen(actor, false)` brings them back.
    unseen: (actor, on = true) => set.tell({ op: 'unseen', who: actor.handle, on }),
    // 🌦️ The sky from now on, in place of Los Angeles's: { rain, snow, cloud (0–1), wind, gust (m/s), from (bearing) }. Call again to change it mid-take.
    weather: (w) => set.tell({ op: 'weather', weather: w }),
    // 🏷️ Names over heads and bikes: tags(false) takes them off; tags(true, 2) draws each of their pixels two HUD pixels wide.
    tags: (on = true, scale = film.tagScale || 1) => set.tell({ op: 'tags', on, scale }),
    counter: (from, to, { seconds = 1.6, label = '', hold = 1.5 } = {}) => set.tell({ op: 'counter', from, to, seconds, label, hold }),
    async roll() {
      const rolling = set.heard((d) => d.op === 'rolling', 5000, 'roll');
      set.tell({ op: 'roll', yuv: !!set.yuv, size: film.size || [1280, 720], fps: film.fps || 60, bitrate: film.bitrate, take: set.take, look: film.look, captions: film.captions, offline: !!set.offline, lazy: !!set.lazy, ring: !!set.ring, noPixels: process.env.RAX_FILM_NO_PIXELS === '1' });
      const answer = await rolling;
      sound.rolledAt = clock.now();
      sound.rolledWall = Date.now();
      return answer;
    },
    actors,
    sound,
  };
}

// 📻 A station, live, into a file from now until stop(): what a carrier's wrist plays through the take
// (sound.mjs). The file runs up to `stoppedAt`, so the roll is found counting back from its end (its
// first bytes land late and in a burst, while it is filling up).
function listen(url, file, onWave) {
  const ffmpeg = existsSync('/opt/homebrew/bin/ffmpeg') ? '/opt/homebrew/bin/ffmpeg' : 'ffmpeg';
  const child = spawn(ffmpeg, ['-y', '-loglevel', 'error', '-i', url, '-c', 'copy', '-f', 'mp3', file,
    '-vn', '-ar', '8000', '-ac', '2', '-f', 's16le', 'pipe:3'], { stdio: ['pipe', 'ignore', 'pipe', 'pipe'] });
  const radio = { file, firstAt: 0, error: '' };
  let samples = Buffer.alloc(0), wave = null, revision = 0;
  child.stdio[3].on('data', bytes => {
    samples = Buffer.concat([samples, bytes]);
    while (samples.length >= 2048) {
      const channels = [[], []];
      for (let ear=0; ear<2; ear++) for (let bin=0; bin<32; bin++) {
        let low=0, high=0;
        for (let j=0; j<16; j++) {
          const v = samples.readInt16LE(4*(bin*16+j)+2*ear);
          low=Math.min(low,v); high=Math.max(high,v);
        }
        channels[ear].push(Math.round(15*high/32768), Math.round(15*low/32768));
      }
      wave = { channels, revision: ++revision }; samples=samples.subarray(2048);
    }
  });
  const waveTimer = setInterval(() => { if (wave) onWave?.(wave); }, 100);
  // What was on: the station's own now-playing (rax's /radio-now), kept with the take for its credits.
  fetch(url.replace(/\/([a-z0-9-]+)\.mp3$/, '/radio-now/$1')).then((r) => r.json()).then((now) => { radio.now = now; }, () => {});
  child.stderr.on('data', (d) => { radio.error += d; });
  const poll = setInterval(async () => { if (!radio.firstAt) try { if ((await stat(file)).size > 0) radio.firstAt = Date.now(); } catch {} }, 40);
  radio.cancel = () => { clearInterval(poll); clearInterval(waveTimer); if (child.exitCode == null && !child.killed) child.kill(); };
  radio.stop = async () => {
    clearInterval(poll); clearInterval(waveTimer);
    const gone = once(child, 'exit');
    try { child.stdin.end('q'); } catch {}
    await Promise.race([gone, sleep(4000)]);
    if (child.exitCode === null) child.kill('SIGKILL');
    radio.stoppedAt = Date.now();
    if (!radio.firstAt) throw Error(`the station sent nothing (${url}): ${radio.error.trim()}`);
    return radio;
  };
  return radio;
}

const transcode = (webm, mp4, fps) => new Promise((ok, fail) => {
  const ffmpeg = existsSync('/opt/homebrew/bin/ffmpeg') ? '/opt/homebrew/bin/ffmpeg' : 'ffmpeg';
  execFile(ffmpeg, ['-y', '-loglevel', 'error', '-i', webm, '-r', String(fps), '-c:v', 'libx264', '-preset', 'slow',
    '-crf', '15', '-pix_fmt', 'yuv420p', '-movflags', '+faststart', '-an', mp4], (error, _o, stderr) =>
    error ? fail(Error(stderr || error.message)) : ok(mp4));
});

// 📷 A camera page of our own (--chrome): Chrome driven by Playwright, so a
// take needs no hand at a keyboard. On Linux it runs in a window (put it in a
// private display: `xvfb-run -a -s "-screen 0 1920x1080x24"`), because a
// headless Linux Chrome has no GPU. `cache` is a directory of what the page
// would fetch from aesthetic.computer (index.json: { url: file }), for a box
// that cannot reach it; anything else from there is left unanswered.
export async function cameraPage(url, { size = [1280, 720], cache = null, record = null, hour = null, offline = false, log }) {
  const { chromium } = await import('playwright');
  const linux = process.platform === 'linux';
  // (RAX_FILM_HEADLESS=1: a box with no display and no GPU, like the oven. Playwright's own Chromium, headless, drawing
  // WebGL2 through SwiftShader in software: slow, so shoot with --capture small and --record, and bake the take.)
  const headless = process.env.RAX_FILM_HEADLESS === '1';
  // 🪟 On a screen, the window is the film's size only when that fits: a vertical film is taller than any Mac's screen, and the page
  // showed its top-left corner (2026-12-12, @jeffrey: "the viewport is always messed up when I'm looking at them"). The page itself stays
  // the film's size (the viewport is emulated, the recording untouched); what is shown is the page scaled by `fit` to the screen.
  let fit = 1;
  if (!offline && !headless && process.platform === 'darwin') {
    try {
      const { execSync } = await import('node:child_process');
      const [, , sw, sh] = execSync(`osascript -e 'tell application "Finder" to get bounds of window of desktop'`, { encoding: 'utf8', timeout: 5000 }).trim().split(/,\s*/).map(Number);
      if (sw > 0 && sh > 0) fit = Math.min(1, (sh - 160) / size[1], (sw - 40) / size[0]);
    } catch {}
  }
  // 🎞️ Offline: Chrome's headless shell under frame control (HeadlessExperimental.beginFrame): the page's clock is virtual and a frame
  // is drawn only when asked for, so a box with no GPU (WebGL2 through SwiftShader) draws the same frames as one with, just slower.
  // The headless shell has no frame control on macOS (it traps on the first frame, SwiftShader or not, 2026-12-12), so on a Mac the
  // offline take runs in Chrome itself, headless, on the GPU: the page's clock is still virtual and advanced a frame at a time, and each
  // frame is asked of the stage (op 'frame') once the clock stands at it; the display's own frames in between draw the same still room.
  // On Linux RAX_FILM_OFFLINE_GPU=1 keeps frame control but draws on a GPU through Vulkan (not yet tried).
  const byFrame = offline && process.platform !== 'darwin', gpu = !!process.env.RAX_FILM_OFFLINE_GPU;
  const browser = await chromium.launch(offline && byFrame ? { headless: true,
    args: ['--enable-begin-frame-control', '--run-all-compositor-stages-before-draw', '--disable-new-content-rendering-timeout', '--disable-threaded-animation', '--disable-threaded-scrolling', '--disable-checker-imaging',
      ...(gpu ? ['--enable-gpu', ...(linux ? ['--enable-features=Vulkan', '--use-vulkan=native', '--use-angle=vulkan'] : [])] : ['--use-angle=swiftshader', '--enable-unsafe-swiftshader']),
      '--ignore-gpu-blocklist', '--autoplay-policy=no-user-gesture-required', '--disable-background-timer-throttling', '--disable-renderer-backgrounding', ...(process.env.RAX_FILM_CHROME_ARGS || '').split(' ').filter(Boolean)] }
  : offline ? { channel: 'chrome', headless: true,
    args: ['--enable-unsafe-webgpu', '--ignore-gpu-blocklist', '--autoplay-policy=no-user-gesture-required', '--disable-background-timer-throttling', '--disable-renderer-backgrounding', ...(process.env.RAX_FILM_CHROME_ARGS || '').split(' ').filter(Boolean)] }
  : headless ? { headless: true,
    args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist', '--autoplay-policy=no-user-gesture-required', '--disable-background-timer-throttling', '--disable-renderer-backgrounding'] }
  : { channel: 'chrome', headless: false,
    args: ['--enable-unsafe-webgpu', `--window-size=${Math.round(size[0] * fit)},${Math.round(size[1] * fit) + 120}`, '--disable-background-timer-throttling', '--disable-renderer-backgrounding', '--autoplay-policy=no-user-gesture-required',
      ...(linux ? ['--enable-gpu', '--ignore-gpu-blocklist', '--enable-features=Vulkan', '--use-vulkan=native', '--use-angle=vulkan'] : [])] });
  const page = await browser.newPage({ viewport: { width: size[0], height: size[1] } });
  if (offline) await page.addInitScript(() => { window.raxFrameControl = true; (function f(t) { window.raxFrameTime = t; requestAnimationFrame(f); })(0); }); // (stage.mjs: finish the card's work inside the frame, so no poll of it burns the virtual clock)
  page.on('pageerror', (e) => log(`camera page error: ${e.message}`));
  if (process.env.RAX_FILM_CONSOLE) page.on('console', (m) => { if (m.type() === 'error' || m.type() === 'warning') log(`camera page ${m.type()}: ${m.text().slice(0, 400)}`); });
  // 🌞 A film's `hour` (0–24, Los Angeles, as sky.mjs keeps it): the page's clock is moved on to that hour today, so a take shot at night can be lit by day. Only the page's Date.now moves; frames and physics keep their own time.
  if (hour != null) {
    const la = Object.fromEntries(new Intl.DateTimeFormat('en-US', { timeZone: 'America/Los_Angeles', hourCycle: 'h23', hour: 'numeric', minute: 'numeric' }).formatToParts(new Date()).map((p) => [p.type, Number(p.value)]));
    const shift = ((((hour - la.hour - la.minute / 60) % 24) + 24) % 24) * 3600000;
    await page.addInitScript((shift) => { const now = Date.now.bind(Date); Date.now = () => now() + shift; }, shift);
  }
  if (cache) {
    const plain = (url) => { try { return decodeURI(url); } catch { return url; } }; // (a browser sends `|` as %7C)
    const index = Object.fromEntries(Object.entries(JSON.parse(await readFile(join(cache, 'index.json'), 'utf8'))).map(([url, file]) => [plain(url), file]));
    await page.route(/^https:\/\/(user\.)?aesthetic\.computer\//, async (route) => {
      const file = index[plain(route.request().url())];
      if (!file) return route.fulfill({ status: 404, body: '' });
      const body = await readFile(join(cache, file));
      return route.fulfill({ status: 200, body, headers: { 'Access-Control-Allow-Origin': '*', 'Content-Type': file.endsWith('.png') ? 'image/png' : 'application/json' } });
    });
  }
  // 🎞️ --record: every frame's draws, camera and sky, written as they come (export/recorder.mjs).
  if (record) {
    const { createWriteStream } = await import('node:fs');
    await mkdir(join(record, 'meshes'), { recursive: true });
    const frames = createWriteStream(join(record, 'frames.jsonl'));
    let count = 0, models = 0;
    await page.exposeFunction('raxRecord', async (chunk) => {
      for (const m of chunk.fresh) { await writeFile(join(record, 'meshes', `${m.id}.bin`), Buffer.from(m.floats, 'base64')); models++; }
      frames.write(JSON.stringify({ ...chunk, fresh: undefined }) + '\n');
      count++;
    });
    browser.record = {
      start: () => page.evaluate(async () => { (window.__rec ||= (await import('/film/recorder.mjs')).installRecorder((c) => window.raxRecord(c))).start(); }),
      stop: async () => {
        await page.evaluate(() => window.__rec?.stop());
        await new Promise((r) => setTimeout(r, 500));
        await new Promise((r) => frames.end(r));
        await writeFile(join(record, 'meta.json'), JSON.stringify({ frames: count, models, size, at: new Date().toISOString() }, null, 1));
        log(`recorded ${count} frames, ${models} models → ${record}`);
      },
    };
  }
  await page.goto(url);
  if (fit < 1) { await page.evaluate((k) => { const h = document.documentElement; h.style.transformOrigin = '0 0'; h.style.transform = `scale(${k})`; }, fit); log(`camera page shown at ${Math.round(fit * 100)}% to fit the screen (the film is drawn at ${size[0]}x${size[1]})`); }
  if (record) await page.evaluate(async () => { window.__rec = (await import('/film/recorder.mjs')).installRecorder((c) => window.raxRecord(c)); });
  browser.page = page;
  if (offline) { browser.cdp = await page.context().newCDPSession(page); browser.byFrame = byFrame; }
  return browser;
}

export async function shoot(name, { open = false, chrome = false, offline = false, cache = null, record = false, capture = null, size = null, look = undefined, captions = undefined, port = 8798, log = console.log } = {}) {
  if (offline) chrome = true;
  const film = { ...(await import(`./films/${name}.mjs`)).default };
  // (`size`: shoot the film at another frame than its own, e.g. 1080x1920 for a vertical Short; the take is named for it.)
  if (size) { film.size = size; film.name = `${film.name}-${size.join('x')}`; }
  if (look !== undefined) film.look = look === 'none' ? null : look; // (--look tape, or --look none for a clean take of a film that has one)
  if (captions !== undefined) film.captions = captions; // (--captions words: only the word being said is up, as it is said; --captions line, the whole line, the default)
  const set = await studio(film, { port });
  set.take = `${film.name}-${new Date().toISOString().replace(/[-:]/g, '').slice(0, 15)}`;
  const d = director(film, set);
  try {
    await film.set?.({ app: set.app, tower: set.app.tower, store: set.app.store });
    // 📻 The station on the carrier's wrist, recording from well before the roll (it takes a while to fill).
    const station = film.radio && stationURL(film.radio.station);
    if (station) { await mkdir(set.out, { recursive: true }); d.radio = listen(station, join(set.out, `${set.take}.radio.mp3`), wave => {
      if (set.connected()) set.tell({ op: 'radio-wave', who: film.radio.who, wave });
    }); d.sound.radioNow = () => d.radio.now; }
    const url = set.pageURL(film.room || 'lobby');
    log(`camera page → ${url}`);
    // A window of its own, so the page is in front and drawing.
    if (open) spawn('open', ['-na', 'Google Chrome', '--args', '--new-window', url], { stdio: 'ignore', detached: true }).unref();
    // (`capture`: the camera page smaller than the film, so a machine with no GPU draws it faster and records more frames a second; a bake draws them again at the film's size.)
    if (chrome) d.browser = await cameraPage(url, { size: capture || film.size, hour: film.hour ?? null, cache, log, offline, record: record ? join(set.out, `${set.take}.raxrec`) : null });
    // 🎞️ Record from the roll to the wrap, as the picture is.
    if (d.browser?.record) { const roll = d.roll; d.roll = async () => { await roll(); await d.browser.record.start(); }; }
    const end = Date.now() + 120000;
    // Up means connected, visible and drawing: a hidden tab films nothing.
    let drawn = -1, told = false;
    for (;;) {
      const st = set.state();
      if (offline && set.connected() && st.connected) break; // (under frame control nothing is drawn until asked)
      if (set.connected() && st.connected && !st.hidden && st.frames > drawn && drawn >= 0) break;
      if (set.connected() && st.hidden && !told) { told = true; log('the camera page is hidden: bring its Chrome tab to the front'); }
      if (set.connected() && st.connected) drawn = st.frames ?? drawn;
      if (Date.now() > end) throw Error('no visible camera page arrived (open the URL above in a Chrome tab and keep it in front)');
      await sleep(300);
    }
    log('camera is up; action');
    if (film.tagScale) d.tags(true); // (names over heads at the film's own size from the first frame)
    const uploaded = new Promise((ok) => set.takes.set(set.take, ok));
    set.watchStalls();
    let mp4, stall = 0, radio;
    if (offline) {
      mp4 = await offlineTake(film, set, d, { log });
      radio = await d.radio?.stop();
      await d.browser?.record?.stop();
      set.tell({ op: 'wrap' });
      const answer = await set.heard((m) => m.op === 'uploaded', 60000, 'the take');
      if (!answer.ok) throw Error(`the take did not upload: ${answer.error || 'refused'}`);
    } else {
      await film.direct(d);
      stall = set.stalled();
      radio = await d.radio?.stop();
      await d.browser?.record?.stop();
      set.tell({ op: 'wrap' });
      const answer = await set.heard((m) => m.op === 'uploaded', 60000, 'the take');
      if (!answer.ok) throw Error(`the take did not upload: ${answer.error || 'refused'}`);
      const webm = await uploaded;
      mp4 = await transcode(webm, webm.replace(/\.webm$/, '.mp4'), film.fps || 60);
    }
    if (stall > 600) throw Error(`the camera page stopped drawing for ${(stall / 1000).toFixed(1)} s (keep its Chrome window visible and in front); the broken take is ${mp4}`);
    // 🔊 A film with lines, a radio or cues is heard as well as seen (sound.mjs; run it again on the take to remix).
    if (film.lines?.length || radio || d.sound.cues.length) {
      await writeFile(mp4.replace(/\.mp4$/, '.sound.json'), JSON.stringify({
        film: film.name, blocking: `${set.take}.blocking.json`, cues: d.sound.cues,
        radio: radio && { file: basename(radio.file), who: film.radio.who, station, now: radio.now || null, rolled: offline ? (clock.now() - d.sound.rolledAt) / 1000 : (radio.stoppedAt - d.sound.rolledWall) / 1000 },
      }, null, 1));
      await mixTake(mp4, { log });
    }
    log(`take → ${mp4}`);
    return mp4;
  } finally {
    d.radio?.cancel();
    for (const a of d.actors) a.leave();
    await d.browser?.close();
    await set.close();
  }
}


// 🎞️ A take shot offline: the film's clock is virtual (clock.mjs), the room's clock steps by request (server.mjs
// app.clock), the camera page is under frame control, and every frame is asked for in turn: the director and the
// actors move, each actor sends one command a room tick, the room ticks, the page's clock advances a frame and the
// page draws it, the stage sends its composed pixels up the control line and ffmpeg writes them into the film.
// However long a frame takes to draw, the film comes out at the film's rate, the same on any machine.
async function offlineTake(film, set, d, { log }) {
  const fps = film.fps || 60, dt = 1000 / fps, [W, H] = film.size || [1280, 720], cdp = d.browser.cdp, byFrame = d.browser.byFrame;
  const ffmpeg = existsSync('/opt/homebrew/bin/ffmpeg') ? '/opt/homebrew/bin/ffmpeg' : 'ffmpeg';
  const mp4 = join(set.out, `${set.take}.mp4`);
  await mkdir(set.out, { recursive: true });
  clock.virtual = true;
  set.offline = true;
  set.app.clock.stepping(true);
  await cdp.send('Emulation.setVirtualTimePolicy', { policy: 'pause' });
  let encoder = null, written = 0, missed = 0, extra = 0, done = false, failure = null, stepsRun = 0, frames = 0;
  const ringOn = process.env.RAX_FILM_RING !== '0';
  set.ring = ringOn; set.lazy = ringOn && !byFrame; set.yuv = ringOn && process.env.RAX_FILM_YUV !== '0'; // (yuv: RAX_FILM_YUV=0 reads RGBA back) // (the roll tells the stage: film/stage.mjs)
  const spent = { room: 0, sync: 0, clock: 0, draw: 0, frame: 0, encode: 0 }; // (ms in each part of a frame, for the log)
  const lap = (() => { let at = Date.now(); return (part) => { const now = Date.now(); spent[part] += now - at; at = now; }; })();
  // 🕰️ The page's clock is steered, not trusted: each frame's budget is what brings it to frames × dt, read back from the page itself (a poll on the card can still spend virtual time).
  const pageNow = async () => (await cdp.send('Runtime.evaluate', { expression: 'performance.now()', returnByValue: true })).result.value;
  const pageStart = await pageNow();
  let drift = 0;
  // 🎟️ A frame's timestamp (what requestAnimationFrame hands the page, which the client keeps as `now`) is wall time under frame control unless told: it is told the page's own clock,
  // in Chrome's ticks, found once from a frame stamped with a known tick (ticks must only go forward, so the stamp is a little past Chrome's clock now).
  let lastTicks = 0, ticksOrigin = 0;
  if (byFrame) {
    await cdp.send('Performance.enable');
    const ticksNow = async () => (await cdp.send('Performance.getMetrics')).metrics.find((m) => m.name === 'Timestamp').value * 1000;
    lastTicks = (await ticksNow()) + 30;
    await cdp.send('HeadlessExperimental.beginFrame', { frameTimeTicks: lastTicks, interval: dt });
    ticksOrigin = lastTicks - (await cdp.send('Runtime.evaluate', { expression: 'window.raxFrameTime', returnByValue: true })).result.value;
  }
  const frameTicks = (pageTime) => (lastTicks = Math.max(lastTicks + 0.001, ticksOrigin + pageTime));
  // Without frame control the clock is run to the frame and the stage asked for one; the display's next frame draws it (immersive.mjs hands the page's clock to the frame).
  const budgetSpent = () => new Promise((ok) => cdp.once('Emulation.virtualTimeBudgetExpired', ok));
  const toFrame = async (pageTime) => {
    if (byFrame) {
      await cdp.send('Emulation.setVirtualTimePolicy', { policy: 'advance', budget: Math.max(0.5, pageTime - (await pageNow())) });
      await set.wantFrame();
      await cdp.send('HeadlessExperimental.beginFrame', { frameTimeTicks: frameTicks(pageTime), interval: dt });
    } else {
      const budget = pageTime - (await pageNow());
      if (budget > 0) { const spent = budgetSpent(); await cdp.send('Emulation.setVirtualTimePolicy', { policy: 'advance', budget }); await spent; }
      await set.wantFrame();
    }
  };
  const started = Date.now();
  const roll = d.roll;
  let rollHold = null; // (while the stage rolls the room stands: no film time passes unrecorded)
  // 🎚️ RAX_FILM_ENCODER: slow (x264, the default off macOS), medium (x264, the default on a Mac, where x264 at slow is what keeps the take waiting), or vt (the Mac's own hardware h264).
  const encoderName = process.env.RAX_FILM_ENCODER || (process.platform === 'darwin' ? 'medium' : 'slow');
  const encoderArgs = { slow: ['-c:v', 'libx264', '-preset', 'slow', '-crf', '15'], medium: ['-c:v', 'libx264', '-preset', 'medium', '-crf', '15'],
    vt: ['-c:v', 'h264_videotoolbox', '-q:v', '80', '-profile:v', 'high'] }[encoderName];
  if (!encoderArgs) throw Error(`RAX_FILM_ENCODER: no encoder called ${encoderName} (slow, medium or vt)`);
  d.roll = async () => {
    let release;
    rollHold = new Promise((ok) => { release = ok; });
    const rolled = await roll().finally(() => { rollHold = null; release(); });
    const yuv = !!rolled?.yuv; // (the stage says which: a take without the tape look comes up RGBA)
    log(`offline: frames come up as ${yuv ? 'yuv420p' : 'rgba'}; encoder ${encoderName}`);
    encoder = spawn(ffmpeg, ['-y', '-loglevel', 'error', '-f', 'rawvideo', '-pix_fmt', yuv ? 'yuv420p' : 'rgba', '-s', `${W}x${H}`, '-r', String(fps), '-i', '-',
      ...encoderArgs, '-pix_fmt', 'yuv420p', '-movflags', process.env.RAX_FILM_FRAGMENTS ? '+frag_keyframe+empty_moov' : '+faststart', '-an', mp4], { stdio: ['pipe', 'ignore', 'pipe'] });
    let err = '';
    encoder.stderr.on('data', (c) => { err += c; });
    encoder.on('close', (code) => { if (code) failure ||= Error(`ffmpeg: ${err.trim() || code}`); });
    return rolled;
  };
  film.direct(d).then(() => { done = true; }, (e) => { failure = e; done = true; });
  // 🐕 A take that stops drawing says which step it is waiting on (wall time: the film's clock may be the thing that stopped).
  let at = 'start', seenFrames = -1;
  // 🔎 The first time, the page's JavaScript is paused to say where it is: no answer means the page is not running script (its GPU or compositor is the one stuck).
  let probed = false;
  const probe = () => {
    probed = true;
    let answered = false;
    cdp.on('Debugger.paused', (e) => {
      answered = true;
      log(`  stuck in the page at: ${e.callFrames.slice(0, 8).map((f) => `${f.functionName || '(anonymous)'} ${f.url.split('/').pop().split('?')[0]}:${f.location.lineNumber + 1}`).join(' < ')}`);
      cdp.send('Debugger.resume').catch(() => {});
    });
    cdp.send('Debugger.enable').then(() => cdp.send('Debugger.pause')).catch((e) => log(`  stuck probe: ${e.message}`));
    setTimeout(() => { if (!answered) log('  stuck probe: the page did not pause in 5 s (no script is running: the GPU or the compositor is what waits)'); }, 5000).unref?.();
  };
  const watchdog = setInterval(() => {
    if (frames === seenFrames) {
      log(`  stuck: frame ${frames} (${written} written) waiting on ${at} for 20 s`);
      cdp.send('Runtime.evaluate', { expression: 'JSON.stringify(window.raxFrameWhy?.() ?? null)', returnByValue: true, timeout: 3000 })
        .then((r) => log(`  the page: ${r.result.value}`), () => {});
      if (!probed) probe();
    }
    seenFrames = frames;
  }, 20000);
  watchdog.unref?.();
  // 🎞️ The fast take (2026-12-13; RAX_FILM_RING=0 runs the one before): one question a frame, and the pixels come up behind it.
  // On a Mac the page draws a film frame only when it is asked for, once its clock stands at the frame's time and the room's tick
  // has come (film/stage.mjs, raxFrameHold): the clock's budget and the ask go out together and the page answers 'framed' when it
  // has drawn. Under frame control (Linux) the ask rides on the sync, then the clock's budget and the frame. Either way the frame
  // leaves the GPU through the tape's readback ring (tape.mjs) without waiting, and a writer puts the pixels into ffmpeg in order.
  // (and the pump stays at most LAG frames ahead of what ffmpeg has taken: frames waiting on the line wait in the page's memory, 3 MB each)
  const LAG = 8;
  let lastT = pageStart, asked = 0, stopAt = null, caughtUp = null;
  const writing = (async () => {
    if (!ringOn) return;
    while (process.env.RAX_FILM_NO_PIXELS !== '1' && (stopAt === null || written < stopAt)) {
      const all = await set.framesIn(stopAt === null ? 2000 : 30000).catch((e) => { if (stopAt !== null) throw e; return []; });
      for (const bytes of all) {
        if (!encoder) continue;
        if (!encoder.stdin.write(bytes)) await once(encoder.stdin, 'drain');
        written++;
        caughtUp?.();
        if (written % (fps * 5) === 0) log(`  ${(written / fps).toFixed(0)} s of film in ${((Date.now() - started) / 1000).toFixed(0)} s · ${asked} asked · ${stepsRun} ticks · rate ${set.app.clock.rate()} · page ${drift >= 0 ? '+' : ''}${drift.toFixed(1)} ms · ${Object.entries(spent).map(([k, v]) => `${k} ${(v / Math.max(1, frames)).toFixed(0)}`).join(' ')} ms/frame · ${d.actors.map((a) => `@${a.handle} ${a.me ? `${a.me.x.toFixed(1)},${a.me.y.toFixed(1)},${a.me.z.toFixed(1)}${a.me.swimming ? ' swimming' : ''}` : '-'}`).join(' · ')}`);
      }
    }
  })();
  // 🔬 RAX_FILM_PROFILE=<second>: the page's JavaScript is profiled for two seconds of film from then, into <take>.cpuprofile (open in Chrome's DevTools, or summed by the log).
  const profileAt = process.env.RAX_FILM_PROFILE ? Math.round(Number(process.env.RAX_FILM_PROFILE) * fps) : -1;
  const profile = async (start) => {
    if (start) { await cdp.send('Profiler.enable'); await cdp.send('Profiler.setSamplingInterval', { interval: 200 }); await cdp.send('Profiler.start'); return; }
    const { profile: p } = await cdp.send('Profiler.stop');
    const file = join(set.out, `${set.take}.cpuprofile`);
    await writeFile(file, JSON.stringify(p));
    const self = new Map(), byId = new Map(p.nodes.map((n) => [n.id, n])), dts = p.timeDeltas;
    p.samples.forEach((id, i) => { const n = byId.get(id), f = n.callFrame, key = `${f.functionName || '(anonymous)'} ${f.url.split('/').pop().split('?')[0]}:${f.lineNumber + 1}`; self.set(key, (self.get(key) || 0) + (dts[i] || 0) / 1000); });
    const total = [...self.values()].reduce((a, b) => a + b, 0);
    log(`  profile → ${file} (${(total / 1000).toFixed(1)} s sampled over ${2 * fps} frames)`);
    for (const [k, ms] of [...self].sort((a, b) => b[1] - a[1]).slice(0, 25)) log(`    ${(ms / (2 * fps)).toFixed(2).padStart(7)} ms/frame  ${k}`);
  };
  while (!done && ringOn) {
    if (rollHold) { at = 'roll'; await rollHold; }
    if (frames === profileAt) await profile(true);
    if (profileAt >= 0 && frames === profileAt + 2 * fps) await profile(false);
    lap('encode');
    at = 'clock.advance';
    await clock.advance(dt);
    const n = set.app.clock.peek(dt);
    at = 'actors tick';
    if (n) await Promise.all(d.actors.map((a) => a.tick(n))); // (each move is in the room before it steps)
    at = 'room step';
    stepsRun += await set.app.clock.step(dt);
    frames++;
    lap('room');
    const pageTime = pageStart + frames * dt, tick = set.app.clock.tick(set.state().room || film.room);
    if (encoder && process.env.RAX_FILM_NO_PIXELS !== '1') while (asked - written >= LAG && !failure) { at = 'encoder (the pump is ahead)'; await new Promise((ok) => { caughtUp = ok; setTimeout(ok, 1000).unref?.(); }); caughtUp = null; }
    const want = encoder && !failure ? { n: ++asked, t: pageTime, tick } : null;
    const framed = want && set.heard((x) => x.op === 'framed' && x.n === want.n, 30000, `frame ${want.n} (held: clock ${pageTime.toFixed(1)}, tick ${tick})`); // (heard from before it is asked for)
    if (byFrame) {
      at = 'page sync';
      await set.sync(tick, 5000, want).catch((e) => log(`  ${e.message}`)); // (the page holds the stepped room, and knows the frame is wanted)
      lap('sync');
      at = 'page clock + beginFrame';
      await cdp.send('Emulation.setVirtualTimePolicy', { policy: 'advance', budget: Math.max(0.5, pageTime - lastT) });
      await cdp.send('HeadlessExperimental.beginFrame', { frameTimeTicks: frameTicks(pageTime), interval: dt });
      lap('clock');
    } else {
      at = 'page clock';
      const budget = pageTime - lastT;
      if (budget > 0.01) { const spentNow = budgetSpent(); await cdp.send('Emulation.setVirtualTimePolicy', { policy: 'advance', budget }); await spentNow; }
      lap('clock');
    }
    if (want) {
      at = `framed ${want.n}`;
      if (!byFrame) await set.sync(tick, 5000, want).catch((e) => log(`  ${e.message}`)); // (the page draws it as soon as it holds the tick)
      const m = await framed.catch(async (e) => {
        const why = await cdp.send('Runtime.evaluate', { expression: 'JSON.stringify(window.raxFrameWhy?.() ?? null)', returnByValue: true, timeout: 3000 }).then((r) => r.result.value, (x) => x.message);
        throw Error(`${e.message}; the page: ${why}`);
      });
      lastT = m.t;
      if (m.tick != null && m.tick < tick) missed++; // (drawn before its tick came: counted, as a frame that is not the room's)
      lap('draw');
    } else lastT = pageTime;
    drift = lastT - pageTime;
    if (process.env.RAX_FILM_NO_PIXELS === '1' && frames % (fps * 5) === 0) log(`  ${frames / fps} s drawn (no pixels) in ${((Date.now() - started) / 1000).toFixed(0)} s · ${Object.entries(spent).map(([k, v]) => `${k} ${(v / frames).toFixed(0)}`).join(' ')} ms/frame`);
  }
  if (ringOn) {
    stopAt = asked;
    at = 'flush';
    if (encoder && set.connected()) { const flushed = set.heard((x) => x.op === 'flushed', 30000, 'flush'); set.tell({ op: 'flush' }); await flushed; }
    await writing;
  }
  while (!done && !ringOn) {
    lap('encode');
    at = 'clock.advance';
    await clock.advance(dt);
    const n = set.app.clock.peek(dt);
    at = 'actors tick';
    if (n) await Promise.all(d.actors.map((a) => a.tick(n))); // (each move is in the room before it steps)
    at = 'room step';
    stepsRun += await set.app.clock.step(dt);
    at = 'page sync';
    await set.sync(set.app.clock.tick(set.state().room || film.room)); // (and the page holds the stepped room before it draws)
    frames++;
    lap('room');
    at = 'toFrame (page clock + frame ask)';
    await toFrame(pageStart + frames * dt);
    at = 'pageNow';
    drift = (await pageNow()) - (pageStart + frames * dt);
    lap('clock');
    if (encoder && !failure) {
      at = 'nextFrame';
      const got = await set.nextFrame().catch(() => null);
      lap('frame');
      if (!got) { missed++; continue; }
      extra += got.extra;
      at = 'encoder drain';
      if (!encoder.stdin.write(got.frame)) await once(encoder.stdin, 'drain');
      at = 'loop';
      written++;
      if (written % (fps * 5) === 0) log(`  ${(written / fps).toFixed(0)} s of film in ${((Date.now() - started) / 1000).toFixed(0)} s · ${stepsRun} ticks · rate ${set.app.clock.rate()} · page ${drift >= 0 ? '+' : ''}${drift.toFixed(1)} ms · ${Object.entries(spent).map(([k, v]) => `${k} ${(v / Math.max(1, frames)).toFixed(0)}`).join(' ')} ms/frame · wire ${set.state().wire ?? 'ok'} · ${d.actors.map((a) => `@${a.handle} ${a.me ? `${a.me.x.toFixed(1)},${a.me.y.toFixed(1)},${a.me.z.toFixed(1)}${a.me.swimming ? ' swimming' : ''}` : '-'}`).join(' · ')}`);
    }
  }
  clearInterval(watchdog);
  if (encoder) { encoder.stdin.end(); await once(encoder, 'close'); }
  if (failure) throw failure;
  log(`offline: page clock ${drift >= 0 ? '+' : ''}${drift.toFixed(1)} ms off the film at the end; its last frame stamped ${((await cdp.send('Runtime.evaluate', { expression: 'window.raxFrameTime - performance.now()', returnByValue: true })).result.value).toFixed(1)} ms off its clock`);
  log(`offline: ${written} frames (${(written / fps).toFixed(2)} s) drawn in ${((Date.now() - started) / 1000).toFixed(0)} s; ${stepsRun} room ticks; ${missed} frames missed, ${extra} extra`);
  return mp4;
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const [name, ...flags] = process.argv.slice(2);
  if (!name) { console.error('usage: shoot.mjs <film> [--open | --chrome [--cache dir] [--record [--capture 480x270]]] [--offline] [--size 1080x1920] [--look tape|none] [--captions line|words] [--port n]'); process.exit(2); }
  const capture = flags.includes('--capture') ? flags[flags.indexOf('--capture') + 1].split('x').map(Number) : null;
  const size = flags.includes('--size') ? flags[flags.indexOf('--size') + 1].split('x').map(Number) : null;
  const port = flags.includes('--port') ? Number(flags[flags.indexOf('--port') + 1]) : 8798;
  const cache = flags.includes('--cache') ? resolve(flags[flags.indexOf('--cache') + 1]) : null;
  const look = flags.includes('--look') ? flags[flags.indexOf('--look') + 1] : undefined;
  const captions = flags.includes('--captions') ? flags[flags.indexOf('--captions') + 1] : undefined;
  shoot(name, { open: flags.includes('--open'), chrome: flags.includes('--chrome'), offline: flags.includes('--offline'), record: flags.includes('--record'), capture, size, look, captions, cache, port }).then(() => process.exit(0), (error) => {
    console.error(`cut: ${error.message}`);
    process.exit(1);
  });
}
