// 🎬 The stage: the page that films. Loaded by client.mjs only when the
// address says ?film. It watches the room without a body, puts the camera
// where the director says (shoot.mjs, over a control socket), composes the
// frame with titles and captions, and records it.
import { pose } from './camera.mjs';
import { glyphRows } from '../handle-font.mjs';
import { paintOverlay, spokenLetters, captionShape, captionChunks } from './overlay.mjs';
import { immersion, waterLevelIn } from '../dive.mjs';
import { wristPiece, wristPointer, wristApps, wristRadioRows } from '../wrist.mjs';
import { wristStations } from '../sfx.mjs';
import { createTape } from './tape.mjs';

// AC's font_1 on a 2D canvas: 6 columns, 10 rows, one square per pixel.
function write(ctx, string, cx, top, unit, color) {
  ctx.fillStyle = color;
  let left = Math.round(cx - ((string.length * 6 - 1) * unit) / 2);
  for (const raw of string) {
    const rows = glyphRows[raw.toLowerCase()] || glyphRows[raw] || glyphRows['?'] || [];
    rows.forEach((bits, row) => {
      for (let col = 0; col < 6; col++)
        if (bits & (1 << col)) ctx.fillRect(left + col * unit, top + row * unit, unit, unit);
    });
    left += 6 * unit;
  }
}
const shadowed = (ctx, s, cx, top, unit, color) => {
  const d = Math.max(1, Math.round(unit / 3));
  write(ctx, s, cx + d, top + d, unit, '#0b0d12');
  write(ctx, s, cx, top, unit, color);
};

// `world()` answers { room, players, members } as the client has them now;
// `travel(room)` moves the watcher to another room.
export function stage({ canvas, world, travel, weather }) {
  let shot = null, cut = 0, shotAt = 0, last = null, lastFrame = performance.now();
  let fade = { from: 0, to: 0, at: 0, seconds: 0 }; // black over the picture, 0 … 1
  let card = null, caption = null, captionAt = null, captionMoved = 0, counter = null, cross = false, flash = null; // (cross, flash: the fall screen's crosshair and white hit)
  let out = null, ctx = null, recorder = null, chunks = [], take = null, frames = 0, tape = null, captionMode = 'line';
  let focus = 0, submerged = 0, lastWet = -Infinity;
  let rolledAt = 0, blocking = []; // 🔊 where the camera and everyone stood, each recorded frame (sound.mjs hears the take from it)
  let offline = false, grab = null, wanted = 0; // 🎞️ (shoot.mjs --offline: a composed frame's pixels go up the control line, raw RGBA, when one is asked for)
  // 🎞️ The fast offline take (shoot.mjs, ring): `wanted` is { n, t, tick }, the frame asked for, its time on the page's clock and the room's tick it shows.
  // `lazy` (a Mac's take, where the display runs its own frames): nothing is drawn until a frame is asked for, the clock stands at its
  // time and the room's tick has come (immersive.mjs asks window.raxFrameHold), so each film frame is drawn once. `ring`: its pixels leave
  // through the tape's readback ring (tape.mjs grab, ready) and go up as they come, after a 'framed' word with the page's clock and tick.
  let lazy = false, ring = false, noPixels = false; // (noPixels: a timing test, RAX_FILM_NO_PIXELS=1: frames drawn, none read back)
  const sendPixels = (wait = false) => {
    if (!tape) return;
    for (const bytes of tape.overflow.splice(0)) socket.send(bytes);
    for (const bytes of tape.ready(wait)) socket.send(bytes);
  };
  window.raxFramePoll = () => { if (ring) sendPixels(); };
  window.raxFrameWhy = () => ({ wanted, now: performance.now(), tick: world().tick, room: world().room, pending: tape?.pending ?? null, lazy, ring, offline, drawnN, stageFrames: frames }); // (🐕 what a held frame waits for: shoot.mjs's watchdog asks)
  // (A lazy take's display frames draw nothing once it rolls: each film frame is drawn once, when a sync carrying it finds the room's tick come.)
  window.raxFrameHold = () => lazy && offline;
  let drawnN = 0;
  const wrists = new Map();
  const speaking = new Map(); // 👄 handle → { mouth, at }: a line being said, its jaw every 40 ms (voices.mjs)
  const unseen = new Set(), hidden = new Map(); // 👁️ handles the camera is looking out of (not drawn), and their bodies this frame (for the blocking)
  const find = (handle) => {
    const w = world(), who = String(handle).replace(/^@/, '').toLowerCase();
    if (who === 'raxbear' && w.cat) return { ...w.cat, yaw: w.cat.yaw * 180 / Math.PI }; // 🐻 (she is no member, but a camera can follow her)
    const m = (w.members || []).find((x) => x.handle?.toLowerCase() === who && x.seat >= 0);
    return (m && (w.players?.[m.seat] || hidden.get(who))) || null;
  };
  const url = new URL('./control', import.meta.url);
  url.protocol = url.protocol === 'https:' ? 'wss:' : 'ws:';
  const socket = new WebSocket(url);
  const tell = (message) => socket.readyState === WebSocket.OPEN && socket.send(JSON.stringify(message));
  socket.addEventListener('open', () => tell({ op: 'ready', width: canvas.width, height: canvas.height }));
  // The director asks who is in view by name: say who is here, four times a second.
  setInterval(() => {
    const w = world();
    tell({ op: 'state', room: w.room, connected: !!w.connected, frames, hidden: document.hidden, riding: !!w.ride?.moving, since: w.since, wire: w.wire?.text || null, silence: w.silence, t: performance.now(),
      here: (w.members || []).filter((m) => m.handle && m.seat >= 0 && w.players?.[m.seat]).map((m) => m.handle.toLowerCase()) });
  }, 250);
  const fadeNow = (now) => {
    const k = fade.seconds ? Math.min(1, (now - fade.at) / (fade.seconds * 1000)) : 1;
    return fade.from + (fade.to - fade.from) * k;
  };
  socket.addEventListener('message', async (event) => {
    const d = JSON.parse(event.data), now = performance.now();
    if (d.op === 'weather') weather?.(d.weather); // 🌦️ the sky the director asks for: { rain, snow, cloud, wind, gust, from } (weather.mjs)
    if (d.op === 'tags') { globalThis.raxBareTags = !d.on; globalThis.raxTagScale = d.scale > 0 ? Math.round(d.scale) : 1; } // names over heads and bikes, on or off, and how many HUD pixels to each of theirs
    if (d.op === 'shot') {
      shot = d.shot;
      shotAt = now;
      if (!d.shot.smooth || d.cut) { last = null; cut++; } // a cut lands at once
    }
    if (d.op === 'room') travel(d.room, d.ride || null);
    if (d.op === 'fade') fade = { from: fadeNow(now), to: d.to, at: now, seconds: d.seconds || 0 };
    if (d.op === 'card') card = d.title ? { ...d, at: now } : null;
    if (d.op === 'caption') { caption = d.text ? { ...d, at: now } : null; captionAt = null; }
    if (d.op === 'hud') cross = !!d.crosshair;
    if (d.op === 'flash') flash = { at: now, seconds: d.seconds || 0.35 };
    if (d.op === 'unseen') { const who = String(d.who).toLowerCase(); d.on ? unseen.add(who) : unseen.delete(who); }
    if (d.op === 'radio-wave') {
      const watch = wrists.get(d.who.toLowerCase());
      if (watch) watch.wave = d.wave;
    }
    if (d.op === 'wrist') {
      const who = d.who.toLowerCase();
      let watch = wrists.get(who);
      if (!watch) {
        watch = { open: false, tab: 'xyz', station: null, volume: 50, cursor: { x: .93, y: -.84 } };
        watch.piece = wristPiece({ press(id) {
          watch.pressed = id;
          if (wristApps.some(app => app.id === id)) watch.tab = id;
          if (id.startsWith('tune:')) {
            const next = wristStations.find(station => 'tune:' + station.id === id);
            watch.station = next === watch.station ? null : next;
          }
          if (id === 'volume-up') watch.volume = Math.min(100, watch.volume + 10);
        } });
        wrists.set(who, watch);
      }
      if (d.action === 'open') {
        watch.open = true; watch.reach = 0; watch.speaker = null; watch.metadata = d.metadata;
        watch.cursor = { x: .93, y: -.84 }; watch.move = null; watch.down = false;
      } else if (d.action === 'close') watch.open = false;
      else if (d.action === 'aim') {
        const b = watch.piece.buttons.find(b => b.id === d.button);
        if (b) { watch.reaching = true; watch.move = { from: watch.cursor, to: { x: (b.x0+b.x1)/2, y: (b.y0+b.y1)/2 }, at: now, ms: d.ms }; }
      } else if (d.action === 'touch') {
        if (watch.move) watch.cursor = watch.move.to;
        watch.contact = (now - rolledAt) / 1000; watch.move = null; watch.down = true; watch.pressed = null;
        wristPointer(watch.piece, 'touch', watch.cursor);
      } else if (d.action === 'lift') {
        wristPointer(watch.piece, 'lift', watch.cursor); watch.down = false; watch.reaching = false;
        tell({ op: 'wrist-pressed', who, button: watch.pressed, contact: watch.contact, released: (now - rolledAt) / 1000, volume: watch.volume, level: watch.station ? watch.volume / 100 : 0 });
      }
    }
    if (d.op === 'speak') speaking.set(String(d.who).toLowerCase(), { mouth: d.mouth || '', at: now });
    if (d.op === 'counter') counter = { ...d, at: now };
    if (d.op === 'roll') {
      out = document.createElement('canvas');
      [out.width, out.height] = d.size;
      ctx = out.getContext('2d');
      ctx.imageSmoothingEnabled = false;
      // 📼 A film with `look: 'tape'` is recorded through tape.mjs: each composed frame goes through it, and the recorder records what comes out.
      tape = null;
      captionMode = d.captions === 'words' ? 'words' : 'line'; // (💬 --captions words: only the word being said)
      if (d.look === 'tape') try { tape = createTape(...d.size, { yuv: !!(d.offline && d.ring && d.yuv) }); } catch (error) { tell({ op: 'note', text: `no tape: ${error.message}` }); }
      if (d.offline) { offline = true; lazy = !!d.lazy; ring = !!d.ring; noPixels = !!d.noPixels; recorder = null; take = d.take; rolledAt = performance.now(); blocking = []; tell({ op: 'rolling', yuv: !!(tape && ring && d.yuv) }); return; } // (yuv: the frames come up as yuv420p, from the tape)
      const type = ['video/webm;codecs=vp9', 'video/webm;codecs=vp8', 'video/webm'].find((t) => MediaRecorder.isTypeSupported(t));
      recorder = new MediaRecorder((tape?.canvas || out).captureStream(d.fps || 60), { mimeType: type, videoBitsPerSecond: d.bitrate || 16e6 });
      chunks = [];
      take = d.take;
      recorder.ondataavailable = (e) => e.data.size && chunks.push(e.data);
      recorder.onstop = async () => {
        const blob = new Blob(chunks, { type: 'video/webm' });
        try { await fetch(new URL(`./blocking?name=${encodeURIComponent(take)}`, import.meta.url), { method: 'POST', body: JSON.stringify(blocking) }); } catch {}
        try {
          const r = await fetch(new URL(`./take?name=${encodeURIComponent(take)}`, import.meta.url), { method: 'POST', body: blob });
          tell({ op: 'uploaded', ok: r.ok, bytes: blob.size });
        } catch (error) {
          tell({ op: 'uploaded', ok: false, error: String(error) });
        }
      };
      recorder.start(500);
      rolledAt = performance.now();
      blocking = [];
      tell({ op: 'rolling' });
    }
    if (d.op === 'wrap' && recorder?.state === 'recording') recorder.stop();
    if (d.op === 'sync') {
      if (d.want && d.want.n !== drawnN) {
        wanted = d.want;
        if (lazy && offline && (world().tick ?? d.want.tick) >= d.want.tick) { drawnN = d.want.n; window.raxDrawNow?.(); } // (drawn now: 'framed' and its pixels go up before the answer)
      }
      tell({ op: 'synced', n: d.n, tick: world().tick ?? null });
      return;
    } // 🔒 (offline: the director asks what tick the page has before it draws)
    if (d.op === 'frame') { wanted = d.want || d.n; if (!d.want) tell({ op: 'framing', n: d.n }); return; }
    if (d.op === 'flush') { sendPixels(true); tell({ op: 'flushed' }); return; } // 🎞️ (the end of a take: every frame still in the ring) // 🎞️ (offline: the next composed frame is sent)
    if (d.op === 'wrap' && offline) {
      offline = false;
      try { await fetch(new URL(`./blocking?name=${encodeURIComponent(take)}`, import.meta.url), { method: 'POST', body: JSON.stringify(blocking) }); } catch {}
      tell({ op: 'uploaded', ok: true, bytes: 0 });
    }
  });

  return {
    // Called every frame before the world is drawn: the camera's pose, or
    // null while the director has not called a shot.
    camera(now) {
      const dt = Math.min(0.1, (now - lastFrame) / 1000);
      lastFrame = now;
      // 👄 The cast's faces carry a mouth (view.mjs draws one for a body with an episode role), open as far
      // as the line they are saying is loud now, and shut between lines. Set every frame, on the very
      // bodies drawn this frame.
      const w = world();
      hidden.clear();
      for (const m of w.members || []) {
        const p = m.handle && m.seat >= 0 && w.players?.[m.seat];
        if (!p) continue;
        const said = speaking.get(m.handle.toLowerCase()), i = said ? Math.floor((now - said.at) / 40) : -1;
        if (said && i >= said.mouth.length) speaking.delete(m.handle.toLowerCase());
        const watch = wrists.get(m.handle.toLowerCase());
        p.filmWrist = watch?.open ? watch : null;
        const signal = watch?.station && watch.wave;
        p.filmRadioPower = signal ? Math.max(...signal.channels[0]) / 15 * watch.volume/100 : 0;
        if (watch?.open) {
          watch.reach += ((watch.reaching ? 1 : 0) - watch.reach) * (1-Math.exp(-dt * (watch.reaching ? 17 : 13)));
          if (watch.move) {
            const move = watch.move, t = Math.min(1, (now - move.at) / move.ms), k = t*t*(3-2*t);
            watch.cursor = { x: move.from.x + (move.to.x-move.from.x)*k, y: move.from.y + (move.to.y-move.from.y)*k };
          }
          const date = new Date();
          watch.piece.set({ items: wristApps, tab: watch.tab, ...w.watchData(p), time: { h: date.getHours(), m: date.getMinutes() },
            rows: watch.tab === 'radio' ? wristRadioRows(wristStations, watch.station) : [],
            radioStatus: (watch.station?.label || 'off') + ' ' + watch.volume + '%',
            radioWave: signal || null, radioNow: watch.station && watch.metadata?.title ? watch.metadata : null });
          wristPointer(watch.piece, 'move', watch.cursor);
        }
        p.episodeRole ||= 'film';
        p.mouth = said && i >= 0 ? Number(said.mouth[i] || 0) : 0;
      }
      if (!shot) return null;
      last = pose(shot, (now - shotAt) / 1000, find, last, dt) || last;
      globalThis.raxFilmEye = shot.kind === 'eye' ? String(shot.who).replace(/^@/, '').toLowerCase() : null; // 👁️ (whose eyes the camera is in: view.mjs draws that body as its own)
      const reading = wrists.get(globalThis.raxFilmEye)?.open;
      focus += ((reading ? 1 : 0)-focus) * (1-Math.exp(-dt*10));
      if (last) {
        last.flat = focus;
        submerged = immersion(waterLevelIn(w.room), last.y);
        if (submerged > .48) lastWet = now;
      }
      // 👁️ One the camera looks out of is not drawn this frame (their own head and arms would fill the lens).
      for (const m of w.members || []) {
        const who = m.handle?.toLowerCase();
        if (!who || !unseen.has(who) || !(m.seat >= 0) || !w.players?.[m.seat]) continue;
        hidden.set(who, w.players[m.seat]);
        w.players[m.seat] = null;
      }
      return last;
    },
    // Called after the world is drawn: compose and record this frame.
    frame(now) {
      frames++;
      if (!ctx) return;
      if (recorder?.state === 'recording' || offline) {
        const w = world(), at = {}, wristsAt = {}, tricks = {}, rag = {}, r = (v) => Math.round(v * 1000) / 1000;
        for (const m of w.members || []) {
          const p = m.handle && m.seat >= 0 && (w.players?.[m.seat] || hidden.get(m.handle.toLowerCase()));
          const watch = wrists.get(m.handle?.toLowerCase());
          if (watch?.open && watch.speaker && shot?.who === m.handle.toLowerCase() && shot.kind === 'eye') wristsAt[m.handle.toLowerCase()] = watch.speaker.map(r);
          if (p?.ragAmount) rag[m.handle.toLowerCase()] = r(p.ragAmount);
          if (p?.rag || p?.footTrick) tricks[m.handle.toLowerCase()] = p.rag ? 'rag' : p.flipOpen ? 'layout' : p.footTrick;
          if (p) at[m.handle.toLowerCase()] = [r(p.x), r(p.y), r(p.z), r(p.yaw), r(p.pitch || 0)]; // (🗣️ the look too: sound.mjs sends a voice the way its face goes)
        }
        blocking.push({ t: r((now - rolledAt) / 1000), lens: last?.aperture ? [last.focalLength, last.aperture, last.focusDistance].map(r) : null, water: last ? r(immersion(waterLevelIn(w.room), last.y)) : 0, camera: last && [r(last.x), r(last.y), r(last.z), r(last.yaw), r(last.pitch)], cut, at, wrists: wristsAt, tricks, ...(Object.keys(rag).length && {rag}) });
      }
      const W = out.width, H = out.height, u = Math.max(1, Math.round(H / 360));
      // The world, cropped to the film's shape.
      const scale = Math.max(W / canvas.width, H / canvas.height);
      const w = canvas.width * scale, h = canvas.height * scale;
      ctx.fillStyle = '#000';
      ctx.fillRect(0, 0, W, H);
      try { ctx.drawImage(canvas, (W - w) / 2, (H - h) / 2, w, h); } catch {}
      const water = blocking.at(-1)?.water;
      if (water > 0) { ctx.fillStyle = `rgba(10, 84, 91, ${water * 0.13})`; ctx.fillRect(0, 0, W, H); }
      // The fade, a title card and a caption (overlay.mjs), as this frame shows them: kept for the recorder too, so a bake lays the same words over the same frame.
      if (card && (now - card.at) / 1000 >= card.seconds) card = null;
      if (caption?.seconds && (now - caption.at) / 1000 >= caption.seconds) caption = null;
      if (caption?.mouth && captionMode === 'words' && !caption.chunks) caption.chunks = captionChunks(caption.text, caption.mouth, { fit: captionShape(caption.text, W, H, 'words').fit, times: caption.words }); // (🧩 its words in groups, each up long enough to read)
      const hit = flash ? Math.max(0, 1 - (now - flash.at) / (flash.seconds * 1000)) : 0;
      if (flash && !hit) flash = null;
      // 💬 The words go where the voice is (2026-12-11, @jeffrey: "more like middle of screen … from the first person voice and the character … spatial localized"):
      // under the speaker's face as the lens sees it now, eased after it so a held camera's shake does not shake them; the voice the lens is in (an `eye` shot's),
      // or one out of the picture, high in it (overlay.mjs).
      let place = null;
      const speaker = caption?.who && String(caption.who).toLowerCase();
      if (speaker && speaker !== globalThis.raxFilmEye) {
        const p = find(speaker), at = p && globalThis.raxProjector?.project(p.x, p.y - 0.36, p.z); // (under the chin, clear of the mouth even as a letter rises)
        if (at && Math.abs(at.x) < 1.05 && at.y > -1.1 && at.y < 1.05) place = [(W - w) / 2 + ((at.x + 1) / 2) * w, (H - h) / 2 + ((1 - at.y) / 2) * h];
      }
      // 🏷️ A first-person line (or one whose speaker is out of the picture) sits high in a portrait frame, and steps above any name tag in its way:
      // a tag floats 0.45 m over a body's eyes (view.mjs: feet + 2.15), the same size however far off, so it is projected and kept clear of.
      if (!place && caption && H > W) {
        const shape = captionShape(caption.text, W, H, captionMode, caption.chunks), u = shape.u, gap = 4 * u, eye = globalThis.raxFilmEye;
        let top = shape.high;
        for (const m of world().members || []) {
          const who = m.handle?.toLowerCase();
          if (!who || m.seat < 0 || who === eye) continue;
          const p = world().players?.[m.seat], at = p && globalThis.raxProjector?.project(p.x, p.y + 0.45, p.z);
          if (!at || Math.abs(at.x) > 1.1 || Math.abs(at.y) > 1.1) continue;
          const tx = (W - w) / 2 + ((at.x + 1) / 2) * w, ty = (H - h) / 2 + ((1 - at.y) / 2) * h, half = (who.length + 1) * 20 * (W / 1080);
          if (Math.abs(tx - W / 2) > shape.widest / 2 + half) continue;
          const tagTop = ty - 22 * u, tagLow = ty + 12 * u; // (the tag's letters stand above its point)
          if (tagLow < top - gap || tagTop > top + shape.block + gap) continue;
          top = tagTop - gap - shape.block >= 18 * u ? tagTop - gap - shape.block : tagLow + gap; // (above it, or below it when there is no room above)
        }
        place = [W / 2, top];
      }
      if (!place) captionAt = null;
      else if (!captionAt) captionAt = place;
      else { const e = 1 - Math.exp(-Math.min(0.1, (now - captionMoved) / 1000) * 10); captionAt = [captionAt[0] + (place[0] - captionAt[0]) * e, captionAt[1] + (place[1] - captionAt[1]) * e]; }
      captionMoved = now;
      const said = caption?.mouth ? spokenLetters(caption.mouth, (now - caption.at) / 1000, caption.text, caption.words) : null; // (🎤 how far through its letters the voice is)
      const over = { fade: fadeNow(now), caption: caption?.text || null, captionAt: caption && captionAt ? captionAt.map(Math.round) : null,
        captionInks: caption?.colors || null, captionSaid: said, captionMode, captionChunks: caption?.chunks || null, cross, flash: hit * hit,
        card: card && { title: card.title, sub: card.sub, ...(card.mark ? { mark: true, titleMark: card.titleMark, t: (now - card.at) / 1000 } : {}), alpha: Math.max(0, Math.min(1, (now - card.at) / (card.mark ? 120 : 250), (card.seconds * 1000 - (now - card.at)) / 250)) } };
      globalThis.raxFilmOverlay = over;
      paintOverlay((x, y, w, h, [r, g, b], a = 1) => { ctx.fillStyle = `rgba(${r},${g},${b},${a})`; ctx.fillRect(x, y, w, h); }, W, H, over);
      // The elevator's own readout while the camera rides: the floor passing now.
      const riding = world().ride;
      if (riding) {
        shadowed(ctx, riding.floor ? `${riding.floor}` : 'G', W / 2, 14 * u, u * 6, riding.moving ? '#f4f1ea' : '#ff3296');
        shadowed(ctx, riding.moving ? (riding.to > riding.from ? 'going up' : 'going down') : riding.handle ? `@${riding.handle}` : 'ground', W / 2, 80 * u, u * 2, '#c9cedb');
      }
      // A floor counter called by the director, top centre.
      if (counter && !riding) {
        const t = (now - counter.at) / 1000, run = Math.min(1, t / counter.seconds), e = 1 - (1 - run) ** 3;
        const n = Math.round(counter.from + (counter.to - counter.from) * e), digits = n ? `${n}` : 'G';
        shadowed(ctx, digits, W / 2, 14 * u, u * 6, run < 1 ? '#f4f1ea' : '#ff3296');
        if (counter.label) shadowed(ctx, run < 1 ? (counter.to > counter.from ? 'going up' : 'going down') : counter.label, W / 2, 80 * u, u * 2, '#c9cedb');
        if (t > counter.seconds + (counter.hold ?? 1.5)) counter = null;
      }
      tape?.draw(out, (now - rolledAt) / 1000, focus, submerged, Math.min(4,(now-lastWet)/1000));
      if (offline && wanted && ring) {
        const n = wanted.n;
        wanted = 0;
        if (tape && !noPixels) tape.grab();
        tell({ op: 'framed', n, t: performance.now(), tick: world().tick ?? null });
        if (noPixels) {} else if (tape) sendPixels();
        else socket.send(ctx.getImageData(0, 0, W, H).data.buffer);
      } else if (offline && wanted) {
        wanted = 0;
        const src = tape?.canvas || out;
        let data;
        if (src === out) data = ctx.getImageData(0, 0, W, H).data;
        else {
          grab ||= Object.assign(document.createElement('canvas'), { width: W, height: H }).getContext('2d', { willReadFrequently: true });
          grab.drawImage(src, 0, 0);
          data = grab.getImageData(0, 0, W, H).data;
        }
        socket.send(data.buffer);
      }
      // 🎞️ Under frame control the card's work is finished inside the frame (lens-host-gl.mjs polls a fence on a timer, and a virtual clock would run on while it waits).
      if (window.raxFrameControl) try { canvas.getContext('webgl2')?.finish(); } catch {}
    },
  };
}
