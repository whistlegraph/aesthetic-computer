// The wrist and the file use the same two cuts and the same game ticks.
import { createCanvasTapeRecorder } from './ac/lib/canvas-tape.mjs';
import { demoCamera, REEL_WIDTH, REEL_HEIGHT } from './demo-camera.mjs';

const REEL_FPS = 30;

export function deathCuts(frames, death, hz, before, after) {
  if (!frames?.length) return [];
  const start = Math.max(frames[0].tick, death - before * hz);
  const end = Math.min(frames.at(-1).tick, death + after * hz);
  if (end <= start) return [];
  const close = Math.max(start, Math.min(end, death) - .85 * hz);
  return [{ start, end, rate: 1, zoom: 1 }, { start: close, end, rate: .75, zoom: 1.3 }];
}

// Ask for one portrait at a time so encoding an old death can run alongside
// a new life. Static meshes cross to the worker only on their first use.
async function renderDemo(tape, hz, describe, cuts, duration) {
  const ids = new WeakMap(), frames = [];
  let nextId = 0, worker, render;
  try {
    if (typeof Worker !== 'undefined' && typeof OffscreenCanvas !== 'undefined') {
      worker = new Worker(new URL('./demo-camera.mjs', import.meta.url), { type: 'module' });
      render = data => new Promise((resolve, reject) => {
        worker.onmessage = ({ data }) => data.error ? reject(Error(data.error)) : resolve(data);
        worker.onerror = event => reject(Error(event.message || 'Replay camera failed'));
        worker.onmessageerror = () => reject(Error('Unreadable replay frame'));
        worker.postMessage(data);
      });
    } else {
      const draw = demoCamera(document.createElement('canvas'));
      render = async data => {
        await new Promise(resolve => setTimeout(resolve, 0));
        const canvas = draw(data);
        return new Promise((resolve, reject) => canvas.toBlob(
          blob => blob ? resolve(blob) : reject(Error('Replay frame failed')), 'image/png'));
      };
    }

    // Store lossless frames compressed. A few seconds of decoded HD frames
    // would occupy over a gigabyte before the encoder could start.
    for (let i = 0; i < Math.ceil(duration * REEL_FPS); i++) {
      const at = i / REEL_FPS;
      const cut = cuts.findLast(part => part.at <= at);
      const tick = Math.min(cut.end, cut.start + (at - cut.at) * hz * cut.rate);
      const models = [], actors = [];
      const command = (mesh, ...pose) => {
        let id = ids.get(mesh);
        if (id === undefined) { id = nextId++; ids.set(mesh, id); models.push([id, mesh]); }
        return [id, ...pose];
      };
      const scenery = i === 0 ? tape.scenery.parts.map(part => command(...part)) : null;
      const shot = describe(tick, (...args) => actors.push(command(...args)));
      frames.push(await render({ models, scenery, background: tape.scenery.sky, actors, shot, zoom: cut.zoom }));
    }
    return frames;
  } finally { worker?.terminate(); }
}

export async function encodeDeathReel(tape, audio, hz, describe) {
  const buffer = tape.sound?.buffer;
  if (!buffer) throw Error('Replay audio unavailable');
  const sources = [], cuts = tape.cuts.map(cut => ({ ...cut }));
  if (!cuts.length) throw Error('Replay demo unavailable');
  let duration = 0;
  for (const cut of cuts) {
    cut.at = duration;
    duration += (cut.end - cut.start) / (hz * cut.rate);
  }
  let stream, recorder, watchdog;
  try {
    const frames = await renderDemo(tape, hz, describe, cuts, duration);
    await audio.resume();
    const canvas = document.createElement('canvas');
    canvas.width = REEL_WIDTH; canvas.height = REEL_HEIGHT;
    const ctx = canvas.getContext('2d', { alpha: false });
    const first = await createImageBitmap(frames[0]);
    try { ctx.drawImage(first, 0, 0); } finally { first.close(); }
    stream = audio.createMediaStreamDestination();
    recorder = createCanvasTapeRecorder(canvas, { fps: REEL_FPS * 2, audioTracks: stream.stream.getAudioTracks(), mp4Only: true, videoBitsPerSecond: 12000000 });
    const chunks = [];
    const completed = new Promise((resolve, reject) => {
      recorder.ondataavailable = e => { if (e.data.size) chunks.push(e.data); };
      recorder.onstop = () => chunks.length ? resolve(new Blob(chunks, { type: 'video/mp4' })) : reject(Error('Empty replay recording'));
      recorder.onerror = () => reject(Error('Replay encoder failed'));
    });
    const start = audio.currentTime + .035;
    for (const cut of cuts) {
      const length = (cut.end - cut.start) / hz, offset = tape.sound.before + (cut.start - tape.tick) / hz;
      const source = audio.createBufferSource();
      source.buffer = buffer; source.playbackRate.value = cut.rate; source.connect(stream);
      const skip = Math.max(0, -offset);
      if (length > skip && offset < buffer.duration) source.start(start + cut.at + skip / cut.rate, Math.max(0, offset), length - skip);
      sources.push(source);
    }
    const waitUntil = time => new Promise(resolve => setTimeout(resolve, Math.max(0, (time - audio.currentTime) * 1000)));
    async function playFrames() {
      for (let i = 1; i < frames.length; i++) {
        const image = await createImageBitmap(frames[i]);
        try {
          await waitUntil(start + i / REEL_FPS);
          if (recorder.state !== 'recording') return completed;
          ctx.drawImage(image, 0, 0);
        } finally { image.close(); }
        // If the tab missed a frame, pick up at the audio playhead.
        i = Math.max(i, Math.floor((audio.currentTime - start) * REEL_FPS));
      }
      await waitUntil(start + duration);
      if (recorder.state === 'recording') recorder.stop();
      return completed;
    }
    recorder.start();
    const timedOut = new Promise((_, reject) => {
      watchdog = setTimeout(() => reject(Error('Replay encoding timed out')), duration * 1000 + 10000);
    });
    return await Promise.race([completed, playFrames(), timedOut]);
  } finally {
    clearTimeout(watchdog);
    if (recorder?.state === 'recording') recorder.stop();
    for (const s of sources) { try { s.stop(); } catch {} s.disconnect(); }
    for (const track of stream?.stream.getTracks() || []) track.stop();
  }
}

// 📼 A finished MP4 posted as an AC tape (2026-12-01, @jeffrey: "should just store it as an ac tape … it should be given a !tape code"): the same three steps the prompt takes for a camera-roll clip (bios.mjs `upload-video-tape`). A signed URL to put it at, the bytes put there, and `track-tape`, which files it and mints its `!code`. Signed in, it is the handle's own tape; signed out, a guest's.
export const AC_ORIGIN = /(^|\.)aesthetic\.computer$/.test(location.hostname) ? '' : 'https://aesthetic.computer';

// (The name a signed-in upload is kept under in its owner's folder: the time, dotted, with no '-', as the prompt's are.)
export const tapeName = (at = new Date()) =>
  at.toISOString().replace(/[-:]/g, '.').replace('T', '.').replace('Z', '').split('.').slice(0, 7).join('.') + '.mp4';

// → { code, slug, url } of the posted tape.
export async function postTape(file, { token = null, seconds = 0, source = 'rax', origin = AC_ORIGIN } = {}) {
  const headers = token ? { Authorization: `Bearer ${token}` } : {};
  const ask = await fetch(`${origin}/presigned-upload-url/mp4${token ? `/${tapeName()}/user` : ''}`, { headers });
  if (!ask.ok) throw new Error(`no place to put the tape (${ask.status})`);
  const { uploadURL, slug: given, error } = await ask.json();
  if (error || !uploadURL) throw new Error(error || 'no place to put the tape');
  const name = new URL(uploadURL, location.origin).pathname.split('/').pop();
  const slug = given ? given.replace(/\.[^.]+$/, '') : name.slice(0, name.lastIndexOf('.'));
  const put = await fetch(uploadURL, {
    method: 'PUT', body: file,
    headers: { 'Content-Type': 'video/mp4', 'Content-Disposition': 'inline', 'x-amz-acl': 'public-read' },
  });
  if (!put.ok) throw new Error(`the tape did not upload (${put.status})`);
  const track = await fetch(`${origin}/api/track-tape`, {
    method: 'POST', headers: { 'Content-Type': 'application/json', ...headers },
    body: JSON.stringify({ slug, ext: 'mp4', metadata: { totalDuration: seconds, source } }),
  });
  const done = await track.json().catch(() => ({}));
  if (!track.ok || !done.code) throw new Error(done.message || done.error || `no !code came back (${track.status})`);
  return { code: done.code, slug: done.slug || slug, url: `https://aesthetic.computer/!${done.code}` };
}
