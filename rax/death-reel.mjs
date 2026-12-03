// The wrist and the file use the same two cuts and the same game ticks.
import { demoCamera } from './demo-camera.mjs';
import { REEL_FPS, reelSoundtrack, replayStampSVG } from './reel-format.mjs';

export function deathCuts(frames, death, hz, before, after) {
  if (!frames?.length) return [];
  const start = Math.max(frames[0].tick, death - before * hz);
  const end = Math.min(frames.at(-1).tick, death + after * hz);
  if (end <= start) return [];
  const close = Math.max(start, Math.min(end, death) - .85 * hz);
  return [{ start, end, rate: 1, zoom: 1 }, { start: close, end, rate: .75, zoom: 1.3 }];
}

// Only the small immediate preview is rasterized here. The uploaded scene
// contains the full geometry, including the close-up, for Oven to render.
export async function prepareDeathTape(tape, hz, describe, revision) {
  await import('./jszip.js');
  const zip = new window.JSZip(), ids = new WeakMap(), models = [], sizes = [];
  const buffer = tape.sound?.buffer, sampleRate = buffer?.sampleRate || 48000;
  const pcm = new Int16Array((buffer?.length || 0) * 2);
  for (let ch = 0; buffer && ch < 2; ch++) {
    const samples = buffer.getChannelData(Math.min(ch, buffer.numberOfChannels - 1));
    for (let i = 0; i < samples.length; i++) pcm[i * 2 + ch] = Math.round(Math.max(-1, Math.min(1, samples[i])) * 32767);
  }
  let duration = 0;
  const cuts = tape.cuts.map(cut => {
    const at = duration;
    duration += (cut.end - cut.start) / (hz * cut.rate);
    return { ...cut, at, offset: (tape.sound?.before || 0) + (cut.start - tape.tick) / hz };
  });
  const demo = { version: 1, revision, duration, sampleRate, cuts, sizes, sky: tape.scenery.sky, frames: [] };
  const timing = [], pendingModels = [];
  const command = (mesh, ...pose) => {
    let id = ids.get(mesh);
    if (id === undefined) {
      id = models.length;
      const vertices = new Float32Array(mesh);
      models.push(vertices); sizes.push(vertices.length); ids.set(mesh, id);
      pendingModels.push([id, vertices]);
    }
    return [id, ...pose];
  };
  demo.dome = tape.scenery.dome?.map(mesh => command(mesh)[0]);
  demo.scenery = tape.scenery.parts.map(part => command(...part));
  let worker;
  try {
    let render;
    if (typeof Worker !== 'undefined' && typeof OffscreenCanvas !== 'undefined') {
      worker = new Worker(new URL('./demo-camera.mjs', import.meta.url), { type: 'module' });
      render = data => new Promise((resolve, reject) => {
        worker.onmessage = ({ data }) => data.error ? reject(Error(data.error)) : resolve(data);
        worker.onerror = e => reject(Error(e.message || 'Replay camera failed'));
        worker.onmessageerror = () => reject(Error('Unreadable replay frame'));
        worker.postMessage(data);
      });
    } else {
      const draw = demoCamera(document.createElement('canvas'));
      render = data => new Promise((resolve, reject) => draw(data).toBlob(blob => blob ? resolve(blob) : reject(Error('Replay frame failed'))));
    }
    for (let i = 0; i < Math.ceil(duration * REEL_FPS); i++) {
      const at = i / REEL_FPS, cut = cuts.findLast(part => part.at <= at), actors = [];
      const shot = describe(Math.min(cut.end, cut.start + (at - cut.at) * hz * cut.rate),
        (...args) => actors.push(command(...args)));
      const frame = { actors, shot, zoom: cut.zoom };
      demo.frames.push(frame);
      const picture = await render({ ...frame, models: pendingModels.splice(0), scenery: i ? null : demo.scenery, dome: i ? null : demo.dome, background: demo.sky });
      zip.file('frame-' + String(timing.length).padStart(5, '0') + '.png', picture);
      timing.push({ timestamp: at * 1000, duration: Math.min(1 / REEL_FPS, duration - at) * 1000 });
    }
  } finally { worker?.terminate(); }
  if (demo.frames[0]?.shot.hud) zip.file('replay-stamp.svg', replayStampSVG(demo.frames[0].shot.hud));
  zip.file('timing.json', JSON.stringify(timing));
  zip.file('soundtrack.wav', reelSoundtrack(demo, pcm));
  zip.file('rax-demo.json', JSON.stringify(demo));
  zip.file('rax-models.bin', await new Blob(models).arrayBuffer());
  zip.file('rax-audio.pcm', pcm.buffer);
  return zip.generateAsync({ type: 'blob', compression: 'DEFLATE', compressionOptions: { level: 1 } });
}

export const AC_ORIGIN = /(^|\.)aesthetic\.computer$/.test(location.hostname) ? '' : 'https://aesthetic.computer';

// (The name a signed-in upload is kept under in its owner's folder: the time, dotted, with no '-', as the prompt's are.)
export const tapeName = (at = new Date()) =>
  at.toISOString().replace(/[-:]/g, '.').replace('T', '.').replace('Z', '').split('.').slice(0, 7).join('.') + '.zip';

// → { code, slug, url } of the posted tape.
export async function postTape(tape, { token = null, seconds = 0, source = 'rax-demo', origin = AC_ORIGIN } = {}) {
  if (!token) throw Error('Sign in to post your replay');
  const headers = { Authorization: `Bearer ${token}` };
  if (!tape.uploadedSlug) {
    const ask = await fetch(`${origin}/presigned-upload-url/zip/${tapeName()}/user`, { headers });
    if (!ask.ok) throw new Error(`no place to put the tape (${ask.status})`);
    const { uploadURL, slug: given, error } = await ask.json();
    if (error || !uploadURL) throw new Error(error || 'no place to put the tape');
    const name = new URL(uploadURL, location.origin).pathname.split('/').pop();
    const slug = given ? given.replace(/\.[^.]+$/, '') : name.slice(0, name.lastIndexOf('.'));
    const put = await fetch(uploadURL, {
      method: 'PUT', body: tape.file,
      headers: { 'Content-Type': 'application/zip', 'Content-Disposition': 'inline', 'x-amz-acl': 'public-read' },
    });
    if (!put.ok) throw new Error(`the tape did not upload (${put.status})`);
    tape.uploadedSlug = slug;
  }
  const slug = tape.uploadedSlug;
  const track = await fetch(`${origin}/api/track-tape`, {
    method: 'POST', headers: { 'Content-Type': 'application/json', ...headers },
    body: JSON.stringify({ slug, ext: 'zip', metadata: { totalDuration: seconds, source } }),
  });
  const done = await track.json().catch(() => ({}));
  if (!track.ok || !done.code) throw new Error(done.message || done.error || `no !code came back (${track.status})`);
  return { code: done.code, slug: done.slug || slug, url: `https://aesthetic.computer/!${done.code}` };
}
