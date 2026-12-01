// The wrist and the file use the same two cuts and the same game ticks.
import { createCanvasTapeRecorder } from './ac/lib/canvas-tape.mjs';
import { wristFilmAt } from './wrist.mjs';

export function deathCuts(frames, death, hz, before, after) {
  if (!frames?.length) return [];
  const start = Math.max(frames[0].tick, death - before * hz);
  const end = Math.min(frames.at(-1).tick, death + after * hz);
  if (end <= start) return [];
  const close = Math.max(start, Math.min(end, death) - .85 * hz);
  return [{ start, end, rate: 1, zoom: 1 }, { start: close, end, rate: .75, zoom: 1.3 }];
}

export async function encodeDeathReel(tape, audio, hz, before, after) {
  const buffer = tape.sound?.buffer;
  if (!buffer) throw Error('Replay audio unavailable');
  const frames = tape.frames.map(f => ({ ...f }));
  const cuts = deathCuts(frames, tape.tick, hz, before, after);
  if (!cuts.length) throw Error('Replay footage unavailable');
  // Snapshot the small atlases on demand. A later respawn may reuse the game banks.
  const pages = new Map(), sources = [];
  let stream, recorder, timer, watchdog;
  try {
    for (const f of frames) {
      if (!pages.has(f.canvas)) pages.set(f.canvas, await createImageBitmap(f.canvas));
      f.canvas = pages.get(f.canvas);
    }
    await audio.resume();
    const canvas = document.createElement('canvas');
    canvas.width = 540; canvas.height = 960;
    const ctx = canvas.getContext('2d', { alpha: false });
    ctx.imageSmoothingEnabled = false;
    stream = audio.createMediaStreamDestination();
    recorder = createCanvasTapeRecorder(canvas, { fps: 60, audioTracks: stream.stream.getAudioTracks(), mp4Only: true, videoBitsPerSecond: 3500000 });
    const chunks = [];
    const completed = new Promise((resolve, reject) => {
      recorder.ondataavailable = e => { if (e.data.size) chunks.push(e.data); };
      recorder.onstop = () => chunks.length ? resolve(new Blob(chunks, { type: 'video/mp4' })) : reject(Error('Empty replay recording'));
      recorder.onerror = () => reject(Error('Replay encoder failed'));
    });
    const start = audio.currentTime + .035;
    let duration = 0;
    for (const cut of cuts) {
      const length = (cut.end - cut.start) / hz, offset = tape.sound.before + (cut.start - tape.tick) / hz;
      const source = audio.createBufferSource();
      source.buffer = buffer; source.playbackRate.value = cut.rate; source.connect(stream);
      const skip = Math.max(0, -offset);
      if (length > skip && offset < buffer.duration) source.start(start + duration + skip / cut.rate, Math.max(0, offset), length - skip);
      sources.push(source);
      cut.at = duration; duration += length / cut.rate;
    }
    function draw() {
      const time = Math.max(0, audio.currentTime - start);
      const cut = time >= cuts[1].at ? cuts[1] : cuts[0];
      const tick = Math.min(cut.end, cut.start + (time - cut.at) * hz * cut.rate);
      const f = wristFilmAt(frames, tick);
      if (f) {
        const w = f.width / cut.zoom, h = f.height / cut.zoom;
        ctx.drawImage(f.canvas, f.x + (f.width-w)/2, f.y + (f.height-h)/2, w, h, 0, 0, canvas.width, canvas.height);
      }
      if (time >= duration && recorder.state === 'recording') recorder.stop();
    }
    draw(); recorder.start(); timer = setInterval(draw, 1000 / 60);
    const timedOut = new Promise((_, reject) => {
      watchdog = setTimeout(() => reject(Error('Replay encoding timed out')), duration * 1000 + 10000);
    });
    return await Promise.race([completed, timedOut]);
  } finally {
    clearInterval(timer);
    clearTimeout(watchdog);
    if (recorder?.state === 'recording') recorder.stop();
    for (const s of sources) { try { s.stop(); } catch {} s.disconnect(); }
    for (const track of stream?.stream.getTracks() || []) track.stop();
    for (const page of pages.values()) page.close();
  }
}
