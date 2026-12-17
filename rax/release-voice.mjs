import { voxArp } from './vox-arp.mjs';

// WORLD takes 24 kHz mono. Keep the original consonants and timing, with
// one rising or falling note per word and a return to G on the last word.
const rate = 24000, notes = [55, 59, 62, 67, 64, 62, 59, 62];
async function sing(pcm, starts, signal) {
  const worker = new Worker(new URL('./aesthetivox-worker.mjs', import.meta.url), { type: 'module' });
  const harmony = new Float32Array(pcm.length);
  let peak = 0;
  try {
    for (let i = 0; i < starts.length; i++) {
      signal.throwIfAborted();
      const start = Math.round(starts[i] * rate);
      const end = Math.min(pcm.length, Math.round((starts[i+1] ?? pcm.length / rate) * rate));
      if (end - start < 512) continue;
      const midi = i === starts.length - 1 ? notes[0] : notes[i % notes.length];
      const samples = await new Promise((resolve, reject) => {
        worker.onmessage = ({ data }) => resolve(data.samples);
        worker.onerror = event => { event.preventDefault(); reject(event); };
        signal.onabort = reject;
        // singer_render_glyph accepts 250–4000 ms. For a quick syllable,
        // fade the sustained harmony at the next onset, leaving speech intact.
        worker.postMessage({ id:i, key:String(i), pcm:pcm.slice(start, end), midi,
          milliseconds:Math.max(250, Math.min(4000, Math.round((end - start) * 1000 / rate))) });
      });
      // The vocoder may skip a very soft or unvoiced word.
      if (!samples) continue;
      for (let j = 0, n = Math.min(end - start, samples.length); j < n; j++) {
        const v = samples[j] * Math.min(1, j / 120, (n - 1 - j) / 120);
        peak = Math.max(peak, Math.abs(v));
        harmony[start+j] = v;
      }
    }
    if (!(peak > 0 && Number.isFinite(peak))) throw Error('No sung words');
    for (let j = 0; j < pcm.length; j++) pcm[j] = .68 * pcm[j] + .32 * harmony[j] / peak;
  } finally {
    signal.onabort = null;
    worker.terminate();
  }
}

async function recording(build, text, signal) {
  const response = await fetch(new URL('./release-voice/' + build, import.meta.url), { signal });
  if (!response.ok) throw Error('No release voice');
  const clip = await response.json();
  if (clip.text !== text) throw Error('Release changed');
  const bytes = clip.mp3 ? Uint8Array.from(atob(clip.mp3), c => c.charCodeAt(0)).buffer
    : await (await fetch(clip.audio, { signal })).arrayBuffer();
  const audio = await new OfflineAudioContext(1, 1, rate).decodeAudioData(bytes);
  const pcm = audio.getChannelData(0);
  try { await sing(pcm, clip.starts, signal); }
  catch { voxArp(pcm, rate); }
  return audio;
}

// Prepare while the world loads. The caller consumes this once, on a
// visible frame with sound unlocked, before the release notice expires.
export function prepareReleaseVoice(build, text) {
  let audio, ready = false;
  const signal = AbortSignal.timeout(5500);
  recording(build, text, signal).then(buffer => { audio = buffer; }, () => {}).finally(() => { ready = true; });
  return sfx => {
    if (!ready && !signal.aborted) return false;
    try {
      if (audio) return !!sfx.speech(audio);
      const synth = globalThis.speechSynthesis;
      if (!synth || !globalThis.SpeechSynthesisUtterance) return true;
      if (synth.speaking || synth.pending) return false;
      const line = new SpeechSynthesisUtterance(text);
      line.lang = 'en-US';
      line.volume = .65 * Math.min(1, sfx.masterVolume.gain.value);
      synth.speak(line);
    } catch { /* The text notice still works on devices without speech. */ }
    return true;
  };
}
