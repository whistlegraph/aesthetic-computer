import { joinSung } from './drone-sfx.mjs';

// WORLD takes 24 kHz mono. Sing each word once, returning to G on the last.
// The original take is a fallback only. Its consonants land at different times.
const rate = 24000, notes = [55, 59, 62, 67, 64, 62, 59, 62];
async function sing(pcm, starts, signal) {
  const worker = new Worker(new URL('./aesthetivox-worker.mjs', import.meta.url), { type: 'module' });
  const words = [];
  try {
    for (let i = 0; i < starts.length; i++) {
      signal.throwIfAborted();
      const start = Math.round(starts[i] * rate);
      const end = Math.min(pcm.length, Math.round((starts[i+1] ?? pcm.length / rate) * rate));
      const word = pcm.subarray(start, end);
      if (word.length < 512) { words.push(word); continue; }
      const midi = i === starts.length - 1 ? notes[0] : notes[i % notes.length];
      const samples = await new Promise((resolve, reject) => {
        worker.onmessage = ({ data }) => resolve(data.samples);
        worker.onerror = event => { event.preventDefault(); reject(event); };
        signal.onabort = reject;
        // Keep the whole note, including the last consonant of short words
        // that singer_render_glyph stretches to its 250 ms minimum.
        worker.postMessage({ id:i, key:String(i), pcm:word.slice(), midi,
          milliseconds:Math.max(250, Math.min(4000, Math.round((end - start) * 1000 / rate))) });
      });
      words.push(samples?.length ? samples : word);
    }
    return joinSung(words, rate);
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
  const context = new OfflineAudioContext(1, 1, rate);
  const audio = await context.decodeAudioData(bytes);
  const sung = await sing(audio.getChannelData(0), clip.starts, signal).catch(() => null);
  if (!sung) return audio;
  // The singer evens out each word. Keep the whole line near the level
  // of the original announcement without boosting quiet takes.
  const rms = Math.sqrt(sung.reduce((sum, v) => sum + v * v, 0) / sung.length);
  if (rms > .08) {
    const gain = .08 / rms;
    for (let i = 0; i < sung.length; i++) sung[i] *= gain;
  }
  const result = context.createBuffer(1, sung.length, rate);
  result.copyToChannel(sung, 0);
  return result;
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
