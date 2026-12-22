// Keep the complete 24 kHz take. The glyph singer expects one vowel and
// can drop syllables beyond it, so let it replace only a steady vowel.
// Leave consonants, pauses and everything between notes on the source clock.
export const VOX_RATE = 24000;
const rate = VOX_RATE, notes = [55, 59, 62, 67, 64, 62, 59, 62];
const energy = samples => samples.reduce((sum, v) => sum + v * v, 0);

// Find a sustained, low-frequency region in 10 ms frames. A word boundary
// from the aligner is approximate. Always protect the attack and release.
export function vowelSpan(word, { maxFrames = 16, tailFrames = 5, smoothing } = {}) {
  // Detect bright vowels on a low-passed copy. The singer always gets
  // the original samples so it keeps the speaker's timbre.
  if (smoothing) {
    let low = 0;
    word = word.map(x => low += smoothing * (x - low));
  }
  const frame = rate / 100, powers = [];
  let peak = 0;
  for (let i = frame; i + frame <= word.length - tailFrames * frame; i += frame) {
    let crossings = 0;
    for (let j = i; j < i + frame; j++) if (word[j] * word[j-1] < 0) crossings++;
    const power = crossings > 28 ? 0 : energy(word.subarray(i, i + frame));
    peak = Math.max(peak, power);
    powers.push(power);
  }
  // Pick the strongest run of at least 40 ms. Short or unvoiced words pass intact.
  let best = 0, span = null, start = 0, sum = 0;
  for (let i = 0; i < powers.length; i++) {
    if (powers[i] < Math.max(frame * .005 ** 2, peak * .06)) {
      start = i + 1;
      sum = 0;
      continue;
    }
    sum += powers[i];
    if (i - start >= maxFrames) sum -= powers[start++];
    if (i - start >= 3 && sum > best) {
      best = sum;
      span = [(start + 1) * frame, (i + 2) * frame];
    }
  }
  return span;
}

// Match the original RMS. Chat may hold the vowel longer, so take the two
// 10 ms crossfades from opposite ends of the original recording.
function replaceVowel(vowel, samples, output) {
  if (!samples || samples.length < output.length) return false;
  const start = Math.floor((samples.length - output.length) / 2);
  const note = samples.subarray(start, start + output.length);
  const gain = Math.sqrt(energy(vowel) / vowel.length / (energy(note) / note.length));
  if (!Number.isFinite(gain) || gain > 4) return false;
  const fade = rate * .01;
  for (let i = 0; i < output.length; i++) {
    const left = output.length - 1 - i;
    const t = Math.min(1, i / fade, left / fade);
    const dry = i < fade ? vowel[i] : left < fade ? vowel[vowel.length - 1 - left] : 0;
    output[i] = dry + (gain * note[i] - dry) * t * t * (3 - 2*t);
  }
  return true;
}

// One worker per take. Each glyph gets only the voiced part of a word.
export async function singVowels(vowels, signal, strict = true) {
  if (!vowels.length) return;
  signal.throwIfAborted();
  const worker = new Worker(new URL('./aesthetivox-worker.mjs', import.meta.url), { type: 'module' });
  try {
    for (const { id, vowel, midi, output = vowel } of vowels) {
      signal.throwIfAborted();
      const milliseconds = Math.max(250, Math.ceil(output.length * 1000 / rate) + 60);
      const samples = await new Promise((resolve, reject) => {
        worker.onmessage = ({ data }) => data.error && strict ? reject(Error(data.error)) : resolve(data.samples);
        worker.onerror = event => { event.preventDefault(); reject(event); };
        signal.onabort = reject;
        worker.postMessage({ id, key:String(id), pcm:vowel.slice(), midi, milliseconds });
      });
      // An in-place note can keep its original vowel. A new, retimed
      // buffer must never leave an empty slot.
      if (!replaceVowel(vowel, samples, output) && output !== vowel) throw Error('Missing sung vowel');
    }
  } finally {
    signal.onabort = null;
    worker.terminate();
  }
}

async function sing(pcm, starts, signal, melody) {
  const vowels = [];
  for (let i = 0; i < starts.length; i++) {
    const start = Math.round(starts[i] * rate);
    const end = Math.round((starts[i+1] ?? pcm.length / rate) * rate);
    const word = pcm.subarray(start, end);
    const span = vowelSpan(word, melody ? { smoothing:.16 } : undefined);
    if (!span) continue;
    const midi = melody ? melody[Math.min(i, melody.length - 1)]
      : i === starts.length - 1 ? notes[0] : notes[i % notes.length];
    vowels.push({ id:i, vowel:word.subarray(...span), midi });
  }
  await singVowels(vowels, signal, !!melody);
}

async function recording(build, text, signal) {
  const response = await fetch(new URL('./release-voice/' + build, import.meta.url), { signal });
  if (!response.ok) throw Error('No release voice');
  const clip = await response.json();
  if (clip.text !== text) throw Error('Release changed');
  const audio = await voiceBuffer(clip, signal);
  return { audio, words: clip.starts.map(s => ({ s })) };
}

export async function voiceBuffer(clip, signal, { melody, fallback, onDecoded, spoken = false } = {}) {
  const bytes = clip.mp3 ? Uint8Array.from(atob(clip.mp3), c => c.charCodeAt(0)).buffer
    : await (await fetch(clip.audio, { signal })).arrayBuffer();
  const context = new OfflineAudioContext(1, 1, rate);
  const audio = await context.decodeAudioData(bytes);
  if (spoken) {
    const take = level(audio);
    onDecoded?.(take);
    return take;
  }
  const pcm = audio.getChannelData(0);
  // Commit a game call as one take. A failed worker on the second word
  // must not put the fallback harmony over an already sung first word.
  const take = fallback || onDecoded ? pcm.slice() : pcm;
  // Allow a deadline-bound caller to use the decoded speech immediately.
  // Never write to a buffer already handed to the audio graph.
  if (onDecoded) onDecoded(level(audio));
  try {
    await sing(take, clip.starts, signal, melody);
  } catch {
    if (fallback) {
      take.set(pcm);
      fallback(take, clip.starts, rate);
    }
  }
  if (take === pcm) return level(audio);
  const sung = context.createBuffer(1, take.length, rate);
  sung.copyToChannel(take, 0);
  return level(sung);
}

function level(audio) {
  const pcm = audio.getChannelData(0);
  const rms = Math.sqrt(energy(pcm) / pcm.length);
  if (rms > .08) {
    const gain = .08 / rms;
    for (let i = 0; i < pcm.length; i++) pcm[i] *= gain;
  }
  return audio;
}

// Prepare while the world loads. The caller consumes this once, on a
// visible frame with sound unlocked, even if the notice has faded.
export function prepareReleaseVoice(build, text, onStart) {
  let clip, ready = false;
  const signal = AbortSignal.timeout(30000);
  recording(build, text, signal).then(take => { clip = take; }, () => {}).finally(() => { ready = true; });
  return sfx => {
    if (!ready && !signal.aborted) return false;
    try {
      if (clip) {
        const voice = sfx.speech(clip.audio, null, { spatial:false });
        if (!voice) return false;
        onStart?.({ text, words:clip.words, began:voice.began, duration:clip.audio.duration });
        return true;
      }
      const synth = globalThis.speechSynthesis;
      if (!synth || !globalThis.SpeechSynthesisUtterance) return true;
      if (synth.speaking || synth.pending) return false;
      const line = new SpeechSynthesisUtterance(text);
      line.lang = 'en-US';
      line.volume = .65 * Math.min(1, sfx.masterVolume.gain.value);
      // Native speech has its own clock. Use word events where available.
      const native = { text, word:-1, ended:false };
      line.onstart = () => onStart?.(native);
      line.onboundary = event => {
        if (event.name !== 'sentence') native.word = text.slice(0, event.charIndex).split(/\s+/).length - 1;
      };
      line.onend = line.onerror = () => { native.ended = true; };
      synth.speak(line);
    } catch { /* The text notice still works on devices without speech. */ }
    return true;
  };
}
