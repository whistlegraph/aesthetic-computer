import { BPM } from './object-language.mjs';
import { stoneMidi } from './stone-song.mjs';
import { vowelSpan, singVowels, VOX_RATE as rate } from './release-voice.mjs';
import { decodeVoice } from './vox-fetch.mjs';

// The bowl's G pentatonic, with the same phrase an octave apart.
const steps = [7, 9, 8, 10, 9, 8, 11, 9];
const sixteenth = Math.round(rate * 60 / BPM / 4);
const sample = t => Math.round(t * rate);

// Move the next word onto the grid by changing just this vowel. Keep the
// consonants and pauses between them, even if a quick word misses a beat.
function score(pcm, words, singer) {
  const notes = [], first = sample(words[0].s);
  let shift = 0;
  for (const [i, word] of words.entries()) {
    const next = words[i + 1], start = sample(word.s);
    const end = Math.min(pcm.length, sample(word.e), sample(next?.s ?? word.e));
    if (start < 0 || end <= start) continue;
    // Leave at least 20 ms for the release, up to 50 ms on longer words.
    const tailFrames = Math.max(2, Math.min(5, Math.floor((end - start) / sample(.04))));
    const span = vowelSpan(pcm.subarray(start, end), { maxFrames:40, smoothing:.08, tailFrames });
    if (!span) continue;
    const from = start + span[0], to = start + span[1], length = to - from;
    const boundary = sample(next?.s ?? word.e) + shift - first;
    // Aim for a sixteenth of sustain and hold the last note one step
    // longer. Shorten by at most a quarter and keep at least 40 ms.
    const hold = next ? Math.max(0, sixteenth - length) : sixteenth;
    const shorten = Math.min(length * .25, length - sample(.04));
    const extend = Math.min(length * 2.25, sample(.18));
    const earliest = Math.ceil((boundary - shorten) / sixteenth);
    const latest = Math.floor((boundary + extend) / sixteenth);
    const ticks = Math.min(latest, Math.max(earliest, Math.round((boundary + hold) / sixteenth)));
    const delta = earliest <= latest ? ticks * sixteenth - boundary : 0;
    const step = next ? steps[i % steps.length] : word.w?.endsWith('?') ? 11 : 10;
    const midi = stoneMidi(step + (singer === 'cheese' ? 5 : 0));
    notes.push({ id:i, from, to, delta, midi });
    shift += delta;
  }
  return { notes, length:pcm.length + shift };
}

// The HUD, mouth and replay all keep the server's original letter timings.
// Read that clock through the same stretches that made the sung buffer.
function originalTime(notes, seconds) {
  let at = seconds * rate;
  for (const { from, to, delta } of notes) {
    if (at < from) break;
    if (at < to + delta) return (from + (at - from) * (to - from) / (to - from + delta)) / rate;
    at -= delta;
  }
  return at / rate;
}

export async function chatSong(context, { audio, words }, ahead, singer) {
  let decoder;
  try {
    if (typeof Worker === 'function' && words.length) decoder = new OfflineAudioContext(1, 1, rate);
  } catch { /* The normal audio context can still play the speech. */ }
  const buffer = await decodeVoice(decoder || context, audio, ahead);
  if (!decoder) return { buffer };
  try {
    const pcm = buffer.getChannelData(0);
    const { notes, length } = score(pcm, words, singer);
    if (!notes.length) return { buffer };
    const sung = decoder.createBuffer(1, length, rate), out = sung.getChannelData(0);
    let cursor = 0, shift = 0;
    const vowels = notes.map(({ id, from, to, delta, midi }) => {
      out.set(pcm.subarray(cursor, from), cursor + shift);
      const output = out.subarray(from + shift, to + shift + delta);
      cursor = to;
      shift += delta;
      return { id, midi, vowel:pcm.subarray(from, to), output };
    });
    out.set(pcm.subarray(cursor), cursor + shift);
    await singVowels(vowels, AbortSignal.timeout(1500));
    return { buffer:sung, sourceTime:t => originalTime(notes, t) };
  } catch {
    // A slow or missing singer must never stall the next chat line, or
    // leave the first half of a line sung and the last half silent.
    return { buffer };
  }
}
