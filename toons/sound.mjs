// Print the very same voices the AC audio worklet plays, one sample at a time.
import Synth from "../system/public/aesthetic.computer/lib/sound/synth.mjs";
import Bubble from "../system/public/aesthetic.computer/lib/sound/bubble.mjs";
import { createOrganic } from "../system/public/aesthetic.computer/lib/sound/organic.mjs";
import { attachSoundtrackToFrames, normalizeTapeAudio } from "../system/public/aesthetic.computer/lib/sound-on-film.mjs";
import { cues, fps, frames } from "../system/public/aesthetic.computer/disks/toons.mjs";

export const rate = 48000;

function instrument({ kind, params: p }, id) {
  if (kind === "bubble") return new Bubble(p.radius, p.rise, p.volume, p.pan, id);
  if (kind !== "synth") return createOrganic({ kind, params: p, id });
  const duration = Math.round(p.duration * rate);
  return new Synth({
    id, type: p.type, duration, pan: p.pan, volume: p.volume, options: p,
    attack: Math.round(p.attack * duration), decay: Math.round(p.decay * duration),
  });
}

export function soundtrack(track = cues, count = frames, pace = fps) {
  const length = Math.round(count * rate / pace);
  const film = Array.from({ length: count }, (_, f) => [1000 * f / pace]);
  attachSoundtrackToFrames(film, length, 1000 * count / pace);
  const channels = [new Float32Array(length), new Float32Array(length)];
  const saved = globalThis.sampleRate;
  globalThis.sampleRate = rate; // AudioWorklet global, absent in Node and on the page.
  try {
    for (const [id, cue] of track.entries()) {
      const voice = instrument(cue, id);
      for (let i = film[cue.f][3].audioStart; voice.playing && i < length; i++) {
        const sample = voice.next(0);
        channels[0][i] += voice.pan(0, sample);
        channels[1][i] += voice.pan(1, sample);
      }
    }
  } finally {
    if (saved === undefined) delete globalThis.sampleRate;
    else globalThis.sampleRate = saved;
  }
  normalizeTapeAudio(channels, { peakCeiling: 0.84 });
  return channels;
}
