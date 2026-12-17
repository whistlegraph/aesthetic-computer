import { voxArp } from './vox-arp.mjs';
import { voiceBuffer } from './release-voice.mjs';
import { HZ, SCHEME_LEAD } from './world.mjs';

// A low D major triad stretched over the serve, then down to the root.
const notes = { ready: [50], set: [54], go: [57], goal: [62], reset: [50] };
// One quiet harmony per word, even for short calls without a sustained
// vowel. Keep the original speech and fade back to it before each ending.
export function ballHarmony(key, pcm, starts, rate) {
  const melody = notes[key] || [57, 54];
  starts.forEach((start, i) => {
    const word = pcm.subarray(Math.round(start * rate), Math.round((starts[i+1] ?? pcm.length / rate) * rate));
    const note = voxArp(word.slice(), rate, melody[Math.min(i, melody.length - 1)]);
    const end = word.length - Math.round(rate * .05);
    for (let j = 0; j < end; j++) {
      const mix = .55 * Math.min(1, j / (rate * .01), (end - j) / (rate * .02));
      word[j] += mix * (note[j] - word[j]);
    }
  });
}

const clips = new Map();
function load(key) {
  if (!clips.has(key)) {
    const signal = AbortSignal.timeout(12000);
    const clip = {};
    clips.set(key, clip);
    if (clips.size > 64) clips.delete(clips.keys().next().value);
    fetch(new URL('./raxball-voice/' + key, import.meta.url), { signal })
      .then(res => res.ok ? res.json() : Promise.reject())
      .then(data => voiceBuffer(data, signal, (pcm, starts, _, rate) => ballHarmony(key, pcm, starts, rate)))
      .then(buffer => { clip.buffer = buffer; })
      .catch(() => { clip.failed = true; clips.delete(key); });
  }
  return clips.get(key);
}

// Feed only the clock's accepted ball packets. Cues are one tick long.
// Let every take finish, even if a fast goal arrives while Go is playing.
export function ballCalls(sfx, prepare = load) {
  let phase, playing, queue = [];
  function add(key, at, life) {
    queue.push({ clip: prepare(key), at, until: at + life });
  }
  return (panels, now, busy) => {
    if (!panels) {
      phase = null;
      queue.length = 0;
      return;
    }
    if (!phase) for (const key of Object.keys(notes)) prepare(key);
    if (panels.cue === 'open') {
      const half = SCHEME_LEAD * 500 / HZ;
      queue.length = 0;
      add('ready', now, half);
      add('set', now + half, half);
    } else if (panels.cue === 'pop') {
      queue.length = 0;
      add('go', now, 1800);
    } else if (panels.cue === 'net') {
      add('goal', now, 3000);
      if (panels.winnerCall) prepare(panels.winnerCall);
    } else if (panels.cue === 'goal' && panels.winnerCall) {
      add(panels.winnerCall, now, 10000);
    } else if (phase === 'scored' && panels.phase === 'ready') {
      add('reset', now, 10000);
    }
    phase = panels.phase;
    while (queue.length && (queue[0].until <= now || queue[0].clip.failed)) queue.shift();
    if (!queue.length || busy || playing?.time() >= 0) return;
    if (!sfx.audio && sfx.audible()) void sfx.wake();
    const { clip, at } = queue[0];
    if (at > now || !clip.buffer || !sfx.ready || !sfx.limiter || !sfx.masterVolume.gain.value) return;
    playing = sfx.speech(clip.buffer, null, { spatial: false });
    if (playing) queue.shift();
  };
}
