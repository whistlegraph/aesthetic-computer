import { voxArp } from './vox-arp.mjs';
import { voiceBuffer } from './release-voice.mjs';
import { HZ, SCHEME_LEAD } from './world.mjs';

// A rising A major arpeggio, with a little skip on “has the ball”.
const notes = { ready: [57], set: [61], go: [64], goal: [69], reset: [57] };
const melodyFor = key => notes[key] || (key.startsWith('has-') ? [64, 66, 61, 64] : [64, 69]);

// Keep the quieter local harmony for browsers without the WASM singer.
export function ballHarmony(key, pcm, starts, rate) {
  const melody = melodyFor(key);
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

export function ballBuffer(key, data, signal, onDecoded) {
  return voiceBuffer(data, signal, {
    melody: melodyFor(key), onDecoded,
    fallback: (pcm, starts, rate) => ballHarmony(key, pcm, starts, rate),
  });
}

const clips = new Map();
function load(key) {
  if (!clips.has(key)) {
    const signal = AbortSignal.timeout(12000);
    const clip = {};
    clips.set(key, clip);
    if (clips.size > 64) clips.delete(clips.keys().next().value);
    // A slow singer should not cost us a call. Keep the decoded take
    // available until the sung one is ready, then retain only that one.
    fetch(new URL('./raxball-voice/' + key, import.meta.url), { signal })
      .then(res => res.ok ? res.json() : Promise.reject())
      .then(data => ballBuffer(key, data, signal, buffer => { clip.decoded = buffer; }))
      .then(buffer => { clip.buffer = buffer; delete clip.decoded; })
      .catch(() => { clip.failed = true; clips.delete(key); });
  }
  return clips.get(key);
}

// Feed only the clock's accepted ball packets. Cues are one tick long.
// Let every take finish, even if a fast goal arrives while Go is playing.
export function ballCalls(sfx, prepare = load) {
  let phase, playing, comment, counting = false, queue = [];
  function add(key, at, life) {
    queue.push({ key, clip: prepare(key), at, until: at + life });
  }
  return (panels, now, busy) => {
    if (!panels) {
      counting = false;
      phase = null;
      comment = null;
      queue.length = 0;
      return;
    }
    if (!phase) for (const key of Object.keys(notes)) prepare(key);
    // A delayed name must never follow a pass or hold up a goal.
    if (comment && (panels.phase !== 'play' || panels.lastTouch !== comment.seat ||
        now >= comment.until || comment.clip.failed)) comment = null;
    if (panels.phase === 'play' && panels.possessionCall && panels.lastTouch != null) {
      const key = panels.possessionCall;
      comment = { key, seat: panels.lastTouch, clip: prepare(key), at: now, until: now + 10000 };
    }
    if (panels.cue === 'open') {
      counting = false;
      const half = SCHEME_LEAD * 500 / HZ;
      queue.length = 0;
      add('ready', now, half);
      add('set', now + half, half);
    } else if (panels.cue === 'pop') {
      // A stalled tab can receive open and pop in the same task. If
      // Ready actually played, finish the count in order. Otherwise
      // skip the missed countdown (e.g. the player only just unmuted).
      if (counting && queue[0]?.key === 'set') {
        queue[0].at = now;
        queue[0].until = now + 6000;
      } else queue.length = 0;
      add('go', now, counting ? 8000 : 1800);
    } else if (panels.cue === 'net') {
      add('goal', now, counting ? 10000 : 3000);
      if (panels.winnerCall) prepare(panels.winnerCall);
    } else if (panels.cue === 'goal' && panels.winnerCall) {
      add(panels.winnerCall, now, 10000);
    } else if (phase === 'scored' && panels.phase === 'ready') {
      add('reset', now, 10000);
    }
    phase = panels.phase;
    while (queue.length && (queue[0].until <= now || queue[0].clip.failed)) queue.shift();
    const call = queue[0] || comment;
    if (!call || busy || playing?.time() >= 0) return;
    if (!sfx.audio && sfx.audible()) void sfx.wake();
    const { key, clip, at } = call;
    // Allow a new name a little longer than the time-critical cues.
    const buffer = clip.buffer || ((notes[key] || now - at >= 1500) && clip.decoded);
    if (at > now || !buffer || !sfx.ready || !sfx.limiter || !sfx.masterVolume.gain.value) return;
    playing = sfx.speech(buffer, null, { spatial: false });
    if (playing) {
      counting = key === 'ready' || key === 'set' || key === 'go';
      if (call === comment) comment = null;
      else queue.shift();
    }
  };
}
