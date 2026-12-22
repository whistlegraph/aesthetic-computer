import { SERVE } from './bowl-soccer.mjs';
import { voxArp } from './vox-arp.mjs';
import { voiceBuffer } from './release-voice.mjs';
import { HZ, SCHEME_LEAD } from './world.mjs';
import { callMelody } from './trick-calls.mjs';

// A rising A major arpeggio, with a little skip on “has the ball”.
const notes = { clean: [69, 76], ready: [57], set: [61], go: [64], goal: [69], reset: [57] };
const melodyFor = key => notes[key] || callMelody(key) || (key.startsWith('bop') ? [61, 64, 69] :
  key.startsWith('has-') ? [64, 66, 61, 64] : [64, 69]);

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

export async function ballBuffer(key, data, signal, onDecoded) {
  // Speak the explanation between sung counts in the announcer's natural voice.
  if (key.startsWith('math-')) return voiceBuffer(data, signal, { spoken: true, onDecoded });
  const audio = await voiceBuffer(data, signal, {
    melody: melodyFor(key), onDecoded,
    fallback: (pcm, starts, rate) => ballHarmony(key, pcm, starts, rate),
  });
  // Echo short calls with a tiny three-note pluck inside the take. No
  // separate timers or extra voices to drift across a delayed serve.
  if (data.starts.length === 1) {
    const pcm = audio.getChannelData(0), rate = audio.sampleRate;
    const start = Math.round((data.starts[0] + .025) * rate);
    const step = Math.min(Math.round(.085 * rate), Math.floor((pcm.length - start - .05 * rate) / 3));
    const root = melodyFor(key)[0];
    // (a count sung at the top of the scale still gets its three plucks)
    const arp = [57,61,64,69,73,76,81,85,88].filter(note => note >= root).slice(0,3);
    if (step > .035 * rate) {
      for (const [i, note] of arp.entries()) {
        const hz = 440 * 2 ** ((note - 69) / 12);
        for (let j = 0; j < step; j++) {
          const t = j / step;
          pcm[start + i * step + j] += .018 * Math.sin(2 * Math.PI * hz * j / rate) *
            Math.min(1, 14 * t) * (1 - t) ** 2;
        }
      }
    }
  }
  return audio;
}

// Prutti's takes can end in 200 ms of silence. Protect the last consonant
// and any trailing harmony while making that pause available for speech.
export function audibleDuration(buffer) {
  const pcm = buffer.getChannelData?.(0);
  if (!pcm) return buffer.duration;
  let end = pcm.length;
  while (end && Math.abs(pcm[end - 1]) < .002) end--;
  return Math.min(buffer.duration, end / buffer.sampleRate + .04);
}

// Keep a brisk reading for short flights. The tablet's tape transport
// changes the pace without raising the pitch.
async function briefLesson(buffer) {
  const { TapeStretch } = await import('./tape-stretch.mjs');
  const rate = buffer.sampleRate, pcm = buffer.getChannelData(0);
  const speed = 1.25, length = Math.ceil(audibleDuration(buffer) * rate / speed);
  const take = new AudioBuffer({ numberOfChannels: 1, length, sampleRate: rate });
  const out = take.getChannelData(0), tape = new TapeStretch(rate, rate);
  for (let i = 0; i < length; i++) out[i] = tape.read(pcm, i * speed, speed, 1);
  return take;
}

const clips = new Map();
// The announcer's takes, shared with the trick calls (trick-voice.mjs).
export function loadCall(key) { return load(key); }
function load(key) {
  if (!clips.has(key)) {
    const signal = AbortSignal.timeout(12000);
    const clip = {};
    clips.set(key, clip);
    if (clips.size > 128) clips.delete(clips.keys().next().value);
    // A slow singer should not cost us a call. Keep the decoded take
    // available until the sung one is ready, then retain only that one.
    let decoded;
    clip.decoding = new Promise(resolve => { decoded = resolve; });
    clip.ready = fetch(new URL('./raxball-voice/' + key, import.meta.url), { signal })
      .then(res => res.ok ? res.json() : Promise.reject())
      .then(data => ballBuffer(key, data, signal, buffer => { clip.decoded = buffer; decoded(); }))
      .then(async buffer => {
        clip.buffer = buffer;
        delete clip.decoded;
        if (key.startsWith('math-')) clip.brief = await briefLesson(buffer).catch(() => null);
      })
      .catch(() => { clip.failed = true; clips.delete(key); decoded(); });
  }
  return clips.get(key);
}

// A packet announces a play, not a metronome beat. Book the serve on Web
// Audio's clock so neither a missing packet nor a late onended delays Go.
export function ballCalls(sfx, prepare = load, available = () => true) {
  let phase, comment;
  const pending = new Map(), booked = new Map();

  function add(key, at, life) {
    const clip = prepare(key);
    const call = { clip, at, life };
    pending.set(key, call);
    // A new handle can finish rendering while the ball is at rest.
    if (!clip.buffer) {
      const retry = () => { if (pending.get(key) === call) play(performance.now()); };
      clip.decoding?.then(retry);
      clip.ready?.then(retry);
    }
  }
  function cancel(key) {
    pending.delete(key);
    const slot = booked.get(key);
    if (slot && slot.start > sfx.audio.currentTime) {
      slot.voice.stop();
      booked.delete(key);
    }
  }
  function clear() {
    pending.clear();
    for (const key of booked.keys()) cancel(key);
    comment = null;
  }
  function play(now) {
    if (!available() || (sfx.masterVolume && !sfx.masterVolume.gain.value)) {
      // A chat line or mute can begin after the countdown was scheduled.
      for (const key of booked.keys()) cancel(key);
      return;
    }
    if (!pending.size) return;
    if (!sfx.audio && sfx.audible()) void sfx.wake();
    if (!sfx.ready || !sfx.limiter || !sfx.masterVolume.gain.value) return;
    const current = sfx.audio.currentTime, speaker = sfx.speakerTime(now);
    let next = current + .005;
    for (const [key, slot] of booked) {
      if (slot.end <= current || slot.voice.time() < 0) booked.delete(key);
      else next = Math.max(next, slot.end + .025);
    }
    for (const [key, call] of pending) {
      const { clip, at, life } = call;
      const target = speaker + (at - now) / 1000;
      const when = Math.max(next, target);
      // A quick re-serve can arrive while Reset is still sounding. Fit a
      // fresh Ready in the gap only if Set can keep its original beat.
      const afterReset = key === 'ready' && booked.has('reset') && now-at <= life &&
        clip.buffer && when + clip.buffer.duration + .12 <= speaker + (pending.get('set')?.at-now)/1000;
      if (clip.failed || (!afterReset && when > target + life / 1000)) {
        pending.delete(key);
        continue;
      }
      // Give a new name a short chance to sing, then use the full take.
      const wait = notes[key] ? -150 : key.startsWith('bop') ? life - 300 : 250;
      const buffer = clip.buffer || (now - at >= wait && clip.decoded);
      if (!buffer || when > current + 3.1) break;
      const voice = sfx.speech(buffer, SERVE, { spatial: true, volume: .38, refDistance: 6, when });
      if (!voice) break;
      pending.delete(key);
      booked.set(key, { voice, start: when, end: when + buffer.duration });
      next = when + buffer.duration + .025;
    }
  }
  return (panels, now, tick, rate = 1) => {
    if (!panels) {
      clear();
      phase = null;
      return;
    }
    if (!phase) for (const key of Object.keys(notes)) prepare(key);
    // The same room UTC as the server ping. A backed-up socket can
    // deliver many consecutive snapshots at once, all with old ticks.
    const lag = Number.isFinite(panels.cueAt) ? sfx.clock() - panels.cueAt : NaN;
    const stamped = lag >= 0;
    const event = stamped ? now - lag : now;
    if (comment && (panels.phase !== 'play' || panels.lastTouch !== comment.seat)) {
      cancel(comment.key);
      comment = null;
    }
    if (panels.cue === 'open') {
      clear();
      const step = 1000 / (HZ * rate);
      const age = tick != null && Number.isFinite(panels.startedAt) ? Math.max(0, tick - panels.startedAt) : 0;
      const start = stamped ? event - step : now - age * step;
      const serve = start + SCHEME_LEAD * step;
      add('ready', start, 500);
      add('set', (start + serve) / 2, 450);
      add('go', serve, 600);
    } else if (panels.cue === 'pop') {
      cancel('ready');
      cancel('set');
      // If the countdown was missed, or the actual launch came early,
      // play Go now. A take already underway or finished is never repeated.
      if (!booked.has('go') || booked.get('go').start > sfx.audio.currentTime + .06) {
        cancel('go');
        add('go', event, 1000);
      }
    } else if (panels.cue === 'net') {
      clear();
      add('goal', event, 1800);
      if (panels.winnerCall) prepare(panels.winnerCall);
    } else if (panels.cue === 'goal' && panels.winnerCall) {
      add(panels.winnerCall, event, 2200);
    } else if (phase === 'scored' && panels.phase === 'ready') {
      // A slow first-time render must not read out the previous result.
      pending.clear();
      add('reset', now, 1400);
    } else if (panels.phase === 'play' && panels.bopCall) {
      if (comment) cancel(comment.key);
      comment = null;
      add(panels.bopCall, event, 2200);
    } else if (panels.phase === 'play' && panels.possessionCall && panels.lastTouch != null) {
      comment = { key: panels.possessionCall, seat: panels.lastTouch };
      add(comment.key, event, 3000);
    }
    phase = panels.phase;
    play(now);
  };
}
