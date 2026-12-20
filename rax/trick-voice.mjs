// 🎙️ The announcer's trick calls (trick-calls.mjs), heard from where the trick
// was done. One voice a body: a newer count replaces one still waiting, a line
// that has waited too long is never said, and each take is sung on its notes by
// the same singer as the Raxball calls (ball-calls.mjs).
import { loadCall } from './ball-calls.mjs';
import { callLine, countKey } from './trick-calls.mjs';

// How long a line may wait for its turn, and for its sung take, in ms.
const LIFE = { count: 800, trick: 1500, end: 2600, best: 4200, record: 4200 };
const SING = { count: 120, trick: 350, end: 450, best: 450, record: 450 };
// The hotter the call, the louder.
const VOLUME = [.3, .33, .37, .41];

export function trickVoice(sfx, { prepare = loadCall, available = () => true } = {}) {
  const seats = new Map(); // seat → { waiting, voice, until, where }
  let last = 0, warmed = false;
  const pump = () => frame(last);

  // `call`: a 'trickcall' event of the room. `where`: () => that body's place now.
  function hear(call, now, where) {
    if (!Array.isArray(call?.keys) || !Number.isInteger(call.seat)) return;
    let seat = seats.get(call.seat);
    if (!seat) seats.set(call.seat, seat = { waiting: [], voice: null, until: 0 });
    seat.where = where;
    // Somebody here is doing tricks: have the first numbers sung before they are wanted.
    if (!warmed) {
      warmed = true;
      for (const n of [1, 2, 3]) prepare(countKey(n));
    }
    if (call.kind === 'count') {
      seat.waiting = seat.waiting.filter(line => line.kind !== 'count');
      // The next number is probably wanted within the second: have it sung by then.
      const next = countKey(call.count + 1);
      if (next) prepare(next);
    }
    for (const key of call.keys.slice(0, 3)) {
      const line = callLine(key);
      if (!line) continue;
      const clip = prepare(key);
      seat.waiting.push({ key, kind: line.kind, heat: line.heat, clip, at: now, life: LIFE[line.kind] });
      if (!clip.buffer) {
        clip.decoding?.then(pump);
        clip.ready?.then(pump);
      }
    }
    frame(now);
  }

  function frame(now) {
    last = now;
    if (!available() || (sfx.masterVolume && !sfx.masterVolume.gain.value)) {
      for (const seat of seats.values()) seat.waiting = [];
      return;
    }
    if (![...seats.values()].some(seat => seat.waiting.length || seat.voice)) return;
    if (!sfx.audio && sfx.audible?.()) void sfx.wake();
    if (!sfx.ready || !sfx.limiter) return;
    const current = sfx.audio.currentTime;
    for (const seat of seats.values()) {
      if (seat.voice) {
        if (seat.voice.time() < 0 || current >= seat.until) seat.voice = null;
        else seat.voice.at(seat.where?.());
      }
      seat.waiting = seat.waiting.filter(line => now - line.at <= line.life && !line.clip.failed);
      const line = seat.waiting[0];
      if (!line || current < seat.until) continue;
      // Give the singer a moment, then say the plain take: a count cannot wait.
      const buffer = line.clip.buffer || (now - line.at >= SING[line.kind] && line.clip.decoded);
      if (!buffer) continue;
      const voice = sfx.speech(buffer, seat.where?.() ?? null, { spatial: true, volume: VOLUME[line.heat], refDistance: 6 });
      if (!voice) continue;
      seat.waiting.shift();
      seat.voice = voice;
      seat.until = current + buffer.duration + .02;
    }
  }

  function clear() {
    for (const seat of seats.values()) {
      seat.waiting = [];
      seat.voice?.stop();
    }
    seats.clear();
  }
  return { hear, frame, clear };
}
