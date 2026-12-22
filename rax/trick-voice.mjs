// 🎙️ One announcer per body. The local mat follows the displayed flight.
// The room supplies other players' tricks, landed names and ranked results.
import { audibleDuration, loadCall } from './ball-calls.mjs';
import { bounceCount, callLine, countKey, lessonKey } from './trick-calls.mjs';
import { bounceMath } from './trampoline-combo.mjs';
import { CFG, HZ } from './world.mjs';

// How long a line may wait for its turn, and for its sung take, in ms.
const LIFE = { count: 800, lesson: 1600, trick: 1500, end: 2600, best: 4200, record: 4200 };
const SING = { count: 120, lesson: 0, trick: 350, end: 450, best: 450, record: 450 };
const VOLUME = [.3, .33, .37, .41];

function stop(seat) {
  seat.voice?.stop();
  seat.voice = seat.playing = null;
  seat.until = 0;
}

function discard(seat, matches) {
  if (!seat) return;
  if (seat.playing && matches(seat.playing)) stop(seat);
  seat.waiting = seat.waiting.filter(line => !matches(line));
}

// The counter stays up through compression. Leave room for the audio
// pickup and a tick of uncertainty before the next takeoff.
function lessonTake(beat, rate, release, clip, buffer) {
  if (beat?.phase !== 'rise') return null;
  const flight = (2 - beat.progress) * beat.launch / CFG.gravity;
  const room = (flight + release / HZ) / rate - .08;
  if (buffer.duration <= room) return buffer;
  return clip.brief?.duration <= room ? clip.brief : null;
}

export function trickVoice(sfx, { prepare = loadCall, available = () => true, localSeat = () => -1 } = {}) {
  const seats = new Map();
  let last = 0, warmed = false, run = null;
  const pump = () => frame(last);
  const quiet = () => !available() || (sfx.masterVolume && !sfx.masterVolume.gain.value);

  function warm() {
    if (warmed) return;
    warmed = true;
    for (const n of [1, 2, 3]) prepare(countKey(n));
  }

  function queue(call, now, where, flight = null) {
    let seat = seats.get(call.seat);
    if (!seat) seats.set(call.seat, seat = { waiting: [], voice: null, until: 0 });
    seat.where = where;
    warm();
    if (call.kind === 'count') {
      seat.waiting = seat.waiting.filter(line => line.kind !== 'count');
      const next = countKey(call.count + 1);
      if (next) prepare(next);
    } else if (call.kind === 'trick') {
      // A named landing takes the place of a lesson that hasn't started.
      seat.waiting = seat.waiting.filter(line => line.kind !== 'lesson');
    }
    for (const key of call.keys.slice(0, 3)) {
      const line = callLine(key);
      if (!line || (line.kind === 'lesson' && !flight)) continue;
      const clip = prepare(key, call);
      seat.waiting.push({ key, kind: line.kind, game: call.game, heat: line.heat, clip, at: now, life: LIFE[line.kind], flight });
      if (!flight && !clip.buffer) {
        clip.decoding?.then(pump);
        clip.ready?.then(pump);
      }
    }
  }

  // A delayed room echo must never count the local mat a second time.
  function hear(call, now, where) {
    if (!Array.isArray(call?.keys) || !Number.isInteger(call.seat)) return;
    if (call.kind === 'count' && (run || (call.game === 'bounce' && call.seat === localSeat()))) return;
    if (run && call.game === 'bounce' && call.seat !== run.seat) return;
    queue(call, now, where);
    frame(now);
  }

  // Called after drawing, with the actual equation that fit beside the count.
  // A rollback onto the same takeoff must not say it again.
  function bounce(now, player, side, rate = 1, where = () => run?.player, release = 0) {
    const id = localSeat(), count = id >= 0 ? bounceCount(player) : 0;
    const phase = player?.trampolineBeat?.phase;
    const sameRider = run && id === run.seat && player?.alive && player.life === run.life;
    if (run && (!count || !sameRider)) {
      discard(seats.get(run.seat), line => line.flight);
      // Rewinding the first takeoff briefly shows zero before it rises again.
      if (sameRider && phase === 'compress' && run.count === 1 && run.said) return;
      run = null;
      if (!count) frame(now);
    }
    if (!count) {
      if (!warmed && id >= 0 && (phase === 'ready' || phase === 'compress') && !quiet()) warm();
      return;
    }
    if (count !== run?.count) {
      const peak = run?.peak ?? 0;
      run = { seat: id, life: player.life, count, peak: Math.max(peak, count), equation: side?.line };
      // The rider needs one unambiguous number, even beside another jumper
      // or while linking flips. Other screens still hear the room's calls.
      for (const [body, seat] of seats)
        discard(seat, line => body === id || line.kind === 'count' || line.game === 'bounce');
      if (count > peak && phase === 'rise' && !quiet()) {
        const keys = [countKey(count)];
        if (side && count > 1) keys.push(lessonKey(side.style, side.line));
        queue({ seat: id, kind: 'count', game: 'bounce', count, keys }, now, where, run);
        const next = side && bounceMath(count + 1)?.[1];
        if (next) prepare(lessonKey(...next));
      }
    }
    run.player = player;
    run.rate = rate;
    run.release = release;
    if (run.equation !== side?.line) run.equation = null;
    frame(now, run);
  }

  function frame(now, shown = null) {
    last = now;
    if (quiet()) {
      for (const seat of seats.values()) {
        seat.waiting = [];
        if (seat.playing?.flight) stop(seat);
      }
      return;
    }
    if (![...seats.values()].some(seat => seat.waiting.length || seat.voice)) return;
    if (!sfx.audio && sfx.audible?.()) void sfx.wake();
    if (!sfx.ready || !sfx.limiter) return;
    const current = sfx.audio.currentTime;
    for (const seat of seats.values()) {
      if (seat.voice) {
        if (seat.voice.time() < 0 || current >= seat.until) seat.voice = seat.playing = null;
        else if (seat.playing.kind === 'lesson' && !run?.equation) stop(seat);
        else seat.voice.at(seat.where?.());
      }
      seat.waiting = seat.waiting.filter(line => now - line.at <= line.life && !line.clip.failed);
      const line = seat.waiting[0];
      if (!line || current < seat.until) continue;
      // Check local audio on a drawn frame, never on an async decode or a packet.
      if (line.flight ? line.flight !== shown : run && line.game === 'bounce') continue;
      let buffer = line.clip.buffer || (now - line.at >= SING[line.kind] && line.clip.decoded);
      if (!buffer) continue;
      if (line.kind === 'lesson') {
        buffer = run.said && run.equation && lessonTake(run.player.trampolineBeat, run.rate, run.release, line.clip, buffer);
        if (!buffer) { seat.waiting.shift(); continue; }
      }
      const voice = sfx.speech(buffer, seat.where?.() ?? null, { spatial: true, volume: VOLUME[line.heat], refDistance: 6 });
      if (!voice) continue;
      if (line.flight && line.kind === 'count') run.said = true;
      seat.playing = seat.waiting.shift();
      seat.voice = voice;
      const duration = line.flight && line.kind === 'count' ? audibleDuration(buffer) : buffer.duration;
      seat.until = (voice.began ?? current) + duration + .02;
    }
  }

  function clear() {
    for (const seat of seats.values()) stop(seat);
    seats.clear();
    warmed = false;
    run = null;
  }
  return { hear, bounce, frame, clear };
}
