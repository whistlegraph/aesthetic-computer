// Short effects at one world position can share a filter, including all the
// partials of a single impact. A moving voice always owns its own panner.
// Keep the two budgets separate so a burst cannot take a speaker's place.
export const SPATIAL = Object.freeze({
  effects: 8, near: 3, stereo: 56, layers: 176, moving: 12, speech: 3,
  busyPoints: 12, busyLayers: 32,
  nearMetres: 6, farMetres: 25, tail: .08, cooldown: 5,
});

export const finiteAudioValue = x => Number.isFinite(x) && Number.isFinite(Math.fround(x));
export const validPoint = p => !!p && finiteAudioValue(p.x) && finiteAudioValue(p.y) && finiteAudioValue(p.z);

export function position(pan, point) {
  if (pan.positionX) {
    pan.positionX.value = point.x;
    pan.positionY.value = point.y;
    pan.positionZ.value = point.z;
  } else pan.setPosition?.(point.x, point.y, point.z);
}

export class SpatialMixer {
  constructor(audio, health) {
    this.audio = audio;
    this.health = health;
    this.fixed = [];
    this.moving = new Map();
    this.ends = [];
    this.nextEnd = Infinity;
    this.coolUntil = this.busyUntil = 0;
    this.reused = this.shared = this.skipped = this.fallbacks = 0;
  }
  distance(p) {
    const l = this.audio.listener;
    if (!l?.positionX) return undefined;
    return Math.hypot(p.x - l.positionX.value, p.y - l.positionY.value, p.z - l.positionZ.value);
  }
  // A failed kernel must not take down the rest of the graph. Leave
  // connections and level automation intact while switching to stereo.
  protect(busy = false) {
    const now = this.audio.currentTime;
    if (now >= this.coolUntil) this.fallbacks++;
    this.coolUntil = now + SPATIAL.cooldown;
    if (busy) this.busyUntil = now + SPATIAL.cooldown;
    for (const {pan} of this.fixed) if (pan.panningModel === 'HRTF') pan.panningModel = 'equalpower';
    for (const pan of this.moving.keys()) pan.panningModel = 'equalpower';
    this.moving.clear();
  }
  // The device counter is optional. Two consecutive losses of audio time
  // also catch a starving render thread in the desktop app. A late frame
  // with an advancing audio clock is harmless.
  observe(live, now, stats) {
    const time = this.audio.currentTime;
    const prev = this.last;
    this.last = live ? {now, time, events:stats?.underrunEvents} : null;
    if (!prev || !live) { this.late = this.underrun = false; return; }
    const elapsed = now - prev.now;
    const late = elapsed >= 150 && elapsed < 1500 &&
      elapsed - (time - prev.time) * 1000 > Math.max(45, .15 * elapsed);
    // A brief device glitch may need only lighter panning. Thin new layers
    // if stereo also misses a deadline or the audio clock is falling behind.
    const missed = this.last.events - prev.events;
    const stalled = late && this.late;
    if (stalled || missed >= 2 || (missed > 0 && (this.underrun || time < this.coolUntil)))
      this.protect(stalled || time < this.coolUntil);
    this.underrun = missed > 0;
    this.late = late;
  }
  enable(pan) {
    try {
      pan.panningModel = 'HRTF';
      if (pan.panningModel === 'HRTF') return true;
    } catch {}
    this.protect();
    return false;
  }
  // Moving emitters renew while audible. Reserve a few filters for voices
  // and radio. Only an unrefreshed owner can yield its filter to a newcomer.
  focus(pan, distance, priority = false, inside = .05, outside = .1) {
    const now = this.audio.currentTime, active = this.moving.get(pan);
    if (now < this.coolUntil || (distance !== undefined &&
        (!Number.isFinite(distance) || distance < (active ? inside : outside)))) {
      if (active) this.moving.delete(pan);
      if (pan.panningModel !== 'equalpower') pan.panningModel = 'equalpower';
      return;
    }
    if (active) {
      active.last = now;
      active.priority = priority;
      return;
    }
    const regularLimit = SPATIAL.moving - SPATIAL.speech;
    if (this.moving.size >= regularLimit) {
      let regular = 0, stale, staleRegular;
      for (const [other, owner] of this.moving) {
        if (!owner.priority) regular++;
        if (now - owner.last < 3) continue;
        stale ??= other;
        if (!owner.priority) staleRegular ??= other;
      }
      const full = !priority && regular >= regularLimit;
      if (full || this.moving.size >= SPATIAL.moving) {
        const other = full ? staleRegular : staleRegular ?? stale;
        if (!other) return;
        other.panningModel = 'equalpower';
        this.moving.delete(other);
      }
    }
    if (this.enable(pan)) this.moving.set(pan, {last:now, priority});
  }
  release(pan) {
    this.moving.delete(pan);
  }
  sweep() {
    const now = this.audio.currentTime;
    if (this.nextEnd <= now) {
      this.nextEnd = Infinity;
      let n = 0;
      for (const end of this.ends) {
        if (end <= now) continue;
        this.ends[n++] = end;
        if (end < this.nextEnd) this.nextEnd = end;
      }
      this.ends.length = n;
    }
    // The listener can move through a ringing point after its attack.
    for (const s of this.fixed) {
      if (s.output && s.until + 1 < now) {
        s.pan.disconnect();
        s.output = null;
      }
      if (s.until > now && s.pan.panningModel === 'HRTF' && this.distance(s) < .05)
        s.pan.panningModel = 'equalpower';
    }
  }
  // Only the mixer may move or disconnect these nodes. Use the audio clock,
  // including scheduled starts, replay speed and a drain time for the kernel.
  effect(point, output, end, ref = 2, rolloff = 1.4, cheap = false) {
    const now = this.audio.currentTime;
    if (!validPoint(point) || !Number.isFinite(end) || end < now) return null;
    const distance = this.distance(point), busy = now < this.busyUntil;
    if (this.nextEnd <= now) this.sweep();
    if (this.ends.length >= (busy ? SPATIAL.busyLayers : SPATIAL.layers)) { this.skipped++; return null; }
    if (distance < .05 || !this.audio.createPanner) return this.admit(output, end);
    const near = distance <= SPATIAL.nearMetres;
    const prefer = !cheap && now >= this.coolUntil && (distance === undefined || distance <= SPATIAL.farMetres);
    let used = 0, playing = 0, hot, light, match;
    for (const s of this.fixed) {
      if (s.until <= now) {
        if (s.pan.panningModel === 'HRTF') hot ??= s;
        else light ??= s;
        continue;
      }
      playing++;
      if (s.pan.panningModel === 'HRTF') used++;
      if (s.output === output && s.ref === ref && s.rolloff === rolloff && s.cheap === cheap &&
          s.x === point.x && s.y === point.y && s.z === point.z) { match = s; break; }
    }
    if (match) {
      match.until = Math.max(match.until, end + SPATIAL.tail);
      this.shared++;
    } else {
      const limit = busy ? SPATIAL.busyPoints : SPATIAL.effects + SPATIAL.stereo;
      const reserve = near ? 0 : SPATIAL.near;
      if (playing >= limit - reserve) { this.skipped++; return null; }
      const hrtf = prefer && used < SPATIAL.effects - reserve;
      // Avoid repeatedly tearing down an idle convolution kernel for a
      // cheap sound. Share idle capacity when the pool fills.
      let slot = hrtf ? hot ?? light : light;
      if (!slot && this.fixed.length >= limit) slot = hot;
      if (slot) this.reused++;
      else {
        slot = { pan: this.audio.createPanner() };
        this.fixed.push(slot);
        this.health?.count('panners');
      }
      const {pan} = slot;
      // A dormant HRTF kernel still remembers its last azimuth. Without
      // resetting it, a click on the right can start in the old left ear.
      if (slot.until && pan.panningModel === 'HRTF') pan.panningModel = 'equalpower';
      if (slot.output !== output) {
        if (slot.output) pan.disconnect();
        pan.connect(output);
      }
      Object.assign(slot, { x:point.x, y:point.y, z:point.z, output, until:end + SPATIAL.tail, ref, rolloff, cheap });
      position(pan, point);
      pan.refDistance = ref;
      pan.rolloffFactor = rolloff;
      pan.maxDistance = 60;
      if (hrtf && pan.panningModel !== 'HRTF') this.enable(pan);
      else if (!hrtf && pan.panningModel !== 'equalpower') pan.panningModel = 'equalpower';
      match = slot;
    }
    return this.admit(match.pan, end);
  }
  admit(output, end) {
    this.ends.push(end);
    this.nextEnd = Math.min(this.nextEnd, end);
    return output;
  }
  snapshot() {
    const now = this.audio.currentTime, active = this.fixed.filter(s => s.until > now);
    return {
      allocated:this.fixed.length, active:active.length, layers:this.ends.filter(end => end > now).length,
      hrtf:active.filter(s => s.pan.panningModel === 'HRTF').length,
      moving:this.moving.size, stereoOnly:now < this.coolUntil, busy:now < this.busyUntil,
      shared:this.shared, reused:this.reused, skipped:this.skipped, fallbacks:this.fallbacks,
    };
  }
}
