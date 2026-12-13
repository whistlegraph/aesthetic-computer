// Monotonic local-clock echo: server time and clock synchronization aren't needed.
export class Connection {
  constructor() {
    this.reset();
  }
  reset() {
    this.next = 0;
    this.firstProbe = null;
    this.pending = new Map();
    this.rtt = null;
    this.jitter = 0;
    this.lastReply = null;
    this.samples = 0;
    this.timeSamples = [];
    this.utcOffset = null;
    this.lastSnapshot = null;
    this.arrivalJitter = 0;
    this.lastTick = null;
  }
  probe(now, canSend = true) {
    for (const [id, at] of this.pending)
      if (now - at > 5000) this.pending.delete(id);
    if (!canSend || now < this.next) return null;
    this.firstProbe ??= now;
    this.next = now + 1000;
    this.pending.set(now, now);
    return { type: 'ping', at: now };
  }
  reply(at, now, epoch) {
    if (!this.pending.has(at)) return false;
    this.pending.delete(at);
    const trip = now - at;
    if (!Number.isFinite(trip) || trip < 0 || trip > 5000) return false;
    if (Number.isFinite(epoch)) {
      this.timeSamples.push({ trip, offset: epoch - (at + trip / 2) });
      if (this.timeSamples.length > 30) this.timeSamples.shift();
      this.utcOffset = this.timeSamples.reduce((best, sample) => sample.trip <= best.trip ? sample : best).offset;
    }
    if (this.rtt === null) this.rtt = trip;
    else {
      this.jitter += (Math.abs(trip - this.rtt) - this.jitter) * 0.15;
      this.rtt += (trip - this.rtt) * 0.15;
    }
    this.samples++;
    this.lastReply = now;
    return true;
  }
  snapshot(tick, now, hz = 60) {
    if (
      this.lastTick !== null &&
      tick > this.lastTick &&
      now - this.lastSnapshot < 2000
    ) {
      const delta = Math.abs(
        now - this.lastSnapshot - ((tick - this.lastTick) * 1000) / hz,
      );
      this.arrivalJitter += (delta - this.arrivalJitter) * 0.1;
    }
    this.lastSnapshot = now;
    this.lastTick = tick;
  }
  state(now, open, queued = 0) {
    const scaled = (value, floor, span) => Math.max(0, Math.min(1, (value - floor) / span));
    const snapshotAge = this.lastSnapshot === null ? null : Math.max(0, now - this.lastSnapshot);
    const echoAt = this.lastReply ?? this.firstProbe;
    const echoAge = echoAt === null ? null : Math.max(0, now - echoAt);
    const stalled = snapshotAge > 1000 || echoAge > 3500 || queued >= 8192;
    const delay = Math.max(scaled(this.rtt, 60, 460) * .85, scaled(snapshotAge, 120, 1500),
      scaled(echoAge, 1400, 2100), scaled(queued, 256, 7936));
    const uneven = Math.max(scaled(this.arrivalJitter, 8, 64), scaled(this.jitter, 12, 125));
    const measured = open && this.rtt !== null;
    const bars = measured && !stalled ? Math.max(1, Math.round(4 * (1 - Math.max(delay, uneven)))) : 0;
    return {
      bars, measured, delay, uneven, snapshotAge, echoAge,
      label: !open
        ? 'OFFLINE'
        : stalled
          ? 'STALLED'
          : this.rtt === null
            ? '...'
            : `${Math.round(this.rtt)} MS`,
      rtt: this.rtt,
      jitter: this.jitter,
      arrivalJitter: this.arrivalJitter,
      samples: this.samples,
      queued,
      stalled,
    };
  }
  shoddy(now) {
    if (this.lastSnapshot === null) return 0;
    const { delay, uneven } = this.state(now, true);
    return Math.max(delay, uneven);
  }
}
