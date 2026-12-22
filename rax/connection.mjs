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
    this.udpRtt = null;
    this.jitter = 0;
    this.lastReply = null;
    this.lastTrip = null;
    this.lastUdpReply = null;
    this.samples = 0;
    this.timeSamples = [];
    this.utcOffset = null;
    this.lastSnapshot = null;
    this.snapshotFloor = null;
    this.snapshotLag = 0;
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
    if (Number.isFinite(epoch)) this.time(trip, epoch - (at + trip / 2));
    if (this.rtt === null) this.rtt = trip;
    else {
      this.jitter += (Math.abs(trip - this.rtt) - this.jitter) * 0.15;
      this.rtt += (trip - this.rtt) * 0.15;
    }
    this.samples++;
    this.lastReply = now;
    this.lastTrip = trip;
    return true;
  }
  // The room's clock is read off the quickest trip of the last thirty, whichever lane made it.
  time(trip, offset) {
    this.timeSamples.push({ trip, offset });
    if (this.timeSamples.length > 30) this.timeSamples.shift();
    this.utcOffset = this.timeSamples.reduce((best, sample) => sample.trip <= best.trip ? sample : best).offset;
  }
  // 🕰️ A round trip on the datagram lane (movement-channel.mjs onEcho): `at`
  // as this page stamped the datagram, `epoch` the room's clock on its
  // receipt. It goes straight to the server and waits behind no lost packet,
  // so it is the shorter and the steadier trip, and the clock set by it is the
  // truer one. The bars and the MS label stay the socket's.
  echo(at, now, epoch) {
    const trip = now - at;
    if (!Number.isFinite(trip) || trip < 0 || trip > 5000 || !Number.isFinite(epoch)) return false;
    this.time(trip, epoch - (at + trip / 2));
    this.lastUdpReply = now;
    this.snapshotFloor = Math.min(this.snapshotFloor ?? Infinity, now - epoch);
    this.udpRtt = this.udpRtt === null ? trip : this.udpRtt + (trip - this.udpRtt) * 0.15;
    return true;
  }
  snapshot(tick, now, hz = 60, epoch) {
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
    // A queue can keep delivering increasingly old pictures at a steady
    // cadence. Compare server send time to the quickest observed delivery.
    // No wall clock on the client, and no dependence on simulation speed.
    if (Number.isFinite(epoch)) {
      const offset = now - epoch;
      this.snapshotFloor = Math.min(this.snapshotFloor ?? offset, offset);
      this.snapshotLag = offset - this.snapshotFloor;
    } else {
      this.snapshotFloor = null;
      this.snapshotLag = 0;
    }
  }
  routeDelay(now) {
    if (this.lastSnapshot === null) return 0;
    const behind = this.snapshotLag + Math.max(0, now - this.lastSnapshot);
    // A fast UDP picture can hide a stuck primary carrying reliable events.
    // Use the recent echo itself, never the long tail of a smoothed ping.
    if (this.firstProbe === null) return behind;
    const since = now - (this.lastReply ?? this.firstProbe);
    const trip = since < 2000 ? this.lastTrip ?? 0 : this.pending.size ? since - 1000 : 0;
    // UDP is optional. When both paths look equally slow, the problem
    // may be local. Without UDP the alternate has to prove itself.
    const udp = this.lastUdpReply !== null && now - this.lastUdpReply <= 2000;
    return Math.max(behind, udp && trip < 4 * this.udpRtt ? 0 : trip);
  }
  state(now, open, queued = 0) {
    const scaled = (value, floor, span) => Math.max(0, Math.min(1, (value - floor) / span));
    const snapshotAge = this.lastSnapshot === null ? null : this.snapshotLag + Math.max(0, now - this.lastSnapshot);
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
