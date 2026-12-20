// Only the game's own graph is measured. Two local taps distinguish a quiet
// source from a silent output while the game is still making sound.
export const LEASE_FADE_SECONDS = .45, LEASE_END_SECONDS = .52;
export const CLIENT_AGENTS = ['app', 'safari', 'chrome', 'firefox', 'other'];
const states = ['running', 'suspended', 'interrupted', 'closed', 'muted', 'parked', 'starting'];
const paths = ['worklet', 'script', 'pending'];
const faults = ['reported', 'underrun', 'lease', 'invalid', 'suspended', 'interrupted', 'clock',
  'silent-mix', 'silent-output', 'processor', 'output', 'device', 'closed'];
const counters = ['checks', 'mixChecks', 'outputChecks', 'reports', 'panners', 'glassTicks', 'underruns', 'underrunMs', 'leaseGaps', 'leaseMaxMs',
  'invalidSamples', 'gapMaxMs', 'processorErrors', 'recoveries'];

// The same bounded schema goes to the anonymous frame ring and private journal.
export function audioRow(input) {
  if (!states.includes(input?.state) || !paths.includes(input.path)) return;
  const row = { state: input.state, path: input.path };
  if (faults.includes(input.fault)) {
    row.fault = input.fault;
    if (CLIENT_AGENTS.includes(input.agent)) row.agent = input.agent;
  }
  for (const key of counters) {
    const n = input[key];
    if (Number.isFinite(n) && n >= 0) row[key] = Math.min(600000, Math.round(n));
  }
  return row;
}

export class AudioHealth {
  constructor() {
    this.window = {};
    this.reset();
  }
  reset() {
    this.previous = this.problem = this.stats = null;
    this.lastLease = null;
    this.expired = false;
  }
  count(key, n = 1) { this.window[key] = (this.window[key] || 0) + n; }
  report() {
    this.state ||= 'starting';
    this.path ||= 'pending';
    this.window.reports = 1;
    this.fault('reported');
  }
  fault(reason) {
    if (faults.indexOf(reason) > faults.indexOf(this.window.fault)) this.window.fault = reason;
  }
  // Check at both ends. The watchdog can outlive a failing frame loop,
  // while a busy main thread may resume drawing before the watchdog runs.
  checkLease(t) {
    if (this.lastLease == null || t < this.lastLease + LEASE_END_SECONDS) return;
    if (!this.expired) this.count('leaseGaps');
    this.expired = true;
    this.window.leaseMaxMs = Math.max(this.window.leaseMaxMs || 0, (t - this.lastLease) * 1000);
    this.fault('lease');
  }
  lease(t) {
    this.checkLease(t);
    this.lastLease = t;
    this.expired = false;
  }
  // The browser may expose cumulative device underruns. Never treat an
  // unsupported counter as evidence that playback was uninterrupted.
  playback(stats) {
    if (!Number.isFinite(stats?.underrunEvents) || !Number.isFinite(stats.underrunDuration)) return;
    const current = { events: stats.underrunEvents, ms: stats.underrunDuration * 1000 };
    if (this.stats) {
      const events = Math.max(0, current.events - this.stats.events);
      const ms = Math.max(0, current.ms - this.stats.ms);
      this.count('underruns', events);
      this.count('underrunMs', ms);
      if (events || ms) this.fault('underrun');
    }
    this.stats = current;
  }
  // Poll on wall time as a stopped audio clock cannot drive its own watchdog.
  // A persistent fault gets one repair attempt, then a cooldown before retry.
  poll({ now, time, state, path, input, output, bed, stats }) {
    this.state = state;
    this.path = path;
    if (state === 'muted' || state === 'parked' || state === 'starting') {
      this.reset();
      return;
    }
    if (state === 'running') this.checkLease(time);
    if (typeof input === 'boolean' && typeof output === 'boolean') {
      this.count('checks');
      if (input) this.count('mixChecks');
      if (output) this.count('outputChecks');
    }
    this.playback(stats);
    const last = this.previous;
    this.previous = { now, time };
    const reason = state !== 'running' ? state :
      last && time === last.time ? 'clock' :
      path === 'pending' ? 'output' :
      output === false && input ? 'silent-output' :
      output === false && bed ? 'silent-mix' : null;
    if (!reason) {
      if (this.problem?.confirmed) {
        // No reading while the frame lease is fading is not a recovery.
        if (this.problem.reason.startsWith('silent-') && !output) return;
        this.fault(this.problem.reason);
        this.count('recoveries');
        this.window.gapMaxMs = Math.max(this.window.gapMaxMs || 0, now-this.problem.since);
      }
      this.problem = null;
      return;
    }
    if (this.problem?.reason !== reason)
      this.problem = { reason, since: reason === 'clock' ? last.now : now, retry: 0 };
    const gap = now - this.problem.since;
    if (gap < (reason === 'output' ? 3000 : reason === 'clock' ? 1500 : 750)) return;
    this.problem.confirmed = true;
    this.fault(reason);
    this.window.gapMaxMs = Math.max(this.window.gapMaxMs || 0, gap);
    if (now >= this.problem.retry) {
      this.problem.retry = now + 5000;
      return reason;
    }
  }
  clear() { this.window = {}; }
  summary(clear = false) {
    const row = audioRow({ state:this.state, path:this.path, ...this.window });
    if (clear && row) this.clear();
    return row;
  }
}

// Reuse a small local buffer. No audio, levels or device labels leave the tab.
export function signalProbe(audio, node) {
  const tap = audio.createAnalyser();
  tap.fftSize = 2048;
  node.connect(tap);
  const samples = new Float32Array(tap.fftSize);
  return () => {
    tap.getFloatTimeDomainData(samples);
    for (let i = 0; i < samples.length; i++) if (Math.abs(samples[i]) > 1e-7) return true;
    return false;
  };
}
