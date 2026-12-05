// All stamps here use the browser's monotonic time origin. Only room ticks cross the wire.
import {TRAMPOLINE_BEAT} from './trampoline.mjs';
import {HZ} from './world.mjs';
export class MatClock {
  constructor() { this.reset(); }
  reset() { this.anchor = null; this.samples = []; this.hz = HZ; this.lastEcho = -Infinity; }
  tick(ms) { return this.anchor === null ? null : this.anchor + ms*this.hz/1000; }
  hear(tick, at, rtt, hz, echo=false) {
    if (!Number.isFinite(tick) || !Number.isFinite(at) || !(hz>0)) return;
    if (hz!==this.hz) this.reset();
    this.hz=hz;
    const trip=Math.max(0,Math.min(500,rtt || 0));
    // Tick is the most recently completed server step. Add the midpoint of
    // its 16.7ms quantization interval at the estimated instant of the sample.
    const offset=tick+.5-(at-trip/2)*hz/1000;
    if (this.anchor===null || Math.abs(offset-this.anchor)>12) {
      this.anchor=offset; this.samples=[]; this.lastEcho=-Infinity;
    }
    if (echo) {
      this.samples.push({trip,offset}); if(this.samples.length>5) this.samples.shift();
      const best=this.samples.reduce((a,b)=>a.trip<b.trip?a:b);
      this.anchor+=(best.offset-this.anchor)*.55;
      this.lastEcho=at;
    } else if(at-this.lastEcho>2500) this.anchor+=(offset-this.anchor)*.16;
  }
}

// This runs only at input receipt on the authoritative room. Its allowance
// comes from the socket's own ping/pong measurements, not a client's RTT claim.
export function matStrikeTick(stamp, receipt, link) {
  const rtt=link?.rtt ?? 50, jitter=link?.jitter || 0;
  const past=Math.min(12,Math.ceil((rtt/2+jitter)*HZ/1000)+3);
  return Math.min(receipt+1,Math.max(receipt-past,stamp));
}

// Schedule against the output timestamp so the audible attack and the visible
// crossing share time, including the hardware's audio buffer when available.
export function scheduleMatBeat(cursor, groove, phase, now, hz, sfx) {
  if (!groove || !sfx.ready || !Number.isFinite(phase)) return null;
  const period=TRAMPOLINE_BEAT.period, slot=Math.ceil((phase-.20)/period);
  const lead=(slot*period-phase)/hz;
  if (lead>.15 || lead<-.012 || (cursor?.origin===groove.origin && cursor.slot>=slot)) return cursor;
  const audio=sfx.audio, output=audio.getOutputTimestamp?.();
  const when=output?.performanceTime>0 && output.contextTime>0
    ? output.contextTime+(now+1000*lead-output.performanceTime)/1000-audio.currentTime
    : lead-(audio.outputLatency || 0);
  const down=slot%TRAMPOLINE_BEAT.bar===0;
  sfx.voice(down?1000:720,.045,{type:'triangle',slide:.67,volume:down?.046:.033,at:Math.max(0,when)});
  return {origin:groove.origin,slot};
}
