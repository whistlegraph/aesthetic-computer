// All stamps here use the browser's monotonic time origin. Only room ticks cross the wire.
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

// Sound each stroke of the bed once, including when snapshots repeat.
export function soundMat(previous, contact, beat, sfx) {
  const phase = contact?.held ? 'load' : beat?.phase === 'rise' ? 'rebound' : null;
  if (phase && phase !== previous && sfx.ready) {
    if (phase === 'load') sfx.voice(142, .20, {type:'triangle', slide:.43, volume:.055});
    else sfx.matRebound(beat.launch, beat.load || 0);
  }
  return phase;
}
