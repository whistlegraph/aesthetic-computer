import { STONES, stoneAt } from './obby.mjs';

// Each second of the mono bank holds one sung stroke and its Pop note.
// Measure before panning so someone across the bowl
// sees the same cone excursion as the person who landed on the stone.
const frames = 60;
export function coneLevels(buffer) {
  const samples=buffer.getChannelData(0), rate=buffer.sampleRate;
  const levels=new Float32Array(STONES.length*frames);
  for (let i=0; i<levels.length; i++) {
    const start=Math.round(i*rate/frames), end=Math.min(samples.length,Math.round((i+1)*rate/frames));
    let energy=0;
    for (let j=start;j<end;j++) energy+=samples[j]*samples[j];
    const rms=Math.sqrt(energy/Math.max(1,end-start));
    const previous=i%frames ? levels[i-1] : 0;
    levels[i]=Math.max(previous*.74,Math.min(1,rms*4.4));
  }
  return levels;
}

export class ObbySpeakers {
  constructor(sfx) {
    this.sfx=sfx;
    this.voices=new Map();
  }

  // The switch gives us the whole rise to load the bank. Keep the normal
  // struck note if the connection is slow, never play a late syllable.
  prepare() {
    const audio=this.sfx.audio;
    if (!audio || this.bank || this.retryAt>Date.now()) return;
    return this.loading ??= (async()=>{
      try {
        const response=await fetch(new URL('./sounds/imab-pop.mp3',import.meta.url));
        if (!response.ok) throw Error('Obby samples unavailable');
        const bank=await audio.decodeAudioData(await response.arrayBuffer());
        if (bank.numberOfChannels!==1 || Math.abs(bank.duration-STONES.length)>.05)
          throw Error('Obby samples do not match this score');
        this.levels=coneLevels(bank);
        this.bank=bank;
      } catch {
        this.retryAt=Date.now()+15000;
      } finally {
        this.loading=null;
      }
    })();
  }

  release(n) {
    const v=this.voices.get(n);
    if (!v) return;
    this.voices.delete(n);
    const t=this.sfx.audio.currentTime;
    v.gain.gain.setTargetAtTime(0,t,.004);
    v.src.stop(t+.024);
  }

  clear() {
    for (const n of this.voices.keys()) this.release(n);
  }

  strike(n,place,strength,volume) {
    if (!this.bank || !this.sfx.ready || !STONES[n-1]) return false;
    const a=this.sfx.audio;
    this.release(n);
    if (this.voices.size>=8) this.release(this.voices.keys().next().value);
    const src=a.createBufferSource(), gain=a.createGain(), pan=this.sfx.positionedOutput(place,3);
    src.buffer=this.bank;
    gain.gain.value=volume*strength;
    src.connect(gain).connect(pan);
    const start=a.currentTime+.003;
    const v={src,gain,pan,start,strength};
    this.voices.set(n,v);
    src.onended=()=>{
      if (this.voices.get(n)===v) this.voices.delete(n);
      src.disconnect();
      gain.disconnect();
      if (pan.positionX || pan.setPosition) pan.disconnect();
    };
    src.start(start,n-1,.99);
    return true;
  }

  // Let the end of a word ring at the moving speaker even if the player
  // has already jumped off. Read the sample reaching the ear, after latency.
  frame(run,tick) {
    if (!this.voices.size) return null;
    if (!run || !this.sfx.ready) { this.clear(); return null; }
    const now=this.sfx.speakerTime(performance.now()), t=this.sfx.audio.currentTime;
    const active=new Map();
    for (const [n,v] of this.voices) {
      const place=stoneAt(STONES[n-1],run,tick);
      if (v.pan.positionX) {
        // Stones sway in the horizontal plane at a constant height.
        follow(v.pan.positionX,place.x,t);
        follow(v.pan.positionZ,place.z,t);
      } else v.pan.setPosition?.(place.x,place.y,place.z);
      const age=now-v.start;
      // During output latency keep the cone still, with no synthesized
      // attack ahead of the word.
      if (age<0) { active.set(n,{age:0,level:0}); continue; }
      if (age>=1) continue;
      const i=(n-1)*frames+Math.floor(age*frames);
      active.set(n,{age,level:this.levels[i]*v.strength});
    }
    return active;
  }
}

function follow(parameter,value,time) {
  if (Math.abs(parameter.value-value)<.002) return;
  parameter.cancelScheduledValues(time);
  parameter.setTargetAtTime(value,time,.01);
}
