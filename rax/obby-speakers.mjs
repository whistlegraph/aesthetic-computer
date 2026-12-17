import { STONES, heldPads, stoneAt, padVolume } from './obby.mjs';

// Start and end of a steady vowel in each one-second slot of imab-pop.mp3.
// In 48 kHz samples, matched by waveform over whole cycles of the sung pitch.
const vowels = [
  [11520,18492], [17952,22354], [6720,10958], [8400,9862], [11712,15766],
  [17280,22619], [2160,4998], [10272,15057], [8592,10962], [14592,18986],
  [14496,17067], [14640,20837], [24624,27973], [11328,15087], [3264,7636],
  [5760,8090], [15072,21459], [4512,9102], [6288,11443], [14784,19199],
];

function note(audio,bank,i) {
  // Give the note its own end so releasing the loop can never sing the
  // next syllable. The browser decodes the bank at the device's rate.
  const rate=bank.sampleRate, buffer=audio.createBuffer(1,rate,rate);
  const x=buffer.getChannelData(0);
  x.set(bank.getChannelData(0).subarray(i*rate,(i+1)*rate));
  const [a,b]=vowels[i].map(t=>Math.round(t*rate/48000));
  // Ease both sides toward the same waveform at the join. This leaves a
  // smooth path through the consonant too, even if released mid-crossfade.
  const fade=Math.round(rate*.012);
  for (let j=-fade;j<=fade;j++) {
    const mix=.25*(1+Math.cos(Math.PI*j/fade));
    const delta=(x[b+j]-x[a+j])*mix;
    x[a+j]+=delta;
    x[b+j]-=delta;
  }
  return {buffer,loopStart:a/rate,loopEnd:b/rate};
}

// One second of @jeffrey's AesthetiVox voice per Whistlegraph stroke.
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
  constructor(sfx,volume=1) {
    this.sfx=sfx;
    this.volume=volume;
    this.voices=new Map();
    this.notes=[];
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

  holding(n) {
    return this.voices.get(n)?.src.loop === true;
  }

  // The room owns the key-up, even between video frames. The last foot
  // leaving a stone lets the recorded ending play through exactly once.
  sync(run,tick) {
    if (!this.voices.size && !run?.steps?.length) return;
    if (!run || !this.sfx.ready) return this.clear();
    const t=this.sfx.audio.currentTime;
    for (const [n,v] of this.voices) {
      if (!v.src.loop) continue;
      const strength=padVolume(run,n);
      if (!strength) {
        v.released=Math.max(0,t-v.start)+v.offset;
        v.src.loop=false;
      } else if (strength!==v.strength) {
        v.strength=strength;
        v.gain.gain.setTargetAtTime(this.volume*strength,t,.012);
      }
    }
    // Joining a chord (or finishing a slow download) should never replay
    // a missed consonant or steal an active voice.
    if (!this.bank || !run.steps.length) return;
    for (const n of heldPads(run).keys()) {
      if (this.voices.size>=8) break;
      if (!this.voices.has(n)) this.strike(n,stoneAt(STONES[n-1],run,tick),padVolume(run,n),true);
    }
  }

  strike(n,place,strength,joining=false) {
    if (!this.bank || !this.sfx.ready || !STONES[n-1]) return false;
    const a=this.sfx.audio;
    this.release(n);
    if (this.voices.size>=8) this.release(this.voices.keys().next().value);
    const src=a.createBufferSource(), gain=a.createGain(), pan=this.sfx.positionedOutput(place,3);
    const key=this.notes[n-1] ??= note(a,this.bank,n-1);
    src.buffer=key.buffer;
    src.loopStart=key.loopStart;
    src.loopEnd=key.loopEnd;
    src.loop=true;
    const offset=joining ? key.loopStart : 0;
    const start=a.currentTime+.003;
    gain.gain.value=joining ? 0 : this.volume*strength;
    if (joining) gain.gain.setTargetAtTime(this.volume*strength,start,.012);
    src.connect(gain).connect(pan);
    const v={src,gain,pan,start,offset,strength,released:Infinity};
    this.voices.set(n,v);
    src.onended=()=>{
      if (this.voices.get(n)===v) this.voices.delete(n);
      src.disconnect();
      gain.disconnect();
      if (pan.positionX || pan.setPosition) pan.disconnect();
    };
    src.start(start,offset);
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
      const {loopStart,loopEnd}=v.src, held=Math.min(age+v.offset,v.released);
      const cursor=held<loopEnd ? held : loopStart+(held-loopStart)%(loopEnd-loopStart);
      const position=cursor+(age+v.offset-held);
      if (position>=1) continue;
      const i=(n-1)*frames+Math.floor(position*frames);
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
