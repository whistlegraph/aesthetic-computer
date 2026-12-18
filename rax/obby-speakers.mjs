import { MELODY, STONES, heldPads, padHz, stoneAt, padVolume, speakerDepth } from './obby.mjs';
import { BPM } from './object-language.mjs';
import { attackDelay, strokeDuration, voiceMillis } from './stone-glyphs.mjs';
import { HZ } from './world.mjs';

// One cycle inside the singer's vowel, measured in the 48 kHz recording.
// Choose similar amplitudes and slopes at both ends so a single playhead
// can repeat the vowel and continue through the final consonant on lift.
const vowels = [
  [20121,465],[19899,274],[18665,496],[15169,461],[22932,465],
  [24493,464],[22233,243],[15682,468],[15691,461],[27940,496],
  [14425,277],[19694,337],[20542,375],[22075,397],[15862,394],
  [14988,365],[30734,449],[17367,503],[16205,462],[24891,459],
];

// The middle number is the Notepat melody. Keep the recording near its
// own pitch by taking the nearer of the two other parts an octave down.
// The softer pair sings the melody and the remaining part.
const voicings = {
  60: [3,4,5], // G C E
  62: [4,6,5], // G D B
  64: [4,5,6], // C E G
  65: [3,4,5], // C F A
  67: [4,6,5], // C G E
  72: [5,8,6], // E C G
};

// Average neighboring cycles at the same phase under a Hann window.
// The output has an exact number of cycles, even at fractional periods.
function vowelWave(x,center,period,size,cycles,radius) {
  const wave=new Float32Array(size);
  for (let j=0;j<size;j++) {
    const phase=j*cycles/size%1;
    for (let k=-radius;k<radius;k++) {
      const d=phase+k, t=center+d*period, p=Math.floor(t);
      const sample=x[p]+(x[p+1]-x[p])*(t-p);
      wave[j]+=sample*(1+Math.cos(Math.PI*d/radius))/(2*radius);
    }
  }
  // A short window can have a strong DC offset, especially on "ping".
  const mean=wave.reduce((sum,v)=>sum+v,0)/size;
  for (let j=0;j<size;j++) wave[j]-=mean;
  return wave;
}

const rms=x=>Math.sqrt(x.reduce((s,v)=>s+v*v,0)/x.length);

function note(audio,bank,i) {
  const rate=bank.sampleRate, buffer=audio.createBuffer(1,rate,rate);
  const x=buffer.getChannelData(0);
  x.set(bank.getChannelData(0).subarray(i*rate,(i+1)*rate));

  const [at,length]=vowels[i], first=Math.round(at*rate/48000);
  const size=Math.round(length*rate/48000), loopEnd=(first+size)/rate;
  const level=rms(x.subarray(first,first+size));
  const hz=padHz(i+1);
  const [a,melody,b]=voicings[MELODY[i]];
  const base=hz/(2*melody);
  const sungHz=rate/size;
  const [low,high]=Math.abs(a*base-sungHz)<Math.abs(b*base-sungHz) ? [a,b] : [b,a];

  // Fit the entire chord into one period of its common fundamental.
  // Use the AesthetiVox sample only for the backing pair.
  const harmony=audio.createBuffer(1,Math.round(rate/base),rate);
  const out=harmony.getChannelData(0);
  const tune=vowelWave(x,.976*rate,rate/hz,out.length,2*melody,3);
  const part=vowelWave(x,.976*rate,rate/hz,out.length,2*high,3);
  const scale=Math.min(2.5,level/(rms(tune)||1));
  for (let j=0;j<out.length;j++) out[j]=scale*(.20*tune[j]+.14*part[j]);

  const end=Math.round((attackDelay+voiceMillis(i)/1000)*rate);
  x.fill(0,end);
  return {buffer,harmony,end:end/rate,loopStart:first/rate,loopEnd,
    speed:low*base/sungHz,harmonySpeed:harmony.duration*base,level:Math.min(1,level*4.4)};
}

function liftHarmony(v,t) {
  // A tap can end before the scheduled swell, including before the
  // first sample. Cancel that attack too, so it can't sound after lift.
  const level=v.blend.gain;
  level.cancelScheduledValues(t);
  level.setTargetAtTime(0,t,.012);
  v.harmony.stop(t+.084);
}

// Only the backing voices wait for the next sixteenth. Compute the
// boundary at the speakers, including the limiter and device latency.
export function harmonyTime(sfx,vowel) {
  if (!sfx.musicClock) return vowel+.04;
  const unit=60000/BPM/4, audible=sfx.speakerTime(performance.now());
  const clock=sfx.musicClock(), earliest=clock+1000*(vowel+.02-audible);
  return audible+(Math.ceil(earliest/unit)*unit-clock)/1000;
}

// One second of @jeffrey's voice per Whistlegraph stroke.
// Measure before panning so someone across the bowl
// sees the same cone excursion as the person who landed on the stone.
const frames = 60;
function coneLevel(energy,count) {
  return Math.min(1,Math.sqrt(energy/Math.max(1,count))*4.4);
}

export function coneLevels(buffer) {
  const samples=buffer.getChannelData(0), rate=buffer.sampleRate;
  const levels=new Float32Array(STONES.length*frames);
  for (let i=0; i<levels.length; i++) {
    const start=Math.round(i*rate/frames), end=Math.min(samples.length,Math.round((i+1)*rate/frames));
    let energy=0;
    for (let j=start;j<end;j++) energy+=samples[j]*samples[j];
    const previous=i%frames ? levels[i-1] : 0;
    levels[i]=Math.max(previous*.74,coneLevel(energy,end-start));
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
        // Decode and shape the loops during the rise, never on a footfall.
        this.notes=STONES.map((_,i)=>note(audio,bank,i));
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
    if (!v.released) liftHarmony(v,t);
    v.gain.gain.cancelScheduledValues(t);
    v.gain.gain.setTargetAtTime(0,t,.004);
    v.src.stop(t<=v.start ? t : t+.024);
  }

  clear() {
    for (const n of this.voices.keys()) this.release(n);
    if (this.flower) {
      const {filter,level,pan}=this.flower;
      filter.disconnect();
      level.disconnect();
      if (pan.positionX || pan.setPosition) pan.disconnect();
      this.flower=null;
    }
  }

  // Give the first key one moving output. The plate, voice and harmony
  // go under together, even during the ringing tail after a short tap.
  firstKey(place) {
    if (!this.sfx.ready) return;
    if (!this.flower) {
      const a=this.sfx.audio, filter=a.createBiquadFilter(), level=a.createGain();
      const pan=this.sfx.positionedOutput(place,3);
      filter.type='lowpass';
      filter.Q.value=-3;
      filter.connect(level).connect(pan);
      this.flower={filter,level,pan};
      this.dampen(place);
    }
    return this.flower;
  }

  dampen(place) {
    const wet=speakerDepth(place), key=this.flower;
    if (key.wet===wet || (wet>0 && Math.abs(key.wet-wet)<.001)) return;
    // At Nyquist the lowpass passes the dry recording sample for sample.
    // Always reach that endpoint, even on a slow drain.
    const a=this.sfx.audio, clear=a.sampleRate/2;
    const cutoff=clear*(340/clear)**wet, gain=1-.58*wet;
    for (const [param,value] of [[key.filter.frequency,cutoff],[key.level.gain,gain]]) {
      if (key.wet==null) param.value=value;
      else param.setTargetAtTime(value,a.currentTime,wet>key.wet ? .012 : .045);
    }
    key.wet=wet;
  }

  holding(n) {
    const v=this.voices.get(n);
    return !!v && !v.released;
  }

  // Before the first repeat, this leaves the whole recording untouched.
  // After a hold, ease back to normal speed as we exit the same loop.
  lift(n,v,t) {
    v.released=true;
    liftHarmony(v,t);
    v.src.loop=false;
    const speed=v.src.playbackRate;
    speed.cancelScheduledValues(t);
    speed.setTargetAtTime(1,t,.007);
    const key=this.notes[n-1];
    const end=v.start-v.offset+key.end;
    v.src.stop(t<=v.start-v.offset+key.loopStart ? end : t+key.end-key.loopStart+.01);
  }

  sync(run,tick) {
    if (!this.voices.size && !run?.steps?.length) return;
    if (!run || !this.sfx.ready) return this.clear();
    const t=this.sfx.audio.currentTime;
    for (const [n,v] of this.voices) {
      if (v.released) continue;
      const strength=padVolume(run,n);
      if (!strength) {
        this.lift(n,v,t);
      } else if (strength!==v.strength) {
        v.strength=strength;
        v.gain.gain.setTargetAtTime(this.volume*strength,t,.012);
      }
    }
    // Joining a chord (or finishing a slow download) should never replay
    // a missed consonant or steal an active voice.
    if (!this.bank || !run.steps.length) return;
    for (const [n,at] of heldPads(run)) {
      // A corrected lift can arrive while a short tap is still ringing.
      if (this.holding(n) || (this.voices.size>=8 && !this.voices.has(n))) continue;
      this.play(n,stoneAt(STONES[n-1],run,tick),padVolume(run,n),Math.max(0,(tick-at)/HZ));
    }
  }

  strike(n,place,strength) {
    if (!this.bank || !this.sfx.ready || !STONES[n-1]) return false;
    return this.play(n,place,strength);
  }

  play(n,place,strength,joinAt) {
    const a=this.sfx.audio;
    const key=this.notes[n-1] ??= note(a,this.bank,n-1);
    const joining=joinAt!=null;
    const offset=Math.min(joinAt ?? 0,key.loopStart);
    this.release(n);
    if (this.voices.size>=8) {
      const keys=[...this.voices.keys()];
      this.release(keys.find(k=>!this.holding(k)) ?? keys[0]);
    }
    const keyOne=n===1 && this.firstKey(place);
    const src=a.createBufferSource(), gain=a.createGain(), pan=keyOne?.pan ?? this.sfx.positionedOutput(place,3);
    const start=a.currentTime+.003;
    const v={src,gain,pan,start,offset,joinAt,strength,released:false};
    gain.gain.value=joining ? 0 : this.volume*strength;
    if (joining) gain.gain.setTargetAtTime(this.volume*strength,start,.012);
    gain.connect(keyOne?.filter ?? pan);
    src.buffer=key.buffer;
    src.loop=true;
    src.loopStart=key.loopStart;
    src.loopEnd=key.loopEnd;
    src.connect(gain);
    // Leave the attack alone, even on a short vowel. Glide only after
    // the very first repeat, then bring in the chord on the shared beat.
    const vowel=start+key.loopEnd-offset;
    const held=joining && joinAt>=key.loopEnd;
    src.playbackRate.value=held ? key.speed : 1;
    if (!held) src.playbackRate.setTargetAtTime(key.speed,vowel,.045);
    const harmony=v.harmony=a.createBufferSource(), blend=v.blend=a.createGain();
    harmony.buffer=key.harmony;
    harmony.loop=true;
    harmony.playbackRate.value=key.harmonySpeed;
    blend.gain.value=0;
    blend.gain.setTargetAtTime(1,held ? start : harmonyTime(this.sfx,vowel+.09),.10);
    harmony.connect(blend).connect(gain);
    harmony.start(held ? start : vowel);
    this.voices.set(n,v);
    src.onended=()=>{
      if (this.voices.get(n)===v) this.voices.delete(n);
      src.disconnect();
      v.harmony?.disconnect();
      v.blend?.disconnect();
      gain.disconnect();
      if (!keyOne && (pan.positionX || pan.setPosition)) pan.disconnect();
    };
    src.start(start,offset);
    return true;
  }

  // Read the sample reaching the ear, after latency. The cone, pad ink
  // and score all read this same position in the original recording.
  frame(run,tick) {
    if (!this.voices.size && !this.flower) return null;
    if (!run || !this.sfx.ready) { this.clear(); return null; }
    const t=this.sfx.audio.currentTime;
    if (this.flower) {
      const place=stoneAt(STONES[0],run,tick);
      this.dampen(place);
      moveSpeaker(this.flower.pan,place,t);
    }
    if (!this.voices.size) return null;
    const now=this.sfx.speakerTime(performance.now());
    const active=new Map();
    for (const [n,v] of this.voices) {
      if (n!==1) moveSpeaker(v.pan,stoneAt(STONES[n-1],run,tick),t);
      if (v.released) continue;
      const age=now-v.start;
      // During output latency keep the cone still, with no synthesized
      // attack ahead of the word.
      const {loopStart,level}=this.notes[n-1];
      // The pen can still be moving after the voice reaches the loop.
      const position=Math.min(strokeDuration(n),(v.joinAt ?? 0)+Math.max(0,age));
      if (age<0) { active.set(n,{age:0,position,level:0}); continue; }
      const i=(n-1)*frames+Math.floor(position*frames);
      active.set(n,{age,position,level:(position>=loopStart ? level : this.levels[i])*v.strength});
    }
    return active;
  }
}

function moveSpeaker(pan,place,t) {
  if (!pan.positionX) return pan.setPosition?.(place.x,place.y,place.z);
  follow(pan.positionX,place.x,t);
  follow(pan.positionY,place.y,t);
  follow(pan.positionZ,place.z,t);
}

function follow(parameter,value,time) {
  if (Math.abs(parameter.value-value)<.002) return;
  parameter.cancelScheduledValues(time);
  parameter.setTargetAtTime(value,time,.01);
}
