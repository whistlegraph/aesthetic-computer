import { MELODY, STONES, heldPads, padHz, stoneAt, padVolume, speakerDepth } from './obby.mjs';
import { BPM } from './object-language.mjs';
import { attackDelay, strokeDuration, voiceMillis } from './stone-glyphs.mjs';
import { HZ } from './world.mjs';

// The melody is the middle number. Keep the two softer voices close
// to it, opening out to a root-position C major chord on "room".
const voicings = {
  60: [3,4,5], // G C E
  62: [4,6,5], // G D B
  64: [4,5,6], // C E G
  65: [3,4,5], // C F A
  67: [4,6,5], // C G E
  72: [5,8,6], // E C G
};

function harmony(audio,rate,wave,i) {
  const [a,lead,b]=STONES[i].summit ? [5,4,6] : voicings[MELODY[i]];
  // Resample only the steady vowel. Fit whole repeats of all three
  // parts into the same sample count so the chord cannot drift or beat.
  const buffer=audio.createBuffer(1,wave.length*lead,rate);
  const out=buffer.getChannelData(0);
  function read(t) {
    const k=Math.floor(t);
    return wave[k]+(wave[(k+1)%wave.length]-wave[k])*(t-k);
  }
  for (let j=0;j<out.length;j++)
    out[j]=.28*read(j*a%out.length/lead)+.22*read(j*b%out.length/lead);
  return buffer;
}

function note(audio,bank,i) {
  // Give the note its own end so releasing the loop can never sing the
  // next syllable. The browser decodes the bank at the device's rate.
  const rate=bank.sampleRate, buffer=audio.createBuffer(1,rate,rate);
  const x=buffer.getChannelData(0);
  x.set(bank.getChannelData(0).subarray(i*rate,(i+1)*rate));

  // Repeating a fragment of speech also repeats its changes in loudness
  // and tone. Average the same phase of six neighboring pitch cycles
  // under a Hann window to hold one stable shape of the singer's vowel.
  // Round four cycles together to keep the note in tune at device rates.
  const size=Math.round(4*rate/padHz(i+1)), period=size/4;
  // The last 40 ms of each slot carry a separate AesthetiVox vowel.
  // Take the loop from there before writing the sustain over that margin.
  const a=Math.round(.976*rate-size/2);
  const wave=new Float32Array(size);
  let energy=0;
  for (let j=0;j<size;j++) {
    const phase=j%period;
    for (let k=-3;k<3;k++) {
      const d=phase+k*period, t=a+size/2+d, p=Math.floor(t);
      const sample=x[p]+(x[p+1]-x[p])*(t-p);
      wave[j]+=sample*(1+Math.cos(Math.PI*d/(3*period)))/6;
    }
    energy+=wave[j]*wave[j];
  }
  // Keep every sample of the word, including its closing consonant.
  // A held foot brings the vowel back up in the slot's silent margin.
  const end=Math.round((attackDelay+voiceMillis(i)/1000)*rate), fade=Math.round(.024*rate);
  for (let j=-fade;j<size;j++) {
    const mix=j<0 ? .5+.5*Math.cos(Math.PI*j/fade) : 1;
    x[end+fade+j]=mix*wave[((j%size)+size)%size];
  }
  return {buffer,harmony:harmony(audio,rate,wave,i),vowel:end/rate-.17,end:end/rate,
    loopStart:(end+fade)/rate,loopEnd:(end+fade+size)/rate,level:coneLevel(energy,size)};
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

  // A lift ends the chord and light now. Let a short press finish the
  // syllable once, without entering the loop or repeating its attack.
  lift(n,v,t) {
    v.released=true;
    liftHarmony(v,t);
    const end=v.start+this.notes[n-1].end-v.offset;
    if (t<end) v.src.stop(end);
    else {
      v.gain.gain.cancelScheduledValues(t);
      v.gain.gain.setTargetAtTime(0,t,.009);
      v.src.stop(t+.063);
    }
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
    src.connect(gain).connect(keyOne?.filter ?? pan);
    src.buffer=key.buffer;
    src.loop=true;
    src.loopStart=key.loopStart;
    src.loopEnd=key.loopEnd;
    // The harmony comes up under the end of the word on a held note.
    const harmony=v.harmony=a.createBufferSource(), blend=v.blend=a.createGain();
    harmony.buffer=key.harmony;
    harmony.loop=true;
    blend.gain.value=0;
    const vowel=start+Math.max(0,key.vowel-offset);
    blend.gain.setTargetAtTime(1,joining ? vowel : harmonyTime(this.sfx,vowel),.07);
    harmony.connect(blend).connect(gain);
    harmony.start(vowel);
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
      const {end,level}=this.notes[n-1];
      // The pen can still be moving after the voice reaches the loop.
      const position=Math.min(strokeDuration(n),(v.joinAt ?? 0)+Math.max(0,age));
      if (age<0) { active.set(n,{age:0,position,level:0}); continue; }
      const i=(n-1)*frames+Math.floor(position*frames);
      active.set(n,{age,position,level:(position>=end ? level : this.levels[i])*v.strength});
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
