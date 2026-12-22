import { stonesFor, heldPads, padHz, soundingRun, voiceAt, padVolume, speakerDepth } from './obby.mjs';
import { BPM } from './object-language.mjs';
import { obbyScore, attackDelay, strokeDuration, voiceMillis } from './stone-glyphs.mjs';
import { HZ } from './world.mjs';

// The middle number is the lead. The softer pair sings the other two
// parts, in B for Alex's recording and C for Jeffrey's Notepat melody.
const voicings = {
  47: [3,4,5], // F# B D#
  49: [4,6,5], // F# C# A#
  51: [4,5,6], // B D# F#
  54: [4,6,5], // B F# D#
  56: [4,5,6], // E G# B
  58: [4,5,6], // F# A# C#
  59: [5,8,6], // D# B F#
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

// How many cycles of the sung note the held vowel repeats: the count that
// comes closest to whole samples, so the playhead barely has to trim it.
// It has to divide the chord's period, or the voice beats against the pair.
export function loopCycles(period,chord) {
  let best=1, error=Infinity;
  for (let n=1;n<=4;n++) {
    if (chord%n) continue;
    const e=Math.abs(n*period-Math.round(n*period))/n;
    if (e<error-1e-9) { error=e; best=n; }
  }
  return best;
}

// The steadiest place in the vowel to repeat: loud, the same shape one
// cycle either side, centred, and closing on itself, so a single playhead
// can circle there and go on to the final consonant on lift. The syllable
// is sung flat on its note, so the loop's length is known; only where it
// sits is looked for. "ping" is loud for a tenth of a second, so look
// from as early in the word as a tap allows.
export function vowelLoop(x,from,to,size,settle=8*size) {
  from=Math.max(from,size);
  // Track the level from a little before the first place, to tell a
  // settled vowel from one still swelling or falling away.
  const lead=Math.min(settle,from), start=from-lead, count=Math.max(1,to-from+1);
  const energy=new Float64Array(lead+count), mean=new Float64Array(lead+count);
  let peak=0, e=0, sum=0;
  for (let k=0;k<size;k++) { e+=x[start+k]*x[start+k]; sum+=x[start+k]; }
  for (let s=start;s<from+count;s++) {
    energy[s-start]=e;
    if (s>=from) peak=Math.max(peak,e);
    mean[s-start]=sum/size;
    e+=x[s+size]*x[s+size]-x[s]*x[s];
    sum+=x[s+size]-x[s];
  }
  // Take the most periodic place that is also centred, closed and settled.
  // If a word has none, take the best compromise.
  let best=from, least=Infinity, clean=-1, cleanest=Infinity;
  for (let s=from;s<from+count;s++) {
    const e=energy[s-start];
    if (e<.1*peak || e<.0036*size) continue;
    let d=0;
    for (let k=0;k<size;k++) {
      const after=x[s+k]-x[s+size+k], before=x[s+k]-x[s-size+k];
      d+=after*after+before*before;
    }
    const seam=Math.abs(x[s]-x[s+size]), dc=Math.abs(mean[s-start]);
    let swell=0;
    for (const back of [lead,lead>>1,lead>>2])
      swell=Math.max(swell,Math.abs(Math.log(e/(energy[s-start-back]||e))));
    // Between equals, take the middle of the word.
    const shape=d/(2*e)+1e-4*Math.abs(2*(s-from)/(count-1||1)-1);
    if (dc<.003 && seam<.02 && swell<.3 && shape<cleanest) { cleanest=shape; clean=s; }
    const score=shape+(80*size*dc*dc+6*size*seam*seam)/e+.5*swell*swell;
    if (score<least) { least=score; best=s; }
  }
  return clean<0 ? best : clean;
}

// The period actually sung at a place in the vowel, within a quarter tone
// of the note. A loop cut to it closes on itself without a tick.
export function sungPeriod(x,at,period) {
  const span=Math.round(2*period), lo=Math.floor(period*.97), hi=Math.ceil(period*1.03);
  const miss=l=>{ let d=0; for (let k=0;k<span;k++) { const v=x[at+k]-x[at+k+l]; d+=v*v; } return d; };
  let best=Math.round(period), least=miss(best);
  for (let l=lo;l<=hi;l++) { const d=miss(l); if (d<least*.98) { least=d; best=l; } }
  if (best<=lo || best>=hi) return period;
  const a=miss(best-1), c=miss(best+1), bend=a-2*least+c;
  return bend>1e-12 ? best+.5*(a-c)/bend : period;
}

// Where one syllable's second of sound holds its vowel: [first sample, length, cycles].
export function heldLoop(x,i,rate,song) {
  const period=rate/padHz(i+1,song), cycles=loopCycles(period,2*voicings[obbyScore(song).melody[i]][1]);
  const word=voiceMillis(i,song)/1000, rough=Math.round(cycles*period);
  // A quick tap (an eighth of a second) has to be up before the first repeat.
  // On lift the word goes on from the loop, so leave it a tenth of a second of ending.
  let last=Math.round((attackDelay+word)*rate);
  while (last>0 && Math.abs(x[last])<.02) last--;
  const from=Math.round((attackDelay+Math.max(.13,.12*word))*rate);
  const to=Math.max(from+rough,Math.min(Math.round((attackDelay+.75*word)*rate),last-Math.round(.115*rate)));
  // The note is held flat, so measure its period once, then place a loop of exactly that length.
  const size=Math.round(cycles*sungPeriod(x,vowelLoop(x,from,to-rough,rough),period));
  return [vowelLoop(x,from,to-size,size,Math.round(.075*rate)),size,cycles];
}

function note(audio,bank,i,song) {
  const rate=bank.sampleRate, buffer=audio.createBuffer(1,rate,rate);
  const x=buffer.getChannelData(0);
  x.set(bank.getChannelData(0).subarray(i*rate,(i+1)*rate));

  const hz=padHz(i+1,song);
  const [a,melody,b]=voicings[obbyScore(song).melody[i]];
  const [first,size,cycles]=heldLoop(x,i,rate,song);
  const loopEnd=(first+size)/rate;
  const level=rms(x.subarray(first,first+size));
  const base=hz/(2*melody);
  const sungHz=cycles*rate/size;

  // Fit both backing parts into one period of the chord's common
  // fundamental, from the AesthetiVox vowel kept after the word.
  const harmony=audio.createBuffer(1,Math.round(rate/base),rate);
  const out=harmony.getChannelData(0);
  // Keep the analysis window inside the last 40 ms, even on B2.
  const radius=Math.min(3,Math.floor(.020*hz));
  const under=vowelWave(x,.976*rate,rate/hz,out.length,2*a,radius);
  const over=vowelWave(x,.976*rate,rate/hz,out.length,2*b,radius);
  // A thin octave over the melody, as a treble line sits on a choir.
  const sheen=vowelWave(x,.976*rate,rate/hz,out.length,4*melody,radius);
  const scale=Math.min(5,level/(rms(under)||1));
  for (let j=0;j<out.length;j++) out[j]=scale*(.17*under[j]+.15*over[j]+.08*sheen[j]);

  const end=Math.round((attackDelay+voiceMillis(i,song)/1000)*rate);
  x.fill(0,end);
  return {buffer,harmony,end:end/rate,loopStart:first/rate,loopEnd,
    speed:hz/sungHz,harmonySpeed:harmony.duration*base,level:Math.min(1,level*4.4)};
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

// One second of recorded voice per Whistlegraph stroke.
// Measure before panning so someone across the bowl
// sees the same cone excursion as the person who landed on the stone.
const frames = 60;
function coneLevel(energy,count) {
  return Math.min(1,Math.sqrt(energy/Math.max(1,count))*4.4);
}

export function coneLevels(buffer) {
  const samples=buffer.getChannelData(0), rate=buffer.sampleRate;
  const levels=new Float32Array(Math.round(buffer.duration)*frames);
  for (let i=0; i<levels.length; i++) {
    const start=Math.round(i*rate/frames), end=Math.min(samples.length,Math.round((i+1)*rate/frames));
    let energy=0;
    for (let j=start;j<end;j++) energy+=samples[j]*samples[j];
    const previous=i%frames ? levels[i-1] : 0;
    levels[i]=Math.max(previous*.74,coneLevel(energy,end-start));
  }
  return levels;
}

// 👼 A tall stone room around the sung pads (2026-12-19, @jeffrey: "it could be a bit more angelic i think … the pads").
// Two and a half seconds of decaying noise, brighter than it is deep, different in each ear.
function hallImpulse(audio) {
  const rate=audio.sampleRate, length=Math.round(2.6*rate), impulse=audio.createBuffer(2,length,rate);
  let seed=7;
  const noise=()=>((seed=(seed*1664525+1013904223)>>>0)/2147483648)-1;
  for (let c=0;c<2;c++) {
    const y=impulse.getChannelData(c);
    let low=0;
    for (let j=0;j<length;j++) {
      const t=j/rate, white=noise();
      low+=(white-low)*.08; // Take the rumble out: a halo, not a cellar.
      y[j]=(white-low)*Math.min(1,t/.03)*Math.exp(-t/.62);
    }
  }
  return impulse;
}

export class ObbySpeakers {
  // `hall`: how much of each voice rings on in the room (0: dry, as the tests measure it).
  constructor(sfx,volume=1,hall=0) {
    this.sfx=sfx;
    this.volume=volume;
    this.wet=hall;
    this.voices=new Map();
    this.notes=[];
    this.song='imab';
    this.generation=0;
  }

  // The switch gives us the whole rise to load the bank. Keep the normal
  // struck note if the connection is slow, never play a late syllable.
  prepare(song='imab') {
    if (this.song!==song) {
      this.clear();
      this.generation++;
      this.song=song;
      this.notes=[];
      this.levels=this.bank=this.loading=null;
      this.retryAt=0;
    }
    const audio=this.sfx.audio;
    if (!audio || this.bank || this.retryAt>Date.now()) return;
    const generation=this.generation;
    return this.loading ??= (async()=>{
      try {
        const score=obbyScore(song);
        const response=await fetch(new URL('./sounds/'+score.bank,import.meta.url));
        if (!response.ok) throw Error('Obby samples unavailable');
        const bank=await audio.decodeAudioData(await response.arrayBuffer());
        // A slow fetch from a previous round must never replace this singer.
        if (this.generation!==generation) return;
        if (bank.numberOfChannels!==1 || Math.abs(bank.duration-score.marks.length)>.05)
          throw Error('Obby samples do not match this score');
        this.levels=coneLevels(bank);
        // Decode and shape the loops during the rise, never on a footfall.
        this.notes=score.marks.map((_,i)=>note(audio,bank,i,song));
        this.bank=bank;
      } catch {
        if (this.generation===generation) this.retryAt=Date.now()+15000;
      } finally {
        if (this.generation===generation) this.loading=null;
      }
    })();
  }

  // One room for every pad, after each pad's own place in the bowl, so a
  // far climber's halo is as far away as their voice.
  hall() {
    const a=this.sfx.audio;
    if (!this.wet || !a.createConvolver || !this.sfx.output) return null;
    if (this.room?.audio!==a) {
      const send=a.createGain(), room=a.createConvolver(), air=a.createBiquadFilter();
      send.gain.value=this.wet;
      room.buffer=hallImpulse(a);
      air.type='highpass';
      air.frequency.value=380;
      send.connect(room).connect(air).connect(this.sfx.output);
      this.room={audio:a,send};
    }
    return this.room.send;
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
    run=soundingRun(run);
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
      this.play(n,voiceAt(stonesFor(this)[n-1],run,tick),padVolume(run,n),Math.max(0,(tick-at)/HZ));
    }
  }

  strike(n,place,strength) {
    if (!this.bank || !this.sfx.ready || !stonesFor(this)[n-1]) return false;
    return this.play(n,place,strength);
  }

  play(n,place,strength,joinAt) {
    const a=this.sfx.audio;
    const key=this.notes[n-1] ??= note(a,this.bank,n-1,this.song);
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
    // In the listener's own head there is no panner: send the voice itself.
    const room=this.hall();
    if (room) (pan===this.sfx.output ? gain : pan).connect(room);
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
      // The room is still ringing with what came through this panner.
      if (!keyOne && (pan.positionX || pan.setPosition)) room ? setTimeout(()=>pan.disconnect(),3000) : pan.disconnect();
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
      const place=voiceAt(stonesFor(this)[0],run,tick);
      this.dampen(place);
      moveSpeaker(this.flower.pan,place,t);
    }
    if (!this.voices.size) return null;
    const now=this.sfx.speakerTime(performance.now());
    const active=new Map();
    for (const [n,v] of this.voices) {
      if (n!==1) moveSpeaker(v.pan,voiceAt(stonesFor(this)[n-1],run,tick),t);
      if (v.released) continue;
      const age=now-v.start;
      // During output latency keep the cone still, with no synthesized
      // attack ahead of the word.
      const {loopStart,level}=this.notes[n-1];
      // The pen can still be moving after the voice reaches the loop.
      const position=Math.min(strokeDuration(n,this.song),(v.joinAt ?? 0)+Math.max(0,age));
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
