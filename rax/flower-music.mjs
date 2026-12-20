// The flowers share one dance. Each changes the key, tune, throat and tempo.
// Schedule against the same room clock as the pose, including on a late join.
import { HELLO, flowerScore, flowerTempo, howlLength } from './flower-score.mjs';
import { flowerLines, protestLines } from './flower-lines.mjs';

const ahead = .14;
const pitch = n => 440 * 2 ** ((n-69)/12);
const tau = 2*Math.PI;

// A little voice for the parts of a fight that can't be recorded in advance.
// A pulse train through three vowel resonances. Sweep from "oo" into "ah"
// on the inhale, reverse it on a break. The two-headed ones sing in harmony.
export function flowerCry(audio, number, cue) {
  const {hz,answer,call} = flowerScore(number);
  const rising = cue==='windup', falling = cue==='fall', howl=cue==='howl';
  const stem=cue==='twang', face=cue==='oof', hurt=face || cue==='ow' || cue==='ouch';
  const rate=24000, duration=rising ? 1 : falling ? .56 : howl ? .85 :
    stem ? .28 : face ? .21 : cue==='ow' ? .16 : .24;
  // Climb the flower's four notes on the warning, cascade back down
  // on the cry. Slide between steps without restarting the glottal pulse.
  const notes=call.map(n=>2**((n%12-3)/12));
  if (!rising) notes.reverse();
  const buffer=audio.createBuffer(1,Math.round(duration*rate),rate);
  const out=buffer.getChannelData(0);
  const count=out.length;
  function sing(base,offset,volume) {
    const poles=[[340,815,96,1],[850,1450,125,.67],[2380,3070,210,.25]]
      .map(([lo,hi,width,gain])=>({lo,hi,gain,r:Math.exp(-Math.PI*width/rate),a:0,b:0}));
    let phase=1, seed=number, previous=0;
    for(let i=offset;i<count;i++) {
      const t=(i-offset)/(count-offset), secs=i/rate;
      const wobble=Math.sin(tau*secs*(number===4 ? 16 : 5+number%4));
      // Catch the top of the inhale, bend down a fifth, then stutter
      // the open vowel. Each throat has its own little break in pitch.
      const rattle=howl ? Math.sin(tau*(3+number%3)*t) : 0;
      // A quick pitch catch on the open "ah", then close the lips to
      // "oo". Once the face has gone, pluck the stalk in the same key.
      const catchUp=hurt ? Math.sin(Math.PI*Math.min(1,t*2.6)) : 0;
      const note=stem ? .44+.58*Math.exp(-13*t)+.07*Math.sin(tau*3*t)*(1-t) :
        hurt ? (face ? .93 : 1.22)+.43*catchUp-.55*t+.11*t*t :
        rising ? .64+.88*t*t : falling ? 1.28-.91*t :
        howl ? 1.51-.55*t+.074*rattle-.15*t*t : 1.62-.95*t;
      const step=t*(howl ? 8 : 4), k=Math.floor(step);
      const slide=Math.max(0,1-(step-k)*5);
      const arp=stem || face || cue==='ow' ? 1 :
        notes[k%4]+(notes[Math.max(0,k-1)%4]-notes[k%4])*slide;
      phase+=base*note*arp*(1+(number===4 ? .16 : .042)*wobble)/rate;
      const impulse=phase>=1 ? 1 : 0;
      phase-=impulse;
      const open=hurt ? (face ? .66 : 1)*Math.min(1,.48+5*t,1.6-1.6*t) :
        rising ? t : howl ? .79+.19*rattle : 1-t;
      if (stem) {
        const tone=Math.sin(tau*phase)+.48*Math.sin(2*tau*phase)*Math.exp(-6*t);
        out[i]+=volume*.72*tone*Math.min(1,t*70)*Math.exp(-5*t)*(1-t);
        continue;
      }
      let v=0;
      for (const p of poles) {
        if (i===offset || i%32===0) {
          const vowel=(p.lo+(p.hi-p.lo)*open)*(.74+.001*hz);
          p.coef=2*p.r*Math.cos(tau*vowel/rate);
        }
        const y=impulse+p.coef*p.a-p.r*p.r*p.b;
        p.b=p.a;
        p.a=y;
        v+=y*p.gain;
      }
      const env=Math.min(1,t*18,(1-t)*14)*(rising ? .3+.7*t : howl ? (.83+.17*rattle)*(1-.49*t) : 1-.78*t);
      // Short, unvoiced "ch" as a petal tears off.
      if (cue==='ouch' && t>.72) {
        seed=(Math.imul(seed,1664525)+1013904223)>>>0;
        const noise=seed/2147483648-1;
        const ch=Math.sin(Math.PI*(t-.72)/.28);
        out[i]+=volume*.19*ch*ch*(noise-previous);
        previous=noise;
      }
      out[i]+=volume*env*Math.tanh(v*.16);
    }
  }
  sing(hz,0,answer ? hurt ? .65 : .73 : 1);
  if (answer) sing(hz*2**(answer/12),Math.floor(.047*rate),hurt ? .5 : .57);
  return buffer;
}

export class FlowerMusic {
  constructor(sfx) {
    this.sfx=sfx;
  }

  // The rest of the band is local synthesis. A missing bank only costs
  // the words, and a late download must never play over the next attack.
  prepare() {
    const a=this.sfx.audio;
    if (!a?.decodeAudioData || this.bank && this.protests || this.retryAt>Date.now()) return;
    const load=async (key,file,count)=>{
      if (this[key]) return;
      try {
        const r=await fetch(new URL('./sounds/'+file,import.meta.url));
        if (!r.ok) throw Error('Missing flower voices');
        const bank=await a.decodeAudioData(await r.arrayBuffer());
        if (bank.numberOfChannels!==1 || Math.abs(bank.duration-count)>.05)
          throw Error('Flower voices out of order');
        this[key]=bank;
      } catch {
        this.retryAt=Date.now()+15000;
      }
    };
    return this.loading ??= Promise.all([
      load('bank','flower-voices.mp3',flowerLines.length-1),
      load('protests','flower-protests.mp3',protestLines.length),
    ]).finally(()=>{ this.loading=null; });
  }

  clear() {
    const run=this.run;
    if (!run) return;
    this.run=null;
    const now=run.audio.currentTime;
    run.mix.gain.setTargetAtTime(0,now,.009);
    // Source and oscillator nodes finish in under a second, even if the
    // room went away in the middle of a note. Cancel any pending entrance.
    run.entrance?.stop(now+.045);
  }

  start(f,score,age,bpm=flowerTempo(score),handoff) {
    this.clear();
    const {audio,output}=this.sfx;
    const mix=audio.createGain(), band=audio.createGain();
    band.connect(mix).connect(output);
    const beats=handoff??age/score.beat;
    this.run={audio,mix,band,score,cries:new Map(),number:f.number,start:f.startedAt,
      age,bpm,beats,next:Math.max(0,Math.floor(beats*2)),broken:0,lastHit:-Infinity,quietUntil:-Infinity,
      sung:age>HELLO+.19 || handoff!=null && age>=HELLO-ahead};
    return this.run;
  }

  // A single 3D voice for the entire fight. Move it with the lips
  // throughout each note, including notes queued ahead of the pose.
  followMouth(point) {
    const run=this.run, now=run.audio.currentTime;
    const pan=run.pan ??= this.sfx.positionedOutput(point,12,run.mix,'HRTF');
    if (!pan.positionX) return pan.setPosition?.(point.x,point.y,point.z);
    const move=(param,value)=>{
      param.cancelScheduledValues(now);
      param.setTargetAtTime(value,now,.018);
    };
    move(pan.positionX,point.x);
    move(pan.positionY,point.y);
    move(pan.positionZ,point.z);
  }

  // Play one source at the mouth. Offset both words and the pitch sweep
  // on a delayed snapshot, keeping the end of the inhale on the fireball.
  sing(buffer,volume,age,at,duration,offset,{speed=buffer===this.bank ? 1 : buffer.duration/duration,stem=false}={}) {
    const {audio,mix}=this.run;
    const src=audio.createBufferSource(), gain=audio.createGain();
    const late=Math.max(0,age-at);
    src.buffer=buffer;
    src.playbackRate.value=speed;
    // Compensate for the stronger centre image of HRTF and give the
    // vocals another 3 dB of space under the band.
    gain.gain.value=volume*(stem ? .71 : .47);
    const output=stem && this.run.stem
      ? this.sfx.positionedOutput(this.run.stem,12,mix,'HRTF') : this.run.pan;
    src.connect(gain).connect(output);
    src.start(audio.currentTime+Math.max(0,at-age),offset+late*speed,(duration-late)*speed);
    return src;
  }

  cry(cue,volume,age,at,duration) {
    const {audio,number,cries}=this.run;
    if (!cries.has(cue)) cries.set(cue,flowerCry(audio,number,cue));
    const voice=cries.get(cue);
    return this.sing(voice,volume,age,at,duration||voice.duration,0,{stem:cue==='twang'});
  }

  step(i,at,broken) {
    const {band:bus,bpm,number,score:{root,call}}=this.run;
    const beat=60/bpm, s=this.sfx, n=i%16, bar=(i>>3)%4, pan=bar%2 ? -.29 : .29;
    // Four on the floor. The second thump of the pulse becomes the bass
    // on the upstroke. Add closed hats, then a sixteenth pickup and clap.
    const bass=bar===3 ? -2 : bar===2 ? 3 : 0;
    if (!(n%2)) {
      s.voice(169,.32,{bus,at,type:'sine',slide:.29,sweep:.068,volume:.092,attack:.002,hold:.074});
      if (n%4===2) {
        s.noise(.15,{bus,at,from:5400,to:870,volume:.039});
        s.voice(213,.115,{bus,at,slide:.58,type:'sine',volume:.031});
        if (number>=13) s.noise(.107,{bus,at:at+.027,from:3600,to:930,volume:.025});
      }
      if (number>=5) s.noise(.045,{bus,at,from:11000,to:7200,volume:.014});
    } else {
      const hz=pitch(root+bass+(n===15 || n===11 ? 7 : 0));
      s.voice(hz,beat*.48,{bus,at,volume:.067,attack:.009,hold:beat*.18});
      if (i>3) s.noise(n%4===1 ? .072 : .128,{bus,at,from:9600,to:4200,volume:.022});
      if (number>=9 && (n===15 || (broken&7)===7 && n%4===3))
        s.voice(hz*2,beat*.21,{bus,at:at+.23*beat,slide:.5,sweep:.065,volume:.041,attack:.005,hold:.025});
    }
    // Space for the greeting. Trade the flower's four notes between the
    // two sides of the bowl, adding a high answer as the face opens up.
    if (i<5) return;
    const j=n%8, open=(broken&7)===7;
    if (j===0 || j===3 || j===5 || j===6 || (open && j%2)) {
      const degree=call[[0,2,1,1,2,2,3,1][j]];
      const high=open && (j===1 || j===7);
      const hz=pitch(root+24+degree+(high ? 12 : 0));
      s.voice(hz,beat*.85,{bus,at,pan,volume:high ? .018 : .035,attack:.006,hold:.023});
      s.voice(hz*2.01,beat*.33,{bus,at,pan,volume:.009,type:'sine',attack:.003});
      if (broken&7) s.voice(hz*.5,beat*.57,{bus,at:at+beat*.34,pan:-pan,type:'sine',volume:.024});
    }
  }

  sync(f,time,mouth,duck=false,heart,handoff,stem) {
    const score=flowerScore(f?.number);
    if (!score || !this.sfx.ready || !Number.isFinite(time)) return this.clear();
    const age=time-f.startedAt, bpm=flowerTempo(score,heart);
    const run=this.run?.start===f.startedAt && this.run.number===f.number
      ? this.run : this.start(f,score,age,bpm,handoff);
    // Integrate tempo. Multiplying elapsed time by the latest rate would
    // jump bars on a sprint and repeat them when the player stops.
    if (age>run.age) {
      run.beats+=(age-run.age)*(run.bpm+bpm)/120;
      run.age=age;
      run.bpm=bpm;
    }
    const {audio,band}=run;
    if (f.hp[3] || !run.pan) this.followMouth(mouth());
    if (stem && !f.hp[3]) run.stem={x:stem.x,y:stem.y,z:stem.z};
    if (!this.bank || !this.protests) this.prepare();
    if (!run.sung) {
      if (age>HELLO+.19) run.sung=true;
      else if (this.bank && age>=HELLO-ahead) {
        run.sung=true;
        run.entrance=this.sing(this.bank,.9,age,HELLO,.95,f.number-1);
      }
    }
    const charge=f.charge;
    if (charge && charge.at!==run.charge && time>=charge.at-ahead) {
      run.charge=charge.at;
      const duration=charge.windup??.8;
      if (time-charge.at<duration-.12)
        run.inhale=this.cry('windup',.118,time,charge.at,duration);
    } else if (!charge && run.inhale) {
      run.inhale.stop(audio.currentTime+.02);
      run.inhale=null;
    }
    // Keep singing through the flight. Cut the tail before the next
    // warning, on the loss of focus, or when the face breaks.
    const protest=f.protest;
    if (protest && f.hp[3] && this.protests && protest.at!==run.protest && time>=protest.at-ahead) {
      run.protest=protest.at;
      if (time-protest.at<.16) {
        const line=score.protests[protest.line];
        const start=Math.max(time,protest.at);
        const src=this.sing(this.protests,charge ? .46 : .72,time,start,.95/line.speed,line.slot,{speed:line.speed});
        const when=audio.currentTime+start-time;
        line.rates.forEach((rate,i)=>src.playbackRate.setValueAtTime(rate,when+i*line.step));
        run.speaking=start+4*line.step;
      }
    }
    const speaking=time<run.speaking;
    const vocal=f.gaze && f.hp[3] && !charge && !speaking;
    if (!vocal && run.answer) {
      run.answer.stop(audio.currentTime+.025);
      run.answer=null;
    }
    if (vocal && f.spit!=null && f.spit!==run.spit && time>=f.spit-ahead) {
      run.spit=f.spit;
      const duration=howlLength(score);
      if (time-f.spit<duration-.1)
        run.answer=this.cry('howl',.13,time,f.spit,duration);
    }
    // Snapshots repeat the last hit on each part. Give a burst one
    // syllable at a time, but always let the break through.
    let struck=-1;
    for (let i=0;i<5;i++) {
      const at=f.hit[i];
      if (at==null || time<at-ahead) continue;
      if (f.hp[i]) {
        if (at>run.lastHit) { run.lastHit=at; struck=i; }
        continue;
      }
      if (run.broken & (1<<i)) continue;
      run.broken|=1<<i;
      if (time-at>.18) continue;
      run.quietUntil=at+(i===3 ? .56 : .24);
      if (i<4) {
        this.cry(i===3 ? 'fall' : 'ouch',speaking ? .10 : .19,time,at,0);
      } else {
        this.cry('twang',.19,time,at,.42);
        const last=f.number===flowerLines.length-1;
        const notes=last ? [0,3,7,10,12,15,19,24] : [0,3,7,12];
        notes.forEach((n,k)=>this.sfx.voice(pitch(score.root+12+n),.65,
          {bus:band,at:.08+k*.133,volume:.062,hold:.06,pan:k%2 ? .24 : -.24}));
      }
    }
    if (struck>=0 && run.lastHit>=run.quietUntil && time-run.lastHit<.12) {
      const cue=struck===4 ? 'twang' : struck===3 ? 'oof' : 'ow';
      // Bend repeated notes a little sharper as the part wears down.
      const hp=f.hp[struck], note=score.call[hp%4]/3+1/(1+hp*.2)*3;
      const duration=[.17,.145,.19,.21,.26][struck]*2**(-note/12);
      const soft=speaking || charge || age<HELLO+.95 || time-f.spit<howlLength(score);
      this.cry(cue,soft ? .085 : .15,time,Math.max(time,run.lastHit),duration);
      run.quietUntil=run.lastHit+Math.max(.18,duration);
    }
    const level=(duck ? .36 : 1)*(age<HELLO+.87 || speaking ? .46 : charge ? .67 : .95);
    if (level!==run.level) {
      run.level=level;
      band.gain.setTargetAtTime(level,audio.currentTime,.042);
    }
    if (!f.hp[4]) return run.beats;
    const step=30/run.bpm;
    run.next=Math.max(run.next,Math.floor(run.beats*2));
    for (;;run.next++) {
      const at=(run.next+(run.next%2)*.062-run.beats*2)*step;
      if (at>ahead) break;
      if (at<-.052) continue;
      this.step(run.next,Math.max(0,at),run.broken);
      // Answer on an offbeat if there's room between screams, including
      // while the target is beyond firing range.
      if (vocal && age>1.55 && time+at>=run.quietUntil && run.next%4===3 && time+at-(f.spit??-Infinity)>howlLength(score)) {
        const note=score.call[(run.next>>2)%4];
        run.answer=this.cry('yelp',.093,time,time+at,step*1.25*2**(-note/12));
      }
    }
    return run.beats;
  }
}
