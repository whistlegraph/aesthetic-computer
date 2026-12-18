// The flowers share one dance. Each changes the key, tune, throat and tempo.
// Schedule against the same room clock as the pose, including on a late join.
import { HELLO, flowerScore, flowerTempo, howlLength } from './flower-score.mjs';
import { flowerLines } from './flower-lines.mjs';

const ahead = .14;
const pitch = n => 440 * 2 ** ((n-69)/12);
const tau = 2*Math.PI;

// A little voice for the parts of a fight that can't be recorded in advance.
// A pulse train through three vowel resonances. Sweep from "oo" into "ah"
// on the inhale, reverse it on a break. The two-headed ones sing in harmony.
export function flowerCry(audio, number, cue) {
  const {hz,answer} = flowerScore(number);
  const rising = cue==='windup', falling = cue==='fall', howl=cue==='howl';
  const rate=24000, duration=rising ? 1 : falling ? .56 : howl ? .85 : .24;
  const buffer=audio.createBuffer(1,Math.round(duration*rate),rate);
  const out=buffer.getChannelData(0);
  const count=out.length;
  function sing(base,offset,volume) {
    const poles=[[340,815,96,1],[850,1450,125,.67],[2380,3070,210,.25]]
      .map(([lo,hi,width,gain])=>({lo,hi,gain,r:Math.exp(-Math.PI*width/rate),a:0,b:0}));
    let phase=1;
    for(let i=offset;i<count;i++) {
      const t=(i-offset)/(count-offset), secs=i/rate;
      const wobble=Math.sin(tau*secs*(number===4 ? 16 : 5+number%4));
      // Catch the top of the inhale, bend down a fifth, then stutter
      // the open vowel. Each throat has its own little break in pitch.
      const rattle=howl ? Math.sin(tau*(3+number%3)*t) : 0;
      const note=rising ? .64+.88*t*t : falling ? 1.28-.91*t :
        howl ? 1.51-.55*t+.074*rattle-.15*t*t : 1.62-.95*t;
      phase+=base*note*(1+(number===4 ? .16 : .042)*wobble)/rate;
      const impulse=phase>=1 ? 1 : 0;
      phase-=impulse;
      const open=rising ? t : howl ? .79+.19*rattle : 1-t;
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
      out[i]+=volume*env*Math.tanh(v*.16);
    }
  }
  sing(hz,0,answer ? .73 : 1);
  if (answer) sing(hz*2**(answer/12),Math.floor(.047*rate),.57);
  return buffer;
}

export class FlowerMusic {
  constructor(sfx) {
    this.sfx=sfx;
    this.cries=new Map();
  }

  // The rest of the band is local synthesis. A missing bank only costs
  // the words, and a late download must never play over the next attack.
  prepare() {
    const a=this.sfx.audio;
    if (!a || this.bank || this.retryAt>Date.now()) return;
    return this.loading ??= (async()=>{
      try {
        const r=await fetch(new URL('./sounds/flower-voices.mp3',import.meta.url));
        if (!r.ok) throw Error('Missing flower voices');
        const bank=await a.decodeAudioData(await r.arrayBuffer());
        if (bank.numberOfChannels!==1 || Math.abs(bank.duration-(flowerLines.length-1))>.05)
          throw Error('Flower voices out of order');
        this.bank=bank;
      } catch {
        this.retryAt=Date.now()+15000;
      } finally {
        this.loading=null;
      }
    })();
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
    this.run={audio,mix,band,score,number:f.number,start:f.startedAt,
      age,bpm,beats,next:Math.max(0,Math.floor(beats*2)),broken:0,
      sung:age>HELLO+.19 || handoff!=null && age>=HELLO-ahead};
    return this.run;
  }

  // Play one source at the mouth. Offset both words and the pitch sweep
  // on a delayed snapshot, keeping the end of the inhale on the fireball.
  sing(buffer,volume,age,at,duration,offset,mouth) {
    const {audio,mix}=this.run;
    const src=audio.createBufferSource(), gain=audio.createGain();
    const late=Math.max(0,age-at), speed=buffer===this.bank ? 1 : buffer.duration/duration;
    src.buffer=buffer;
    src.playbackRate.value=speed;
    gain.gain.value=volume;
    src.connect(gain).connect(this.sfx.positionedOutput(mouth(),15,mix,'equalpower'));
    src.start(audio.currentTime+Math.max(0,at-age),offset+late*speed,(duration-late)*speed);
    return src;
  }

  cry(cue,volume,age,at,duration,mouth) {
    const run=this.run, {audio,number}=run;
    const id=number+cue;
    if (!this.cries.has(id)) this.cries.set(id,flowerCry(audio,number,cue));
    const voice=this.cries.get(id);
    return this.sing(voice,volume,age,at,duration||voice.duration,0,mouth);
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

  sync(f,time,mouth,duck=false,heart,handoff) {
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
    if (!run.sung) {
      this.prepare();
      if (age>HELLO+.19) run.sung=true;
      else if (this.bank && age>=HELLO-ahead) {
        run.sung=true;
        run.entrance=this.sing(this.bank,.9,age,HELLO,.95,f.number-1,mouth);
      }
    }
    const charge=f.charge;
    if (charge && charge.at!==run.charge && time>=charge.at-ahead) {
      run.charge=charge.at;
      const duration=charge.windup??.8;
      if (time-charge.at<duration-.12)
        run.inhale=this.cry('windup',.118,time,charge.at,duration,mouth);
    } else if (!charge && run.inhale) {
      run.inhale.stop(audio.currentTime+.02);
      run.inhale=null;
    }
    // Keep singing through the flight. Cut the tail before the next
    // warning, on the loss of focus, or when the face breaks.
    const vocal=f.gaze && f.hp[3] && !charge;
    if (!vocal && run.answer) {
      run.answer.stop(audio.currentTime+.025);
      run.answer=null;
    }
    if (vocal && f.spit!=null && f.spit!==run.spit && time>=f.spit-ahead) {
      run.spit=f.spit;
      const duration=howlLength(score);
      if (time-f.spit<duration-.1)
        run.answer=this.cry('howl',.13,time,f.spit,duration,mouth);
    }
    for (let i=0;i<5;i++) {
      if (f.hp[i] || (run.broken & (1<<i)) || time<f.hit[i]-ahead) continue;
      run.broken|=1<<i;
      if (time-f.hit[i]>.18) continue;
      if (i<4) {
        this.cry(i===3 ? 'fall' : 'yelp',.16,time,f.hit[i],0,mouth);
      } else {
        const last=f.number===flowerLines.length-1;
        const notes=last ? [0,3,7,10,12,15,19,24] : [0,3,7,12];
        notes.forEach((n,k)=>this.sfx.voice(pitch(score.root+12+n),.65,
          {bus:band,at:.08+k*.133,volume:.062,hold:.06,pan:k%2 ? .24 : -.24}));
      }
    }
    const level=(duck ? .36 : 1)*(age<HELLO+.87 ? .46 : charge ? .67 : .95);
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
      if (vocal && age>1.55 && run.next%4===3 && time+at-(f.spit??-Infinity)>howlLength(score)) {
        const note=score.call[(run.next>>2)%4];
        run.answer=this.cry('yelp',.093,time,time+at,step*1.25*2**(-note/12),mouth);
      }
    }
    return run.beats;
  }
}
