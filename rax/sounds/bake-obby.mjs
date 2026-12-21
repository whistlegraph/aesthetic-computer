import { execFileSync } from 'node:child_process';
import { readFile } from 'node:fs/promises';
import { join } from 'node:path';
import { WASI } from 'node:wasi';
import { obbyScore, attackDelay, sungMillis, voiceMillis } from '../stone-glyphs.mjs';
import { heldLoop } from '../obby-speakers.mjs';

const rate=24000, samples=ms=>Math.round(ms*rate/1000);
const format=['-f','f32le','-ar',String(rate),'-ac','1'];
function filter(input,effect) {
  const args=typeof input==='string' ? ['-i',input] : [...format,'-i','pipe:0'];
  const raw=execFileSync('ffmpeg',['-v','error','-filter_threads','1',...args,'-af',effect,...format,'pipe:1'],
    {input:typeof input==='string' ? undefined : input,maxBuffer:4<<20});
  return new Float32Array(raw.buffer,raw.byteOffset,raw.byteLength/4);
}
const rms=x=>Math.sqrt(x.reduce((sum,v)=>sum+v*v,0)/x.length);

const wasi=new WASI({version:'preview1'});
const wasm=await readFile(new URL('../../system/public/aesthetic.computer/lib/aesthetivox.wasm',import.meta.url));
const {instance}=await WebAssembly.instantiate(wasm,wasi.getImportObject());
wasi.initialize(instance);
const api=instance.exports;

function render(part,midi,ms,center) {
  const input=api.malloc(part.length*8);
  new Float64Array(api.memory.buffer,input,part.length).set(part);
  const singer=api.singer_create(input,part.length,rate);
  api.singer_analyze_chunk(singer,0,api.singer_total_frames(singer));
  const length=api.malloc(4);
  const output=api.singer_render_glyph(singer,midi,ms,length);
  const count=new Int32Array(api.memory.buffer,length,1)[0];
  if (!output || !count) throw Error('Could not sing '+midi);
  const raw=new Float64Array(api.memory.buffer,output,count);
  // Keep the original full precision for the short harmony window.
  const note=center==null ? Float32Array.from(raw) : raw.slice(center-samples(20),center+samples(20));
  api.free(output);
  api.free(length);
  api.singer_destroy(singer);
  api.free(input);
  return note;
}
// The singer lands within a quarter tone. Read the note it actually sang
// from the voiced frames, as a ratio to the melody (1 is in tune).
function sharp(clip,hz) {
  const period=rate/hz, span=Math.round(3*period), found=[];
  for (let at=0;at+span+Math.ceil(period*1.06)+1<clip.length;at+=samples(10)) {
    const miss=l=>{ let d=0; for (let k=0;k<span;k++) { const v=clip[at+k]-clip[at+k+l]; d+=v*v; } return d; };
    let energy=0;
    for (let k=0;k<span;k++) energy+=clip[at+k]**2;
    const lo=Math.floor(period*.95), hi=Math.ceil(period*1.05);
    let best=lo, least=Infinity;
    for (let l=lo;l<=hi;l++) { const d=miss(l); if (d<least) { least=d; best=l; } }
    if (best<=lo || best>=hi || least>.12*energy) continue; // breath, consonant or silence
    const a=miss(best-1), c=miss(best+1), bend=a-2*least+c;
    found.push(period/(best+(bend>0 ? .5*(a-c)/bend : 0)));
  }
  if (found.length<3) return 1;
  return found.sort((a,b)=>a-b)[found.length>>1];
}
// Even out the body of a sung word (2026-12-19, @jeffrey: "'my' before my room is weird"). On the
// note, a vowel that closes toward "ee" lands its first resonance on the pitch and comes out twice as
// loud as the rest of the word ("my", "ter"), and a nasal falls away ("ping"). Bring the voiced part
// most of the way to its own middle level. Breaths and consonants under a quarter of the peak stay as sung.
function level(clip) {
  const half=samples(15), env=new Float32Array(clip.length);
  let sum=0;
  for (let j=-half;j<clip.length+half;j++) {
    if (j+half<clip.length) sum+=clip[j+half]**2;
    if (j-half-1>=0) sum-=clip[j-half-1]**2;
    if (j>=0 && j<clip.length) env[j]=Math.sqrt(Math.max(0,sum)/(2*half+1));
  }
  const top=env.reduce((p,v)=>Math.max(p,v),0), body=[...env].filter(v=>v>.25*top).sort((a,b)=>a-b);
  const middle=body[body.length>>1];
  if (!(middle>0)) return clip;
  const out=new Float32Array(clip.length), ease=1/samples(12);
  let gain=1;
  for (let pass=0;pass<2;pass++) { // Smooth forward, then back, so the gain neither leads nor lags.
    gain=1;
    for (let k=0;k<clip.length;k++) {
      const j=pass ? clip.length-1-k : k;
      const body=Math.min(1,Math.max(0,(env[j]/top-.15)/.1));
      const want=1+body*(Math.min(1.8,Math.max(.6,(middle/env[j])**.65))-1);
      gain+=(want-gain)*ease;
      out[j]=pass ? (out[j]+gain)/2 : gain;
    }
  }
  for (let j=0;j<clip.length;j++) out[j]*=clip[j];
  return out;
}
// Sing the word, then play it back at the speed that puts it on the note.
function sung(part,midi,ms) {
  const hz=440*2**((midi-69)/12);
  let ratio=1, out;
  for (let pass=0;pass<3;pass++) {
    const note=render(part,midi,ms*ratio), count=Math.min(samples(ms),Math.floor(note.length*ratio));
    out=new Float32Array(count);
    for (let j=0;j<count;j++) {
      const t=j/ratio, p=Math.floor(t);
      out[j]=note[p]+((note[p+1] ?? note[p])-note[p])*(t-p);
    }
    // The resynthesis can sway far under the note. Nothing sung lives there.
    out=filter(out,'highpass=f='+Math.round(hz*.6)+':poles=2').subarray(0,count);
    const off=sharp(out,hz);
    if (Math.abs(1200*Math.log2(off))<3) break;
    ratio*=off;
  }
  return level(out);
}

function place(bank,start,clip,drive,peak,attack,release) {
  const energy=rms(clip);
  if (!(energy>.001)) throw Error('Silent key at '+start/rate);
  for (let j=0;j<clip.length;j++) {
    const envelope=Math.min(1,j/attack,(clip.length-1-j)/release);
    bank[start+j]=peak*envelope*Math.tanh(clip[j]*drive/energy);
  }
}
// Render a one-second mono slot per landing, including the harmony vowel.
export function bakeObby(song,source,{parts,attacks={},borrowed={},shortened={}}={}) {
  const score=obbyScore(song);
  const pcm=filter(source,'aresample=24000,highpass=f=83');
  const bank=new Float32Array(rate*score.marks.length);
  score.marks.forEach(([word],i)=>{
    const [label,a,b,center]=parts?.[i] ?? score.marks[i].slice(0,3);
    if (word!==label || samples(b)>pcm.length) throw Error('Voice and score disagree at '+word);
    const part=pcm.slice(samples(a),samples(b));
    const {breath=0,gain,fade=16,highpass}=attacks[word] ?? {};
    for (let j=0;j<samples(breath);j++)
      part[j]*=1+(gain-1)*Math.min(1,(samples(breath)-j)/samples(fade));
    const ms=voiceMillis(i,song);
    let voiced=part;
    if (shortened[word]) {
      voiced=part.slice(0,samples(shortened[word].to));
      for (let j=0;j<samples(25);j++) voiced[voiced.length-1-j]*=j/samples(25);
    }
    let spoken=sung(voiced,score.melody[i],ms);
    if (borrowed[word]) {
      const {from,to,level,lap}=borrowed[word];
      const burst=filter(pcm.slice(samples(from),samples(to)),'highpass=f=1200:poles=2');
      const scale=level*rms(spoken)/rms(burst), shift=burst.length-samples(lap);
      const out=new Float32Array(Math.min(samples(ms),spoken.length+shift));
      // Close the mouth first: the vowel waits behind the t, and comes up through its last few ms.
      for (let j=shift;j<out.length;j++) out[j]=spoken[j-shift]*Math.min(1,(j-shift)/samples(lap));
      for (let j=0;j<burst.length;j++) out[j]+=scale*burst[j]*Math.min(1,j/samples(3),(burst.length-j)/samples(lap));
      spoken=out;
    }
    if (spoken.length>samples(ms) || spoken.length<samples(ms*.9) || attackDelay*1000+ms>950) throw Error('Invalid slot for '+word+' '+spoken.length+' '+samples(ms));
    place(bank,i*rate+samples(attackDelay*1000),spoken,.26,.83,95,431);
    // For takes without hand-marked vowels, use the same stable loop as
    // the lead. The backing parts get an isolated 40 ms window of it.
    const slot=bank.subarray(i*rate,(i+1)*rate);
    // Plosives can leave an offset after soft clipping. Remove it before
    // choosing the steady vowel.
    if (highpass) slot.set(filter(slot,'highpass=f='+highpass+':poles=2'));
    const at=center==null ? heldLoop(slot,i,rate,song)[0] : samples(center);
    const vowel=center==null ? slot.slice(at-samples(20),at+samples(20))
      : render(part,score.melody[i],sungMillis(i,song),at);
    if (vowel.length!==samples(40)) throw Error('Missing vowel '+word);
    place(bank,i*rate+samples(956),vowel,.33,.59,120,120);
  });
  execFileSync('ffmpeg',['-v','error','-y',...format,'-i','pipe:0','-ar','48000',
    '-c:a','libmp3lame','-b:a','96k',join(import.meta.dirname,score.bank)],{input:bank});
}
