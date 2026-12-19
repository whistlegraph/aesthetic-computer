// Rebuild the landing bank offline from @jeffrey's sung Whistlegraph.
// node rax/sounds/bake-imab.mjs [whistlegraph-7335667959647456555.wav]
import { execFileSync } from 'node:child_process';
import { readFile } from 'node:fs/promises';
import { join } from 'node:path';
import { WASI } from 'node:wasi';
import { MELODY } from '../obby.mjs';
import { attackDelay, butterfly, sungMillis, voiceMillis } from '../stone-glyphs.mjs';

// The performance includes a pickup ("it's") outside the twenty marks.
// Keep each consonant with its vowel. Times are ms in the source recording,
// followed by a stable vowel or hum in the AesthetiVox rendition.
const parts=[
  ["I'm",541,1740,805], ['a',1756,2733,414], ['but',2850,3474,188],
  ['ter',3474,3678,155], ['fly',3678,4876,288], ['flap',5060,6227,389],
  ['ping',6305,7294,233],
  // Keep the r on "for" so "you" starts on the glide.
  ['for',7410,7998,257], ['you',7998,8341,209],
  // The t releases after the gap. Leave it on "just", before the second "a".
  ['guys',8341,9536,352], ['just',9808,10851,272], ['a',10851,11626,406],
  ['cos',11908,12968,420], ['tume',12968,13915,286], ['I',14346,14967,104],
  ['put',14967,15598,146], ['on',15598,16653,410], ['in',16653,17226,149],
  ['my',17226,18010,207], ['room',18010,18970,318],
];
// Lift both f's and the p above the plate. On "flap" ease back over
// the whole breath so the burst before the l doesn't sound like "clap".
// All times are in ms from the start of each source syllable.
const attacks={
  flap:{breath:139,gain:9,fade:72,keep:214},
  // (Sung, the p needs no lift: 2.8 made a burst the vowel fell away from.)
  ping:{breath:73,gain:1.3,keep:112},
  for:{breath:129,gain:4,fade:24,keep:145},
};
// 🦋 What the take doesn't give a sung pad (2026-12-19, @jeffrey).
// "the 'ter' in but ter loses the 't' part": he says "budder", a flap with no t in it, so "ter" borrows
// the t of "tume" (ms in the source), at its own speed, ahead of the sung vowel.
// "'ping' is a bit unstretched": seven tenths of the take's "ping" is the ng, which is thin on a high
// note. Sing only its first `to` ms, so the vowel fills half the pad's time and the ng closes it.
const borrowed={ter:{from:12928,to:12996,level:.8,lap:14}};
const shortened={ping:{to:450}};
const source=process.argv[2] || join(import.meta.dirname,
  '../../toolchain/whistlegraph/downloads/whistlegraph-7335667959647456555.wav');
const rate=24000, samples=ms=>Math.round(ms*rate/1000);
const format=['-f','f32le','-ar',String(rate),'-ac','1'];
function filter(input,effect) {
  const args=typeof input==='string' ? ['-i',input] : [...format,'-i','pipe:0'];
  const raw=execFileSync('ffmpeg',['-v','error','-filter_threads','1',...args,'-af',effect,...format,'pipe:1'],
    {input:typeof input==='string' ? undefined : input,maxBuffer:4<<20});
  return new Float32Array(raw.buffer,raw.byteOffset,raw.byteLength/4);
}
const pcm=filter(source,'aresample=24000,highpass=f=83');
const bank=new Float32Array(rate*MELODY.length);
const rms=x=>Math.sqrt(x.reduce((sum,v)=>sum+v*v,0)/x.length);

// Leave the two f sounds and the short p release at their original speed.
// Compress the vowel behind each, joining the two with a crossfade.
function pronounce(part,ms,lead=0) {
  const keep=samples(lead), blend=Math.min(keep,samples(12));
  const offset=keep-blend;
  const onset=part.subarray(0,keep);
  part=part.subarray(offset);
  const count=samples(ms)-offset, tempo=part.length/count;
  const padded=new Float32Array(part.length+samples(140));
  for (let i=0;i<part.length;i++)
    padded[samples(40)+i]=part[i]*Math.min(1,i/95,(part.length-1-i)/359);
  const clip=filter(padded,'rubberband=tempo='+tempo.toFixed(6)+
    ':formant=preserved:transients=mixed:detector=soft:window=short');
  const start=Math.round(samples(40)/tempo);
  const body=clip.subarray(start,start+count);
  if (!keep || body.length!==count) return body;
  const out=new Float32Array(samples(ms));
  out.set(onset);
  out.set(body.subarray(blend),keep);
  for (let j=0;j<blend;j++) out[offset+j]+=(body[j]-out[offset+j])*j/blend;
  return out;
}

const wasi=new WASI({version:'preview1'});
const wasm=await readFile(new URL('../../system/public/aesthetic.computer/lib/aesthetivox.wasm',import.meta.url));
const {instance}=await WebAssembly.instantiate(wasm,wasi.getImportObject());
wasi.initialize(instance);
const api=instance.exports;

// Store a separate pitched vowel for long holds. The game can sustain
// it without looping the closing consonant or overwriting the word.
function vowel(part,key,center) {
  const input=api.malloc(part.length*8);
  new Float64Array(api.memory.buffer,input,part.length).set(part);
  const singer=api.singer_create(input,part.length,rate);
  api.singer_analyze_chunk(singer,0,api.singer_total_frames(singer));
  const length=api.malloc(4);
  const output=api.singer_render_glyph(singer,MELODY[key],sungMillis(key),length);
  const count=new Int32Array(api.memory.buffer,length,1)[0];
  if (!output || count<samples(center+20)) throw Error('Missing vowel '+key);
  const note=new Float64Array(api.memory.buffer,output,count);
  const held=note.slice(samples(center-20),samples(center+20));
  api.free(output);
  api.free(length);
  api.singer_destroy(singer);
  api.free(input);
  return held;
}

// 🎼 The whole syllable on its Notepat note (2026-12-19, @jeffrey: "the jeffrey syllables on the pads
// arent pitched accurately / dnt sound angelic … they sounded pretty good before"). The take is sung
// two to five semitones under the melody, in its own key, so a tap rang against the bowl's chord. The
// AesthetiVox singer holds the word's own consonants and vowel flat on the note, as it did before the
// recording replaced the update voice (e1d9eaf43c).
function render(part,key,ms) {
  const input=api.malloc(part.length*8);
  new Float64Array(api.memory.buffer,input,part.length).set(part);
  const singer=api.singer_create(input,part.length,rate);
  api.singer_analyze_chunk(singer,0,api.singer_total_frames(singer));
  const length=api.malloc(4);
  const output=api.singer_render_glyph(singer,MELODY[key],ms,length);
  const count=new Int32Array(api.memory.buffer,length,1)[0];
  if (!output || !count) throw Error('Could not sing '+key);
  const note=Float32Array.from(new Float64Array(api.memory.buffer,output,count));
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
function sung(part,key,ms) {
  const hz=440*2**((MELODY[key]-69)/12);
  let ratio=1, out;
  for (let pass=0;pass<3;pass++) {
    const note=render(part,key,ms*ratio), count=Math.min(samples(ms),Math.floor(note.length*ratio));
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

function place(start,clip,drive,peak,attack,release) {
  const energy=rms(clip);
  if (!(energy>.001)) throw Error('Silent key at '+start/rate);
  for (let j=0;j<clip.length;j++) {
    const envelope=Math.min(1,j/attack,(clip.length-1-j)/release);
    bank[start+j]=peak*envelope*Math.tanh(clip[j]*drive/energy);
  }
}
butterfly.forEach(([word],i)=>{
  const [label,a,b,center]=parts[i];
  if (word!==label || samples(b)>pcm.length) throw Error('Voice and score disagree at '+word);
  const part=pcm.slice(samples(a),samples(b));
  const {breath=0,gain,fade=16,keep}=attacks[word] ?? {};
  for (let j=0;j<samples(breath);j++)
    part[j]*=1+(gain-1)*Math.min(1,(samples(breath)-j)/samples(fade));
  const ms=voiceMillis(i);
  let voiced=part;
  if (shortened[word]) {
    voiced=part.slice(0,samples(shortened[word].to));
    for (let j=0;j<samples(25);j++) voiced[voiced.length-1-j]*=j/samples(25);
  }
  let spoken=sung(voiced,i,ms);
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
  place(i*rate+samples(attackDelay*1000),spoken,.26,.83,95,431);
  place(i*rate+samples(956),vowel(part,i,center),.33,.59,120,120);
});
execFileSync('ffmpeg',['-v','error','-y',...format,'-i','pipe:0','-ar','48000',
  '-c:a','libmp3lame','-b:a','96k',join(import.meta.dirname,'imab-pop.mp3')],{input:bank});
