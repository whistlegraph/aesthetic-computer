// Rebuild the landing voices once. No speech requests or synthesis in play.
// node rax/sounds/bake-imab.mjs [directory with take.mp3 and timing.json]
import { execFileSync } from 'node:child_process';
import { readFile } from 'node:fs/promises';
import { join } from 'node:path';
import { WASI } from 'node:wasi';
import { MELODY } from '../obby.mjs';
import { attackDelay, butterfly, sungMillis } from '../stone-glyphs.mjs';
import { voiceLine } from '../vox-line.mjs';

// Give the update voice the separated syllables as they'd be pronounced.
// Give the short vowels a pause on either side so they get a full note.
const say = {a:'A', but:'Buh', ter:'Turr', fly:'Fly', just:'Just', cos:'Coss', tume:'toom'};
const pause = new Set(["I'm",'a','but','ter','guys','just','room']);
const text = butterfly.map(([word])=>(say[word] ?? word)+(pause.has(word)?'.':',')).join(' ');
async function recording(dir) {
  if (dir) {
    const take=JSON.parse(await readFile(join(dir,'timing.json'),'utf8'));
    if (take.text!==text) throw Error('Wrong take');
    return {words:take.words, audio:await readFile(join(dir,'take.mp3'))};
  }
  let audio;
  const line=await voiceLine(text,fetch,bytes=>audio=bytes,false);
  if (!line) throw Error('No update voice');
  audio ??= Buffer.from(await (await fetch(line.audio)).arrayBuffer());
  return {words:line.words,audio};
}
const {words,audio}=await recording(process.argv[2]);
if (words.map(w=>w.w).join(' ')!==text) throw Error('Voice and score disagree');
const rate=24000;
const raw=execFileSync('ffmpeg',['-v','error','-i','pipe:0','-af','highpass=f=75',
  '-ac','1','-ar',String(rate),'-f','f32le','pipe:1'],{input:audio,maxBuffer:4<<20});
const pcm=new Float32Array(raw.buffer,raw.byteOffset,raw.byteLength/4);

// Word timestamps can land on the vowel. Cut in the nearest quiet gap
// so the consonant stays on its own key.
const sample=t=>Math.round(t*rate);
const cuts=words.map(({s},i)=>{
  if (!i) return 0;
  const middle=(words[i-1].e+s)/2;
  let best=Infinity, cut;
  for (let j=sample(middle-.16);j<=sample(middle+.09);j+=24) {
    let energy=0;
    for (let k=j-192;k<j+192;k++) energy+=pcm[k]**2;
    energy+=.001*(j/rate-middle)**2;
    if (energy<best) { best=energy; cut=j; }
  }
  return cut;
});
cuts.push(pcm.length);

// Use the same AesthetiVox WORLD singer as the update announcements.
const wasi=new WASI({version:'preview1'});
const wasm=await readFile(new URL('../../system/public/aesthetic.computer/lib/aesthetivox.wasm',import.meta.url));
const {instance}=await WebAssembly.instantiate(wasm,wasi.getImportObject());
wasi.initialize(instance);
const api=instance.exports;
const bank=new Float32Array(rate*MELODY.length);
function sing(key,ms) {
  const word=key+1, end=cuts[word];
  let a=cuts[key], b=end;
  // On “buh” preserve the lip closure, then cut the trailing breath
  // before stretching the vowel. Other notes need their final consonants.
  const buh=butterfly[key][0]==='but';
  const peak=pcm.subarray(a,b).reduce((p,x)=>Math.max(p,Math.abs(x)),0);
  const threshold=Math.max(.001,peak*(buh ? .095 : .012));
  while (a<b && Math.abs(pcm[a])<threshold) a++;
  while (b>a && Math.abs(pcm[b-1])<threshold) b--;
  if (b-a<512) throw Error('Silent word '+word);
  const part=pcm.subarray(Math.max(cuts[key],a-(buh ? 960 : 240)),Math.min(end,b+(buh ? 160 : 480)));
  const input=api.malloc(part.length*8);
  new Float64Array(api.memory.buffer,input,part.length).set(part);
  const singer=api.singer_create(input,part.length,rate);
  api.singer_analyze_chunk(singer,0,api.singer_total_frames(singer));
  const length=api.malloc(4);
  const output=api.singer_render_glyph(singer,MELODY[key],ms,length);
  const count=new Int32Array(api.memory.buffer,length,1)[0];
  if (!output || !count) throw Error('Could not sing word '+word);
  const note=new Float64Array(api.memory.buffer,output,count);
  const rms=Math.sqrt(note.reduce((sum,x)=>sum+x*x,0)/count);
  if (!(rms>.001)) throw Error('Empty note '+word);
  const start=sample(key+attackDelay);
  if (start+count>rate*(key+1)-480) throw Error('Note exceeds key '+key);
  for (let j=0;j<count;j++) {
    const envelope=Math.min(1,j/96,(count-1-j)/600);
    bank[start+j]=.84*envelope*Math.tanh(note[j]*.235/rms);
  }
  api.free(output);
  api.free(length);
  api.singer_destroy(singer);
  api.free(input);
}
butterfly.forEach((_,i)=>sing(i,sungMillis(i)));
execFileSync('ffmpeg',['-v','error','-y','-f','f32le','-ar',String(rate),'-ac','1','-i','pipe:0',
  '-ar','48000','-c:a','libmp3lame','-b:a','96k',join(import.meta.dirname,'imab-pop.mp3')],{input:bank});
