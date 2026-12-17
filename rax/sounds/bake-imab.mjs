// Run with node rax/sounds/bake-imab.mjs. The three performances have
// already been aligned by pop/imab/bin/aligntake.py for the pop choir.
import { execFileSync } from 'node:child_process';
import { join, resolve } from 'node:path';
import { IMAB } from '../stone-glyphs.mjs';

const dir = resolve(process.argv[2] || join(import.meta.dirname,'../../pop/imab/samples/takes'));
const rate = 48000;
const takes = ['6896890505016134918','6898918283290971398','6953058670695517446'].map(id=>{
  const pcm = execFileSync('ffmpeg',['-v','error','-i',join(dir,id+'.wav'),'-ar',String(rate),
    '-ac','1','-af','highpass=f=85','-f','f32le','-'],{maxBuffer:4*1024*1024});
  return new Float32Array(pcm.buffer,pcm.byteOffset,pcm.byteLength/4);
});

// Take, attack, release in ms. Consonants vary across takes. Give the
// turns within a stroke a different rendition of the same syllable.
const cuts = [
  [0,54,961], [1,51,997], [0,1040,1790],               // I'm, I'm, a
  [0,1960,2514], [0,2514,2715], [0,2715,3410],         // but-ter-fly
  [0,3860,4746], [1,3790,4746], [2,3894,4836],         // flap × 3
  [0,4848,5745], [0,5770,6245], [0,6245,6534], [0,6534,7380],
  [0,7718,8685], [0,8695,9360],                        // it's just, a
  [0,9578,10543], [1,9590,10500], [0,10543,11347],    // cos, cos, tume
  [0,11562,12066], [0,12066,12398], [1,12098,12468],  // I, put, put
  [0,12398,13363], [0,13658,14034], [0,14034,14505], [0,14505,15340],
];
if (cuts.length!==IMAB.length) throw Error('Missing butterfly gestures');

// Give each landing one second with silence on both sides.
// Match level before soft limiting.
const bank=new Float32Array(rate*cuts.length);
for (const [i,[take,from,to]] of cuts.entries()) {
  const clip=takes[take].subarray(from*48,to*48);
  const size=clip.length;
  const rms=Math.sqrt(clip.reduce((s,x)=>s+x*x,0)/clip.length);
  if (!rms || size!==(to-from)*48 || size>.97*rate) throw Error('Invalid cut on stone '+(i+1));
  for (let j=0;j<size;j++) {
    const envelope=Math.min(1,j/(rate*.004),(size-j-1)/(rate*.033));
    bank[i*rate+480+j]=.81*Math.tanh(clip[j]*.19/(.81*rms))*envelope;
  }
}
execFileSync('ffmpeg',['-v','error','-y','-f','f32le','-ar',String(rate),'-ac','1','-i','-',
  '-c:a','libmp3lame','-b:a','112k',join(import.meta.dirname,'imab-pop.mp3')],{input:bank});
