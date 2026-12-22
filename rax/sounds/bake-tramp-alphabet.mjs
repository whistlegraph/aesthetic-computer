// node rax/sounds/bake-tramp-alphabet.mjs [--make]
// --make asks ElevenLabs once per missing take. Keep the takes in voice/out/
// and send only the finished bank to browsers. See sounds/CREDITS.md.
import { execFileSync } from 'node:child_process';
import { createHash } from 'node:crypto';
import { existsSync, mkdirSync, readFileSync, writeFileSync } from 'node:fs';
import { join, resolve } from 'node:path';
import { parseEnv } from 'node:util';
import { MODEL } from '../../system/backend/scream.mjs';
import { ALPHABET, alphabetLines, LETTER_SLOT } from '../tramp-alphabet.mjs';

const root = resolve(import.meta.dirname,'../..'), out = join(root,'rax/voice/out/alphabet');
const vault = process.env.AC_VAULT || join(root,'aesthetic-computer-vault');
const env = join(vault,'lith/.env');
const voice = process.env.PRUTTI_ELEVENLABS_VOICE_ID ||
  (existsSync(env) && parseEnv(readFileSync(env,'utf8')).PRUTTI_ELEVENLABS_VOICE_ID);
const takes = [];
for (let i=0;i<ALPHABET.length;i+=4) {
  const words = ALPHABET.slice(i,i+4).flatMap(({letter,examples})=>
    [letter,...examples.map(e=>e.word[0].toUpperCase()+e.word.slice(1))]);
  // Spell out the last two names so Y and Z are always /waɪ/ and /zi/.
  const text = words.map(w=>({Y:'Why',Z:'Zee'})[w] || w).join('! ')+'!';
  const body = {text, model_id:MODEL,
    voice_settings:{stability:.45,similarity_boost:.9,style:.42,use_speaker_boost:true,speed:1.06},seed:3401+i};
  const hash = createHash('sha256').update(JSON.stringify([voice,body])).digest('hex').slice(0,16);
  const path = join(out,hash);
  takes.push({body,words,raw:path+'.mp3'});
}
const missing = takes.filter(t=>!existsSync(t.raw));
const cost = missing.reduce((n,t)=>n+t.body.text.length,0);
console.log(missing.length+' missing takes, '+cost+' characters');
if (!process.argv.includes('--make')) process.exit();
mkdirSync(out,{recursive:true});
if (missing.length) {
  if (!voice || cost>400) throw Error('Check the Pruttivox voice and alphabet length');
  const {elevenLabsKey} = await import('../../pop/bin/elevenlabs-key.mjs');
  const headers = {'xi-api-key':elevenLabsKey('ac'),'content-type':'application/json'};
  for (const {body,raw} of missing) {
    const url = 'https://api.elevenlabs.io/v1/text-to-speech/'+voice+'/with-timestamps?output_format=mp3_44100_128';
    const res = await fetch(url,{method:'POST',headers,body:JSON.stringify(body)});
    if (!res.ok) throw Error('ElevenLabs '+res.status);
    const data = await res.json();
    writeFileSync(raw,Buffer.from(data.audio_base64,'base64'));
  }
}

// The provider's character times can drift a whole syllable. These takes
// have distinct rests between calls. Keep short gaps *inside* words, e.g.
// the gap before the final p of ape, and cut in the middle of each rest.
const rate = 24000, format = ['-ar',String(rate),'-ac','1','-f','f32le'];
function decode(file) {
  const bytes = execFileSync('ffmpeg',['-v','error','-i',file,...format,'pipe:1'],{maxBuffer:4<<20});
  return new Float32Array(bytes.buffer,bytes.byteOffset,bytes.byteLength/4);
}
function boundaries({words,raw}) {
  const pcm = decode(raw), cuts = [0], frame = rate/200;
  let rest = 0;
  for (let j=0;j<pcm.length;j+=frame) {
    if (pcm.subarray(j,j+frame).every(x=>Math.abs(x)<.012)) rest+=frame;
    else {
      if (rest>=.14*rate && j>rest) cuts.push((j-rest/2)/rate);
      rest=0;
    }
  }
  if (cuts.length!==words.length) throw Error('Check pauses in '+words);
  return [...cuts,pcm.length/rate];
}

// Call and response on the main mat's A major scale. Let a little more
// of the announcer's inflection through on the two answers.
const tune = [0,1,2,4,5,4,2, 1,2,4,2,1,0,1,2,0, 4,5,4,2,1,0, 5,4,2,0];
const scale = ['A3','B3','C#4','D4','E4','F#4'];
// Short pickup on the first two, before the trampoline builds height.
const pickup = [.75,.64,.68,.88,.74,.78];
const jobs = [], lines = [...alphabetLines.values()];
for (const take of takes) {
  const cuts = boundaries(take);
  take.words.forEach((say,i)=>{
    const {slot,kind,text} = lines[jobs.length], letter = kind==='count';
    if (say.toLowerCase()!==text.toLowerCase()) throw Error('Unexpected word '+say);
    const stem = join(out,String(slot)), alignment = stem+'.json';
    writeFileSync(alignment,JSON.stringify({characters:[...say],
      character_start_times_seconds:Array(say.length).fill(cuts[i]),
      character_end_times_seconds:Array(say.length).fill(cuts[i+1])}));
    const degree = tune[Math.floor(slot/3)];
    const note = scale[letter ? degree : slot%3===1 ? Math.min(5,degree+2) : Math.max(0,degree-1)];
    jobs.push({id:slot,raw:take.raw,alignment,say,notes:[note],register:'written',
      bpm:120,beats:pickup[slot] ?? (letter ? 1 : say.length>=5 ? 1.06 : .86),inflect:letter ? .12 : .42,
      halo:letter?-13:-21,lufs:-17,wav:stem+'.wav',mp3:stem+'.mp3'});
  });
}
const batch = join(out,'batch.json');
writeFileSync(batch,JSON.stringify(jobs));
const measures = JSON.parse(execFileSync(process.env.PYTHON || join(root,'pop/.venv/bin/python'),
  [join(root,'rax/voice/avox.py'),batch],{stdio:['ignore','pipe','inherit']}));
writeFileSync(join(out,'measures.json'),JSON.stringify(measures));
const stride = rate*LETTER_SLOT, bank = new Float32Array(stride*jobs.length);
for (const {id,error,measure} of measures) {
  const job = jobs[id];
  if (error) throw Error(job.say+' '+error);
  const audio = decode(job.wav);
  if (audio.length<rate*.15 || audio.length>stride-rate*.035 || !measure.voiced)
    throw Error('Check '+job.say+' at '+audio.length/rate+' seconds');
  bank.set(audio,id*stride);
}
execFileSync('ffmpeg',['-v','error',...format,'-i','pipe:0','-c:a','libmp3lame','-q:a','4',
  '-map_metadata','-1','-bitexact','-y',join(import.meta.dirname,'tramp-alphabet.mp3')],{input:Buffer.from(bank.buffer)});
