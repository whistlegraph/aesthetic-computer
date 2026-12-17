// node rax/sounds/bake-imab.mjs <released mp3> [source checkout]
// Needs FFmpeg, Rubber Band 3 and the original recording. See CREDITS.md.
import { execFileSync } from 'node:child_process';
import { createHash } from 'node:crypto';
import { mkdtempSync, readFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { IMAB, butterflyFrame } from '../stone-glyphs.mjs';

const root = resolve(process.argv[3] || join(import.meta.dirname, '../..'));
const project = join(root, 'pop/imab');
const melody = JSON.parse(readFileSync(join(project, 'melody.json'))).sylls;
const score = JSON.parse(readFileSync(new URL('../../aesel/media/whistlegraph/examples/imab.whistlegraph', import.meta.url)));
const voice = score.voices.find(v => v.id === 'pop');
const master = process.argv[2];
const take = join(root, 'toolchain/whistlegraph/downloads/whistlegraph-7311159624588070175.wav');
function verify(file, hash) {
  if (!file || createHash('sha256').update(readFileSync(file)).digest('hex') !== hash)
    throw Error('Expected the score recording ' + (file || voice.audio));
}
verify(master, '018d642413433b879597e7783eae5392f818b2d4580b23111098a539e25cf3aa');
verify(take, '6433952a9f85afdff1a3326a9df5923e387b4affd74bc0f953fb64f182560fe5');

// The original lead and its instrument, in milliseconds. Start from the
// drawn boundaries and lyric-overrides, then trim the air before each
// consonant. The last column retunes three notes to the Notepat punch-in.
const cuts = [
  [83,1050], [1340,2298], [2490,3040], [3050,3355], [3365,4350],
  [4670,5640], [5940,6700,3], [7115,7700], [7775,8115], [8125,9190],
  [9570,10410], [10425,11350], [11825,12725,-1], [12725,13680,-2],
  [14120,14690], [14710,15292], [15292,16110], [16410,16900], [16940,17420], [17460,18660],
];
const rate = 44100;
const sample = t => Math.round(t * rate);
function decode(file, filter='anull') {
  const pcm = execFileSync('ffmpeg', ['-v','error','-i',file,'-af',filter,
    '-ar',String(rate),'-ac','1','-f','f32le','-'], {maxBuffer:32*1024*1024});
  return new Float32Array(pcm.buffer,pcm.byteOffset,pcm.byteLength/4);
}

// The Pop kit's xylophone gives even the quietest syllable a pitched attack.
const keys = new Map();
function mallet(note) {
  const key = note === 'F4' ? 'E5' : note[0] + '5';
  if (!keys.has(key)) keys.set(key,decode(join(project,'samples/kit/xylo-'+key+'.wav')));
  const data = keys.get(key);
  const speed = note === 'C5' ? 1 : note === 'F4' ? .5*2**(1/12) : .5;
  return Float32Array.from({length:sample(.89)}, (_,i) => {
    const t = i*speed, a = Math.floor(t);
    return a+1 < data.length ? (data[a]+(t-a)*(data[a+1]-data[a]))*Math.exp(-6*i/rate) : 0;
  });
}

const rms = a => Math.sqrt(a.reduce((s,v) => s+v*v,0)/a.length);
function layer(mix, pcm, level, delay=0, window=pcm.length) {
  const gain = level / rms(pcm.subarray(0,window));
  if (!Number.isFinite(gain) || delay+pcm.length > sample(.97)) throw Error('Invalid Obby cut');
  for (let j=0;j<pcm.length;j++) {
    const fade = Math.min(1, j/sample(.004), (pcm.length-1-j)/sample(.029));
    mix[delay+j] += pcm[j]*fade*gain;
  }
}

// The released chorus leads the drawing by one beat at 124 BPM plus 35 ms.
// Keep the record at speed. Fit the original lead into the same note.
const base = voice.start - 60/124 - .035;
const record = decode(master,'highpass=f=80');
const bank = new Float32Array(rate*IMAB.length);
const temp = mkdtempSync(join(tmpdir(),'rax-pop-'));
const raw = join(temp,'cut.wav'), sung = join(temp,'sung.wav');
let index = 0, pickup = null;
try {
  for (const {mark,from,to,text} of voice.syllables) {
    if (mark == null) { pickup = from; continue; }
    const i = index++, {label,note} = melody[i];
    if (mark !== i || text.toLowerCase().replaceAll('’',"'") !== label ||
        !butterflyFrame(i+1,0).syllable.toLowerCase().endsWith(label))
      throw Error('Pop and Whistlegraph scores disagree at ' + label);
    const [a,b,pitch=0] = cuts[i];
    const start = pickup ?? from;
    pickup = null;
    const mix = new Float32Array(rate);
    const chorus = record.subarray(sample(base+start),sample(base+to));
    execFileSync('ffmpeg',['-v','error','-y','-ss',String(a/1000),'-t',String((b-a)/1000),
      '-i',take,'-af','highpass=f=80','-c:a','pcm_f32le',raw]);
    execFileSync('rubberband',['-q','-3','-D',String(Math.max(.32,to-from)),'-p',String(pitch),raw,sung]);
    const dry = to-from < .45 ? .72 : .60;
    layer(mix,chorus,1-dry);
    layer(mix,decode(sung),dry,sample(from-start));
    layer(mix,mallet(note),.29,0,sample(.2));
    const gain = .20/rms(mix.subarray(0,chorus.length));
    // One second per stone, with silent guards for decoder padding.
    for (let j=0;j<sample(.97);j++) bank[i*rate+sample(.01)+j] = .81*Math.tanh(gain*mix[j]/.81);
  }
  if (index !== IMAB.length || index !== melody.length || index !== cuts.length || pickup != null)
    throw Error('Incomplete Pop score');
  execFileSync('ffmpeg',['-v','error','-y','-f','f32le','-ar',String(rate),'-ac','1','-i','-',
    '-ar','48000','-c:a','libmp3lame','-b:a','112k',join(import.meta.dirname,'imab-pop.mp3')],{input:bank});
} finally {
  rmSync(temp,{recursive:true,force:true});
}
