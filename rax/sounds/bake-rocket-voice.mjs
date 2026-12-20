// Run node rax/sounds/bake-rocket-voice.mjs with eSpeak NG and FFmpeg.
import {execFileSync} from 'node:child_process';
import {fileURLToPath} from 'node:url';
import {CALL_SECONDS, ROCKET_CALLS} from '../rocket-calls.mjs';

const rate=24000, stride=rate*CALL_SECONDS;
const calls=Object.values(ROCKET_CALLS);
const bank=new Float32Array(stride*calls.length);
for (const [i,line] of calls.entries()) {
  const wav=execFileSync('espeak-ng',['--stdout','-z','-v','en-us+f4','-p','63','-s','166','-a','116',line]);
  const raw=execFileSync('ffmpeg',['-loglevel','error','-i','pipe:0','-ar',String(rate),
    '-af','highpass=f=125,lowpass=f=8000','-f','f32le','pipe:1'],{input:wav});
  const wave=new Float32Array(raw.buffer,raw.byteOffset,raw.length/4);
  const start=Math.max(0,wave.findIndex(v=>Math.abs(v)>.006)-215);
  const end=Math.min(wave.length,wave.findLastIndex(v=>Math.abs(v)>.006)+330);
  if (end-start<rate*.14) throw Error(line);
  // An upward bend, a lower double a few milliseconds late, then a
  // single, softer reflection from the opposite side of the bowl.
  const size=Math.round(Math.min(.99*rate,(end-start)/1.06));
  const read=t=>{
    if (t<0 || t>=1) return 0;
    const u=start+(end-start)*(t-.037*Math.sin(Math.PI*t)+.007*Math.sin(3*Math.PI*t));
    const k=Math.floor(u);
    return wave[k]+((wave[k+1]||0)-wave[k])*(u-k);
  };
  const voice=new Float32Array(stride);
  let energy=0;
  for(let j=0;j<stride;j++) {
    const v=read(j/size)+.28*read(.956*(j-195)/size)+.18*read((j-2820)/size);
    voice[j]=v*Math.min(1,j/96,(stride-j)/1150);
    energy+=v*v;
  }
  const gain=.245/Math.sqrt(energy/size);
  for(let j=0;j<stride;j++) bank[i*stride+j]=.86*Math.tanh(voice[j]*gain);
}
execFileSync('ffmpeg',['-loglevel','error','-f','f32le','-ar',String(rate),'-ac','1','-i','pipe:0',
  '-c:a','libmp3lame','-b:a','64k','-map_metadata','-1','-bitexact','-y',
  fileURLToPath(new URL('rocket-voice.mp3',import.meta.url))],{input:Buffer.from(bank.buffer)});
