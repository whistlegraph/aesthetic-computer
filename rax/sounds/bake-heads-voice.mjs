// Run node rax/sounds/bake-heads-voice.mjs with eSpeak NG and FFmpeg.
import {execFileSync} from 'node:child_process';
import {fileURLToPath} from 'node:url';
import { HEAD_CALLS } from '../heads-round.mjs';

const rate=24000, bank=new Float32Array(rate*HEAD_CALLS.length);
for (const [i,text] of HEAD_CALLS.entries()) {
  const wav=execFileSync('espeak-ng',['--stdout','-z','-v','en-us+f4','-p','70','-s','175','-a','115',text]);
  const raw=execFileSync('ffmpeg',['-loglevel','error','-i','pipe:0','-ar',String(rate),'-af',
    'highpass=f=170,lowpass=f=7600','-f','f32le','pipe:1'],{input:wav});
  const samples=new Float32Array(raw.buffer,raw.byteOffset,raw.length/4);
  const voiced=x=>Math.abs(x)>.005;
  const start=Math.max(0,samples.findIndex(voiced)-180), end=Math.min(samples.length,samples.findLastIndex(voiced)+420);
  if (end-start<rate*.15) throw Error(text);
  const length=Math.round(Math.min(.88*rate,(end-start)/1.09));
  let energy=0;
  // A little upward scoop and a soft, detuned double. Keep the word
  // boundaries clean so every call can start independently.
  const take=new Float32Array(length);
  for(let j=0;j<length;j++) {
    const t=j/length;
    const u=start+(end-start)*(t-.036*Math.sin(Math.PI*t)+.004*Math.sin(4*Math.PI*t));
    const read=k=>(samples[Math.floor(k)]||0)*(1-k%1)+(samples[Math.floor(k)+1]||0)*(k%1);
    take[j]=(read(u)+.18*read(u+42*Math.sin(8*t)))*Math.min(1,j/96,(length-j)/240);
    energy+=take[j]**2;
  }
  const gain=.23/Math.sqrt(energy/length);
  for(let j=0;j<length;j++) bank[i*rate+380+j]=.87*Math.tanh(take[j]*gain);
}
execFileSync('ffmpeg',['-loglevel','error','-f','f32le','-ar',String(rate),'-ac','1','-i','pipe:0',
  '-c:a','libmp3lame','-b:a','64k','-map_metadata','-1','-bitexact','-y',
  fileURLToPath(new URL('heads-voice.mp3',import.meta.url))],{input:Buffer.from(bank.buffer)});
