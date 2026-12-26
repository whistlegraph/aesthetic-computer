// Run node rax/sounds/bake-field-voice.mjs with eSpeak NG and FFmpeg.
import { execFileSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { FIELD_CALLS, FIELD_SECONDS } from '../field-calls.mjs';

const rate=24000, stride=FIELD_SECONDS*rate, calls=Object.entries(FIELD_CALLS);
const bank=new Float32Array(stride*calls.length);
for (const [i,[cue,text]] of calls.entries()) {
  const team=cue.endsWith('Team') || cue.startsWith('wave') || cue.startsWith('left') || ['clear','lost','won'].includes(cue);
  const wav=execFileSync('espeak-ng',['--stdout','-z','-v',team?'en-us+m3':'en-us+f4',
    '-p',team?'38':'58','-s',team?'163':'171','-a','128',text]);
  const raw=execFileSync('ffmpeg',['-loglevel','error','-i','pipe:0','-ar',String(rate),'-af',
    'highpass=f=115,equalizer=f=2300:width_type=o:w=1.2:g=3,lowpass=f=6800','-f','f32le','pipe:1'],{input:wav});
  const samples=new Float32Array(raw.buffer,raw.byteOffset,raw.length/4);
  const voiced=x=>Math.abs(x)>.004;
  const lo=Math.max(0,samples.findIndex(voiced)-240), hi=Math.min(samples.length,samples.findLastIndex(voiced)+460);
  if (hi-lo<rate*.15 || hi-lo>stride*1.3) throw Error(text);
  const length=Math.round(Math.min(stride-.24*rate,(hi-lo)*(team ? 1.11 : 1.03)));
  const voice=new Float32Array(stride);
  let energy=0;
  // Two early reflections, then the far wall. The longer bounce fades
  // before the next slot, even for the longer end-of-game calls.
  for(let j=0;j<length;j++){
    const t=j/length, u=lo+(hi-lo)*(t+.014*Math.sin(Math.PI*t)), k=Math.floor(u);
    voice[j]=(samples[k]+((samples[k+1]||0)-samples[k])*(u-k))*Math.min(1,j/120,(length-j)/240);
    energy+=voice[j]**2;
  }
  const gain=.225/Math.sqrt(energy/length);
  for(let j=0;j<stride;j++) {
    const v=voice[j]+.24*(voice[j-343]||0)+.16*(voice[j-1000]||0)+.11*(voice[j-3590]||0);
    bank[i*stride+j]=.87*Math.tanh(v*gain);
  }
}
execFileSync('ffmpeg',['-loglevel','error','-f','f32le','-ar',String(rate),'-ac','1','-i','pipe:0',
  '-c:a','libmp3lame','-b:a','64k','-map_metadata','-1','-bitexact','-y',
  fileURLToPath(new URL('field-voice.mp3',import.meta.url))],{input:Buffer.from(bank.buffer)});
