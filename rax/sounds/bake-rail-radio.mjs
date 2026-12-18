// node rax/sounds/bake-rail-radio.mjs [slug]  (eSpeak NG and FFmpeg on PATH)
// Keep the first 16 seconds in two-second slots, then five half-second foley
// cuts. The cartridges and their local players need no network audio access.
import {execFileSync} from 'node:child_process';
import {mkdirSync} from 'node:fs';
import {fileURLToPath} from 'node:url';
import {scripts,sounds,slotSeconds,effectSeconds} from '../pieces/rail-radio.mjs';

const voices={
  cop:          ['en-us+m3',49,167, 0, .040,.15],
  'floss-boss': ['en-us+f4',69,179, 3, .022,.09],
  'egg-moon':   ['en+f3',55,167, 2, .145,.29],
  'sock-hop':   ['en-us+m2',72,174, 3, .106,.23],
  croak:        ['en-us+m7',36,185,-3, .079,.20],
  'ghost-post': ['en+f2',39,174,-2, .165,.33],
  'cow-tow':    ['en-us+m4',40,169,-1, .053,.16],
};
const rate=22050, tau=Math.PI*2;
const {abs,sin,min,max,exp,round}=Math;
function voice(slug,text,slot) {
  const [variant,pitch,speed,bend,delay,mix]=voices[slug];
  const wav=execFileSync('espeak-ng',['--stdout','-z','-v',variant,'-p',pitch,'-s',speed,text].map(String));
  if (wav.readUInt32LE(24)!==rate) throw Error('Unexpected sample rate');
  const pcm=new Int16Array(wav.buffer,wav.byteOffset+44,(wav.length-44)/2);
  const stride=max(2**(bend/12),pcm.length/(slot.length-rate*.23));
  const echo=round(delay*rate);
  let bass=0, treble=0;
  for(let i=0;i<slot.length;i++) {
    const t=i/rate, k=(i-880)*stride, j=Math.floor(k);
    const raw=k>=0 && j+1<pcm.length ? (pcm[j]+(pcm[j+1]-pcm[j])*(k-j))/32768 : 0;
    bass+=(raw-bass)*(slug==='cop' ? .073 : .026);
    treble+=(raw-bass-treble)*(slug==='cop' ? .52 : .81);
    let y=Math.tanh(treble*3.4);
    if(slug==='egg-moon') y*=.85+.15*sin(47*tau*t);
    if(slug==='croak') y*=.76+.24*sin(28*tau*t);
    if(slug==='ghost-post') y+=.42*(slot[i-round(rate*(.022+.003*sin(4*tau*t)))]||0);
    slot[i]=y+(slot[i-echo]||0)*mix;
  }
}
function foley(slug,name,slot) {
  let seed=127;
  function note(start,dur,f0,f1,volume,kind='sine',flutter=0) {
    let phase=0, low=0;
    const first=round(rate*start), n=round(rate*dur);
    for(let i=0;i<n && first+i<slot.length;i++) {
      const u=i/n, t=i/rate;
      const freq=f0*(f1/f0)**u;
      phase+=tau*freq/rate;
      let sample=sin(phase);
      if (kind==='noise') {
        seed=(Math.imul(seed,1664525)+1013904223)>>>0;
        low+=((seed/2147483648-1)-low)*min(1,freq*tau/rate);
        sample=low*2;
      }
      if(kind==='reed') sample+=.42*sin(phase*2)+.24*sin(phase*3)+.13*sin(phase*5);
      if(kind==='metal') sample+=.56*sin(phase*2.41)+.26*sin(phase*3.76);
      const trem=flutter ? .6+.4*sin(tau*t*flutter) : 1;
      slot[first+i]+=sample*volume*min(1,t*510)*exp(-u*2.5)*(1-u*u)*trem;
    }
  }
  const hit=name==='hit', miss=name==='miss', danger=name==='danger', contact=name==='contact';
  if(miss || danger) {
    const root={cop:245,'floss-boss':900,'egg-moon':660,'sock-hop':390,croak:155,'ghost-post':96,'cow-tow':372}[slug];
    note(0,.32,root,root*.42,.48,'reed',danger?18:0);
    note(.015,.25,root*2,root*.27,.3,'noise');
    if(danger) note(.095,.39,root*1.4,root*.22,.7,'metal');
    return;
  }
  switch(slug) {
    case 'cop': // Pulse emitter and exploding drone.
      note(0,.117,1380,124,.52,'reed');
      if(hit) { note(.025,.45,1460,85,1,'noise'); note(.03,.27,148,38,1); }
      if(contact) note(.01,.22,540,1290,.5,'metal');
      break;
    case 'floss-boss': // Motor under load, then a suction pop.
      note(0,.18,contact?730:580,contact?1710:1120,.44,'reed',67);
      note(0,.12,3320,1150,.18,'noise');
      if(hit) { note(.025,.14,208,948,.9); note(.099,.26,366,1510,.65); }
      break;
    case 'egg-moon': // A brittle shell, then the soft elastic centre.
      if(hit) { note(0,.19,510,104,.64,'reed'); note(.071,.29,244,1187,.43); }
      else {
        for(let i=0;i<(contact?6:2);i++) {
          note(.012*i,.046,4100,1330,1/(1+i*.3),'noise');
          note(.013*i,.155,1880-i*105,1840-i*105,.29,'metal');
        }
      }
      break;
    case 'sock-hop': // A spray of powder and a two-note lift bell.
      note(0,.21,4100,102,.66,'noise');
      note(.01,.103,159,71,.52);
      if(contact||hit) note(.041,.28,660,659,.5,'metal');
      if(hit) note(.129,.35,988,986,.47,'metal');
      break;
    case 'croak': // Tongue flick and pulsed throaty croak.
      note(0,.099,302,1480,.48);
      if(hit||contact) {
        note(.02,.33,hit?185:335,84,.85,'reed',31);
        note(.025,.27,712,405,.28,'reed',31);
      }
      if(hit) note(.222,.24,145,90,.52,'reed',26);
      break;
    case 'ghost-post': // Paper slap, armoured mail slot and a tolling bell.
      note(0,.108,870,4170,.4,'noise'); note(.038,.13,1960,170,.6,'noise');
      if(contact) note(.018,.32,1030,980,.52,'metal');
      if(hit) { note(.024,.46,221,212,.68,'metal'); note(.09,.4,156,110,.32,'reed',8); }
      break;
    case 'cow-tow': // Beam winding down and a swinging brass cowbell.
      note(0,.164,hit?1920:770,124,.45,'reed',38);
      if(hit||contact) for(const i of [0,.133]) {
        note(i+.025,.32,578,565,.47,'metal'); note(i+.02,.23,838,829,.26,'metal');
      }
      break;
  }
}
const dir=new URL('./rail/',import.meta.url);
mkdirSync(dir,{recursive:true});
for(const [slug,lines] of Object.entries(scripts)) {
  if (process.argv[2] && process.argv[2]!==slug) continue;
  const pcm=new Float32Array(round(rate*(slotSeconds*lines.length+effectSeconds*sounds.length)));
  let start=0;
  for(const [i,text] of [...lines,...sounds].entries()) {
    const spoken=i<lines.length;
    const slot=pcm.subarray(start,start+round(rate*(spoken?slotSeconds:effectSeconds)));
    start+=slot.length;
    if(spoken) voice(slug,text,slot);
    else foley(slug,text,slot);
    let peak=0;
    for(const v of slot) peak=max(peak,abs(v));
    if(!peak) throw Error('Empty cue '+text);
    for(let n=0;n<slot.length;n++) slot[n]*=.86/peak*min(1,(slot.length-n)/700);
  }
  execFileSync('ffmpeg',['-loglevel','error','-y','-f','f32le','-ar',String(rate),'-ac','1','-i','pipe:0',
    '-map_metadata','-1','-c:a','libmp3lame','-b:a','56k',fileURLToPath(new URL(slug+'.mp3',dir))],
    {input:Buffer.from(pcm.buffer)});
  console.log(slug,pcm.length/rate,'s');
}
