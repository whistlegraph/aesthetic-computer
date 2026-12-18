// Record a whole climb through the same snapshots, samples, impact, harmony,
// spatial mix and limiter as the game. No microphone or network voice service.
import { strict as assert } from 'node:assert';
import { execFileSync } from 'node:child_process';
import { once } from 'node:events';
import { mkdir, mkdtemp, readFile, writeFile } from 'node:fs/promises';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STONES, stoneAt } from '../obby.mjs';
import { playObby } from './obby-browser.mjs';

const [dir,...tests]=process.argv.slice(2);
assert.ok(dir,'Give a directory for the test recordings');
const rendered=['score','edge','quick'];
const modes=[...rendered,'jump'];
for (const name of tests) assert.ok(modes.includes(name) || name==='hold','Unknown climb '+name);
const climbs=tests.length ? tests : modes;
const controlled=climbs.filter(name=>rendered.includes(name));
await mkdir(dir,{recursive:true});
if (controlled.length) {
  const app=createRaxServer({guests:true});
  let browser;
  try {
    await app.ready;
    app.server.listen(0,'127.0.0.1');
    await once(app.server,'listening');
    browser=await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL || undefined});
    await recordPads(browser,app.server.address().port);
  } finally {
    await browser?.close();
    await app.close();
  }
}
for (const mode of ['jump','hold']) {
  if (climbs.includes(mode)) await playObby(game=>recordJumps(game,mode));
}

async function recordPads(browser,port) {
  const page=await browser.newPage();
  await page.goto('http://127.0.0.1:'+port+'/health');
  for (const mode of controlled) {
    const {pcm,starts,rate,peak}=await page.evaluate(async mode=>{
      // Keep the random plate noise the same from one listen to the next.
      let seed=12345;
      Math.random=()=>((seed=Math.imul(seed,1664525)+1013904223)>>>0)/4294967296;
      const {Sfx,StereoLimiter}=await import('./sfx.mjs');
      const {PadPlayback}=await import('./obby-playback.mjs');
      const {stoneAt,STONES,padStrength,Obby}=await import('./obby.mjs');
      const {strokeDuration}=await import('./stone-glyphs.mjs');
      const {HZ}=await import('./world.mjs');
      const rate=48000, starts=[], events=[];
      let when=.35;
      for (const {n} of STONES) {
        const duration=strokeDuration(n), down=mode==='quick' ? .12 : duration+.07;
        starts.push(when);
        events.push([when,n,true],[when+down,n,false]);
        when+=down+(mode==='quick' ? .52 : .22);
      }
      const audio=new OfflineAudioContext(2,128*Math.ceil((when+1.3)*rate/128),rate);
      const sfx=new Sfx({clock:()=>audio.currentTime*1000});
      // Offline contexts are suspended at each snapshot, including the
      // instants at which a real-time context would be running.
      Object.defineProperty(sfx,'ready',{value:true});
      sfx.audio=audio;
      sfx.speakerTime=()=>audio.currentTime;
      sfx.output=audio.createGain();
      sfx.paperMix(audio,sfx.output).connect(audio.destination);
      await sfx.obbySpeakers.prepare();
      if (!sfx.obbySpeakers.bank) throw Error('Missing pad voices');
      const playback=new PadPlayback(sfx);
      const run=new Obby(0).snapshot([]);
      const receive=(state,tick)=>playback.receive(state,{tick,seat:0,life:1,now:audio.currentTime*1000});
      const start=20*HZ;
      receive(run,start);
      const waits=events.map(([time])=>audio.suspend(time));
      const rendered=audio.startRendering();
      for (const [i,[time,n,down]] of events.entries()) {
        await waits[i];
        const tick=start+Math.round(time*HZ), stone=STONES[n-1];
        const at=stoneAt(stone,run,tick), [dx,dz]=stone.outline[0];
        const r=mode==='edge' ? .96 : 0;
        const foot={x:at.x+r*dx,z:at.z+r*dz};
        const pressure=padStrength(stone,at,foot);
        const l=audio.listener;
        l.positionX.value=foot.x;
        l.positionY.value=at.y+1.7;
        l.positionZ.value=foot.z;
        const win=down && n===STONES.length ? {winner:0,summitAt:tick} : {};
        receive({...run,...win,steps:[[0,n,down ? tick : null,pressure]],
          hits:down ? [[0,n,pressure,.64]] : []},tick);
        if (sfx.obbySpeakers.holding(n)!==down) throw Error('Wrong foot state on '+n);
        await audio.resume();
      }
      const out=await rendered, limiter=new StereoLimiter(rate);
      const channels=[out.getChannelData(0),out.getChannelData(1)];
      const pair=[new Float32Array(128),new Float32Array(128)];
      const samples=new Int16Array(out.length*2);
      let peak=0;
      for (let i=0;i<out.length;i+=128) {
        limiter.process(channels.map(x=>x.subarray(i,i+128)),pair);
        for (let j=0;j<128;j++) for (let c=0;c<2;c++) {
          const v=pair[c][j];
          if (!Number.isFinite(v)) throw Error('Invalid output');
          peak=Math.max(peak,Math.abs(v));
          samples[2*(i+j)+c]=Math.round(v*32767);
        }
      }
      for (const [i,time] of starts.entries()) {
        const first=Math.ceil(time*rate), last=first+.4*rate;
        if (!samples.subarray(2*first,2*last).some(v=>Math.abs(v)>500))
          throw Error('Silent pad '+(i+1));
      }
      const bytes=new Uint8Array(samples.buffer);
      let pcm='';
      for (let i=0;i<bytes.length;i+=24576) pcm+=btoa(String.fromCharCode(...bytes.subarray(i,i+24576)));
      return {pcm,rate,starts,peak};
    },mode);
    assert.ok(peak>0 && peak<1);
    await save(mode,pcm,rate,starts);
    console.log(mode,starts.length,'landings, peak',peak.toFixed(3));
  }
}

async function save(mode,pcm,rate,starts) {
  const bytes=Buffer.from(pcm,'base64'), header=Buffer.alloc(44);
  header.write('RIFF'); header.writeUInt32LE(bytes.length+36,4);
  header.write('WAVEfmt ',8); header.writeUInt32LE(16,16);
  header.writeUInt16LE(1,20); header.writeUInt16LE(2,22);
  header.writeUInt32LE(rate,24); header.writeUInt32LE(4*rate,28);
  header.writeUInt16LE(4,32); header.writeUInt16LE(16,34);
  header.write('data',36); header.writeUInt32LE(bytes.length,40);
  await writeFile(join(dir,mode+'.wav'),Buffer.concat([header,bytes]));
  await writeFile(join(dir,mode+'.json'),JSON.stringify(starts));
}

// Record what reaches the climber after the limiter, including takeoffs,
// the room and the summit. Aim landings from the server. Space and the
// real movement code must release each pad before the following landing.
async function recordJumps({actor,match,seat,place},mode) {
  // Hold the opening, the two halves of "flapping" and several different
  // consonant endings long past the original one-second sample slot.
  const holds=mode==='hold' ? {1:1.45,5:1.3,6:1.25,7:1.35,10:1.45,11:1.3,14:1.4,17:1.5} : {};
  const first=await actor.evaluate(async()=>{
    await raxSfx.protected;
    if (!raxSfx.limiter) throw Error('Missing limiter');
    // A separate tap on the master saves uncompressed stereo. Keep the
    // recorder off the playback path, with no input device or codec.
    const audio=raxSfx.audio;
    const code=`registerProcessor('climb',class extends AudioWorkletProcessor {
      constructor() {
        super();
        this.blocks=[];
        this.peak=0;
        this.port.onmessage=()=>this.port.postMessage({blocks:this.blocks,peak:this.peak});
      }
      process([[left,right]]) {
        if (!left) return true;
        const data=new Int16Array(2*left.length);
        for (let i=0;i<left.length;i++) {
          this.peak=Math.max(this.peak,Math.abs(left[i]),Math.abs((right||left)[i]));
          data[2*i]=Math.round(left[i]*32767);
          data[2*i+1]=Math.round((right||left)[i]*32767);
        }
        this.blocks.push(data);
        return true;
      }
    });`;
    const url=URL.createObjectURL(new Blob([code],{type:'text/javascript'}));
    await audio.audioWorklet.addModule(url);
    URL.revokeObjectURL(url);
    const tap=new AudioWorkletNode(audio,'climb',{numberOfOutputs:0});
    raxSfx.masterVolume.connect(tap);
    const level=raxSfx.takeoffLevel.bind(raxSfx);
    window.takeoffs=[];
    raxSfx.takeoffLevel=pad=>{
      const gain=level(pad);
      takeoffs.push([pad,gain]);
      return gain;
    };
    window.stopClimb=()=>new Promise(resolve=>{
      tap.port.onmessage=({data})=>{
        raxSfx.masterVolume.disconnect(tap);
        const reader=new FileReader();
        reader.onload=()=>resolve({pcm:reader.result.split(',')[1],rate:audio.sampleRate,peak:data.peak});
        reader.readAsDataURL(new Blob(data.blocks));
      };
      tap.port.postMessage('stop');
    });
    window.startClimb=raxSfx.audio.currentTime;
    return syllables.length;
  });
  const waitUntil=time=>actor.waitForFunction(t=>raxSfx.audio.currentTime-startClimb>=t,time,{polling:10});
  const starts=[];
  await waitUntil(.38);
  for (const stone of STONES) {
    const {n}=stone;
    if (n>1) assert.ok(match.obby.steps.get(match.seats[seat])?.air,'Expected flight to pad '+n);
    place(stoneAt(stone,match.obby,match.tick));
    const hit=await actor.waitForFunction(({seat,n})=>{
      const run=raxDebug().obby, keys=raxSfx.obbySpeakers;
      if (!run?.steps.some(([i,k,t])=>i===seat && k===n && t!=null) || !keys.holding(n)) return false;
      const v=keys.voices.get(n);
      return {at:v.start-startClimb,offset:v.offset,marks:run.scores?.find(([i])=>i===seat)?.[1],winner:run.winner};
    },{seat,n},{polling:25,timeout:5000});
    const {at,offset,marks,winner}=await hit.jsonValue();
    assert.equal(offset,0,'Missed start of pad '+n);
    assert.equal(marks,2**n-1,'Incomplete drawing on pad '+n);
    starts.push(at);
    if (n<STONES.length) {
      // Aim the next landing just past the apex of the jump, before a
      // slow browser could let the player fall back onto the same pad.
      await waitUntil(at+(holds[n] ?? .32));
      if (holds[n]) {
        const held=await actor.evaluate(n=>{
          const v=raxSfx.obbySpeakers.voices.get(n);
          const note=raxSfx.obbySpeakers.notes[n-1];
          return !!v && !v.released && v.src.loop && v.blend.gain.value>.98 &&
            Math.abs(v.src.playbackRate.value-note.speed)<.001;
        },n);
        assert.ok(held,'Lost the held vowel on pad '+n);
      }
      await actor.keyboard.press('Space');
      await actor.waitForFunction(n=>!raxSfx.obbySpeakers.holding(n),n,{polling:15,timeout:2600});
    } else assert.equal(winner,seat);
    await waitUntil(at+(holds[n] ?? .32)+.44);
  }
  await waitUntil(starts.at(-1)+1.26);
  const {pcm,rate,peak}=await actor.evaluate(()=>stopClimb());
  assert.ok(peak>0 && peak<1,'Silent or clipped game mix');
  const heard=await actor.evaluate(i=>syllables.slice(i).map(([n])=>n),first);
  assert.deepEqual(heard,STONES.map(stone=>stone.n));
  // The input click and, when rendered, the hop both follow the pad
  // we're leaving. Track each pad once regardless of render cadence.
  const cues=await actor.evaluate(()=>takeoffs);
  const quiet=cues.filter(([,gain])=>gain>0 && gain<=.4).map(([pad])=>pad);
  assert.deepEqual([...new Set(quiet)],STONES.slice(0,-1).map(stone=>stone.n),
    'A jump masked a singing key');
  assert.ok(Buffer.byteLength(pcm,'base64')>4*rate*starts.at(-1));
  await save(mode,pcm,rate,starts);
  console.log(mode,starts.length,'landings, peak',peak.toFixed(3),'and completed butterfly');
}

// First transcribe the mixed recordings without a lyric prompt. Only
// compare words afterwards. A fresh directory rules out stale results.
if (process.env.OBBY_WHISPER) {
  const out=await mkdtemp(join(dir,'whisper-'));
  execFileSync(process.env.OBBY_WHISPER,[
    ...climbs.map(name=>join(dir,name+'.wav')),
    '--model','small.en','--device','cpu','--threads','3','--language','en','--fp16','False',
    '--temperature','0','--temperature_increment_on_fallback','None','--beam_size','None',
    '--condition_on_previous_text','False','--output_format','txt','--output_dir',out,
  ]);
  const words=text=>text.toLowerCase().replace(/['’]/g,'').match(/[a-z]+/g) ?? [];
  const lyric=words("I'm a butterfly flapping for you guys Just a costume I put on in my room");
  const misses=[];
  for (const name of climbs) {
    const heard=(await readFile(join(out,name+'.txt'),'utf8')).trim();
    console.log(name,heard);
    if (words(heard).join(' ')!==lyric.join(' ')) misses.push(name);
  }
  assert.deepEqual(misses,[],'Whisper missed words on '+misses.join(', '));
}
