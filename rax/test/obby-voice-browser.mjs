// Exercise the actual MP3, resampler and Web Audio loop/release behavior,
// without needing an audio device or landing on twenty stones in real time.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const app=createRaxServer({guests:true});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  browser=await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL || undefined});
  const page=await browser.newPage();
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/health');
  for (const rate of [44100,48000]) {
    const notes=await page.evaluate(async rate=>{
      const {ObbySpeakers}=await import('./obby-speakers.mjs');
      const {padHz,STONES}=await import('./obby.mjs');
      const sfx={ready:true,positionedOutput:()=>sfx.output};
      const speakers=new ObbySpeakers(sfx), results=[];
      for (let n=1;n<=STONES.length;n++) {
        const audio=sfx.audio=new OfflineAudioContext(2,rate*3,rate);
        const merger=audio.createChannelMerger(2);
        merger.connect(audio.destination);
        sfx.output=audio.createGain();
        sfx.output.connect(merger,0,0);
        await speakers.prepare();
        if (!speakers.strike(n,STONES[n-1],1)) throw Error('Missing syllable '+n);
        const voice=speakers.voices.get(n);
        // The right channel plays an ordinary tap as a sample-accurate
        // reference, including Web Audio's fractional start time.
        const tap=audio.createBufferSource();
        tap.buffer=voice.src.buffer;
        tap.connect(merger,0,1);
        tap.start(voice.start);
        const pause=audio.suspend(1.9);
        const rendering=audio.startRendering();
        await pause;
        speakers.sync({steps:[]});
        const lift=Math.round(audio.currentTime*rate);
        await audio.resume();
        const rendered=await rendering;
        const x=rendered.getChannelData(0), y=rendered.getChannelData(1);
        const cycle=rate/padHz(n), lag=Math.round(cycle);
        // A loop can have the right pitch and no click at its seam, yet
        // pulse loudly. Track short-term power over three sung cycles.
        const span=Math.round(3*cycle);
        let xx=0,yy=0,xy=0,power=0,low=Infinity,high=0;
        for (let i=rate;i<lift;i++) {
          xx+=x[i]*x[i];
          yy+=x[i-lag]*x[i-lag];
          xy+=x[i]*x[i-lag];
          power+=x[i]*x[i];
          if (i>=rate+span) power-=x[i-span]*x[i-span];
          if (i>=rate+span-1) {
            low=Math.min(low,power);
            high=Math.max(high,power);
          }
        }
        const rms=arr=>Math.sqrt(arr.reduce((sum,v)=>sum+v*v,0)/arr.length);
        const first=Math.floor((voice.start+voice.src.loopEnd)*rate);
        const period=Math.round((voice.src.loopEnd-voice.src.loopStart)*rate);
        const shift=Math.ceil((lift-first)/period)*period;
        const error=(from,to,offset)=>rms(y.slice(from,to).map((v,i)=>v-x[from+offset+i]));
        // Check the whole release starting on the sample where the foot
        // leaves. Only the middle of the vowel may change in a short tap.
        const original=speakers.bank.getChannelData(0).subarray((n-1)*rate,n*rate);
        const key=voice.src.buffer.getChannelData(0);
        const from=voice.src.loopStart-.015, to=voice.src.loopEnd+.015;
        const changed=original.some((v,i)=>(i/rate<from || i/rate>to) && v!==key[i]);
        results.push({n,changed,attack:error(0,first,0),tail:error(lift-shift,rate,shift),
          level:Math.sqrt(xx/(lift-rate)),pitch:xy/Math.sqrt(xx*yy),rippleDb:10*Math.log10(high/low),
          ending:rms(x.subarray(lift,lift+rate/4)),silent:rms(x.subarray(lift+rate))});
      }
      return results;
    },rate);
    for (const note of notes) {
      const info=JSON.stringify({rate,...note});
      assert.ok(!note.changed && note.attack<.0001 && note.tail<.0001,info);
      assert.ok(note.rippleDb<.2,info);
      assert.ok(note.level>.05 && note.pitch>.99,info);
      assert.ok(note.ending>.015 && note.silent<.0001,info);
    }
    const worst=Math.max(...notes.map(note=>note.rippleDb)).toFixed(3);
    console.log(notes.length,'sung attacks, holds, endings and rests passed at',rate,'Hz. Maximum ripple',worst,'dB.');
  }
} finally {
  await browser?.close();
  await app.close();
}
