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
        const audio=sfx.audio=new OfflineAudioContext(3,rate*3,rate);
        const merger=audio.createChannelMerger(3);
        merger.connect(audio.destination);
        sfx.output=audio.createGain();
        sfx.output.connect(merger,0,0);
        await speakers.prepare();
        if (!speakers.strike(n,STONES[n-1],1)) throw Error('Missing syllable '+n);
        const voice=speakers.voices.get(n);
        // Check the dry lead independently of the audible chord.
        voice.src.connect(merger,0,2);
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
        const mix=rendered.getChannelData(0), y=rendered.getChannelData(1), x=rendered.getChannelData(2);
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
        // Measure the actual mix over complete chord periods. The two
        // backing voices must fade back out before the final consonant.
        const backing=mix.map((v,i)=>v-x[i]);
        const chord=Math.round(voice.harmony.buffer.duration*rate);
        const settled=Math.round(1.25*rate);
        let min=Infinity,max=0,energy=0;
        for (let i=settled;i<lift;i++) {
          energy+=mix[i]*mix[i];
          if (i>=settled+chord) energy-=mix[i-chord]*mix[i-chord];
          if (i>=settled+chord-1) {
            min=Math.min(min,energy);
            max=Math.max(max,energy);
          }
        }
        results.push({n,changed,attack:error(0,first,0),tail:error(lift-shift,rate,shift),
          level:Math.sqrt(xx/(lift-rate)),pitch:xy/Math.sqrt(xx*yy),rippleDb:10*Math.log10(high/low),
          peak:mix.reduce((p,v)=>Math.max(p,Math.abs(v)),0),chordDb:10*Math.log10(max/min),
          harmonies:rms(backing.subarray(settled,lift)),early:rms(backing.subarray(0,first)),
          late:rms(backing.subarray(lift+rate/10)),
          ending:rms(mix.subarray(lift,lift+rate/4)),silent:rms(mix.subarray(lift+rate))});
      }
      return results;
    },rate);
    for (const note of notes) {
      const info=JSON.stringify({rate,...note});
      assert.ok(!note.changed && note.attack<.0001 && note.tail<.0001,info);
      assert.ok(note.rippleDb<.2,info);
      assert.ok(note.level>.05 && note.pitch>.99,info);
      assert.ok(note.chordDb<.1 && note.peak<1,info);
      assert.ok(note.harmonies>note.level*.2 && note.harmonies<note.level*.5,info);
      assert.ok(note.early<.0001 && note.late<.0001,info);
      assert.ok(note.ending>.015 && note.silent<.0001,info);
    }
    const worst=Math.max(...notes.map(note=>note.rippleDb)).toFixed(3);
    const chord=Math.max(...notes.map(note=>note.chordDb)).toFixed(3);
    console.log(notes.length,'sung attacks, holds, endings and rests passed at',rate,'Hz. Maximum ripple',worst,'dB lead,',chord,'dB chord.');

    // Hold one vowel through a dip and a drain. Record the same complete
    // chord on the other channel just before the flower's moving filter.
    const dip=await page.evaluate(async rate=>{
      const {ObbySpeakers}=await import('./obby-speakers.mjs');
      const audio=new OfflineAudioContext(2,rate*3,rate);
      const channels=audio.createChannelMerger(2), out=audio.createGain();
      out.connect(channels,0,0);
      channels.connect(audio.destination);
      const s=new ObbySpeakers({audio,ready:true,positionedOutput:()=>out});
      await s.prepare();
      const dry={y:3.14,water:2.55}, wet={y:2.4,water:2.55};
      s.strike(1,dry,1);
      s.voices.get(1).gain.connect(channels,0,1);
      const turns=[[.75,wet],[1.5,dry]].map(([t,place])=>audio.suspend(t).then(()=>{
        s.dampen(place);
        return audio.resume();
      }));
      const [render]=await Promise.all([audio.startRendering(),...turns]);
      const mix=render.getChannelData(0), ref=render.getChannelData(1);
      const rms=x=>Math.sqrt(x.reduce((sum,v)=>sum+v*v,0)/x.length);
      const delta=mix.map((v,i)=>v-ref[i]);
      const held=x=>rms(x.subarray(rate,1.4*rate));
      return {before:rms(delta.subarray(0,.7*rate)),after:rms(delta.subarray(2.5*rate)),
        db:20*Math.log10(held(mix)/held(ref)),peak:mix.reduce((p,v)=>Math.max(p,Math.abs(v)),0)};
    },rate);
    assert.ok(dip.before<.0001 && dip.after<.0001 && Number.isFinite(dip.db) && dip.db<-6 && dip.peak<1,JSON.stringify(dip));
    console.log('Held chord dropped',(-dip.db).toFixed(1),'dB underwater and recovered at',rate,'Hz.');

    const stress=await page.evaluate(async rate=>{
      const {ObbySpeakers}=await import('./obby-speakers.mjs');
      const {STONES}=await import('./obby.mjs');
      const audio=new OfflineAudioContext(2,rate*3,rate);
      const stereo=audio.createChannelMerger(2), out=audio.createGain();
      out.connect(stereo,0,0);
      stereo.connect(audio.destination);
      const s=new ObbySpeakers({audio,ready:true,positionedOutput:()=>out},.5);
      await s.prepare();
      const hit=n=>{
        s.strike(n,STONES[n-1],1);
        const v=s.voices.get(n);
        v.blend.connect(stereo,0,1);
        return v;
      };
      const play=(...steps)=>s.sync({startedAt:0,steps},audio.currentTime*60);
      const first=hit(13);
      let lead,held;
      const events=[
        [.04,()=>play()],                       // up before the swell
        [.92,()=>hit(11)],
        [.97,()=>{lead=hit(11);hit(3);}],       // fast repeat and a chord
        [1.51,()=>play([0,11,58],[1,11,90,.4],[2,3,58])],
        [1.65,()=>{
          play([1,11,90,.4],[2,3,58]);
          held=s.voices.get(11)===lead && s.holding(11);
        }],
        [1.83,()=>play([1,11,90,.4])],          // only "just" remains
        [2.1,()=>{hit(7);s.clear();}],          // a hit in the reset frame
      ];
      const turns=events.map(([t,act])=>audio.suspend(t).then(()=>{act();return audio.resume();}));
      const [render]=await Promise.all([audio.startRendering(),...turns]);
      const peak=(channel,from,to)=>render.getChannelData(channel).subarray(
        Math.round(from*rate),Math.round(to*rate)).reduce((max,x)=>Math.max(max,Math.abs(x)),0);
      return {held,short:!first.src.loop,early:peak(1,0,1.1),full:peak(0,0,3),chord:peak(1,1.5,1.8),
        solo:peak(1,1.97,2.08),reset:peak(0,2.15,3),tail:peak(1,2.2,3),left:s.voices.size};
    },rate);
    assert.ok(stress.held && stress.short && stress.early===0 && stress.full<1 &&
      stress.chord>.01 && stress.solo>.01 && !stress.reset && !stress.tail && !stress.left,JSON.stringify(stress));
    console.log('Tap, re-strike, shared pad, two pads and mid-attack reset passed at',rate,'Hz.');
  }
} finally {
  await browser?.close();
  await app.close();
}
