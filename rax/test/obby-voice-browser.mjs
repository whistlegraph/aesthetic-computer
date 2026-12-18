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
        // The right channel is the uninterrupted record, including
        // Web Audio's fractional start time.
        const tap=audio.createBufferSource();
        tap.buffer=voice.src.buffer;
        tap.connect(merger,0,1);
        tap.start(voice.start);
        const pause=audio.suspend(1.9);
        const rendering=audio.startRendering();
        await pause;
        speakers.sync({startedAt:0,steps:[]},120);
        speakers.voices.get(n).src.connect(merger,0,2);
        const lift=Math.round(audio.currentTime*rate);
        await audio.resume();
        const rendered=await rendering;
        const mix=rendered.getChannelData(0), y=rendered.getChannelData(1), x=rendered.getChannelData(2);
        const cycle=rate/padHz(n), lag=Math.floor(cycle), fraction=cycle-lag;
        // A loop can have the right pitch and no click at its seam, yet
        // pulse loudly. Track short-term power over three sung cycles.
        const span=Math.round(3*cycle);
        let xx=0,yy=0,xy=0,power=0,low=Infinity,high=0;
        for (let i=rate;i<lift;i++) {
          xx+=x[i]*x[i];
          // Interpolate the fractional pitch period at this device rate.
          const past=x[i-lag]*(1-fraction)+x[i-lag-1]*fraction;
          yy+=past*past;
          xy+=x[i]*past;
          power+=x[i]*x[i];
          if (i>=rate+span) power-=x[i-span]*x[i-span];
          if (i>=rate+span-1) {
            low=Math.min(low,power);
            high=Math.max(high,power);
          }
        }
        const rms=arr=>Math.sqrt(arr.reduce((sum,v)=>sum+v*v,0)/arr.length);
        const first=Math.floor((voice.start+voice.src.loopEnd)*rate);
        const attack=rms(y.slice(0,first).map((v,i)=>v-x[i]));
        // Only the crossfade into the sustain may change the recording.
        // After the turn, compare every sample against the forward take.
        const original=speakers.bank.getChannelData(0).subarray((n-1)*rate,n*rate);
        const key=voice.src.buffer.getChannelData(0);
        const from=voice.src.loopStart-.096, to=voice.src.loopEnd+.001;
        const changed=original.some((v,i)=>(i/rate<from || i/rate>to) && v!==key[i]);
        const turn=Math.round(voice.src.loopStart*rate), skip=Math.ceil(.04*rate);
        const tail=rms(x.slice(lift+skip,lift+turn).map((v,i)=>v-key[turn-skip-1-i]));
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
        const vowel=Math.floor((voice.start+speakers.notes[n-1].vowel)*rate);
        results.push({n,changed,attack,tail,
          level:Math.sqrt(xx/(lift-rate)),pitch:xy/Math.sqrt(xx*yy),rippleDb:10*Math.log10(high/low),
          peak:mix.reduce((p,v)=>Math.max(p,Math.abs(v)),0),chordDb:10*Math.log10(max/min),
          harmonies:rms(backing.subarray(settled,lift)),early:rms(backing.subarray(0,vowel)),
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
    console.log(notes.length,'sung attacks, holds, reversals and rests passed at',rate,'Hz. Maximum ripple',worst,'dB lead,',chord,'dB chord.');

    // Turn around mid-word several times without reaching either end.
    // Compare the dry output with the same part of the original take,
    // including each re-press before a rewind has finished.
    const scratch=await page.evaluate(async rate=>{
      const {ObbySpeakers}=await import('./obby-speakers.mjs');
      const {STONES}=await import('./obby.mjs');
      const audio=new OfflineAudioContext(2,rate*2,rate);
      const channels=audio.createChannelMerger(2), out=audio.createGain();
      out.connect(channels,0,0);
      channels.connect(audio.destination);
      const s=new ObbySpeakers({audio,ready:true,positionedOutput:()=>out},.5);
      await s.prepare();
      const press=()=>s.strike(2,STONES[1],1);
      press();
      const key=s.voices.get(2).src.buffer.getChannelData(0);
      const turns=[], times=[.315,.428,.573,.682,.916];
      let offset=0, last=s.voices.get(2).start;
      const pauses=times.map((t,i)=>audio.suspend(t).then(()=>{
        const now=audio.currentTime, reverse=i%2===0;
        offset+=(now-last)*(reverse ? 1 : -1);
        last=now;
        if (reverse) s.sync({startedAt:0,steps:[]},now*60);
        else press();
        const v=s.voices.get(2);
        if (v.reverse!==reverse || Math.abs(v.offset-offset)>1/rate) throw Error('Lost the playhead on turn '+i);
        v.src.connect(channels,0,1);
        turns.push({at:Math.round(v.start*rate),pos:Math.round(offset*rate),reverse});
        return audio.resume();
      }));
      const [render]=await Promise.all([audio.startRendering(),...pauses]);
      const mix=render.getChannelData(0), dry=render.getChannelData(1);
      let error=0, step=0;
      for (const [i,{at,pos,reverse}] of turns.entries()) {
        // Ignore the 24 ms tail from the previous direction. A start at a
        // fractional sample may round to the neighboring buffer offset.
        const end=(turns[i+1]?.at ?? at+pos)-2;
        const compare=shift=>{
          let peak=0;
          for (let j=at+Math.ceil(.03*rate);j<end;j++) {
            const k=pos+shift+(reverse ? at-j-1 : j-at);
            peak=Math.max(peak,Math.abs(dry[j]-key[k]));
          }
          return peak;
        };
        error=Math.max(error,Math.min(...[-1,0,1].map(compare)));
        step=Math.max(step,Math.abs(mix[at]-mix[at-1]));
      }
      const peak=x=>x.reduce((p,v)=>Math.max(p,Math.abs(v)),0);
      return {error,step,peak:peak(mix),rest:peak(mix.subarray(Math.ceil(1.6*rate)))};
    },rate);
    assert.ok(scratch.error<.0001 && scratch.step<.1 && scratch.peak>.05 &&
      scratch.peak<1 && scratch.rest<.0001,JSON.stringify({rate,...scratch}));
    console.log('Five partial turns retraced the recording at',rate,'Hz.');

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
      hit(13);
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
      return {held,short:peak(0,.10,.91)===0,early:peak(1,0,1.1),full:peak(0,0,3),chord:peak(1,1.5,1.8),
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
