// Exercise the actual MP3, resampler and Web Audio loop/release behavior,
// without needing an audio device or landing on every stone in real time.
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
  for (const song of ['imab','fire']) for (const rate of [44100,48000]) {
    const notes=await page.evaluate(async ({rate,song})=>{
      const {ObbySpeakers}=await import('./obby-speakers.mjs');
      const {stonesFor}=await import('./obby.mjs'), stones=stonesFor({song});
      const sfx={ready:true,positionedOutput:()=>sfx.output};
      const speakers=new ObbySpeakers(sfx), results=[];
      for (let n=1;n<=stones.length;n++) {
        const audio=sfx.audio=new OfflineAudioContext(3,rate*3,rate);
        const merger=audio.createChannelMerger(3);
        merger.connect(audio.destination);
        sfx.output=audio.createGain();
        sfx.output.connect(merger,0,0);
        await speakers.prepare(song);
        if (!speakers.strike(n,stones[n-1],1)) throw Error('Missing syllable '+n);
        const voice=speakers.voices.get(n);
        // Listen to the single playhead separately from the backing pair.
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
        const lift=Math.round(audio.currentTime*rate);
        await audio.resume();
        const rendered=await rendering;
        const mix=rendered.getChannelData(0), y=rendered.getChannelData(1), x=rendered.getChannelData(2);
        const note=speakers.notes[n-1], spanMs=ms=>Math.round(rate*ms/1000);
        const size=Math.round((note.loopEnd-note.loopStart)*rate);
        const cycle=size/note.speed, lag=Math.floor(cycle), fraction=cycle-lag;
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
        const first=Math.floor((voice.start+note.loopStart)*rate);
        const attack=rms(y.slice(0,first).map((v,i)=>v-x[i]));
        // Both f sounds have to survive the plate and the room. Keep
        // the breath within 12 dB of the vowel but softer than it.
        if (song==='imab' && (n===6 || n===8)) {
          const level=(a,b)=>rms(x.subarray((voice.start+a)*rate,(voice.start+b)*rate));
          const ratio=level(.018,.105)/level(.15,.225);
          if (!(ratio>.25 && ratio<1)) throw Error('Unbalanced f on pad '+n+' at '+rate+' Hz: '+ratio);
        }
        // Match the ending against the one-shot sample. Lifting can land
        // anywhere within one cycle, with a fractional sample of phase.
        const original=speakers.bank.getChannelData(0);
        const key=voice.src.buffer.getChannelData(0);
        const count=Math.round(note.end*rate);
        const changed=key.subarray(0,count).some((v,i)=>v!==original[(n-1)*rate+i]);
        const start=Math.round(note.loopStart*rate);
        const seam=Math.abs(key[start]-key[start+size]);
        const shift=Math.abs(12*Math.log2(note.speed));
        const dc=Math.abs(key.slice(start,start+size).reduce((s,v)=>s+v,0)/size);
        const back=lift+spanMs(60);
        let coda=Infinity,end;
        const base=lift-start;
        for (let delay=base-size-spanMs(2);delay<=base+spanMs(2);delay++) {
          const stop=count+delay;
          let xx=0,xy=0,yy=0;
          for (let j=back;j<stop;j+=5) {
            const delta=x[j]-key[j-delay], slope=key[j-delay-1]-key[j-delay];
            xx+=delta*delta;
            xy+=delta*slope;
            yy+=slope*slope;
          }
          const f=Math.min(1,Math.max(0,xy/(yy||1)));
          const diff=Math.sqrt(5*Math.max(0,xx-2*f*xy+f*f*yy)/(stop-back));
          if (diff<coda) { coda=diff; end=stop; }
        }
        const tail=rms(mix.subarray(end+spanMs(2)));
        // A stable note after a silent gap would still pass a pitch check.
        // Follow the actual lead across the vowel and both transitions.
        let floor=Infinity;
        for (const from of [first,lift]) {
          for (let i=from;i<from+spanMs(80);i+=spanMs(3))
            floor=Math.min(floor,rms(x.subarray(i,i+spanMs(16))));
        }
        // Measure the actual mix over complete chord periods.
        const backing=mix.map((v,i)=>v-x[i]);
        const chord=Math.round(voice.harmony.buffer.duration*rate/note.harmonySpeed);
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
        const at=Math.round((voice.start+note.loopEnd)*rate);
        const change=20*Math.log10(rms(x.subarray(at+spanMs(90),at+spanMs(165)))/
          rms(x.subarray(at-spanMs(75),at)));
        results.push({n,changed,attack,tail,coda,floor,dc,seam,shift,change,
          level:Math.sqrt(xx/(lift-rate)),pitch:xy/Math.sqrt(xx*yy),rippleDb:10*Math.log10(high/low),
          peak:mix.reduce((p,v)=>Math.max(p,Math.abs(v)),0),chordDb:10*Math.log10(max/min),
          harmonies:rms(backing.subarray(settled,lift)),early:rms(backing.subarray(0,at)),
          late:rms(backing.subarray(lift+rate/10)),
          ending:rms(mix.subarray(lift,lift+rate/4)),silent:rms(mix.subarray(lift+rate))});
      }
      return results;
    },{rate,song});
    for (const note of notes) {
      const info=JSON.stringify({song,rate,...note});
      assert.ok(!note.changed && note.attack<.0001 && note.tail<.0001,info);
      assert.ok(note.coda<.001 && note.floor>.02,info);
      assert.ok(note.seam<.035 && note.dc<.005,info);
      assert.ok(note.shift<1.8 && Math.abs(note.change)<2,info);
      assert.ok(note.rippleDb<.1,info);
      assert.ok(note.level>.05 && note.pitch>.99,info);
      assert.ok(note.chordDb<.1 && note.peak<1,info);
      assert.ok(note.harmonies>note.level*.18 && note.harmonies<note.level*.31,info);
      assert.ok(note.early<.0001 && note.late<.0001,info);
      assert.ok(note.ending>.015 && note.silent<.0001,info);
    }
    const worst=Math.max(...notes.map(note=>note.rippleDb)).toFixed(3);
    const chord=Math.max(...notes.map(note=>note.chordDb)).toFixed(3);
    const shift=Math.max(...notes.map(note=>note.shift)).toFixed(2);
    const change=Math.max(...notes.map(note=>Math.abs(note.change))).toFixed(2);
    console.log(song,notes.length,'sung attacks, holds, releases and rests passed at',rate,'Hz.',
      'Maximum shift',shift,'semitones,',change,'dB. Maximum ripple',worst,'dB lead,',chord,'dB chord.');

    // Compare quick taps and releases just before the first repeat with
    // the decoded bank. Neither should introduce a glide or a chord.
    await page.evaluate(async ({rate,song})=>{
      const {ObbySpeakers}=await import('./obby-speakers.mjs');
      const {stonesFor}=await import('./obby.mjs'), stones=stonesFor({song});
      const {attackDelay,voiceMillis}=await import('./stone-glyphs.mjs');
      const sfx={ready:true,positionedOutput:()=>sfx.output};
      const s=new ObbySpeakers(sfx);
      for (const {n} of stones) for (const quick of [true,false]) {
        const audio=sfx.audio=new OfflineAudioContext(2,rate*1.2,rate);
        const channels=audio.createChannelMerger(2);
        channels.connect(audio.destination);
        sfx.output=audio.createGain();
        sfx.output.connect(channels,0,0);
        await s.prepare(song);
        s.strike(n,stones[n-1],1);
        const v=s.voices.get(n);
        const count=Math.round((attackDelay+voiceMillis(n-1,song)/1000)*rate);
        const ref=audio.createBufferSource();
        ref.buffer=audio.createBuffer(1,count,rate);
        ref.buffer.copyToChannel(s.bank.getChannelData(0).subarray((n-1)*rate,(n-1)*rate+count),0);
        ref.connect(channels,0,1);
        ref.start(v.start);
        const up=audio.suspend(quick ? .12 : v.start+v.src.loopStart-.006);
        const rendering=audio.startRendering();
        await up;
        s.sync({startedAt:0,steps:[]},Math.round(audio.currentTime*60));
        if (s.holding(n)) throw Error('Stuck pad '+n);
        await audio.resume();
        const render=await rendering;
        s.clear(); // The next tap has its own audio context, including the first flower.
        const mix=render.getChannelData(0), expected=render.getChannelData(1);
        const peak=(a,b)=>mix.subarray(a,b).reduce((p,x)=>Math.max(p,Math.abs(x)),0);
        const error=Math.sqrt(mix.reduce((sum,x,i)=>sum+(x-expected[i])**2,0)/mix.length);
        if (!(error<.0001 && peak(.16*rate,count)>.05 && !peak(count+.01*rate)))
          throw Error('Tap on pad '+n+' failed at '+rate+' Hz, RMS error '+error);
      }
    },{rate,song});
    console.log(song,notes.length,'taps and pre-loop lifts played the full recording once at',rate,'Hz.');

    // Hold one vowel through a dip and a drain. Record the same complete
    // chord on the other channel just before the flower's moving filter.
    const dip=await page.evaluate(async ({rate,song})=>{
      const {ObbySpeakers}=await import('./obby-speakers.mjs');
      const audio=new OfflineAudioContext(2,rate*3,rate);
      const channels=audio.createChannelMerger(2), out=audio.createGain();
      out.connect(channels,0,0);
      channels.connect(audio.destination);
      const s=new ObbySpeakers({audio,ready:true,positionedOutput:()=>out});
      await s.prepare(song);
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
    },{rate,song});
    assert.ok(dip.before<.0001 && dip.after<.0001 && Number.isFinite(dip.db) && dip.db<-6 && dip.peak<1,JSON.stringify(dip));
    console.log('Held chord dropped',(-dip.db).toFixed(1),'dB underwater and recovered at',rate,'Hz.');

    const stress=await page.evaluate(async ({rate,song})=>{
      const {ObbySpeakers}=await import('./obby-speakers.mjs');
      const {stonesFor}=await import('./obby.mjs'), stones=stonesFor({song});
      const audio=new OfflineAudioContext(2,rate*3,rate);
      const stereo=audio.createChannelMerger(2), out=audio.createGain();
      out.connect(stereo,0,0);
      stereo.connect(audio.destination);
      const s=new ObbySpeakers({audio,ready:true,positionedOutput:()=>out},.5);
      await s.prepare(song);
      const hit=n=>{
        s.strike(n,stones[n-1],1);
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
        [1.83,()=>play([1,11,90,.4])],          // only pad eleven remains
        [2.1,()=>{hit(7);s.clear();}],          // a hit in the reset frame
      ];
      const turns=events.map(([t,act])=>audio.suspend(t).then(()=>{act();return audio.resume();}));
      const [render]=await Promise.all([audio.startRendering(),...turns]);
      const peak=(channel,from,to)=>render.getChannelData(channel).subarray(
        Math.round(from*rate),Math.round(to*rate)).reduce((max,x)=>Math.max(max,Math.abs(x)),0);
      return {held,short:peak(0,.1,.8)>.05 && peak(0,.86,.91)===0,early:peak(1,0,1.1),full:peak(0,0,3),chord:peak(1,1.5,1.8),
        solo:peak(1,1.97,2.08),reset:peak(0,2.15,3),tail:peak(1,2.2,3),left:s.voices.size};
    },{rate,song});
    assert.ok(stress.held && stress.short && stress.early===0 && stress.full<1 &&
      stress.chord>.01 && stress.solo>.01 && !stress.reset && !stress.tail && !stress.left,JSON.stringify(stress));
    console.log('Tap, re-strike, shared pad, two pads and mid-attack reset passed at',rate,'Hz.');
  }
} finally {
  await browser?.close();
  await app.close();
}
