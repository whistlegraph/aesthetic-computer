// Render the actual PannerNode and production master DSP without using a speaker.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { readFile, writeFile } from 'node:fs/promises';
import { createServer } from 'node:http';
import { chromium, webkit } from 'playwright';

const dir = new URL('../', import.meta.url);
const shared = ['/xbox/live/object-lisp.mjs', '/system/public/aesthetic.computer/lib/pmove.mjs',
  '/system/public/aesthetic.computer/dep/@akamfoad/qr/qr.mjs',
  '/system/public/aesthetic.computer/lib/hud-pack.mjs', '/system/public/aesthetic.computer/lib/gamepad.mjs',
  '/system/public/aesthetic.computer/lib/chunky-font.mjs', '/system/public/aesthetic.computer/lib/pixel-font-data.mjs'];
const server = createServer(async (req, res) => {
  if (/^\/[\w-]+\.mjs$/.test(req.url) || shared.includes(req.url)) {
    res.setHeader('Content-Type', 'application/javascript');
    const base = shared.includes(req.url) ? new URL('../', dir) : dir;
    res.end(await readFile(new URL(req.url.slice(1), base)));
  } else if (req.url === '/sounds/rocket-voice.mp3') {
    res.setHeader('Content-Type', 'audio/mpeg');
    res.end(await readFile(new URL(req.url.slice(1), dir)));
  } else if (req.url === '/sounds/board-rev.wav' || req.url === '/sounds/park-wheels.wav') {
    res.setHeader('Content-Type', 'audio/wav');
    res.end(await readFile(new URL(req.url.slice(1), dir)));
  } else res.end('<!doctype html><title>RAX audio</title>');
});
server.listen(0, '127.0.0.1');
await once(server, 'listening');
let browser;
try {
  const channel=process.env.RAX_CHROME_CHANNEL || (existsSync('/Applications/Google Chrome.app') ? 'chrome' : undefined);
  browser = process.env.RAX_WEBKIT === '1' ? await webkit.launch() :
    await chromium.launch({ headless: true, channel });
  const page = await browser.newPage();
  await page.goto('http://127.0.0.1:' + server.address().port);
  const rocket = await page.evaluate(async () => {
    const {Sfx}=await import('/sfx.mjs');
    const {CALL_SECONDS,ROCKET_CALLS}=await import('/rocket-calls.mjs');
    const rate=48000;
    const make=seconds=>{
      const sfx=new Sfx(), audio=new OfflineAudioContext(1,rate*seconds,rate);
      sfx.audio=audio; sfx.output=sfx.pulseAir=audio.destination;
      Object.defineProperty(sfx,'ready',{value:true});
      return sfx;
    };
    const rms=(wave,a,b,sr=rate)=>Math.sqrt(wave.subarray(a*sr,b*sr)
      .reduce((sum,x)=>sum+x*x,0)/((b-a)*sr));
    const voice=make(3);
    voice.rocketAnnounce({call:'direct',finish:'win'});
    const bank=await voice.rocketBank;
    const calls=Object.keys(ROCKET_CALLS).map((_,i)=>rms(bank.getChannelData(0),
      i*CALL_SECONDS,(i+1)*CALL_SECONDS,bank.sampleRate));
    const words=(await voice.audio.startRendering()).getChannelData(0);
    const effect=async fn=>{
      const s=make(2);
      fn(s);
      const wave=(await s.audio.startRendering()).getChannelData(0);
      return {attack:rms(wave,0,.12),body:rms(wave,.12,.27),tail:rms(wave,1.6,2),
        peak:wave.reduce((v,x)=>Math.max(v,Math.abs(x)),0)};
    };
    return {calls,hit:rms(words,.13,.95),gap:rms(words,1.16,1.26),
      win:rms(words,1.28,2.15),end:rms(words,2.6,3),
      launch:await effect(s=>s.rocketLaunch(null)), blast:await effect(s=>s.rocketBlast(null)),
      pass:await effect(s=>s.rocketFlight([{id:8,weaponId:'rocket-fight-1',
        x:0,y:0,z:0,dir:{x:1,y:0,z:0}}]))};
  });
  console.log('rocket',rocket);
  assert(rocket.calls.every(rms=>rms>.06 && rms<.25));
  assert(rocket.hit>.04 && rocket.win>.04 && rocket.gap<.005 && rocket.end===0);
  for(const fx of [rocket.launch,rocket.blast,rocket.pass]) {
    assert(fx.attack>.004 && fx.peak<1 && fx.tail<.0001);
  }
  assert(rocket.blast.body>rocket.launch.body);
  const jumpCue = await page.evaluate(async () => {
    const { Sfx } = await import('/sfx.mjs');
    const rate = 48000, audio = new OfflineAudioContext(1, .4 * rate, rate);
    const sfx = new Sfx();
    sfx.audio = audio;
    sfx.output = audio.destination;
    Object.defineProperty(sfx, 'ready', { value: true });
    sfx.doubleJump();
    const wave = (await audio.startRendering()).getChannelData(0);
    const rms = (a, b) => Math.sqrt(wave.subarray(a * rate, b * rate)
      .reduce((sum, x) => sum + x*x, 0) / ((b - a) * rate));
    return { peak: wave.reduce((peak, x) => Math.max(peak, Math.abs(x)), 0),
      push: rms(0, .04), ring: rms(.08, .12), tail: rms(.32, .4) };
  });
  assert(jumpCue.peak < .25 && jumpCue.push > .01 && jumpCue.ring > .01);
  assert.equal(jumpCue.tail, 0);
  console.log('double jump', jumpCue);
  const springs = await page.evaluate(async () => {
    const { Sfx } = await import('/sfx.mjs');
    const rate = 48000;
    async function stroke(play) {
      const sfx = new Sfx(), audio = new OfflineAudioContext(1, rate, rate);
      sfx.audio = audio;
      sfx.output = audio.destination;
      Object.defineProperty(sfx, 'ready', { value: true });
      play(sfx);
      const wave = (await audio.startRendering()).getChannelData(0);
      const rms = (from, to) => Math.sqrt(wave.subarray(from * rate, to * rate)
        .reduce((sum, v) => sum + v * v, 0) / ((to - from) * rate));
      // Measure successive periods of the actual sound, including its overtone.
      const swings = (from, to) => {
        const periods = [];
        let last;
        for (let i = from * rate; i < to * rate; i++) if (wave[i-1] < 0 && wave[i] >= 0) {
          if (last) periods.push(i - last);
          last = i;
        }
        return periods.length ? Math.max(...periods) / Math.min(...periods) : 0;
      };
      return { peak: wave.reduce((v, x) => Math.max(v, Math.abs(x)), 0),
        attack: rms(0, .06), ring: rms(.4, .5), end: rms(.9, 1),
        early: swings(.01, .22), late: swings(.4, .55) };
    }
    return Promise.all([stroke(s => s.matLoad(0)), stroke(s => s.matLoad(40)),
      stroke(s => s.matRebound(4, 0)), stroke(s => s.matRebound(42, 1))]);
  });
  const [press, impact, edge, centre] = springs;
  assert(springs.every(s => s.peak < .25 && s.attack > .01 && s.end === 0));
  assert(impact.attack > press.attack * 1.5 && edge.ring === 0);
  assert(centre.ring > .008 && centre.early > 2 && centre.late > 1 && centre.late < centre.early);
  console.log('trampoline', springs);
  const coast = await page.evaluate(async () => {
    const { skateRoom, skateRollEnd } = await import('/skate-sfx.mjs');
    const rate = 24000, audio = new OfflineAudioContext(2, 2 * rate, rate);
    const sfx = { ready: true, audio, environmentOutput: () => audio.destination };
    const rider = { alive:true, x:0, y:1.7, z:-1, yaw:0, onGround:true, monowheel:{ type:'skateboard', speed:6 } };
    const row = ['skateboard-wave-1', 0, 1.7, -1, 0, 0, 0];
    const frame = (riders, player) => {
      skateRoom(sfx, [row], riders, 0, player, 1.7);
      skateRollEnd(sfx);
    };
    frame([rider], rider);
    const changes = [
      [.2, () => frame([rider], {alive:true})], // jump predicted before the server releases the deck
      [.5, () => { row[5] = -1; row[1] = 2; row[7] = {speed:4, onGround:true, slope:0}; frame([]); }],
      [1, () => { row[7].speed = .4; frame([]); }],
      [1.5, () => { row.length = 7; frame([]); }],
    ].map(([t, fn]) => audio.suspend(t).then(() => { fn(); return audio.resume(); }));
    const [buffer] = await Promise.all([audio.startRendering(), ...changes]);
    const rms = (ch, t) => Math.sqrt(buffer.getChannelData(ch).subarray(t*rate, (t+.1)*rate)
      .reduce((sum, x) => sum + x*x, 0) / (.1*rate));
    return { jump:rms(1,.38), left:rms(0,.8), right:rms(1,.8), slow:rms(1,1.35), stopped:rms(1,1.85) };
  });
  assert(coast.jump > .001 && coast.right > .0001 && coast.right > coast.left * 2);
  assert(coast.slow > 0 && coast.slow < coast.right * .5);
  assert.equal(coast.stopped, 0);
  console.log('skateboard dismount', coast);
  const bubbles = await page.evaluate(async () => {
    const { Sfx } = await import('/sfx.mjs');
    const { WaterSynth } = await import('/water-sfx.mjs');
    const rate = 44100;
    // No recording loaded. Each cloud should reach the listener from its own position.
    async function burst(kind,x) {
      const audio = new OfflineAudioContext(2, .5*rate, rate);
      const sfx = new Sfx();
      sfx.audio = audio;
      sfx.pulseAir = audio.destination;
      sfx.ear = {x:0,y:0,z:0};
      let seed = 718;
      sfx.waterSynth = new WaterSynth(()=>((seed=Math.imul(seed,1664525)+1013904223)>>>0)/2**32);
      Object.defineProperty(sfx, 'ready', {value:true});
      sfx.bubbles({kind,x,y:0,z:0,power:.9,depth:.4,density:.8});
      const buffer = await audio.startRendering();
      return [0,1].map(c=>Math.sqrt(buffer.getChannelData(c)
        .reduce((sum,v)=>sum+v*v,0)/buffer.length));
    }
    return [await burst('wade',2),await burst('drops',-2),await burst('drain',0),await burst('step',22)];
  });
  const [shin, spray, grate, far] = bubbles;
  assert(shin[1]>.00005 && shin[1]>shin[0]*1.4, JSON.stringify(bubbles));
  assert(spray[0]>.00005 && spray[0]>spray[1]*1.4, JSON.stringify(bubbles));
  assert(grate[0]>.00005 && grate[0]===grate[1]);
  assert.deepEqual(far,[0,0]);
  console.log('water bubbles', bubbles);

  const contacts = await page.evaluate(async () => {
    const { Sfx } = await import('/sfx.mjs');
    const rate = 44100, audio = new OfflineAudioContext(2, 7*rate, rate);
    const sfx = new Sfx();
    sfx.audio = audio;
    sfx.pulseAir = audio.destination;
    Object.defineProperty(sfx, 'ready', {value:true});
    const sources = [], create = audio.createBufferSource.bind(audio);
    audio.createBufferSource = () => {
      const node = create();
      sources.push(node);
      return node;
    };
    audio.createOscillator = () => { throw Error('pitched splash'); };
    const events = [[.1,'step',.04],[.6,'step',.04],[1.1,'step',.6],
      [1.8,'stroke'],[2.6,'jump'],[3.5,'entry'],[5.9,'entry',.05,0],
      [6.07,'step',.08],[6.24,'step',.18],[6.41,'step',.3]];
    const contacts = events.map(([time,kind,depth,fall])=> audio.suspend(time).then(()=>{
      sfx.splash({kind,depth,fall,power:.72,x:0,y:0,z:0});
      return audio.resume();
    }));
    const [buffer] = await Promise.all([audio.startRendering(), ...contacts]);
    const signal = buffer.getChannelData(0);
    const rms = (at,len) => Math.sqrt(signal.subarray(at*rate,(at+len)*rate)
      .reduce((sum,x)=>sum+x*x,0)/(len*rate));
    const lengths = sources.map(node=>node.buffer.duration);
    const a = sources[0].buffer.getChannelData(0), b = sources[1].buffer.getChannelData(0);
    return {lengths, varied:a.some((x,i)=>i<b.length && Math.abs(x-b[i])>.001), levels:events.map(([t])=>rms(t,.32)), tail:rms(4.4,.55),
      gap:rms(5.84,.05), peak:signal.reduce((m,x)=>Math.max(m,Math.abs(x)),0)};
  });
  assert.equal(contacts.lengths.length,10,'one source per hit, including bubbles');
  const [first,next,wade,stroke,jump,entry,bank] = contacts.lengths;
  assert(first<.41 && next<.41 && contacts.varied && bank<.41);
  assert(wade>.43 && wade<.53 && stroke>.54 && stroke<.65);
  assert(jump>.68 && jump<.83 && entry>1.9 && entry<2.3);
  assert(contacts.levels.every(v => v > .001 && v < .1), JSON.stringify(contacts));
  assert(contacts.tail > .0001 && contacts.gap < .00001 && contacts.peak < .8, JSON.stringify(contacts));
  console.log('water contacts', contacts);

  const approach = await page.evaluate(async () => {
    const {Sfx} = await import('/sfx.mjs');
    const {SEA_PERIOD} = await import('/bowl-ship.mjs');
    const rate=24000, audio=new OfflineAudioContext(2,rate*7,rate);
    const sfx=new Sfx();
    sfx.audio=audio;
    sfx.pulseAir=audio.destination;
    Object.defineProperty(sfx,'ready',{value:true});
    const frame=()=>sfx.breaker({age:SEA_PERIOD-19+audio.currentTime,
      angle:Math.PI*(3-Math.sqrt(5))+Math.PI/2,cycle:0});
    frame();
    const updates=Array.from({length:60},(_,i)=>audio.suspend((i+1)/10).then(()=>{
      frame();
      return audio.resume();
    }));
    const [buffer]=await Promise.all([audio.startRendering(),...updates]);
    function rms(channel,t) {
      const samples=buffer.getChannelData(channel).subarray(t*rate,(t+.25)*rate);
      return Math.sqrt(samples.reduce((sum,x)=>sum+x*x,0)/samples.length);
    }
    const levels=Array.from({length:22},(_,i)=>rms(1,.25+i*.25));
    return {near:Math.max(...levels),low:Math.min(...levels),opposite:rms(0,1),tail:rms(1,6.7)};
  });
  console.log('distant swell',approach);
  assert(approach.near>.001 && approach.near<.015 && approach.near>1.6*approach.low);
  assert(approach.opposite<.0002 && approach.tail<.00001);

  const horns = await page.evaluate(async () => {
    const { Sfx } = await import('/sfx.mjs');
    const { SEA_PERIOD } = await import('/bowl-ship.mjs');
    const levels=[];
    for (const cycle of [0,1]) {
      const rate=24000, audio=new OfflineAudioContext(2,3*rate,rate);
      const sfx=new Sfx();
      sfx.audio=audio;
      sfx.pulseAir=audio.destination;
      Object.defineProperty(sfx,'ready',{get:()=>true});
      const bearing=Math.PI*(3-Math.sqrt(5))+Math.PI/2;
      for(let i=0;i<20;i++) sfx.breaker({age:SEA_PERIOD-7+i/60,angle:bearing,cycle});
      const signal=(await audio.startRendering()).getChannelData(1);
      // Check the low note and bell harmonics in the sustained call.
      if (!levels.length) {
        const amplitude = hz=>{
          let x=0,y=0;
          for(let i=rate/4;i<rate*3/4;i++){
            const phase=i*2*Math.PI*hz/rate;
            x+=signal[i]*Math.sin(phase);
            y+=signal[i]*Math.cos(phase);
          }
          return Math.hypot(x,y)*4/rate;
        };
        const [low,second,third,high]=[111,222,333,1554].map(amplitude);
        if (!(low>.005 && second>.2*low && third>.1*low && high<.02*low))
          throw Error('horn harmonics '+[low,second,third,high]);
      }
      levels.push([.25,1.2,1.7,2.75].map(t=>Math.sqrt(signal.subarray(t*rate,(t+.1)*rate)
        .reduce((sum,x)=>sum+x*x,0)/(.1*rate))));
    }
    return levels;
  });
  console.log('offshore calls',horns);
  for(const [first,gap,second,tail] of horns)
    assert(first>.001 && first<.15 && second>.001 && tail<.0001);
  assert(horns[0][1]>.001 && horns[1][1]<.0001);

  const breaker = await page.evaluate(async () => {
    const { Sfx } = await import('/sfx.mjs');
    const rate = 24000, audio = new OfflineAudioContext(2, 2 * rate, rate);
    const sfx = new Sfx();
    sfx.audio = audio;
    sfx.pulseAir = audio.destination;
    Object.defineProperty(sfx, 'ready', { get: () => true });
    const frame = age=>sfx.breaker({age,angle:Math.PI/2,cycle:1});
    frame(5);
    const start = sfx.breaking;
    const updates = Array.from({length:15},(_,i)=>audio.suspend((i+1)/10).then(()=>{
      frame(5+audio.currentTime);
      if (sfx.breaking!==start) throw Error('restarted the wave');
      return audio.resume();
    }));
    const [buffer] = await Promise.all([audio.startRendering(),...updates]);
    const rms = (ch,t)=>Math.sqrt(buffer.getChannelData(ch).subarray(t*rate,(t+.3)*rate)
      .reduce((sum,x)=>sum+x*x,0)/(.3*rate));
    return {left:rms(0,.2),right:rms(1,.2),late:rms(1,1.13),quiet:rms(1,1.91)};
  });
  console.log('wave crash', breaker);
  assert(breaker.right>.002 && breaker.right<.02 && breaker.right>1.5*breaker.left);
  assert(breaker.late>.001 && breaker.quiet<.0001);

  const drain = await page.evaluate(async () => {
    const { Sfx } = await import('/sfx.mjs');
    const { DRAIN_AT, WASH_END } = await import('/bowl-ship.mjs');
    const rate = 24000, audio = new OfflineAudioContext(2, 2 * rate, rate);
    const sfx = new Sfx();
    sfx.audio = audio;
    sfx.pulseAir = audio.destination;
    audio.listener.positionY.value = 3;
    // Load the offline HRTF kernel before suspending the render thread.
    audio.createPanner().panningModel = 'HRTF';
    Object.defineProperty(sfx, 'ready', { get: () => true });
    sfx.drain({age:DRAIN_AT-1});
    const events = [[.3,(DRAIN_AT+WASH_END)/2],[.6,WASH_END-.5],[.9,WASH_END-.2],[1.2,WASH_END]]
      .map(([t,age]) => audio.suspend(t).then(() => { sfx.drain({age}); return audio.resume(); }));
    const [buffer] = await Promise.all([audio.startRendering(), ...events]);
    const rms = t => Math.sqrt(buffer.getChannelData(0).subarray(t*rate,(t+.2)*rate)
      .reduce((sum,x) => sum+x*x,0) / (.2*rate));
    return {full:rms(0), flowing:rms(.32), last:rms(.91), empty:rms(1.5)};
  });
  assert.equal(drain.full, 0);
  assert(drain.flowing > .0004 && drain.flowing < .0025, JSON.stringify(drain));
  assert(drain.last > .00005 && drain.last < .0008, JSON.stringify(drain));
  assert.equal(drain.empty, 0);
  console.log('bowl drain', drain);
  const stream = await page.evaluate(async () => {
    const { Sfx } = await import('/sfx.mjs');
    const rate = 24000, audio = new OfflineAudioContext(2, 2 * rate, rate);
    const sfx = new Sfx();
    sfx.audio = audio;
    sfx.pulseAir = audio.destination;
    Object.defineProperty(sfx, 'ready', {value:true});
    audio.createPanner().panningModel = 'HRTF';
    const { DRAIN_AT } = await import('/bowl-ship.mjs');
    const age=DRAIN_AT+5;
    sfx.drain({age});
    const original = sfx.drainVoice.source;
    const updates = Array.from({length:14}, (_,i) => audio.suspend((i+1)/10).then(()=>{
      audio.listener.positionX.value = -1.5;
      sfx.drain({age:age+audio.currentTime});
      if (sfx.drainVoice.source !== original) throw Error('restarted the drain');
      return audio.resume();
    }));
    const [buffer] = await Promise.all([audio.startRendering(), ...updates]);
    const left = buffer.getChannelData(0), right = buffer.getChannelData(1);
    return {stereo:left.some((v,i)=>Math.abs(v-right[i])>.0001),
      late:left.subarray(1.25*rate,1.4*rate).some(v=>Math.abs(v)>.0001),
      stopped:left.subarray(1.85*rate).every(v=>v===0)};
  });
  assert.deepEqual(stream, {stereo:true,late:true,stopped:true});
  const crossing = await page.evaluate(async () => {
    const { Sfx } = await import('/sfx.mjs');
    const rate = 24000, audio = new OfflineAudioContext(2, 3.6 * rate, rate);
    const sfx = new Sfx();
    sfx.audio = audio;
    sfx.pulseAir = audio.destination;
    Object.defineProperty(sfx, 'ready', { get: () => true });
    audio.createPanner().panningModel = 'HRTF';
    // Start at the same point in the turbulence to isolate direction and distance.
    const { DRAIN_AT } = await import('/bowl-ship.mjs');
    function gulp() { sfx.drain({age:DRAIN_AT+6}); }
    // Join while the listener is still at the origin, then walk across the
    // grate. Allow one gulp per stop for the HRTF filter to settle.
    gulp();
    const steps = [-2,-2,2,2,6,6].map((x, i) => audio.suspend(.6 + .5*i).then(() => {
      audio.listener.positionX.value = x;
      audio.listener.positionY.value = .45;
      gulp();
      return audio.resume();
    }));
    const [buffer] = await Promise.all([audio.startRendering(), ...steps]);
    // Above the pipe rumble, the listener’s head shadows the splashes.
    return [1.1, 2.1, 3.1].map(t => [0,1].map(ch => Math.sqrt(
      buffer.getChannelData(ch).subarray(t*rate,(t+.45)*rate)
        .reduce((sum,x,i,data) => sum+(x-(data[i-1]||0))**2,0) / (.45*rate))));
  });
  const [[westL,westR],[eastL,eastR],[farL]] = crossing;
  assert(westR > 1.2*westL && eastL > 1.2*eastR, JSON.stringify(crossing));
  assert(farL > 0 && farL < .45*eastL, JSON.stringify(crossing));
  console.log('crossing the drain', crossing);
  // Measure synthesis and spatial source setup separately from audio
  // rendering. A burst here is a moving shin, returning spray and intake.
  const synthCost = await page.evaluate(async()=>{
    const { Sfx } = await import('/sfx.mjs');
    const rate = 48000, audio = new OfflineAudioContext(2,3*rate,rate);
    const sfx = new Sfx();
    sfx.audio = audio;
    sfx.pulseAir = audio.destination;
    sfx.ear = {x:0,y:1,z:0};
    Object.defineProperty(sfx,'ready',{value:true});
    const timings = {moving:[],step:[],plunge:[]};
    function time(name,fn) {
      const start = performance.now();
      fn();
      timings[name].push(performance.now()-start);
    }
    for(let i=0;i<48;i++) {
      const hit = {x:1.4,y:0,z:i%3,depth:.4,power:.78,duration:.06};
      time('moving',()=>{
        sfx.bubbles({...hit,kind:'wade'});
        sfx.bubbles({...hit,kind:'drops'});
        sfx.bubbles({...hit,kind:'drain',density:.68});
      });
      time('step',()=>sfx.splash({...hit,kind:'step'}));
      time('plunge',()=>sfx.splash({...hit,kind:'entry',fall:12}));
    }
    return Object.fromEntries(Object.entries(timings).map(([key,t])=>{
      const cold = t.shift();
      t.sort((a,b)=>a-b);
      return [key,{cold,median:t[23],p95:t[44]}];
    }));
  });
  console.log('water setup in ms',synthCost);

  const cry = await page.evaluate(async () => {
    const { Sfx, fallDepth } = await import('/sfx.mjs');
    const rate = 48000, audio = new OfflineAudioContext(1, 10 * rate, rate);
    const sfx = new Sfx();
    sfx.audio = audio;
    sfx.output = sfx.pulseAir = audio.destination;
    Object.defineProperty(sfx, 'ready', { get: () => true });
    const p = {alive:true, x:17, y:7, z:0, vy:3};
    if (!sfx.fallScream(fallDepth(p, 100, true), 'own', null, -p.vy)) throw Error('missing fall tone');
    const fall = sfx.screams.get('own');
    const { SWIM_TICKS, SINK_TICKS, HZ } = await import('/world.mjs');
    const handoffs = [], events = [];
    for (let tick=1; tick<.8*HZ; tick++) events.push(audio.suspend(tick/HZ).then(() => {
      sfx.fallScream(tick/(.8*HZ));
      if (sfx.screams.get('own')!==fall || fall.src.type!=='sine') throw Error('fall tone restarted or changed wave');
      return audio.resume();
    }));
    events.push(audio.suspend(.8).then(() => {
      handoffs.push(audio.currentTime);
      if (!sfx.waterCry('own', {...p, swimming:true, seaTicks:1})) throw Error('missing hum');
      return audio.resume();
    }));
    for (let tick=1; tick<=SINK_TICKS; tick++) events.push(audio.suspend(.8+(SWIM_TICKS+tick)/HZ).then(() => {
      const depth = fallDepth({...p, swimming:true, seaTicks:SWIM_TICKS+tick}, 100, true);
      sfx.fallScream(depth, 'own', null, 7, true);
      return audio.resume();
    }));
    events.push(audio.suspend(2.5).then(() => {
      if (!sfx.waterCry('own', {drowned:true})) throw Error('hum cut short');
      return audio.resume();
    }));
    const locations = [];
    for (let tick=0; tick<2.3*HZ; tick++) events.push(audio.suspend(2.7+tick/HZ).then(() => {
      const voice = sfx.screams.get('own');
      const height = 30*(1-tick/(2.3*HZ))**2;
      if (!sfx.waterCry('own', {...p, reborn:true, skyEntry:true, y:1.7+height}) ||
          !voice?.air || voice !== sfx.screams.get('own')) throw Error('breath restarted');
      if (voice.source?.panningModel === 'HRTF') locations.push(voice.source.positionX.value);
      return audio.resume();
    }));
    events.push(audio.suspend(5).then(() => {
      handoffs.push(audio.currentTime);
      sfx.fallScream(null);
      sfx.landingBoom(null);
      return audio.resume();
    }));
    events.push(audio.suspend(6.3).then(() => { sfx.midlifeChime(); return audio.resume(); }));
    events.push(audio.suspend(7.1).then(() => {
      sfx.frag(); sfx.headshot(); sfx.gibBurst(null, 1.5); sfx.bloodSpurt(null);
      return audio.resume();
    }));
    events.push(audio.suspend(7.45).then(() => {
      for (const size of [.25,.5,1,1.6]) sfx.gibLand(null, {size, speed:9});
      sfx.bloodPatter(null);
      return audio.resume();
    }));
    events.push(audio.suspend(8).then(() => { sfx.streetHit(null, 100); return audio.resume(); }));
    events.push(audio.suspend(8.65).then(() => { sfx.cloudFall(null); return audio.resume(); }));
    events.push(audio.suspend(9.4).then(() => { sfx.edge(1); return audio.resume(); }));
    const [rendered] = await Promise.all([audio.startRendering(), ...events]);
    const data = rendered.getChannelData(0);
    const peak = (a,b) => data.subarray(a*rate,b*rate).reduce((v,x) => Math.max(v,Math.abs(x)),0);
    const amplitude = (hz, start, seconds=1) => {
      const count = Math.round(rate*seconds);
      let x = 0, y = 0;
      for (let i=0; i<count; i++) {
        const angle = i*2*Math.PI*hz/rate, v = data[Math.round(start*rate)+i];
        x += v*Math.cos(angle);
        y += v*Math.sin(angle);
      }
      return 2*Math.hypot(x,y)/count;
    };
    // First differences emphasize abrupt changes and high-frequency spray.
    function rms(start, duration, high = false) {
      let sum = 0;
      const from = Math.round(start*rate), count = Math.round(duration*rate);
      for (let i=from; i<from+count; i++) sum += (data[i] - (high ? data[i-1] : 0))**2;
      return Math.sqrt(sum/count);
    }
    const floor = Math.min(...Array.from({length:86}, (_,i) => rms(.8 + i*.05,.05)));
    const steps = handoffs.map(t => {
      const i = Math.round(t*rate);
      return Math.abs(data[i]-data[i-1]);
    });
    return {air:peak(0,.8), water:peak(.8,1.4), hum:[110,220,330,275].map(hz => amplitude(hz,1.5)),
      travel:Math.max(...locations)-Math.min(...locations), floor, steps, rush:rms(2.6,.4,true),
      sweep:rms(4.1,.16,true), release:rms(4.5,.35,true), landing:peak(5,5.6),
      rise:[220,330,440].map((hz,i) => amplitude(hz,5.09+i*.105,.06)),
      chime:peak(6.3,6.95), burst:peak(7.1,7.4), pieces:peak(7.45,7.8), street:peak(8,8.7),
      impactNoise:rms(7.1,1.6,true), cloud:peak(8.65,9.25), after:peak(9.25,9.38),
      rail:peak(9.4,9.6), railTail:peak(9.9,10)};
  });
  console.log('fall, hum, landing and impacts', cry);
  assert.ok(cry.travel > 1, 'overtone moves across the listener');
  for (const cue of ['air','water','landing','chime','burst','pieces','street','cloud','rail'])
    assert.ok(cry[cue] > .01 && cry[cue] < .15, cue+' stays audible and soft');
  assert.ok(cry.railTail < .0001, 'the rail whistle fades even without another frame');
  assert.ok(cry.floor > .003 && cry.steps.every(x=>x<.006) && cry.after === 0);
  assert.ok(cry.rush > cry.release && cry.sweep > cry.release && Math.max(cry.rush,cry.sweep,cry.impactNoise)<.004);
  assert.ok(cry.hum[0] > .02 && cry.hum[1] > .006 && cry.hum[2] > .002 && cry.hum[3] < cry.hum[2]/4);
  assert.ok(cry.rise.every(x => x > .008), 'three rising sines after touchdown');
  // A stalled main thread sends no game frames between open and pop.
  // Inspect the actual stereo samples after the limiter, including Go's tail.
  const serve = await page.evaluate(async () => {
    const { Sfx } = await import('/sfx.mjs');
    const { ballCalls } = await import('/ball-calls.mjs');
    const { SERVE } = await import('/bowl-soccer.mjs');
    const rate = 48000, audio = new OfflineAudioContext(2, 4 * rate, rate);
    window.AudioContext = function () { return audio; };
    const sfx = new Sfx();
    sfx.heal = () => {};
    Object.defineProperty(sfx, 'ready', { get: () => true });
    await sfx.wake();
    await sfx.protected;
    sfx.frame();
    const buffer = audio.createBuffer(1, rate / 2, rate);
    const samples = buffer.getChannelData(0);
    for (let i=0; i<samples.length; i++) samples[i] = .05 * Math.sin(2*Math.PI*1200*i/rate);
    audio.listener.positionX.value = SERVE.x;
    audio.listener.positionY.value = SERVE.y;
    audio.listener.positionZ.value = SERVE.z + 3;
    ballCalls(sfx, () => ({buffer}))({phase:'countdown',cue:'open',startedAt:100}, 0, 112);
    // Walk across the opening, then back away during Set.
    const L = audio.listener;
    L.positionX.setValueAtTime(SERVE.x + 3, .15);
    L.positionX.setValueAtTime(SERVE.x - 3, .30);
    L.positionX.setValueAtTime(SERVE.x, .55);
    L.positionZ.setValueAtTime(SERVE.z + 24, 1);
    L.positionZ.setValueAtTime(SERVE.z + 3, 2);
    sfx.masterVolume.gain.setValueAtTime(0, 3.2);
    const rendered = await audio.startRendering();
    return [0,1].map(channel => {
      const pcm = rendered.getChannelData(channel);
      return [.1, .22, .42, .65, 1.28, 1.34, 1.78, 1.84, 2.78, 2.84, 3.18, 3.25].map(t => {
        const i = Math.round(t * rate);
        return Math.sqrt(pcm.subarray(i, i+480).reduce((n,x)=>n+x*x,0)/480);
      });
    });
  });
  console.log('cave speaker', serve);
  assert.ok(serve[0][1] > serve[1][1] && serve[0][2] < serve[1][2]);
  for (const channel of serve) {
    assert.ok(channel[0] > 3 * channel[5] && channel[0] < .04);
    assert.deepEqual(channel.map(v=>v>.001), [true,true,true,false,false,true,true,false,false,true,true,false]);
  }
  // The title camera can move across the room while an update is playing.
  // Sample both sides of that jump through the actual protected stereo mix.
  for (const fallback of [false, true]) {
    const levels = await page.evaluate(async fallback => {
      const { Sfx } = await import('/sfx.mjs');
      const rate = 48000, audio = new OfflineAudioContext(2, rate, rate);
      if (fallback) Object.defineProperty(audio, 'audioWorklet', { value: null });
      window.AudioContext = function () { return audio; };
      const sfx = new Sfx();
      sfx.heal = () => {};
      Object.defineProperty(sfx, 'ready', { get: () => true });
      await sfx.wake();
      await sfx.protected;
      sfx.frame();
      const voice = audio.createBuffer(1, rate, rate);
      voice.getChannelData(0).fill(.05);
      sfx.speech(voice, null, { spatial:false });
      audio.listener.positionX.setValueAtTime(100, .17);
      sfx.masterVolume.gain.setValueAtTime(0, .35);
      const rendered = await audio.startRendering();
      return [0,1].map(channel => [.13,.30,.44].map(t => rendered.getChannelData(channel)[Math.round(t*rate)]));
    }, fallback);
    for (const [before, after, muted] of levels) {
      assert.ok(before > .05 && Math.abs(before - after) < .001, JSON.stringify(levels));
      assert.equal(muted, 0);
    }
  }
  for (const fallback of [false, true]) {
    const result = await page.evaluate(async (fallback) => {
      const { Sfx, SpatialTones } = await import('/sfx.mjs');
      await import('/smash-sfx.mjs');
      const rate = 48000, audio = new OfflineAudioContext(2, rate, rate);
      if (fallback) Object.defineProperty(audio, 'audioWorklet', { value: null });
      window.AudioContext = function () { return audio; };
      const sfx = new Sfx();
      sfx.heal = () => {};
      Object.defineProperty(sfx, 'ready', { get: () => true });
      await sfx.wake();
      await sfx.protected;
      sfx.frame();
      const listener = { x: 0, y: 0, z: 0, fx: 0, fy: 1, fz: 0 }, tones = new SpatialTones(sfx);
      const tone = (x, id) => ({ key: id, wave: 'triangle', x, y: 0, z: 0, gain: () => 1, frequency: () => 330 });
      tones.update([tone(0, 'center'), tone(-2, 'left')], listener, 0);
      const nearModel = tones.voices.get('center').pan.panningModel, farModel = tones.voices.get('left').pan.panningModel;
      const at = { x: -1.5, y: 0, z: 1 };
      // Competing full-scale combat events over sustained positional audio.
      for (let i = 0; i < 36; i++) { sfx.shot(null, true, at); sfx.gibBurst(at); }
      // Keep driving both ears past full scale until well after the simulated frames stop.
      const loud = audio.createOscillator(), gain = audio.createGain();
      gain.gain.value = 12; loud.connect(gain).connect(sfx.output); loud.start(0.1);
      const rendered = await audio.startRendering();
      let peak = 0, tail = 0, stereo = 0;
      const l = rendered.getChannelData(0), r = rendered.getChannelData(1);
      for (let i = 0; i < l.length; i++) {
        const sample = Math.max(Math.abs(l[i]), Math.abs(r[i]));
        peak = Math.max(peak, sample);
        if (i > rate * 0.70) tail = Math.max(tail, sample);
        if (i < rate * 0.1) stereo += Math.abs(l[i] - r[i]);
      }
      return { path: sfx.limiter?.constructor.name, peak, tail, stereo, nearModel, farModel };
    }, fallback);
    console.log(result);
    assert.equal(result.path, fallback ? 'ScriptProcessorNode' : 'AudioWorkletNode');
    assert.equal(result.nearModel, 'equalpower');
    assert.equal(result.farModel, 'HRTF');
    assert.ok(result.peak > 0.75 && result.peak <= Math.fround(0.8));
    assert.ok(result.stereo > 0.1);
    assert.equal(result.tail, 0);
  }
  const rev = await page.evaluate(async save => {
    const { Sfx } = await import('/sfx.mjs');
    const rate = 24000, audio = new OfflineAudioContext(1, 3.4 * rate, rate);
    const sfx = new Sfx();
    sfx.audio = audio;
    sfx.output = audio.destination;
    sfx.pulseAir = audio.destination;
    Object.defineProperty(sfx, 'ready', { get: () => true });
    sfx.boardRev({speed:6}, true);
    await sfx.boardRevLoading;
    if (!sfx.boardRevBuffer || sfx.boardRevVoice) throw Error('board mount must preload silently');
    const ride = (speed, grounded=true) => sfx.boardRev({speed, crouched:true, turbo:speed>15}, grounded);
    const gestures = [[.1, () => ride(2)], [.32, () => sfx.boardRev()], [.65, () => ride(4)],
      [1.05, () => ride(10)], [1.4, () => ride(17)], [2.25, () => ride(17,false)],
      [2.58, () => ride(12)], [2.73, () => sfx.boardRev()], [2.79, () => ride(15)], [3, () => sfx.boardRev()]];
    const changes = gestures.map(([at, action]) => audio.suspend(at).then(() => { action(); return audio.resume(); }));
    const [rendered] = await Promise.all([audio.startRendering(), ...changes]);
    const data = rendered.getChannelData(0);
    const peak = (a,b) => data.subarray(a*rate,b*rate).reduce((v,x) => Math.max(v,Math.abs(x)),0);
    const pcm = new Int16Array(save ? data.length : 0);
    for(let i=0;i<pcm.length;i++) pcm[i]=Math.round(data[i]*32767);
    return { peak:peak(0,3.4), tap:peak(.12,.3), held:peak(1.8,2.24), quiet:Math.max(peak(0,.09),peak(.44,.64),peak(2.37,2.56),peak(3.12,3.4)),
      pcm: save ? Array.from(pcm) : null, rate };
  }, !!process.env.RAX_BOARD_AUDITION);
  assert(rev.tap > .035 && rev.held > .09 && rev.peak < .35);
  assert.equal(rev.quiet, 0, 'mount, release, lip airs and dismount are silent outside the envelope');
  if (rev.pcm) {
    const bytes = Buffer.alloc(44 + rev.pcm.length * 2);
    bytes.write('RIFF',0); bytes.writeUInt32LE(bytes.length-8,4); bytes.write('WAVEfmt ',8);
    bytes.writeUInt32LE(16,16); bytes.writeUInt16LE(1,20); bytes.writeUInt16LE(1,22);
    bytes.writeUInt32LE(rev.rate,24); bytes.writeUInt32LE(rev.rate*2,28);
    bytes.writeUInt16LE(2,32); bytes.writeUInt16LE(16,34); bytes.write('data',36);
    bytes.writeUInt32LE(bytes.length-44,40); rev.pcm.forEach((x,i)=>bytes.writeInt16LE(x,44+i*2));
    await writeFile(process.env.RAX_BOARD_AUDITION,bytes);
  }
  console.log('sampled board rev', {peak:rev.peak,tap:rev.tap,held:rev.held,quiet:rev.quiet});
  // The ring travels out from each impact, stays local to the correct
  // side of the room and finishes even if there is no further snapshot.
  const rings=await page.evaluate(async()=>{
    const {Sfx}=await import('/sfx.mjs');
    const hz=48000;
    const render=async (x,rate=1)=>{
      const fx=new Sfx(), audio=new OfflineAudioContext(2,2*hz,hz);
      fx.audio=audio; fx.output=audio.destination; fx.rate=rate;
      const at={x,y:0,z:-4};
      fx.rocketResonance(at,fx.positionedOutput(at,10));
      const buffer=await audio.startRendering();
      const l=buffer.getChannelData(0), r=buffer.getChannelData(1);
      const rms=(s,a,b)=>Math.sqrt(s.subarray(a*hz,b*hz).reduce((v,n)=>v+n*n,0)/((b-a)*hz));
      const width=l.map((v,i)=>v-r[i]);
      return {l:rms(l,.04,.28),r:rms(r,.04,.28),spread:rms(width,.16,.52),
        after:rms(l,1,1.3),quiet:rms(l,1.9,2)+rms(r,1.9,2),
        peak:l.reduce((v,n,i)=>Math.max(v,Math.abs(n),Math.abs(r[i])),0)};
    };
    return [await render(-5),await render(5),await render(0),await render(-5,.5)];
  });
  console.log('rocket resonance',rings);
  const [west,east,straight,slowed]=rings;
  assert(west.l>west.r && east.r>east.l);
  assert(straight.spread>.001 && straight.after===0);
  assert(slowed.after>.001);
  for (const fx of rings) assert(fx.quiet===0 && fx.peak<.45 && fx.peak>.02);
} finally { await browser?.close(); server.close(); }
