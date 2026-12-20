// Render both ears without a speaker. RAX_SPATIAL_STRESS=1 also exercises
// the live mixer with the same moving listener and repeated effect bursts.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { readFile } from 'node:fs/promises';
import { createServer } from 'node:http';
import { chromium } from 'playwright';
import { SPATIAL } from '../spatial-audio.mjs';

const root = new URL('../../', import.meta.url);
const server = createServer(async (req, res) => {
  const file = new URL('.' + req.url, root);
  if (file.href.startsWith(root.href) && file.pathname.endsWith('.mjs')) {
    try {
      const bytes = await readFile(file);
      res.setHeader('Content-Type','text/javascript');
      return res.end(bytes);
    } catch { res.statusCode = 404; }
  }
  res.end('<!doctype html><title>Rax spatial audio</title>');
});
server.listen(0,'127.0.0.1');
await once(server,'listening');
let browser;
try {
  browser = await chromium.launch({ channel:process.env.RAX_CHROME_CHANNEL || undefined,
    args:['--mute-audio','--autoplay-policy=no-user-gesture-required'] });
  const page = await browser.newPage();
  const errors=[];
  page.on('pageerror', e=>errors.push(e.message));
  await page.goto('http://127.0.0.1:'+server.address().port);
  const ears = await page.evaluate(async () => {
    const { Sfx }=await import('/rax/sfx.mjs');
    const rate=48000, a=new OfflineAudioContext(2,3*rate,rate), sfx=new Sfx();
    sfx.audio=a;
    sfx.output=a.destination;
    Object.defineProperty(sfx,'ready',{value:true});
    const hit=x=>{
      for (const hz of [1500,2200]) sfx.voice(hz,.32,{place:{x,y:0,z:0},type:'sine',volume:.02});
    };
    hit(-3);
    const first=sfx.spatial.fixed[0].pan;
    const model=first.panningModel;
    const at=(t,fn)=>a.suspend(t).then(()=>{fn();return a.resume();});
    let reused, fallback;
    const steps=[
      at(1,()=>{hit(3);reused=sfx.spatial.fixed[0].pan===first && first.positionX.value===3;}),
      at(2,()=>{sfx.spatial.protect();hit(-3);fallback=sfx.spatial.fixed.find(s=>s.until>2).pan.panningModel;}),
    ];
    const render=await a.startRendering();
    await Promise.all(steps);
    const rms=(c,t,span=.4)=>{
      const data=render.getChannelData(c).subarray(t*rate,(t+span)*rate);
      return Math.sqrt(data.reduce((sum,x)=>sum+x*x,0)/data.length);
    };
    const levels=span=>[0,1,2].map(t=>[rms(0,t,span),rms(1,t,span)]);
    return {model,reused,fallback,attack:levels(.025),levels:levels(.4),pool:sfx.spatial.snapshot()};
  });
  console.log('Spatial rendering',ears);
  assert.equal(ears.model,'HRTF');
  assert.equal(ears.reused,true);
  assert.equal(ears.fallback,'equalpower');
  assert.ok(ears.pool.shared>=3);
  for (const phase of ['attack','levels']) {
    for (const [i,[l,r]] of ears[phase].entries()) {
      assert.ok(Number.isFinite(l+r) && (i===1 ? r > 1.15*l : l > 1.15*r), phase+' direction '+i);
    }
  }
  if (process.env.RAX_SPATIAL_STRESS) {
    const width=Number(process.env.RAX_SPATIAL_STRESS)===1 ? 8 : Number(process.env.RAX_SPATIAL_STRESS);
    assert.ok(Number.isInteger(width) && width>0 && width<=32);
    const result=await page.evaluate(async width=>{
      const { Sfx, SpatialTones }=await import('/rax/sfx.mjs');
      await import('/rax/smash-sfx.mjs');
      const s=new Sfx(), tones=new SpatialTones(s);
      s.loadScream=()=>{};
      await s.wake(); await s.protected;
      const point=i=>({x:Math.sin(i*2.39)*(3+i%10),z:Math.cos(i*2.39)*(3+i%10),y:1.6+(i%5-2)*.3});
      const steady=Array.from({length:6},(_,i)=>({...point(i),key:'note'+i,wave:'sine',frequency:()=>210+30*i,gain:()=>.012}));
      const sounds=[p=>s.landingBoom(p),p=>s.noodleBop(p),p=>s.noodleSwing(p),
        p=>s.hop(p),p=>s.balloonPop(p),p=>s.ricochet(.8,p)];
      let count=0, peak=0;
      const timer=setInterval(()=>{
        const t=s.audio.currentTime;
        s.frame();
        tones.update(steady,{x:0,y:1.65,z:0,fx:Math.sin(t),fy:0,fz:-Math.cos(t)},t);
        const mix=s.spatial.snapshot();
        peak=Math.max(peak,mix.hrtf+mix.moving);
      },16);
      const interval=setInterval(()=>{
        for(let i=0;i<width;i++) sounds[count%sounds.length](point(count++));
      },93);
      await new Promise(done=>setTimeout(done,12000));
      clearInterval(interval); clearInterval(timer);
      return {count,peak,...window.raxAudio()};
    },width);
    console.log('Spatial stress',result);
    assert.ok(result.count>50 && result.time>1 && result.state==='running');
    assert.equal(result.stopped,0);
    assert.ok(result.peak<=SPATIAL.effects+SPATIAL.moving);
    assert.ok(result.spatial.allocated<=SPATIAL.effects+SPATIAL.stereo);
    assert.ok(result.spatial.shared && result.spatial.reused);
  }
  assert.deepEqual(errors,[]);
} finally {
  await browser?.close();
  server.close();
}
