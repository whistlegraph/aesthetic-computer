import assert from 'node:assert/strict';
import {once} from 'node:events';
import {mkdtemp, rm} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import {chromium} from 'playwright';
import {createRaxServer} from '../server.mjs';
import {STAGE} from '../world.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-tablet-controls-'));
const app = createRaxServer({stateDir:dir, guests:false, listHandles:async()=>[]});
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({args:['--autoplay-policy=no-user-gesture-required']});
  const page = await browser.newPage({viewport:{width:800,height:480}});
  page.setDefaultTimeout(12000);
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  await page.addInitScript(() => {
    Object.defineProperty(navigator,'webdriver',{value:false});
    sessionStorage.setItem('ac-density','2.5');
    const pad = window.pad = {id:'8BitDo Ultimate 2 Wireless (Vendor: 2dc8 Product: 6012)',mapping:'',connected:true,index:0,
      axes:Array(8).fill(0), buttons:Array.from({length:24},()=>({pressed:false,value:0}))};
    Object.defineProperty(navigator,'getGamepads',{value:()=>[pad]});
  });
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/?debug&room='+STAGE);
  await page.waitForFunction(()=>window.rax?.state().connected && window.raxDebug?.().panels);
  const width = () => page.locator('#game').evaluate(c=>c.width);
  const initial = await width();
  await page.evaluate(()=>{pad.buttons[10]={value:1,pressed:true};pad.axes[7]=-1;});
  await page.waitForFunction(w=>document.querySelector('#game').width>w,initial);
  await page.evaluate(()=>{pad.axes[7]=1;});
  await page.waitForFunction(w=>document.querySelector('#game').width===w,initial);
  await page.evaluate(()=>{pad.axes[7]=0;pad.buttons[10]={value:0,pressed:false};});
  console.log('Select and D-pad changed the actual drawing buffer in both directions.');
  const panels=await page.evaluate(()=>raxDebug().panels);
  for(const id of ['bowl-ada','ac-stample','bowl-groove']) assert.ok(!panels.includes(id));
  assert.deepEqual(await page.evaluate(()=>performance.getEntriesByType('resource').filter(r=>/silver-room|bowl-groove|tablet-voice/.test(r.name)).map(r=>r.name)),[]);
  await page.mouse.dblclick(120,95);
  await page.waitForFunction(()=>document.pointerLockElement?.id==='game' && !raxDebug().freeCursor);
  const notes=await page.evaluate(async()=>{
    const rate=48000,ctx=new OfflineAudioContext(1,rate*1.2,rate);
    await ctx.audioWorklet.addModule(new URL('./tablet-voice.mjs',location.href));
    const voice=new AudioWorkletNode(ctx,'rax-tablet-voice',{numberOfInputs:0,outputChannelCount:[1]});
    voice.connect(ctx.destination);
    const pcm=Float32Array.from({length:rate*2},(_,i)=>i>=.42*rate && i<.58*rate ? 0 : .5*Math.sin(i*220*Math.PI*2/rate));
    voice.port.postMessage({type:'seek',at:0,offset:0,octaves:1,pcm,hz:rate},[pcm.buffer]);
    const pause=ctx.suspend(.6), finished=ctx.startRendering();
    await pause;voice.port.postMessage({type:'release'});await ctx.resume();
    const samples=(await finished).getChannelData(0);
    function crossings(start){
      let count=0;const first=Math.floor(start*rate),end=first+rate/4;
      for(let i=first;i<end;i++)if(samples[i]<=0 && samples[i+1]>0)count++;
      return 4*count;
    }
    let gap=0;
    for(let i=Math.floor(.49*rate);i<.53*rate;i++)gap=Math.max(gap,Math.abs(samples[i]));
    return [crossings(.15),crossings(.93),gap];
  });
  assert.ok(Math.abs(notes[0]-440)<10 && Math.abs(notes[1]-220)<6 && notes[2]<.01,notes.join(' / '));
  console.log('Rendered frequencies (Hz)',notes.slice(0,2),'peak during original timed rest',notes[2]);
  assert.deepEqual(errors,[]);
} finally {
  await browser?.close();await app.close();await rm(dir,{recursive:true,force:true});
}
