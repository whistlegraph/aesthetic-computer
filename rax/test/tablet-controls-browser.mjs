import assert from 'node:assert/strict';
import {once} from 'node:events';
import {mkdtemp, rm} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import {chromium} from 'playwright';
import {createRaxServer} from '../server.mjs';
import {tabletFace} from '../bowl-tablet.mjs';
import {dockPose} from '../dock.mjs';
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
    localStorage.setItem('ac-density','2.5');
    const pad = window.pad = {id:'8BitDo Ultimate 2 Wireless (Vendor: 2dc8 Product: 6012)',mapping:'',connected:true,index:0,
      axes:Array(8).fill(0), buttons:Array.from({length:24},()=>({pressed:false,value:0}))};
    Object.defineProperty(navigator,'getGamepads',{value:()=>[pad]});
    window.offsets = [];window.bendRate=1;window.tabletDSP=false;
    const NativeWorklet=window.AudioWorkletNode;
    window.AudioWorkletNode=class extends NativeWorklet {
      constructor(context,name,options){
        super(context,name,options);
        if(name!=='rax-tablet-voice')return;
        window.tabletDSP=true;
        const send=this.port.postMessage.bind(this.port);
        this.port.postMessage=(m,...args)=>{
          if(m.type==='seek')offsets.push(m.offset);
          if(m.type==='seek'||m.type==='bend')window.bendRate=2**m.octaves;
          if(m.type==='release')window.bendRate=1;
          return send(m,...args);
        };
      }
    };
    const start = AudioBufferSourceNode.prototype.start;
    AudioBufferSourceNode.prototype.start = function(...args) {
      if (this.loop && this.buffer?.duration === 8) {offsets.push(args[1]);}
      return start.apply(this,args);
    };
  });
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/?debug&room='+STAGE);
  await page.waitForFunction(()=>window.raxDebug?.().panels.includes('bowl-ada'));
  const width = () => page.locator('#game').evaluate(c=>c.width);
  const initial = await width();
  await page.evaluate(()=>{pad.buttons[10]={value:1,pressed:true};pad.axes[7]=-1;});
  await page.waitForFunction(w=>document.querySelector('#game').width>w,initial);
  await page.evaluate(()=>{pad.axes[7]=1;});
  await page.waitForFunction(w=>document.querySelector('#game').width===w,initial);
  await page.evaluate(()=>{pad.axes[7]=0;pad.buttons[10]={value:0,pressed:false};});
  console.log('Select and D-pad changed the actual drawing buffer in both directions.');
  const at = dockPose(tabletFace,{sx:1,sy:1});
  await page.waitForFunction(at=>{raxLook(at);return raxDebug().focus==='panel:bowl-ada';},at);
  await page.keyboard.press('f');
  await page.waitForFunction(()=>raxDebug().dock?.id==='panel:bowl-ada' && raxDebug().dock.t===1);
  await page.evaluate(()=>raxSfx.wake());
  await page.waitForFunction(()=>tabletDSP && offsets.length>0);
  await page.waitForFunction(()=>raxDebug().freeCursor);
  await page.evaluate(()=>{pad.axes[2]=.9;pad.axes[4]=1;});
  await page.waitForFunction(()=>raxDebug().dock.cursor.x>145);
  await page.evaluate(()=>{pad.axes[2]=0;pad.axes[3]=-.75;});
  await page.waitForFunction(()=>bendRate>1.12);
  await page.evaluate(()=>{pad.axes[3]=0;pad.axes[4]=-1;});
  await page.waitForFunction(()=>bendRate===1);
  const before = await page.evaluate(()=>offsets.length);
  const point = (u,v) => page.evaluate(([f,u,v])=>{
    const a=f.pitch*Math.PI/180, up=(.5-v)*f.h;
    const p=raxProjector.project(f.x+(.5-u)*f.w,f.y+Math.cos(a)*up,f.z+Math.sin(a)*up);
    const r=document.getElementById('game').getBoundingClientRect();
    return [r.left+(1+p.x)*r.width/2,r.top+(1-p.y)*r.height/2];
  },[tabletFace,u,v]);
  await page.mouse.move(30,100);
  await page.waitForFunction(()=>raxDebug().pointerSource==='mouse');
  await page.mouse.move(...await point(.30,.63));
  const cursor=page.locator('canvas.surface-pointer');
  await cursor.waitFor({state:'visible'});
  const first=await cursor.boundingBox();
  await page.mouse.down();
  await page.mouse.move(...await point(.65,.63),{steps:8});
  await page.mouse.move(...await point(.65,.32),{steps:5});
  await page.waitForFunction(()=>bendRate>1.1);
  const bent=await cursor.boundingBox();
  assert.ok(bent.x>first.x+10 && bent.y<first.y-10);
  await page.mouse.up();
  await page.waitForFunction(()=>bendRate===1);
  await page.waitForFunction(n=>offsets.length>=n+3,before);
  const picks = await page.evaluate(n=>offsets.slice(n),before);
  assert.ok((picks.at(-1)-picks[0]+8)%8>.5);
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
  console.log('Focused the angled tablet with F, dragged across its tape, resumed at the selected offset, and double-clicked into mouse lock.');
} finally {
  await browser?.close();await app.close();await rm(dir,{recursive:true,force:true});
}
