// Run with RAX_CHROME_CHANNEL=chrome node rax/test/pair-code-browser.mjs.
// A local screen and a simulated phone, using real Web Audio and HUD pixels.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { writeFileSync } from 'node:fs';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';
import { PAIR_SLOT } from '../pair-voice.mjs';

const app = createRaxServer({ guests:false, guestPlay:true, oneRoom:true, listHandles:async()=>[] });
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const channel = process.env.RAX_CHROME_CHANNEL;
  browser = await chromium.launch({channel, args:['--enable-unsafe-swiftshader', '--autoplay-policy=no-user-gesture-required',
    ...(channel && process.platform==='linux' ? ['--enable-gpu','--use-angle=gl'] : [])]});
  const page = await browser.newPage({viewport:{width:640,height:360},reducedMotion:'reduce'});
  const errors = [], loads = [];
  let address;
  page.on('pageerror', e=>errors.push(e.message));
  page.on('console', m=>{ if (/rax frame|validation error|invalid shader/i.test(m.text())) errors.push(m.text().slice(0,500)); });
  page.on('request', r=>{ if (r.url().includes('pair-voice.mp3')) loads.push(new URL(r.url()).pathname); });
  page.on('websocket', socket=>socket.on('framereceived', ({payload})=>{
    if (typeof payload !== 'string' || !payload.includes('"pair"')) return;
    const data = JSON.parse(payload);
    if (data.type==='pair' && data.address) address = data.address;
  }));
  await page.addInitScript(()=>{
    window.pad={connected:true,id:'Xbox Wireless Controller',index:0,mapping:'standard',
      axes:[0,0,0,0],buttons:Array.from({length:17},()=>({pressed:false,value:0}))};
    Object.defineProperty(navigator,'getGamepads',{value:()=>[pad]});
  });
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/?console=ff1&debug&gl&grain=0');
  await page.waitForFunction(()=>window.raxDebug?.().guestCodeReady && window.raxSfx);
  await page.evaluate(()=>{
    const game=document.querySelector('#game');
    game.setAttribute('data-inspect-hud','');
    window.card=()=>game.raxStats.hudRegions?.find(r=>r.id==='pair-code');
    window.calls=[];
    const speak=raxSfx.speech.bind(raxSfx);
    raxSfx.speech=(buffer,at,options)=>{
      const v=speak(buffer,at,options);
      if (v && options?.spatial===false) calls.push({v,buffer,volume:options.volume});
      return v;
    };
  });
  await page.waitForFunction(()=>document.querySelector('#game').raxStats.hudRegions?.some(r=>r.id==='guest-start'));
  assert.deepEqual(loads, [], 'the idle QR is silent');
  assert.equal((await app.pairing.locate(address,null,'phone')).status,200);
  await page.waitForFunction(()=>card() && calls.length===1 && calls[0].v.time()>.1);
  assert.equal(await page.evaluate(()=>calls[0].buffer.duration),4*PAIR_SLOT);
  const room = app.rooms.get(STAGE), [screen] = room.sessions.values();
  const send = data=>room.send(screen.ws,{type:'pair',code:'local-screen',address:'1234',number:'0765',ttl:60000,...data});
  const capture = async name=>{
    const pixels=await page.screenshot();
    if (process.env.RAX_TITLE_CAPTURE) writeFileSync(process.env.RAX_TITLE_CAPTURE+name+'.png',pixels);
    return PNG.sync.read(pixels);
  };
  await capture('digits');
  send({userCode:'AAQZ-0129'});
  await page.waitForFunction(()=>card() && calls.length===2 && calls[1].v.time()>.1);
  assert.equal(await page.evaluate(()=>calls[0].v.time()),-1,'a new code immediately stops the digits');
  assert.equal(await page.evaluate(()=>calls[1].buffer.duration),9*PAIR_SLOT);
  assert.ok(await page.evaluate(()=>calls[1].volume>0 && calls[1].volume<.3));
  // Sample the top of each cell and the first row of ink, independently of
  // the audio code. These pixels distinguish repeated letters and the dash.
  const {rect,grid}=await page.evaluate(()=>({rect:card(),grid:document.querySelector('#game').raxStats.grid}));
  const check=async(name,index)=>{
    const shot=await capture(name);
    const pixel=(x,y)=>{
      const col=Math.floor((rect.x+x)*shot.width/grid.width);
      const row=Math.floor((rect.y+y)*shot.height/grid.height);
      return shot.data.readUIntBE(4*(row*shot.width+col),3);
    };
    const step=(rect.w-16)/9;
    for (let i=0;i<9;i++) {
      const x=8+i*step;
      assert.equal(pixel(x+2,19),i===index?0xffe566:0x140d23,name+' background '+i);
      if (i!==4 && i!==6) assert.equal(pixel(x+step*.43,24),
        i===index?0x140d23:i<4?0xbaffed:0xffdbf0,name+' ink '+i);
    }
  };
  await check('first',0);
  await page.waitForFunction(slot=>calls[1].v.time()>slot+.08,PAIR_SLOT);
  await check('second',1);
  await page.evaluate(async()=>{
    for (const pressed of [true,false]) {
      Object.assign(pad.buttons[9],{pressed,value:Number(pressed)});
      await new Promise(resolve=>requestAnimationFrame(()=>requestAnimationFrame(resolve)));
    }
  });
  assert.ok(screen.seat<0 && !screen.trial,'Start cannot interrupt a confirmation');
  await page.waitForFunction(slot=>calls[1].v.time()>slot*4+.08,PAIR_SLOT);
  await check('pause',-1);
  await page.waitForFunction(slot=>calls[1].v.time()>slot*5+.08,PAIR_SLOT);
  await check('resumed',5);
  await page.setViewportSize({width:320,height:360});
  await page.waitForFunction(()=>card() && document.querySelector('#game').raxStats.grid.width<=320);
  await capture('split');
  await page.waitForFunction(()=>calls.length===3 && calls[2].v.time()>.05);
  assert.ok(await page.evaluate(()=>calls[2].v.began-calls[1].v.began>=calls[1].buffer.duration+4));
  await page.evaluate(()=>{
    Object.defineProperty(document,'hidden',{configurable:true, value:true});
    document.dispatchEvent(new Event('visibilitychange'));
  });
  assert.equal(await page.evaluate(()=>calls[2].v.time()),-1);
  await page.evaluate(()=>{
    delete document.hidden;
    document.dispatchEvent(new Event('visibilitychange'));
  });
  await page.waitForFunction(()=>calls.length===4 && calls[3].v.time()>.05);
  assert.deepEqual(loads,['/sounds/pair-voice.mp3']);
  send({error:'gone'});
  await page.waitForFunction(()=>!card() && calls[3].v.time()===-1);
  assert.deepEqual(errors,[]);
  console.log('A local screen spoke both codes, paused, repeated, and stopped on dismissal.');
} finally {
  await browser?.close();
  await app.close();
}
