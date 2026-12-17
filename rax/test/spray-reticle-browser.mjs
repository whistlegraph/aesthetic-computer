// Read the actual HUD pixels in Chrome, including a moving touch on an odd grid.
import assert from 'node:assert/strict';
import {once} from 'node:events';
import {existsSync} from 'node:fs';
import {mkdtemp,rm} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import {chromium} from 'playwright';
import {PNG} from 'pngjs';
import {createRaxServer} from '../server.mjs';
import {STAGE} from '../world.mjs';
import {SEA_PERIOD} from '../bowl-ship.mjs';

const stateDir=await mkdtemp(join(tmpdir(),'rax-spray-reticle-'));
const app=createRaxServer({stateDir,guests:true,listHandles:async()=>['tester'],
  verifyIdentity:async token=>({handle:token,sub:'account:'+token})});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  browser=await chromium.launch({
    channel:existsSync('/usr/bin/google-chrome') || existsSync('/Applications/Google Chrome.app') ? 'chrome' : undefined,
    args:['--enable-unsafe-webgpu','--use-angle=gl','--ignore-gpu-blocklist']});
  const page=await browser.newPage({viewport:{width:642,height:402},hasTouch:true});
  const errors=[];
  page.on('pageerror',e=>errors.push(e.message));
  await page.addInitScript(()=>{window.acTOKEN='tester';});
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/?debug');
  await page.waitForFunction(()=>window.raxDebug?.().seat>=0 && raxDebug().orbitMix===0);
  const seat=await page.evaluate(()=>raxDebug().seat);
  const m=app.rooms.get(STAGE).match;
  m.now=()=>Date.UTC(2026,11,13)+(SEA_PERIOD+75)*1000;
  m.washAshore(0,m.now()/1000);
  const can=[...m.items.values()].find(i=>i.kind==='spraypaint');
  can.holder=seat;
  await page.waitForFunction(()=>document.querySelector('#game').raxStats.spray);
  const check=async (name,x,y,visible=true)=>{
    const {width,height,w,h}=await page.evaluate(()=>{
      const canvas=document.querySelector('#game');
      return {...canvas.raxStats.grid,w:canvas.clientWidth,h:canvas.clientHeight};
    });
    const png=PNG.sync.read(await page.screenshot({path:process.env.RAX_BOWL_CAPTURE &&
      join(process.env.RAX_BOWL_CAPTURE,name+'.png')}));
    const cx=Math.floor(x==null ? width/2 : x*width/w);
    const cy=Math.floor(y==null ? height/2 : y*height/h);
    const pixel=(dx,dy)=>{
      const px=Math.floor((cx+dx+.5)*w/width),py=Math.floor((cy+dy+.5)*h/height);
      return png.data.readUInt32BE((py*png.width+px)*4)>>>8;
    };
    const color=can.sprayColor, point=color===0 ? 0 : 0xffffff;
    const directions=[[1,0],[-1,0],[0,1],[0,-1]];
    // Sample eight arcs independently of the draw routine, leaving the
    // four contrasting compass points out of the paint-colour check.
    const radius=[8,9,10,11,12].find(r=>directions.every(([dx,dy])=>
      [-1,1].every(side=>[1,2,3,4].every(i=>{
        const j=Math.round(Math.sqrt(r*r-i*i));
        return pixel(dx*j+dy*i*side,dy*j+dx*i*side)===color;
      }))));
    if (!visible) return assert.equal(radius,undefined,'drop removes the sight');
    assert.ok(radius,name+' has a circular outline');
    assert.equal(pixel(0,0),point,'aim point');
    return radius;
  };
  await page.evaluate(()=>rax.look({yaw:0,pitch:60}));
  const idle=await check('ready');
  assert.equal(idle,8);
  await page.keyboard.down('KeyF');
  await page.waitForFunction(()=>document.querySelector('#game').raxStats.aerosol>0);
  assert.ok(await check('air')>idle,'spraying opens the sight');
  assert.ok(can.sprayTip?.air,'the sight stays on screen without a surface');
  await page.keyboard.up('KeyF');
  await page.evaluate(()=>rax.look({yaw:0,pitch:-48}));
  await page.waitForFunction(()=>!document.querySelector('#game').raxStats.aerosol);
  const session=await page.context().newCDPSession(page);
  const touch=(type,x,y)=>session.send('Input.dispatchTouchEvent',{type,touchPoints:x==null ? [] : [{x,y}]});
  await touch('touchStart',234,164);
  await page.waitForFunction(()=>document.querySelector('#game').raxStats.aerosol>0);
  await check('stroke',234,164);
  await touch('touchMove',408,258);
  await check('drag',408,258);
  await touch('touchEnd');
  await page.waitForFunction(()=>!document.querySelector('#game').raxStats.aerosol);
  assert.equal(await check('release'),idle);
  for (const color of [0,0xffffff]) {
    can.sprayColor=color;
    await page.waitForTimeout(350);
    await check(color ? 'white' : 'black');
  }
  // Keep the can out of reach while Chrome reads the next frame.
  m.release(can,m.seats[seat].player,0,0);
  can.cool[seat]=Infinity;
  await page.waitForFunction(()=>!document.querySelector('#game').raxStats.spray);
  await check('drop',null,null,false);
  assert.deepEqual(errors,[]);
  console.log('The spray sight tracks touch, returns to centre and disappears on drop.');
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir,{recursive:true,force:true});
}
