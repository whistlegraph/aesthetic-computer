// A player walks up to the real stone, fires and restarts the same sandbox.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';
import { OSKIE_PANEL } from '../bowl-walk.mjs';
import { faceStone, gameGlass } from './stone-player.mjs';
import { wideScreen } from '../pieces/oskie-panel.mjs';
import { gardenPlayer, probeGarden } from './oskie-probe.mjs';

const app=createRaxServer(gardenPlayer);
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const base='http://127.0.0.1:'+app.server.address().port;
  const channel=process.env.RAX_CHROME_CHANNEL || undefined;
  browser=await chromium.launch({channel,args:['--enable-unsafe-swiftshader','--autoplay-policy=no-user-gesture-required',
    ...(channel && process.platform==='linux' ? ['--use-angle=gl','--ignore-gpu-blocklist'] : []),
    '--host-resolver-rules=MAP * ~NOTFOUND, EXCLUDE 127.0.0.1']});
  const p=await browser.newPage({viewport:{width:880,height:660},hasTouch:true});
  if (process.env.RAX_COP_SOFT) await p.route('**/lens-host-gl.mjs*',route=>route.abort());
  const errors=[];
  p.on('pageerror',e=>{errors.push(e.message);console.warn(e.stack?.slice(0,316));});
  p.on('console',m=>{if(m.text().startsWith('Oskie panel:')) {errors.push(m.text());console.warn(m.text());}});
  await p.addInitScript(probeGarden);
  await p.addInitScript(()=>{
    if (window!==top || location.protocol!=='http:') return;
    sessionStorage.setItem('ac-density','3');
    window.pad={id:'Xbox Wireless Controller',mapping:'standard',connected:true,index:0,
      axes:[0,0,0,0],buttons:Array.from({length:17},()=>({pressed:false,value:0}))};
    Object.defineProperty(navigator,'getGamepads',{value:()=>[pad]});
    window.color=(x,y,r,g,b)=>window.gamePixels && [r,g,b].every((v,i)=>gamePixels[4*(y*256+x)+i]===v);
  });
  const shot=async name=>{
    if (process.env.ART_CAPTURE) await p.screenshot({path:process.env.ART_CAPTURE+'.'+name+'.png'});
  };
  const wait=(fn,timeout=30000)=>p.waitForFunction(fn,null,{timeout,polling:60});
  const docked=()=>wait(()=>window.raxDebug?.().dock?.t===1 && raxDebug().inside?.id==='oskie-panel' && gameFrames>=2);
  const point=async(x,y)=>{
    const {left,top,dx,dy}=await gameGlass(p);
    return {x:left+x*dx,y:top+y*dy};
  };
  if (process.env.RAX_ISLAND) {
    await p.goto(base+'/~island-crisis?debug&gl=1');
    await docked();
    await wait(()=>gameFrames>8);
    // The title's two red and yellow rows cover the middle of the frame.
    // Check that the game has entered the hall, not just animated the menu.
    const redLetters=()=>p.evaluate(({width:w,height:h})=>{
      let red=0;
      for (let y=Math.round(h*.32);y<h*.67;y++) for(let x=w/8;x<w*7/8;x++) {
        const i=(y*w+x)*4;
        if (gamePixels[i]>160 && gamePixels[i]-gamePixels[i+1]>80) red++;
      }
      return red;
    },wideScreen);
    const menu=await redLetters();
    await shot('title');
    const frame=await (await p.locator('iframe[title="island-crisis"]').elementHandle()).contentFrame();
    await frame.evaluate(()=>{
      window.seen=[];
      for (const type of ['keydown','keyup','pointerdown','pointerup']) addEventListener(type,e=>{
        seen.push([type,e.code,e.clientX,e.clientY]);
      });
    });
    const before=await p.evaluate(()=>gameFrames);
    await p.keyboard.down('Enter');
    await wait(()=>gameKeys.includes('Enter'));
    await p.keyboard.up('Enter');
    await p.waitForFunction(n=>gameFrames>n+25,before);
    await shot('enter');
    assert.ok(menu>80 && await redLetters()<menu*.5,'Start opened the hall');
    assert.deepEqual(await frame.evaluate(()=>seen.slice(0,2).map(a=>a.slice(0,2))),[['keydown','Enter'],['keyup','Enter']]);
    assert.ok(await frame.evaluate(()=>document.hasFocus()));
    const aim=await point(wideScreen.x+wideScreen.width/2,wideScreen.y+wideScreen.height/2);
    await p.mouse.click(aim.x,aim.y);
    await frame.waitForFunction(()=>seen.some(e=>e[0]==='pointerup'),null,{polling:50,timeout:5000});
    const [,,x,y]=await frame.evaluate(()=>seen.find(e=>e[0]==='pointerdown'));
    assert.ok(Math.abs(x-960)<50 && Math.abs(y-540)<50,JSON.stringify({x,y}));
    await p.evaluate(()=>{pad.axes[2]=.65;pad.buttons[7]={pressed:true,value:1};});
    await frame.waitForFunction(()=>navigator.getGamepads()[0]?.buttons[7].pressed && navigator.getGamepads()[0].axes[2]>.35,null,{polling:50,timeout:5000});
    await shot('play');
    assert.equal(await p.evaluate(()=>raxDebug().room),STAGE);
    assert.equal(await p.locator('iframe[title="island-crisis"]').getAttribute('sandbox'),'allow-scripts');
    assert.deepEqual(errors,[]);
    console.log('Island Crisis plays in the shared stone sandbox.');
  } else {
    await p.goto(base+'/~cop?debug&gl=1');
    await docked();
    await p.keyboard.press('Escape');
    await wait(()=>!raxDebug().dock);
    await faceStone(app,p,OSKIE_PANEL);
    await wait(()=>raxDebug().focus==='panel:oskie-panel' && window.gameFrames>0);
    await shot('wall');
    await p.keyboard.press('f');
    await docked();
    assert.equal(await p.locator('iframe[title="COP"]').getAttribute('sandbox'),'allow-scripts');
    await shot('title');
    const start=await point(125,164);
    await p.mouse.click(start.x,start.y);
    await wait(()=>color(100,43,255,62,103));
    assert.equal(await p.evaluate(()=>raxDebug().locked),false);
    const aim=await point(115,110);
    await p.mouse.move(aim.x,aim.y);
    await p.mouse.down();
    await wait(()=>gamePointer.down);
    await wait(()=>color(144,33,65,250,239),8000).catch(async e=>{
      await shot('miss');
      console.error(await p.evaluate(()=>({pointer:gamePointer,steps:gameSteps,ticks:gameTicks,frame:document.querySelector('#game').raxStats.screenFrame})));
      throw e;
    });
    await p.mouse.up();
    await wait(()=>!gamePointer.down);
    await shot('hit');
    const touch=await p.context().newCDPSession(p);
    await touch.send('Input.dispatchTouchEvent',{type:'touchStart',touchPoints:[await point(163,98)]});
    await wait(()=>gamePointer.down && gamePointer.x>600);
    await touch.send('Input.dispatchTouchEvent',{type:'touchMove',touchPoints:[await point(86,85)]});
    await wait(()=>gamePointer.down && gamePointer.x<440);
    await touch.send('Input.dispatchTouchEvent',{type:'touchEnd',touchPoints:[]});
    await wait(()=>!gamePointer.down);
    await touch.detach();
    await p.keyboard.down('ArrowRight');
    await p.keyboard.down('Space');
    await wait(()=>gameKeys.includes('Space') && gameKeys.includes('ArrowRight'));
    await p.keyboard.up('Space');
    await p.keyboard.up('ArrowRight');
    await p.evaluate(()=>{pad.axes[0]=-.56;pad.buttons[7]={pressed:true,value:1};});
    await wait(()=>gameInput?.down.includes('RightTrigger') && gameInput.leftX<-.2);
    await p.evaluate(()=>{pad.axes.fill(0);pad.buttons[7]={pressed:false,value:0};});
    await wait(()=>!gameInput?.down.length);
    await shot('ride');
    await wait(()=>color(79,49,13,11,38) && color(75,156,255,222,96),240000);
    await shot('end');
    await p.keyboard.press('Space');
    await wait(()=>color(100,43,255,62,103));
    await p.keyboard.press('Escape');
    await wait(()=>!raxDebug().dock);
    await p.goto(base+'/~cop?debug&gl=1');
    await docked();
    assert.equal(await p.evaluate(()=>raxDebug().room),STAGE);
    assert.equal(await p.locator('iframe[title="COP"]').count(),1);
    assert.deepEqual(errors,[]);
    console.log('COP walk-up, scoped iframe, mouse, touch, keyboard, RT, finish, replay, exit and direct entry passed.');
  }
} finally {
  await browser?.close();
  await app.close();
}
