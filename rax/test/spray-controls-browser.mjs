import assert from 'node:assert/strict';
import {once} from 'node:events';
import {setTimeout as delay} from 'node:timers/promises';
import {chromium} from 'playwright';
import {createRaxServer} from '../server.mjs';
import {STAGE,CFG} from '../world.mjs';
import {SEA_PERIOD} from '../bowl-ship.mjs';
import {join} from 'node:path';

const app=createRaxServer({guests:true,listHandles:async()=>['tester'],
  verifyIdentity:async token=>({handle:token,sub:'account:'+token})});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  browser=await chromium.launch({args:['--disable-webgl','--host-resolver-rules=MAP * ~NOTFOUND, EXCLUDE 127.0.0.1']});
  const p=await browser.newPage({viewport:{width:800,height:480},hasTouch:true});
  const errors=[];
  p.on('pageerror',e=>{ errors.push(e.message); console.error(e.stack?.slice(0,330)); });
  await p.addInitScript(()=>{
    window.acTOKEN='tester';
    Object.defineProperty(navigator,'gpu',{value:undefined});
    window.pad={connected:true,index:0,id:'Xbox Wireless Controller',mapping:'standard',
      axes:[0,0,0,0],buttons:Array.from({length:17},()=>({pressed:false,value:0}))};
    Object.defineProperty(navigator,'getGamepads',{value:()=>[window.pad]});
  });
  const setPad=(i,value)=>p.evaluate(([i,value])=>{
    Object.assign(pad.buttons[i],{value,pressed:!!value});
  },[i,value]);
  const shot=async name=>{
    if (process.env.RAX_BOWL_CAPTURE) await p.screenshot({path:join(process.env.RAX_BOWL_CAPTURE,name+'.png')});
  };
  await p.goto('http://127.0.0.1:'+app.server.address().port+'/?debug');
  await p.waitForFunction(()=>window.raxDebug?.().seat>=0 && raxDebug().orbitMix===0);
  const seat=await p.evaluate(()=>raxDebug().seat);
  const m=app.rooms.get(STAGE).match;
  m.now=()=>Date.UTC(2026,11,13)+(SEA_PERIOD+75)*1000;
  m.washAshore(0,m.now()/1000);
  const can=[...m.items.values()].find(i=>i.kind==='spraypaint');
  can.holder=seat;
  can.sprayColor=0xff0088;
  Object.assign(m.seats[seat].player,{x:0,y:CFG.eyeHeight,z:-6,vy:0,vx:0,vz:0,yaw:0,skyEntry:false,onGround:true});
  await p.waitForFunction(()=>document.querySelector('#game').raxStats.spray);
  const wait=async (test,what)=>{
    for (let i=0;i<110 && !test();i++) await delay(50);
    assert.ok(test(),what+' '+JSON.stringify({tip:can.sprayTip,holder:can.holder,errors}));
  };
  await p.evaluate(()=>rax.look({yaw:0,pitch:20}));
  await p.mouse.move(400,240);
  await p.mouse.down({button:'right'});
  await p.mouse.wheel(0,-100);
  await p.keyboard.press('ArrowRight');
  await shot('adjust');
  await p.mouse.down({button:'left'});
  await wait(()=>can.sprayTip?.size===1 && can.sprayTip.fan===1,'right button, wheel and arrow');
  await wait(()=>can.sprayTip?.arc?.paint,'ballistic aim');
  await shot('nozzle');
  await p.mouse.up({button:'left'});
  await wait(()=>!can.sprayTip,'left release while aiming');
  await p.mouse.up({button:'right'});
  assert.equal(await p.evaluate(()=>raxDebug().locked),false);
  await wait(()=>m.bowlPaint.tiles.size>0 && !can.sprayTip,'land after release');
  await p.evaluate(()=>rax.look({yaw:0,pitch:-30}));
  await p.keyboard.down('KeyZ');
  await p.keyboard.press('ArrowDown');
  await p.keyboard.press('ArrowRight');
  await p.keyboard.down('KeyF');
  await wait(()=>can.sprayTip?.fan===2 && !can.sprayTip.size && !can.sprayTip.air,'keyboard cap');
  await shot('fan');
  await p.keyboard.up('KeyF');
  await p.keyboard.up('KeyZ');
  await setPad(6,1);
  await delay(180);
  await setPad(12,1);
  await setPad(15,1);
  await delay(220);
  await setPad(12,0);
  await setPad(15,0);
  await setPad(7,1);
  await wait(()=>can.sprayTip?.fan===3 && can.sprayTip.size===1,'LT + D-pad');
  await setPad(7,0);
  await setPad(6,0);
  await wait(()=>!can.sprayTip,'release RT');
  const cdp=await p.context().newCDPSession(p);
  const touch=(type,touchPoints)=>cdp.send('Input.dispatchTouchEvent',{type,touchPoints});
  const first={id:1,x:310,y:280}, second={id:2,x:540,y:340};
  await touch('touchStart',[first]);
  await wait(()=>!!can.sprayTip,'first finger paints');
  await touch('touchStart',[first,second]);
  await touch('touchMove',[first,{...second,x:590}]);
  await wait(()=>can.sprayTip?.fan===4,'second finger turns');
  await touch('touchMove',[first,{...second,x:590,y:290}]);
  await wait(()=>can.sprayTip?.size===2,'second finger widens');
  await touch('touchEnd',[]);
  await wait(()=>!can.sprayTip,'finger release');
  assert.equal(can.holder,seat);
  assert.deepEqual(errors,[]);
  console.log('Nozzle, size, delayed paint, keyboard, mouse, controller and two-finger controls passed.');
} finally {
  await browser?.close();
  await app.close();
}
