// A real Origin client walks off the stone. The room decides whether
// the hands held, while the page draws the meter and plays the voice.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { phoneInput } from './phone-input.mjs';
import { createRaxServer } from '../server.mjs';
import { CFG, HZ, STAGE } from '../world.mjs';
import { STONES, Obby, stoneAt } from '../obby.mjs';
import { playButtons, touchButtons } from '../touch.mjs';

const stateDir = await mkdtemp(join(tmpdir(), 'rax-obby-grip-'));
const capture = process.env.OBBY_CAPTURE;
const app = createRaxServer({stateDir,guests:true,debugClock:'film',listHandles:async()=>['tester'],
  verifyIdentity:async token=>({handle:token,sub:'account:'+token})});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const channel=process.env.RAX_CHROME_CHANNEL || undefined;
  const gpu=channel && process.platform==='linux' ? ['--enable-gpu','--use-angle=gl'] : [];
  browser = await chromium.launch({channel,
    args:['--enable-unsafe-swiftshader','--autoplay-policy=no-user-gesture-required',...gpu]});
  const page = await browser.newPage({viewport:capture ? {width:600,height:400} : {width:360,height:240},...phoneInput});
  const errors = [];
  page.on('pageerror', e=>{errors.push(e.message); console.error(e.stack);});
  await page.addInitScript(()=>{
    if (window!==window.top) return;
    window.acTOKEN='tester';
    localStorage.setItem('ac:fps-hud','1');
    localStorage.setItem('rax:debug-until',String(Date.now()+180000));
    const pad=window.pad={id:'Xbox Wireless Controller', mapping:'standard',connected:true,index:0,
      axes:[0,0,0,0],buttons:Array.from({length:17},()=>({pressed:false,value:0}))};
    Object.defineProperty(navigator,'getGamepads',{value:()=>[pad]});
  });
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/?debug&gl=1&grain=0&lens=0&fovea=0');
  await page.waitForFunction(()=>window.raxDebug?.().player && raxDebug().seat>=0);
  const {match}=app.rooms.get(STAGE);
  match.lastWash=null;
  match.now=()=>Date.UTC(2026,11,13);
  const index=await page.evaluate(()=>raxDebug().seat);
  const seat=match.seats[index];
  const until=async (condition,label,seconds=20)=>{
    for(let i=0;i<seconds*50;i++){
      if (condition(seat.player)) return;
      await delay(20);
    }
    const {x,y,z,vy,onGround,obbyGrip,obbyRide,alive}=seat.player;
    assert.fail(label+' '+JSON.stringify({x,y,z,vy,onGround,obbyGrip,obbyRide,alive,errors}));
  };
  const shot=async name=>{
    if(capture) await page.screenshot({path:join(capture,name+'.png')});
  };
  await page.keyboard.press('Shift+Backslash');
  await page.waitForFunction(()=>raxDebug().simulationRate===.5);
  await page.evaluate(()=>{
    document.querySelector('#game').setAttribute('data-inspect-hud','');
    window.raxStatsPanel(false);
    void raxSfx.wake();
    window.cues=[];
    for(const name of ['jump','doubleJump','catchRim','hop']) {
      const play=raxSfx[name].bind(raxSfx);
      raxSfx[name]=(...args)=>{ if (!args[0]) cues.push(name); return play(...args); };
    }
    const scream=raxSfx.fallScream.bind(raxSfx);
    window.yelped=false;
    raxSfx.fallScream=(...args)=>{
      const playing=scream(...args);
      if(raxSfx.screams?.get('own')?.yelp) window.yelped=true;
      return playing;
    };
  });
  match.obby=new Obby(match.tick-6*HZ);
  // Start on the court under the second flower. The server and client
  // must both stop the jump under the stone without sounding a landing.
  const court=async (x,z)=>{
    Object.assign(seat.player,{x,z,y:CFG.eyeHeight,vx:0,vy:0,vz:0,onGround:true,skyEntry:false});
    await page.waitForFunction(([x,z,eye])=>{
      const p=raxDebug().player;
      return p && Math.hypot(p.x-x,p.z-z,p.y-eye)<.1;
    },[x,z,CFG.eyeHeight]);
  };
  const second=match.walls.find(b=>b.obby===2);
  await court(second.x,second.z);
  let peak=0;
  await page.keyboard.press('Space');
  await until(p=>{
    peak=Math.max(peak,p.y);
    assert.ok(!p.obbyRide && !p.obbyGrip && p.y+.2<=second.yMin+.001);
    return peak>CFG.eyeHeight+.1 && p.onGround;
  },'bump underside and land on court');
  await page.waitForFunction(y=>Math.abs(raxDebug().player.y-y)<.01 && !raxDebug().obby.steps.length,CFG.eyeHeight);
  // Keep the camera parallel to the rim and strafe into it. The grip
  // starts on contact, before the first step can score or sound.
  const meter=visible=>document.querySelector('#game').raxStats.hudRegions?.some(r=>r.id==='obby-grip')===visible;
  const first=STONES[0], at=stoneAt(first,match.obby,match.tick);
  const radial=([x,z])=>x*first.nx+z*first.nz;
  const [x,z]=first.outline.reduce((a,b)=>radial(a)<radial(b)?a:b);
  const reach=Math.hypot(x,z), scale=1+.6/reach;
  await court(at.x+x*scale,at.z+z*scale);
  await page.evaluate(yaw=>{raxLook({yaw,pitch:0});cues.length=0;},Math.atan2(-x,-z)*180/Math.PI+90);
  await page.keyboard.down('d');
  await until(p=>p.obbyGrip?.n===1,'strafe into the first petal');
  await page.keyboard.up('d');
  await page.waitForFunction(meter,true);
  assert.deepEqual(match.snapshot().obby.steps,[]);
  assert.equal(await page.evaluate(()=>raxDebug().obby.steps.length),0);
  await page.waitForFunction(()=>raxDebug().obby?.springs?.[1]?.[1]===1);
  await shot('side-hang');
  await page.keyboard.down('Space');
  await until(p=>p.obbyRide?.[0]===1 && p.onGround,'pull up from the side');
  await page.keyboard.up('Space');
  await page.waitForFunction(meter,false);
  await page.waitForFunction(i=>raxDebug().obby?.steps.some(([s,n])=>s===i && n===1),index);
  assert.equal(match.obby.springs[1][1],1,'the climb moved the same weight onto the flower');
  assert.deepEqual(await page.evaluate(()=>cues.splice(0)),['catchRim','hop']);
  console.log('Bumped the underside, caught the flower sideways and pulled up for the first step');
  // Miss a moving shard from above without steering into it. The room
  // supplies the fall, the player sees the grip and pulls up with Jump.
  const shard=STONES[16], edge=stoneAt(shard,match.obby,match.tick+1);
  const [dx,dz]=shard.outline.reduce((a,b)=>Math.hypot(...a)>Math.hypot(...b)?a:b);
  const offset=1+.47/Math.hypot(dx,dz);
  Object.assign(seat.player,{x:edge.x+dx*offset,z:edge.z+dz*offset,y:edge.y+CFG.eyeHeight+.1,
    vx:0,vy:-12,vz:0,onGround:false,obbyRide:undefined,obbyGrip:undefined});
  await until(p=>p.obbyGrip?.n===shard.n && p.obbyGrip.age>=14,'catch a missed landing');
  await page.waitForFunction(meter,true);
  await page.waitForFunction(y=>Math.abs(raxDebug().player.y-y)<.15,seat.player.y);
  await shot('fall-hang');
  await page.keyboard.down('Space');
  await until(p=>p.onGround && p.obbyRide?.[0]===shard.n,'recover from a missed landing');
  await page.keyboard.up('Space');
  await page.waitForFunction(meter,false);
  await page.waitForFunction(([i,n])=>raxDebug().obby?.steps.some(([s,k])=>s===i && k===n),[index,shard.n]);
  console.log('Caught a moving shard while falling straight down and climbed back up');
  const place=n=>{
    const {x,y,z}=stoneAt(STONES[n-1],match.obby,match.tick);
    Object.assign(seat.player,{x,z,y:y+CFG.eyeHeight,vx:0,vy:0,vz:0,onGround:true,
      skyEntry:false,obbyRide:undefined,obbyGrip:undefined});
  };
  async function walk(n) {
    place(n);
    await until(p=>p.obbyRide?.[0]===n,'landing on '+n);
    await page.waitForFunction(([i,n])=>raxDebug().obby?.steps.some(([s,k])=>s===i && k===n),[index,n]);
    await page.evaluate(()=>{raxLook({yaw:0,pitch:0});cues.length=0;});
    await page.keyboard.down('w');
    await until(p=>p.obbyGrip?.n===n,'catch '+n);
    await page.keyboard.up('w');
    await until(p=>p.obbyGrip?.age>=17,'hanging');
    await page.waitForFunction(meter,true);
  }
  async function climb(n,button,label) {
    await walk(n);
    await shot(label+'-hang');
    await button(true);
    await until(p=>p.obbyGrip?.pull>=7,'pull');
    await shot(label);
    await until(p=>p.onGround && p.obbyRide?.[0]===n,'climb '+label);
    await button(false);
    await page.waitForFunction(meter,false);
    assert.deepEqual(await page.evaluate(()=>cues.splice(0)),['catchRim','hop'],label);
    assert.equal(await page.evaluate(()=>yelped),false);
    console.log(label,'caught, climbed and played the grip cues');
  }
  await climb(13,down=>page.keyboard[down?'down':'up']('Space'),'keyboard');
  await climb(19,down=>page.evaluate(pressed=>{
    pad.buttons[0]={pressed,value:Number(pressed)};
  },down),'xbox');
  const viewport={width:320,height:540};
  await page.setViewportSize(viewport);
  const jump=touchButtons('play',viewport.width,viewport.height,{context:playButtons({body:true})})[0];
  const finger=await page.context().newCDPSession(page);
  await climb(1,down=>finger.send('Input.dispatchTouchEvent',{type:down?'touchStart':'touchEnd',
    touchPoints:down?[{x:jump.x+jump.w/2,y:jump.y+jump.h/2}]:[]}), 'touch');
  await page.waitForFunction(()=>raxSfx.ready);
  await walk(18);
  // The grip expires in movement ticks. A slow portrait view at half
  // speed can spend more than 20 wall seconds sending those 132 inputs.
  await until(p=>!p.obbyGrip && p.vy<0,'slip from a high stone before the summit',60);
  await page.waitForFunction(meter,false);
  await page.waitForFunction(()=>yelped);
  await until(p=>p.onGround || !p.alive,'land after a long fall');
  await page.waitForFunction(()=>!raxSfx.screams?.has('own'));
  assert.deepEqual(errors,[]);
  console.log('Yelped on a long fall and stopped on landing');
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir,{recursive:true,force:true});
}
