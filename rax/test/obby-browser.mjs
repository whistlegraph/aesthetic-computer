// A seated player presses the north stone. An independent spectator sees
// the same spiral rise, including the climber's landing and summit.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE, CFG, HZ } from '../world.mjs';
import { STONES, OBBY_BUTTON } from '../obby.mjs';

const app = createRaxServer({guests:true, listHandles:async()=>['tester'],
  verifyIdentity:async token=>({handle:token,sub:'account:'+token})});
const capture = process.env.OBBY_CAPTURE;
const touch = process.env.OBBY_INPUT === 'touch';
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const base = 'http://127.0.0.1:'+app.server.address().port+'/?debug&gl=1&grain=0&lens=0&fovea=0';
  browser = await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL || undefined,
    args:['--enable-unsafe-swiftshader','--autoplay-policy=no-user-gesture-required']});
  const errors = [];
  async function join(viewer) {
    const viewport = touch && !viewer ? {width:320,height:540}
      : capture ? {width:512,height:368} : {width:360,height:240};
    const page = await browser.newPage({viewport,hasTouch:touch && !viewer,
      reducedMotion:viewer ? 'reduce' : 'no-preference'});
    if (!viewer) await page.addInitScript(()=>{
      window.acTOKEN='tester';
      localStorage.setItem('ac:fps-hud','1');
    });
    // Supply the film camera only for captures. A regular guest follows
    // the player in orbit, which overrides the chosen observation point.
    if (viewer && capture) await page.route('**/film/stage.mjs*', route=>route.fulfill({
      contentType:'application/javascript', body:'export const stage = () => ({camera(){},frame(){}});'
    }));
    page.on('pageerror', e=>{errors.push(e.message); console.error(e.stack);});
    await page.goto(base+(viewer?'&film':''));
    await page.waitForFunction(()=>window.raxDebug?.().tick > 5);
    console.log('Joined',viewer?'viewer':'climber');
    await page.evaluate(() => {
      void raxSfx.wake();
      const obby = raxSfx.obby.bind(raxSfx);
      window.cues = [];
      raxSfx.obby = (...args) => { cues.push(args[0]); obby(...args); };
    });
    return page;
  }
  const viewer = await join(true);
  const {match} = app.rooms.get(STAGE);
  match.lastWash = null;
  match.now = () => Date.UTC(2026,11,13);
  const shot = async (name, look) => {
    if (!capture) return;
    if (look) {
      await viewer.evaluate(pos=>{
        clearInterval(window.aim);
        window.aim = setInterval(()=>raxLook(pos),16);
      },look);
      await viewer.evaluate(()=>new Promise(resolve=>requestAnimationFrame(()=>requestAnimationFrame(()=>resolve()))));
    }
    await (look?viewer:actor).screenshot({path:capture+'/'+name+'.png'});
  };
  const yaw = OBBY_BUTTON.bearing*180/Math.PI;
  const approach = r=>({x:r*Math.sin(OBBY_BUTTON.bearing),z:r*Math.cos(OBBY_BUTTON.bearing)});
  await shot('bank',{...approach(6.3),y:2.1,yaw:yaw+12,pitch:-4});
  const actor = await join(false);
  await actor.waitForFunction(()=>raxDebug().seat >= 0 && raxDebug().player?.x != null);
  const seat = await actor.evaluate(()=>raxDebug().seat);
  if (process.env.OBBY_INPUT === 'pad') await actor.evaluate(()=>{
    const pad = {id:'Xbox Controller', connected:true, index:0, mapping:'standard',
      buttons:Array.from({length:17},()=>({pressed:false,value:0})), axes:[0,0,0,0]};
    Object.defineProperty(navigator,'getGamepads',{value:()=>[pad]});
    window.pressTrigger = async () => {
      pad.buttons[7]={pressed:true,value:1};
      await new Promise(resolve=>requestAnimationFrame(()=>requestAnimationFrame(()=>resolve())));
      pad.buttons[7]={pressed:false,value:0};
    };
  });
  const place = ({x,y,z}) => Object.assign(match.seats[seat].player, {x,z,y:y+CFG.eyeHeight,
    vx:0,vy:0,vz:0,onGround:true,skyEntry:false});
  const press = async () => {
    const {width,height} = actor.viewportSize();
    if (touch) return actor.touchscreen.tap(width/2,height/2);
    if (process.env.OBBY_INPUT === 'pad') return actor.evaluate(()=>pressTrigger());
    if (process.env.OBBY_INPUT === 'click') return actor.mouse.click(width/2,height/2);
    return actor.keyboard.press('KeyF');
  };
  // A tap on the floor would set a walk destination.
  if (!touch) {
    await actor.mouse.click(160,100);
    await press();
    await actor.waitForTimeout(250);
    assert.ok(!match.obby);
  }
  place({...approach(10.05),y:0});
  await actor.waitForFunction(({x,z})=>Math.hypot(raxDebug().player.x-x,raxDebug().player.z-z)<.5,approach(10.05));
  await actor.evaluate(yaw=>raxLook({yaw,pitch:0}),yaw);
  await actor.evaluate(()=>window.raxStatsPanel(true));
  const hasHint = () => !!document.querySelector('#game').raxStats?.hudRegions?.some(r=>r.id==='obby-hint');
  await actor.waitForFunction(hasHint,null,{timeout:12000});
  await shot('ready');
  await press();
  for (const page of [actor, viewer])
    await page.waitForFunction(()=>raxDebug().obby && cues.includes('press'),null,{timeout:10000});
  const start = match.obby.startedAt;
  for (const page of [actor,viewer]) assert.equal(await page.evaluate(()=>raxDebug().obby.startedAt),start);
  await actor.waitForFunction(()=>document.querySelector('#game').raxStats.hudRegions.some(r=>r.id==='scheme'));
  assert.equal(await actor.evaluate(hasHint),false);
  await actor.evaluate(()=>window.raxStatsPanel(false));
  await shot('rising',{...approach(4),y:2.75,yaw:yaw-19,pitch:0});
  await viewer.waitForFunction(t=>raxDebug().tick>=t && cues.includes('rise'),start+5*HZ,{timeout:16000});
  await shot('spiral',{x:0,y:28,z:-32,yaw:0,pitch:-16});
  for (const i of [0,STONES.length-1]) {
    place(STONES[i]);
    for (const page of [actor,viewer])
      await page.waitForFunction(([seat,n])=>raxDebug().obby?.steps.some(([s,k])=>s===seat && k===n),
        [seat,i+1],{timeout:6000});
    await actor.waitForFunction(cue=>cues.includes(cue),i?'summit':'land');
    if (capture) await actor.evaluate(pos=>raxLook(pos),
      i ? {yaw:yaw+165,pitch:-42} : {yaw:yaw-123,pitch:-15});
    await shot(i?'summit':'first');
  }
  assert.ok(!await viewer.evaluate(()=>cues.includes('summit')));
  assert.equal(match.obby.startedAt,start);
  assert.deepEqual(errors,[]);
  console.log('OBBY switch, shared ascent, personal landings and summit passed in Chrome with',process.env.OBBY_INPUT || 'F');
} finally {
  await browser?.close();
  await app.close();
}
