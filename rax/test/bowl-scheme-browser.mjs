// A second player starts Obby while a real browser is looking at the rack.
// The prompt and crossed blades vanish and the browser stops sending F.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdir, mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { phoneInput } from './phone-input.mjs';
import { createRaxServer } from '../server.mjs';
import { CFG, STAGE, STAGE_HALF } from '../world.mjs';
import { HEADS_BUTTON } from '../bank-stone.mjs';
import { bowlHeight } from '../skate-bowl.mjs';
import { OBBY_BUTTON } from '../obby.mjs';
import { atRack, rackApproach } from '../raxette.mjs';

const dir = await mkdtemp(join(tmpdir(), 'bowl-stones-'));
const capture = process.env.ART_CAPTURE;
const app = createRaxServer({stateDir:dir, guests:true, movementRTC:true, listHandles:async()=>['rose','ice'],
  verifyIdentity:async token=>({handle:token,sub:'test:'+token})});
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL || undefined, args:!process.env.BOWL_GL ? ['--disable-webgl'] : process.platform==='linux' ? ['--enable-gpu','--use-angle=gl','--ignore-gpu-blocklist'] : []});
  const page = await browser.newPage({...(process.env.BOWL_INPUT==='touch' && phoneInput),viewport:process.env.BOWL_PORTRAIT ? {width:412,height:856} : {width:960,height:540}});
  const errors = [];
  page.on('pageerror', e => { errors.push(e.message); console.error(e.stack); });
  page.on('response', res => {
    if (res.status()>=400 && /\.mjs(\?|$)/.test(res.url()) && !res.url().includes('/aesthetic.computer/')) console.error(res.status(),res.url());
  });
  await page.addInitScript(() => {
    window.acTOKEN = 'rose';
    window.RTCPeerConnection = undefined;
    window.presses = 0;
    window.headCalls = [];
    const start = AudioBufferSourceNode.prototype.start;
    AudioBufferSourceNode.prototype.start = function(...args) {
      if (args[2]===.96 && Math.abs(this.buffer?.duration-6)<.12) {
        const offset = args[1], rate=this.buffer.sampleRate;
        const samples = this.buffer.getChannelData(0).subarray(offset*rate,(offset+.96)*rate);
        window.headCalls.push([offset,Math.sqrt(samples.reduce((s,x)=>s+x*x,0)/samples.length)]);
      }
      return start.apply(this,args);
    };
    const send = WebSocket.prototype.send;
    WebSocket.prototype.send = function (data) {
      if (typeof data === 'string' && data.includes('"type":"saber-open"')) window.presses++;
      send.call(this,data);
    };
  });
  const url = 'http://127.0.0.1:'+app.server.address().port+'/~raxette?debug&grain=0&lens=0'+(process.env.BOWL_GL ? '&gl=1&fovea=0' : '');
  await page.goto(url);
  await page.waitForFunction(() => window.raxDebug?.().seat >= 0 && raxDebug().player);
  const m = app.rooms.get(STAGE).match;
  m.lastWash = null;
  m.now = () => Date.UTC(2026,11,13,0,1,30); // Dry court.
  await page.evaluate(() => document.querySelector('#game').setAttribute('data-inspect-hud',''));
  const hint = (enabled, game = null) => page.waitForFunction(({enabled,game}) => {
    const hud = document.querySelector('#game').raxStats?.hudRegions;
    return (raxDebug().bowlScheme ?? null) === game && hud && hud.some(r => r.id === 'saber-hint') === enabled;
  },{enabled,game});
  const snap = async name => {
    await page.waitForTimeout(500);
    if (capture) {
      await mkdir(capture, {recursive:true});
      await page.screenshot({path:join(capture, name+'.png')});
    }
  };
  await hint(true);
  const seat = await page.evaluate(() => raxDebug().seat);
  assert.ok(atRack(m.seats[seat].player));
  await snap('available');
  const other = m.join(), button = OBBY_BUTTON;
  Object.assign(m.seats[other].player, {x:button.x*.8, z:button.z*.8, y:CFG.eyeHeight,
    onGround:true, skyEntry:false, vx:0,vy:0,vz:0});
  assert.ok(m.pressStone('obby', other, 0));
  await hint(false,'obby');
  await snap('during-obby');
  const busy = await page.evaluate(() => ({text:rax.describe(), state:rax.state()}));
  assert.equal(busy.state.bowlScheme,'obby');
  assert.match(busy.text,/Obby is active/);
  assert.doesNotMatch(busy.text,/Press the flower stone|Raxette saber rack|Rocket Fight panel/);
  await page.keyboard.press('KeyF');
  await page.waitForTimeout(180);
  assert.equal(await page.evaluate(() => window.presses), 0);
  assert.ok(atRack(m.seats[seat].player));
  assert.equal(m.duel.snapshot(), null);
  assert.equal(m.bowlScheme, 'obby');
  m.obby.until = m.tick + 1;
  await hint(true);
  await snap('available-again');
  assert.equal(await page.evaluate(() => rax.state().bowlScheme),undefined);
  await page.keyboard.press('KeyF');
  await page.waitForFunction(() => raxDebug().bowlScheme === 'saber' && rax.state().duel?.phase === 'waiting');
  assert.equal(await page.evaluate(() => window.presses), 1);
  assert.equal(m.pressStone('obby', other, 1), false);
  await page.keyboard.press('KeyX');
  await hint(true);
  assert.equal(m.bowlTurn, 2);

  // Start and finish another round entirely between two full snapshots.
  // Even a player with no UDP must see the rack change on the backup.
  await page.waitForFunction(() => raxMovement().backup);
  const received = await page.evaluate(() => raxMovement().backupReceived);
  const [primary] = app.rooms.get(STAGE).clients.keys();
  const send = primary.send.bind(primary);
  const held = [];
  primary.send = (text,...args) => {
    if (typeof text === 'string' && text.startsWith('{"type":"snapshot"')) held.push([text,...args]);
    else send(text,...args);
  };
  try {
    assert.ok(m.pressStone('obby', other, 2));
    await hint(false,'obby');
    await page.keyboard.press('KeyF');
    assert.equal(await page.evaluate(() => window.presses), 1);
    m.obby.until = m.tick + 1;
    await hint(true);
    assert.equal(await page.evaluate(() => raxDebug().bowlTurn), 3);
    assert.ok(await page.evaluate(() => raxMovement().backupReceived) > received);
    assert.ok(held.length > 3);
    // The rocket stone must suppress the saber rack on the backup too.
    Object.assign(m.seats[other].player,{...rackApproach(other,'rocket'),
      y:CFG.eyeHeight,onGround:true,skyEntry:false,vx:0,vy:0,vz:0});
    assert.ok(m.pressStone('rocket',other,3));
    await hint(false,'rocket');
    await page.keyboard.press('KeyF');
    assert.equal(await page.evaluate(() => window.presses),1);
    m.useItem(m.seats[other],{drop:true});
    await hint(true);
    assert.equal(await page.evaluate(() => raxDebug().bowlTurn),4);
  } finally {
    primary.send = send;
    for (const args of held) send(...args);
  }
  await page.keyboard.press('KeyF');
  await page.waitForFunction(() => raxDebug().bowlScheme === 'saber' && rax.state().duel?.phase === 'waiting');
  assert.equal(await page.evaluate(() => window.presses), 2);
  assert.equal(m.duel.holders.filter(id => id != null).length, 1);
  await page.keyboard.press('KeyX');
  await hint(true);

  let teammate, peer;
  if (process.env.BOWL_TEAM) {
    teammate=await browser.newPage({viewport:{width:640,height:400}});
    teammate.on('pageerror',e=>{errors.push(e.message);console.error(e.stack);});
    await teammate.addInitScript(()=>{window.acTOKEN='ice';});
    await teammate.goto(url);
    await teammate.waitForFunction(()=>window.raxDebug?.().seat>=0 && raxDebug().player);
    peer=await teammate.evaluate(()=>{
      document.querySelector('#game').setAttribute('data-inspect-hud','');
      raxLook({yaw:0,pitch:10});
      return raxDebug().seat;
    });
    assert.notEqual(peer,seat);
  }
  // Face the northeast stone and start the room's first wave from the browser.
  const p = m.seats[seat].player;
  const scale = 1 - 2.5 / Math.hypot(HEADS_BUTTON.x, HEADS_BUTTON.z);
  const x = HEADS_BUTTON.x * scale, z = HEADS_BUTTON.z * scale;
  Object.assign(p, {x,z,y:CFG.eyeHeight + bowlHeight(x,z,STAGE_HALF),
    onGround:true, skyEntry:false, sitting:false, vx:0,vy:0,vz:0,life:p.life+1});
  await page.waitForFunction(({x,z}) => Math.hypot(raxDebug().player.x-x,raxDebug().player.z-z) < .4,{x,z});
  await page.evaluate(() => raxLook({yaw:45,pitch:-5}));
  await page.waitForFunction(() => document.querySelector('#game').raxStats.hudRegions?.some(r => r.id === 'heads-hint'));
  await snap('heads-ready');
  if (process.env.BOWL_WIN) m.random=()=>.03;
  const {width,height}=page.viewportSize();
  if (process.env.BOWL_INPUT==='touch') await page.touchscreen.tap(width/2,height/2);
  else await page.keyboard.press('KeyF');
  await page.waitForFunction(() => raxDebug().bowlScheme === 'flying-heads' && raxDebug().stageScheme === 'flying-heads');
  const countdown = m.snapshot();
  // Keep three one-hit heads, but launch them along different bearings.
  if (process.env.BOWL_WIN) m.random=()=>[.05,.25,.46][m.heads.length] ?? .03;
  assert.ok(countdown.schemeStartTick > countdown.tick);
  assert.equal(countdown.items.filter(it => it.onHatch).length,6);
  assert.equal(countdown.headsRound.lineup.length,3);
  assert.match(await page.evaluate(() => rax.describe()), /Flying Heads is active/);
  const hudHas = id => page.waitForFunction(id=>document.querySelector('#game').raxStats.hudRegions?.some(r=>r.id===id),id,{timeout:6000});
  await hudHas('heads-spin');
  await snap('heads-countdown');
  await hudHas('heads-gun');
  for(let i=0;i<100 && m.tick<countdown.headsRound.start+56;i++) await page.waitForTimeout(20);
  assert.ok(m.snapshot().items.some(it=>it.onHatch && it.rack==null && !it.away));
  await snap('heads-grab');
  assert.match(await page.evaluate(()=>rax.describe()),/Grab wall gun/);
  if (process.env.BOWL_INPUT==='touch') await page.touchscreen.tap(width/2,height/2);
  else if (process.env.BOWL_INPUT==='click') await page.mouse.click(width/2,height/2);
  else await page.keyboard.press('KeyF');
  await page.waitForFunction(()=>rax.state().you.holding,undefined,{timeout:5000});
  const weapon = m.held(seat);
  assert.ok(weapon && weapon.stageSlot===seat);
  if (teammate) {
    await teammate.waitForFunction(()=>document.querySelector('#game').raxStats.hudRegions?.some(r=>r.id==='heads-gun'),undefined,{timeout:5000});
    await teammate.keyboard.press('KeyF');
    await teammate.waitForFunction(()=>rax.state().you.holding,undefined,{timeout:5000});
    assert.equal(m.held(peer).stageSlot,peer);
    assert.notEqual(m.held(peer),weapon);
    await teammate.waitForFunction(()=>rax.state().headsRound.lineup.every(Boolean));
    await page.waitForFunction(()=>rax.state().headsRound.lineup.every(Boolean));
    assert.deepEqual(await teammate.evaluate(()=>rax.state().headsRound.lineup),await page.evaluate(()=>rax.state().headsRound.lineup));
  }
  await page.waitForFunction(() => document.querySelector('#game').raxStats.hudRegions?.some(r => r.id === 'enemies-left'));
  assert.equal(m.wave,1);
  assert.equal(m.heads[0].kind || 'head',m.headsRound.lineup[0]);
  await page.waitForFunction(()=>document.querySelector('#game').raxStats.hudRegions?.some(r=>r.id.startsWith('heads-target')),undefined,{timeout:6000});
  await snap('heads-wave');
  assert.match(await page.evaluate(()=>rax.describe()),/Shoot [^\n]+\.\n[1-3] left\./);
  const replacement = [...m.items.values()].find(it=>it.onHatch && it.stageSlot===weapon.stageSlot);
  assert.ok(replacement && replacement!==weapon && !replacement.awayUntil);
  assert.equal(m.held(seat),weapon);
  const target=m.heads[0], eye=m.seats[seat].player;
  const dx=target.x-eye.x, dz=target.z-eye.z;
  await page.evaluate(aim=>raxLook(aim),{yaw:Math.atan2(dx,dz)*180/Math.PI,pitch:Math.atan2(target.y-eye.y,Math.hypot(dx,dz))*180/Math.PI});
  await snap('heads-target');
  if (process.env.BOWL_WIN) {
    for(let i=0;i<100 && m.heads.length<3;i++) await page.waitForTimeout(20);
    assert.equal(m.heads.length,3);
    const ammo=weapon.ammo;
    await page.keyboard.press('Tab');
    await page.waitForTimeout(350);
    for(let i=0; m.headsRound && i<10; i++){
      await page.keyboard.press('KeyF');
      await page.waitForTimeout(425);
      if (!i) assert.equal(weapon.ammo,ammo-1,'a real trigger press fired the gun from the wall');
    }
    console.log('Fired',ammo-weapon.ammo,'shots from the wall gun');
    assert.equal(m.headsRound,null);
  } else for (const s of m.seats) if (s) m.damage(s.player.seat,150,-1);
  await page.waitForFunction(() => !raxDebug().bowlScheme && raxDebug().stageScheme === 'practice');
  assert.equal(m.bowlTurn,6);
  const result=process.env.BOWL_WIN ? 'won' : 'lost';
  assert.equal(m.snapshot().headsRound.result,result);
  await snap('heads-'+result);
  const calls = await page.evaluate(()=>window.headCalls);
  console.log(result,calls,await page.evaluate(()=>document.querySelector('#game').raxStats.hudRegions?.map(r=>r.id).slice(0,22)));
  await hudHas('heads-result');
  assert.ok(calls.some(([i])=>i===2));
  assert.equal(calls.at(-1)[0],result==='won' ? 4 : 5);
  assert.ok(calls.every(([,rms])=>rms>.03 && rms<.32));
  assert.deepEqual(errors, []);
  console.log('Rack restored on both sockets. Flying Heads starts, arms the team and returns to practice.');
} finally {
  await browser?.close();
  await app.close();
  await rm(dir, {recursive:true, force:true});
}
