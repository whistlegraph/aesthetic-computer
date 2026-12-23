// Reproduce the compact Rax window, then change the HUD without reloading.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { finishRenderPage } from './render-fixture.mjs';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';
import { smallWidth } from '../paint.mjs';
import { guestViewHint } from '../hud.mjs';
import { stickHome, touchButtons, playButtons } from '../touch.mjs';

const probe = `
import { createView } from './view.mjs';
import { spawn, STAGE, STAGE_HALF } from './world.mjs';
import { SCHEME as botbop } from './bop.mjs';
const canvas = document.querySelector('#game'), view = await createView(canvas);
const me = {...spawn(0), alive:true, wrist:true, onGround:true, x:-2, y:2.1, z:-11.3, yaw:0, pitch:0};
const self = {seat:0, handle:'jeffrey', owner:'local'};
window.frame = async ({stats, peer, extra, paper = null}) => {
  view.grid(paper);
  const state = {
    inspectHud:true, stats, me, players:[me], seat:0, self, owner:'local',
    members:[self, {seat:-1, name:peer, owner:'visitor', guestView:true}],
    face:{seat:0, health:100, alive:true, grinAt:0, hurtAt:0}, braincells:1100000,
    version:'1gs', battery:{level:.85}, connection:{label:'62 ms',bars:4}, served:'ca',
    input:'keys', legend:true, held:{keys:['KeyW']}, corner:true, worldPosition:me,
    prompt:{open:false,text:'',cursor:0}, third:true, wheelDevice:1, shadows:false,
    ...extra
  };
  await new Promise(requestAnimationFrame);
  view.render(state);
  const {grid, hudRegions, zoomStage, scanStrokes} = canvas.raxStats;
  const hit = (id, method) => {
    const r = hudRegions.find(r => r.id === id);
    return !!r && !!view[method]((r.x+r.w/2)*canvas.clientWidth/grid.width,(r.y+r.h/2)*canvas.clientHeight/grid.height);
  };
  return {grid, hudRegions, zoomStage, scanStrokes, handle:hit('handle','handleHit'), prompt:hit('prompt-button','cornerHit')};
};
window.bopFrame = (combo, score) => frame({stats:false, extra:{
  roomKey:'botbop', scheme:botbop, bops:[score], combos:[combo], legend:false,
}});
window.bowlPortrait = handle => {
  const member = {...self, handle, colors:[{r:68,g:170,b:255}]};
  return frame({extra:{roomKey:STAGE, stageScheme:'practice', half:STAGE_HALF, roof:true,
    face:{seat:0, health:100, alive:true, grinAt:-10000, hurtAt:-10000},
    worldTime:1, windSeconds:Date.UTC(2026,11,13)/1000+95, self:member, members:[member]}});
};
// A view over four overlapping players, from the bowl and its outer walk.
window.crowd = async (outside, paper = false, screens = false) => {
  const me = {...spawn(0), alive:true, x:outside ? STAGE_HALF+.4 : STAGE_HALF-.1,
    y:5.8, z:4, yaw:237, pitch:-8};
  const players = [me, ...[[8,-1],[-4,0],[4,0],[5,2]].map(([x,z],i) =>
    ({...spawn(i+1),x,y:1.7,z,alive:true,onGround:true}))];
  const members = ['local','violet','marigold','olive','periwinkle'].map((handle,seat)=>({seat,handle,country:'US'}));
  if (screens) {
    members[1].acView = screens.player;
    members[2] = {seat:2, name:'guest lino', acView:screens.guest, country:'US'};
  }
  return frame({stats:false, extra:{roomKey:STAGE, stageScheme:'practice', half:STAGE_HALF, roof:true,
    third:false, me, players, members, self:members[0], worldPosition:me,
    ...(paper && { bare:true, blueprint:true, self:null, members:[],
      tagMembers:[members[0],members[1],{seat:2,name:"guest_2"},members[4]] })}});
};`;
const dir = await mkdtemp(join(tmpdir(),'rax-hud-layout-'));
const app = createRaxServer({stateDir:dir, guests:true, listHandles:async()=>[]});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch(existsSync('/Applications/Google Chrome.app') ? {channel:'chrome'} : {});
  const page = await browser.newPage({deviceScaleFactor:2});
  const errors = [];
  page.on('pageerror', e => { errors.push(e.message); console.error(e.message); });
  await page.addInitScript(() => sessionStorage.setItem('ac-density','2'));
  await page.route('**/client.mjs*', r => r.fulfill({contentType:'application/javascript', body:probe}));
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/?invite&grain=0');
  await page.waitForFunction(() => window.frame);
  // Check the pixels on the FF1 grid. The peer bounds include the gold eye
  // and shadow, so comparing the two boxes alone misses a raised name.
  const tv = await browser.newPage({viewport:{width:1280,height:720}});
  tv.on('pageerror', e => errors.push(e.message));
  await tv.route('**/client.mjs*', r => r.fulfill({contentType:'application/javascript', body:probe}));
  await tv.goto('http://127.0.0.1:'+app.server.address().port+'/?console=ff1&grain=0');
  await tv.waitForFunction(() => window.frame);
  await tv.evaluate(() => document.documentElement.classList.remove('rax-boot'));
  const player = {seat:0, handle:'jeffrey', owner:'player'};
  const guest = {seat:-1, name:'nofo', guestView:true, owner:'guest'};
  for (const self of [player, guest]) {
    const {grid,hudRegions} = await tv.evaluate(extra => frame({stats:false, extra}), {
      input:'pad', roomKey:'origin', seat:self.seat, self, members:[player,guest], battery:null,
      ...(self === guest && {me:null,face:null,watchOnly:true,third:false,legend:false}),
    });
    assert.deepEqual(grid,{width:640,height:360});
    const peer = hudRegions.find(r => r.id === 'peers');
    const shot = PNG.sync.read(await tv.screenshot({clip:{x:0,y:676,width:256,height:44},
      ...(process.env.RAX_HUD_CAPTURE && {path:process.env.RAX_HUD_CAPTURE+'-tv-'+self.owner+'.png'})}));
    const rows = (ink, left, right) => {
      const ys = [];
      for (let y = 0; y < 22; y++) for (let x = left; x < right; x++)
        if (shot.data.readUInt32BE(4*(2*y*shot.width+2*x)) >>> 8 === ink) ys.push(y);
      assert(ys.length, 'missing TV ink ' + ink.toString(16));
      return [Math.min(...ys),Math.max(...ys)];
    };
    const eye = self === guest ? 4 : peer.x + 9;
    const name = self === guest ? 20 : eye + 15;
    const [handleTop] = rows(0xc498ff, 0, 128);
    const [guestTop] = rows(0xffffff, name, name + 23);
    const [eyeTop, eyeBottom] = rows(0x251428, eye, eye + 13);
    const [plusTop, plusBottom] = rows(0xffffff, peer.x, peer.x + 5);
    assert.equal(handleTop, guestTop, 'both f ascenders share row zero');
    assert.equal(eyeTop + eyeBottom, plusTop + plusBottom, 'eye centered on plus');
    assert.equal(handleTop, 7, 'same name row from either seat');
  }
  // The Bowl's wash once hid the face but left its frame and hearts intact.
  // Look for Fifi's yellow hair inside the frame, then change only the handle.
  const yellowHair = async handle => {
    const {grid,hudRegions} = await tv.evaluate(h => bowlPortrait(h), handle);
    const box = hudRegions.find(r => r.id === 'avatar');
    const unit = box.w/27, scale = 1280/grid.width;
    const {data} = PNG.sync.read(await tv.screenshot({clip:{
      x:(box.x+unit)*scale, y:(box.y+unit)*scale, width:24*unit*scale, height:24*unit*scale,
    }}));
    let yellow = 0;
    for (let i = 0; i < data.length; i += 4)
      if (data[i] > 185 && data[i+1] > 145 && data[i+2] < 100) yellow++;
    return yellow / (data.length/4);
  };
  assert.ok(await yellowHair('fifi') > .15, 'the portrait stays above the pool tint');
  assert.ok(await yellowHair('lenko') < .01, 'different hair on the same palette');
  assert.ok(await yellowHair('Fifi') > .15, 'return to the first portrait');
  await finishRenderPage(tv);
  await page.bringToFront();
  for (const [width,height] of [[465,388],[320,520],[880,460],[392,300]]) {
    await page.setViewportSize({width,height});
    // The AC host can have a taller inset above the grid than below it.
    for (const paper of [null, {pixel:2, safeTop:5, safeBottom:0}]) {
      let footer;
      for (const steamMode of [null,'link','title','scan']) {
        const tv = steamMode === 'title' || steamMode === 'scan';
        const {grid,hudRegions,handle,prompt} = await page.evaluate(state=>frame(state),{paper,extra:{
          watchOnly:true, me:null, face:null, seat:-1, self:guest, members:[guest,player], third:false, legend:false,
          input:tv?'pad':'keys', steamMode, guestLogin:tv?'title':null, tvMode:tv,
          pair:{url:'https://rax.ac/pair#preview',address:'9411'},
          titleInput:tv?{buttons:0,LS:[0,0],RS:[0,0],LT:0,RT:0}:null,
        }});
        const region = id=>hudRegions.find(r=>r.id===id);
        assert.ok(handle && prompt);
        const peers = region('peers');
        // The battery may join the row if the clock runs out of space.
        const origins = [region('handle'),peers.x,peers.y];
        footer ??= origins;
        assert.deepEqual(origins,footer,'the guest and peer keep their places as the title changes');
        if (!steamMode) continue;
        const link = region('steam-link');
        assert.ok(link);
        assert.equal(grid.width-link.x-link.w,paper?6:4);
        assert.equal(grid.height-link.y-link.h,paper?10:4);
        assert.ok(peers.x+peers.w+2 <= link.x);
      }
      for (const [local, other] of [['nofo', 'jeffrey'], ['jeffrey', 'nofo']]) {
        const self = {seat:0, handle:local, owner:'local'};
        const {hudRegions} = await page.evaluate(state => frame(state), {paper, extra:{
          self, members:[self, {seat:1, handle:other, owner:'visitor'}], battery:null,
        }});
        const handle = hudRegions.find(r => r.id === 'handle');
        const peers = hudRegions.find(r => r.id === 'peers');
        if (process.env.RAX_HUD_CAPTURE && width === 880)
          await page.screenshot({path:process.env.RAX_HUD_CAPTURE+'-'+local+(paper ? '-inset' : '')+'.png', clip:{x:0,y:height-72,width:360,height:72}});
        // Both names have an f reaching row zero. The handle hit box starts
        // four units above the origin and the top of that row is one unit up.
        const unit = hudRegions.find(r => r.id === 'portrait').w / 28;
        assert.equal(peers.y, handle.y + 3*unit, JSON.stringify({width,local,paper,handle,peers}));
      }
    }
    for (const input of ['keys', 'touch', 'pad']) {
      const { grid, hudRegions } = await page.evaluate(extra => frame({ stats:false, extra }), {
        watchOnly:true, guestHint:guestViewHint(input), input, me:null, seat:-1, face:null,
        self:{seat:-1, name:'eye'}, members:[], third:false, legend:false,
      });
      const hint = hudRegions.find(r => r.id === 'guest-view');
      if (input === 'touch') {
        assert.equal(hint, undefined);
        continue;
      }
      assert.ok(hint && hint.x >= 0 && hint.y >= 0 && hint.x + hint.w <= grid.width &&
        hint.y + hint.h <= grid.height, JSON.stringify({ width, height, input, hint }));
    }
    // Measure the whole reserved line, including the cursor's overhang.
    const reconnect = async outageAge => {
      const {hudRegions} = await page.evaluate(state => frame(state), {
        stats:false, peer:'lila', extra:{offline:true, corner:false, outageAge},
      });
      const box = hudRegions.find(r => r.id === 'network');
      assert.ok(box, 'reconnecting should be visible');
      return box;
    };
    assert.deepEqual(await reconnect(500), await reconnect(100), 'the cursor blink must not move the reconnecting line');
    const home = stickHome(width, height);
    const play = touchButtons('play',width,height,{context:playButtons({body:true})});
    for (const [stats,peer,extra] of [
      [false,'lila',{}],
      [false,'someone-with-a-long-name',{nearZoom:2.5, micLevel:4, micCaption:'hello there', subtitle:'hello', hold:{label:'watch',progress:.4}}],
      [true,'lila',{nowPlaying:{label:'radio', title:'blue', out:0}, phonesLink:{linked:false,why:'range',lostFor:400}}],
      [false,'lila',{input:'touch', touchButtons:[{x:width-56, y:height-54, w:48, h:44, name:'A',color:0xffae00}]}],
      [false,'lila',{input:'touch', touchButtons:[{x:8, y:height-54, w:48, h:44, name:'B',color:0x00ff55}]}],
      [false,'lila',{input:'touch',touchButtons:play,touch:{scheme:'sticks', home, untaught:'drag to look',
        stick:{ox:home.x,oy:home.y,x:home.x+home.r,y:home.y}}}],
      [false,'lila',{freeCursor:true, cursorHover:{}, cursor:{x:width-32,y:height-52}}],
      [false,'lila',{sticks:{move:[0,0],look:[0,0],buttons:[]}, gauge:{mph:10,rpm:3120,feet:18}}],
      [false,'lila',{third:false, wheelDevice:0, nearZoom:1.4, lockedOn:true, canCycleTargets:true, reticle:true,
        scanner:true, lockCursor:{x:.5,y:.5},
        focusObject:{id:'cube', code:'box', x:-2,y:2.1,z:-5, geometry:{name:'box'},
          box:{xMin:-2.5,xMax:-1.5,yMin:1.6,yMax:2.6,zMin:-5.5,zMax:-4.5}}}],
    ]) {
      const {grid,hudRegions,zoomStage,scanStrokes,handle,prompt} = await page.evaluate(state => frame(state),{stats,peer,extra});
      if (process.env.RAX_HUD_CAPTURE && width===465) {
        await page.screenshot({path:process.env.RAX_HUD_CAPTURE+'-'+(Object.keys(extra)[0] || 'base')+'.png'});
      }
      assert.equal(zoomStage,extra.lockedOn ? 'ads' : 'distance');
      assert(handle && prompt, 'visible buttons must be clickable');
      if (width===465 && !Object.keys(extra).length) {
        assert.deepEqual(grid,{width:233,height:194});
        assert(hudRegions.some(r=>r.id==='intro'),'jump hint must still fit');
      }
      const boxes = hudRegions.filter(r => !r.parent);
      for (const child of hudRegions.filter(r => r.parent)) {
        const p = boxes.find(r => r.id === child.parent);
        assert(p && child.x>=p.x && child.y>=p.y && child.x+child.w<=p.x+p.w && child.y+child.h<=p.y+p.h,
          JSON.stringify({p,child}));
      }
      if (process.env.RAX_HUD_LOG) console.log(JSON.stringify({grid,boxes,zoomStage}));
      const required = ['handle','portrait','avatar','profile-stats','peers','zoom','clock','invite'];
      if (extra.lockedOn) required.push('code','target-bracket','target-hint','target-navigation');
      if (extra.sticks) required.push('controller','drone-gauges');
      if (extra.touchButtons) required.push('touch-'+extra.touchButtons[0].name);
      if (extra.touch) required.push('touch-stick','touch-hint');
      if (extra.cursorHover) required.push('cursor-hint');
      if (extra.micLevel) required.push('profile-mic','hold','subtitle');
      if (stats) required.push('debug-chart','now-playing','phones-lost');
      for (const id of required)
        assert(hudRegions.some(r=>r.id===id), id+' missing '+JSON.stringify(hudRegions));
      if (extra.scanner) assert(scanStrokes?.length, 'scanner marks should still be visible');
      for (const [i,r] of boxes.entries()) {
        assert(r.x>=0 && r.y>=0 && r.x+r.w<=grid.width && r.y+r.h<=grid.height, JSON.stringify({grid,r}));
        for (const s of [...boxes.slice(i+1), ...scanStrokes || []]) {
          assert(r.x>=s.x+s.w || s.x>=r.x+r.w || r.y>=s.y+s.h || s.y>=r.y+r.h,JSON.stringify({grid,r,s}));
        }
      }
    }
  }
  await page.setViewportSize({width:600,height:360});
  // The score stays at the top. The chain and the banked points use
  // the small type just above center, even on the first frame of a bop.
  for (const [combo,score] of [[[3,6],0],[0,6]]) {
    const {grid,hudRegions} = await page.evaluate(args => bopFrame(...args), [combo,score]);
    const label = hudRegions.find(r => r.id === 'bop-combo');
    const total = hudRegions.find(r => r.id === 'score');
    assert.ok(total && label && total.y+total.h < label.y, JSON.stringify({grid,label,total}));
    assert.ok(label.h <= 10 && Math.abs(label.x + label.w/2 - grid.width/2) <= 2);
    assert.ok(Math.abs(label.y + label.h/2 - grid.height*.43) <= 3);
  }
  await page.waitForTimeout(350);
  const landed = await page.evaluate(() => bopFrame(0,6));
  assert.ok(!landed.hudRegions.some(r => r.id === 'bop-combo'));
  for (const outside of [false,true]) {
    const {hudRegions,grid} = await page.evaluate(outside => crowd(outside),outside);
    const tags = hudRegions.filter(r => r.id==='player-name');
    assert.equal(tags.length, 4, 'every visible player keeps a name, including from outside the bowl');
    for (const t of tags) {
      assert(t.x>=0 && t.y>=0 && t.x+t.w<=grid.width && t.y+t.h<=grid.height);
      for (const r of hudRegions) if (r!==t && !r.parent)
        assert(t.x>=r.x+r.w || r.x>=t.x+t.w || t.y>=r.y+r.h || r.y>=t.y+t.h, JSON.stringify({t,r}));
    }
  }
  const paper = await page.evaluate(() => crowd(false,true));
  const tags = paper.hudRegions.filter(r=>r.id==='player-name');
  assert.deepEqual(tags.map(t=>t.w).sort(), ['@violet','@periwinkle'].map(h=>smallWidth(h)+2).sort());
  assert.ok(tags.every(t=>t.h===11));
  assert.ok(!paper.hudRegions.some(r=>r.id==='handle'));
  if (process.env.RAX_HUD_CAPTURE) await page.screenshot({path:process.env.RAX_HUD_CAPTURE+'-wire.png'});
  // The screen label is part of the collision box beside the name. Each
  // player keeps a tag even when the view is too small for every suffix.
  for (const width of [1024, 480]) {
    await page.setViewportSize({width, height:width === 1024 ? 640 : 360});
    const plain = await page.evaluate(() => crowd(false,false,{}));
    const {hudRegions,grid} = await page.evaluate(() => crowd(false,false,{player:'prompt', guest:'piece'}));
    const names = hudRegions.filter(r=>r.id==='player-name');
    assert.equal(names.length, 4);
    for (const name of names) {
      assert.ok(name.x>=0 && name.x+name.w<=grid.width);
      assert.ok(!names.some(r=>r!==name && name.x<r.x+r.w && r.x<name.x+name.w &&
        name.y<r.y+r.h && r.y<name.y+name.h));
    }
    if (width===1024) {
      const before = plain.hudRegions.filter(r=>r.id==='player-name');
      const added = names.map((r,i)=>r.w-before[i].w).filter(Boolean);
      assert.deepEqual(added.sort(), [smallWidth('prompt')+6, smallWidth('AC piece')+6].sort());
    }
  }
  assert.deepEqual(errors,[]);
  console.log('Rax HUD stays clear across resize, peer, distance, caption, debug and touch changes.');
} finally {
  await browser?.close();
  await app.close();
  await rm(dir,{recursive:true,force:true});
}
