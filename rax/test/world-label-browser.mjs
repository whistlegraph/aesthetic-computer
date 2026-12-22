// Drive the same camera past one coloured handle, then through both live crops.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { join } from 'node:path';
import { launchChrome } from './render-fixture.mjs';
import { createRaxServer } from '../server.mjs';
import { patchHandles } from '../../toolchain/tv/rax-live/live-overlay.mjs';

const fixture = `
import { createView } from './view.mjs';
import { spawn, STAGE, STAGE_HALF } from './world.mjs';
const canvas = document.querySelector('#game'), view = await createView(canvas);
const player = {...spawn(0), x:1.3,y:1.68,z:-2,yaw:0,alive:true,onGround:true};
const colors = [0xff90bd,0xa3eaff,0xffde6d,0x57ff95,0xff84fa,0xff9e63].map(n=>({r:n>>16,g:n>>8&255,b:n&255}));
const member = {seat:0, role:'player', handle:'ember', colors};
window.sample = async (d,live=false,pov=false) => {
  window.liveQR = live;
  window.station = {subject:0,host:-1};
  window.livePOV = pov;
  const camera = {x:1.3,y:1.7,z:d-2,yaw:180,pitch:0};
  await new Promise(requestAnimationFrame);
  view.render({seat:-1,me:null,camera,players:[player],members:[member],
    roomKey:STAGE,half:STAGE_HALF,roof:true,stageScheme:'practice',
    bare:true,plainTags:true,episodeCamera:live,inspectHud:true,shadows:false,
    worldTime:4,windSeconds:Date.UTC(2026,11,13)/1000+95});
  const {grid,hudRegions}=canvas.raxStats;
  return {grid, tags:hudRegions.filter(t=>t.id==='player-name')};
};`;
const app=createRaxServer({guests:false,listHandles:async()=>[]});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1'); await once(app.server,'listening');
  browser=await launchChrome();
  for (const [name,width,height] of [['game',960,540],['tall',720,1280],['wide',1280,720]]) {
    const live=name!=='game';
    const page=await browser.newPage({viewport:{width,height}});
    const errors=[];
    page.on('pageerror',e=>{errors.push(e.message);console.log('page',e.message.slice(0,160))});
    if(live) await page.route('**/view.mjs*',async r=>{
      const response=await r.fetch(), source=await response.text();
      await r.fulfill({response,body:patchHandles(source)});
    });
    await page.route('**/client.mjs*',r=>r.fulfill({contentType:'application/javascript',body:fixture}));
    await page.goto('http://127.0.0.1:'+app.server.address().port+'/?gl=1&grain=0&lens=0&pixel=2&fovea=0');
    await page.waitForFunction(()=>window.sample,null,{timeout:16000});
    await page.evaluate(()=>document.documentElement.classList.remove('rax-boot'));
    const rows=[];
    for (const distance of [11,6,2.5]) {
      const {grid,tags}=await page.evaluate(args=>sample(...args),[distance,live]);
      if(process.env.ART_CAPTURE) await page.screenshot({path:join(process.env.ART_CAPTURE,name+'-'+distance+'.png')});
      console.log(name,distance,grid,tags);
      assert.equal(tags.length,1);
      const [tag]=tags;
      assert.ok(tag.x>=0&&tag.x+tag.w<=grid.width&&tag.y>=0&&tag.y+tag.h<=grid.height);
      rows.push(tag);
    }
    assert.notEqual(rows[0].w,rows[1].w);
    assert.ok(rows[2].h>rows[1].h);
    if(live) {
      assert.deepEqual((await page.evaluate(()=>sample(5,true,true))).tags,[]);
      for (const id of ['live-play-link','live-badge']) {
        const {tags}=await page.evaluate(async ([id,box])=>{
          const sign=document.createElement('canvas');
          sign.id=id;
          Object.assign(sign.style,{position:'fixed',left:box.x*2+'px',top:box.y*2+'px',width:box.w*2+'px',height:box.h*2+'px'});
          document.documentElement.append(sign);
          const frame=await sample(6,true);
          sign.remove();
          return frame;
        },[id,rows[1]]);
        assert.equal(tags.length,1);
        assert.ok(tags[0].y+tags[0].h<=rows[1].y, 'keep the name above the invitation');
      }
    }
    assert.deepEqual(errors,[]);
    await page.close();
  }
} finally { await browser?.close(); await app.close(); }
