// Render the real encounter and project the locked head through the same view used in play.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const dir = await mkdtemp(join(tmpdir(),'rax-boss-hud-'));
const app = createRaxServer({stateDir:dir, guests:true, listHandles:async()=>[]});
const probe = `
import {createView} from './view.mjs';
import {spawn, STAGE, STAGE_HALF} from './world.mjs';
const canvas=document.querySelector('#game'), view=await createView(canvas);
window.encounter = async ({close, stage, guest, locked=true, aimed=false}) => {
  const me={...spawn(0),x:0,y:8.1,z:0,yaw:0,pitch:0,alive:true};
  const kind=stage===-1?'bishop':'brass-molar', r=stage===-1?.8:stage===0?1.5:1.2;
  const hp=stage===-1?8:stage===0?12:8;
  const x=close===2?4:0, y=me.y+(close===2?.8:0), z=close?2.4:9;
  const box={xMin:x-r,xMax:x+r,yMin:y-r,yMax:y+r,zMin:z-r,zMax:z+r};
  const state={me:guest?null:me,players:guest?[]:[me],seat:guest?-1:0,
    camera:guest?{x:0,y:me.y,z:0,yaw:0,pitch:0}:null,reticle:true,
    face:guest?null:{seat:0,health:71,alive:true,grinAt:0,hurtAt:0},
    members:[{seat:guest?-1:0,name:'pilot',handle:'pilot'}],self:{handle:'pilot'},
    stageScheme:'flying-heads',half:STAGE_HALF,roomKey:STAGE,roof:true,
    wave:3,waveElapsed:48,ammo:6,shadows:false,stats:true,connection:{label:'24 MS',bars:4},
    joinURL:'https://rax.ac',pair:guest?{url:'https://rax.ac/pair#wxyz',number:'1234',address:'0134'}:null,
    heads:[['h2',x,y,z,0,kind,Math.max(0,stage),1,null,hp-1,hp]],enemiesLeft:1,
    boss:{kind,stage:Math.max(0,stage),hp:hp-1,max:hp}, lockedOn:locked,lockEnemy:locked,aimHeadId:aimed?'head:h2':null,
    focusObject:{id:'head:h2',aimTarget:true,x,y,z,geometry:{name:kind},box}};
  for(let i=0;i<5;i++){view.render(state);await new Promise(requestAnimationFrame);}
  return {boxes:canvas.raxStats.hudRegions,grid:canvas.raxStats.grid};
};`;
const overlap=(a,b)=>a.x<b.x+b.w && b.x<a.x+a.w && a.y<b.y+b.h && b.y<a.y+a.h;
let browser;
try {
  await app.ready;app.server.listen(0,'127.0.0.1');await once(app.server,'listening');
  browser=await chromium.launch({channel:'chrome'});
  for(const [width,height,flags] of [[1040,650,''],[420,320,''],[800,450,'&console=ff1']]) {
    const page=await browser.newPage({viewport:{width,height}});
    await page.route('**/client.mjs*',r=>r.fulfill({contentType:'application/javascript',body:probe}));
    await page.goto('http://127.0.0.1:'+app.server.address().port+'/?grain=0'+flags);
    await page.waitForFunction(()=>window.encounter);
    for(const [close,stage,guest] of [[0,0,false],[1,1,false],[2,-1,true]]) {
      const {boxes,grid}=await page.evaluate(s=>encounter(s),{close,stage,guest});
      const region=id=>boxes.find(r=>r.id===id);
      assert(!region('boss'),'No global boss bar');
      for(const id of ['enemies-left','target-bracket','target-health']) assert(region(id),[width,id,JSON.stringify(boxes)]);
      for(const id of ['enemies-left','target-health']) {
        const a=region(id);
        assert(a.x>=0 && a.y>=0 && a.x+a.w<=grid.width && a.y+a.h<=grid.height);
        for(const b of boxes.filter(r=>['clock','ff1-status','pair','handle','portrait','profile-stats','target-navigation','prompt-button','boss','enemies-left','target-health'].includes(r.id)&&r!==a)) {
          assert(!overlap(a,b),[width,close,a.id,b.id,JSON.stringify([a,b])]);
        }
      }
      assert(!overlap(region('target-health'),region('target-bracket')));
      if (guest) assert(region('pair'));
      if(flags) assert(region('ff1-status'));
      if(process.env.RAX_BOSS_HUD_CAPTURE) await page.screenshot({path:join(process.env.RAX_BOSS_HUD_CAPTURE,width+'-'+close+'.png')});
    }
    const loose=await page.evaluate(()=>encounter({close:0,stage:0,guest:false,locked:false,aimed:true}));
    assert(loose.boxes.some(r=>r.id==='target-health'),'Looking at the boss reveals its readout without a lock');
    const elsewhere=await page.evaluate(()=>encounter({close:0,stage:0,guest:false,locked:false,aimed:false}));
    assert(!elsewhere.boxes.some(r=>r.id==='target-health'||r.id==='boss'),'Looking away clears the readout');
    await page.close();
  }
  console.log('Boss, wave and locked enemy readouts clear fixed HUD, join code and targeting brackets on desktop, a narrow viewport and FF1.');
} finally {await browser?.close();await app.close();await rm(dir,{recursive:true,force:true});}
