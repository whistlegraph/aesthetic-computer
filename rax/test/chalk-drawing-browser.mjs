// The held prop and its HUD thumbnail use the same worn stick on both renderers.
import assert from 'node:assert/strict';
import {once} from 'node:events';
import {join} from 'node:path';
import {chromium} from 'playwright';
import {PNG} from 'pngjs';
import {createRaxServer} from '../server.mjs';
import {chalkFor} from '../armory.mjs';
import {STAGE} from '../world.mjs';

const fixture=`import {createView} from './view.mjs';
import {sourceFrame} from './object-language.mjs';
import {chalkForm,chalkSprite} from './chalk-tool.mjs';
import {Projector} from './project.mjs';
import {gripPoint} from './sights.mjs';
import {spawn,STAGE,STAGE_HALF} from './world.mjs';
const canvas=document.querySelector('#game'),view=await createView(canvas);
const object=${JSON.stringify(chalkFor(STAGE)[0])}, vertices=sourceFrame(object.geometry).vertices, p={...spawn(0),x:0,y:1.7,z:0,yaw:0,pitch:-63};
let form,drawn,dust=0;
const draw=Projector.prototype.draw;
Projector.prototype.draw=function(m,x,y,z,yaw,pitch,scale,...rest){
  if(form && m?.length===form.vertices.length && Math.abs(m[3]-form.vertices[3])<.0001) drawn={x,y,z,yaw,pitch,scale};
  if(m?.[3]>.94&&m?.[4]>.88&&m?.[4]<.90&&m?.[5]>.74&&m?.[5]<.77) dust++;
  return draw.call(this,m,x,y,z,yaw,pitch,scale,...rest);
};
window.frame=async ({writing,third,peer,left,x})=>{
  dust=0; form=chalkForm(vertices,left);
  const tip={x,y:.018,z:.54}, holder=peer?1:0;
  const prop={id:object.id,kind:'chalk',x:0,y:.01,z:0,holder,chalkLeft:left,
    ...(writing&&peer?{chalkTip:tip}:{})};
  const players=peer?[null,{...p,seat:1}]:[p];
  const camera=third||peer?{x:-2.6,y:1.35,z:1.7,yaw:122,pitch:-12}:null;
  for(let i=0;i<22;i++) {
    view.render({me:peer?null:p,players,seat:peer?-1:0,third,camera,half:STAGE_HALF,roomKey:STAGE,roof:true,
      stageScheme:'practice',objects:[object],items:[prop],chalk:writing?Array.from({length:holder+1},(_,i)=>i===holder?[[{x:x-.65,y:.018,z:.54},tip]]:[]):[],
      chalkLocal:writing&&!peer?[tip]:[],
      shadows:false,stats:true,worldTime:performance.now()/1000});
    await new Promise(requestAnimationFrame);
  }
  const nib=gripPoint(drawn,[0,.073*.8,.209*.8*form.length]);
  return {drawn,nib,dust,sprite:chalkSprite(form),grid:canvas.raxStats.grid,
    box:canvas.raxStats.hudRegions.find(b=>b.id==='chalk'), backend:canvas.raxStats.backend};
};`;
const server=createRaxServer({guests:false,listHandles:async()=>[]});let browser;
try {
  await server.ready;server.server.listen(0,'127.0.0.1');await once(server.server,'listening');
  browser=await chromium.launch({channel:'chrome',args:['--enable-unsafe-webgpu']});
  for(const ff1 of [false,true]) {
    const page=await browser.newPage({viewport:{width:640,height:400}});
    if(ff1) await page.addInitScript(()=>Object.defineProperty(navigator,'gpu',{value:undefined}));
    await page.route('**/client.mjs*',r=>r.fulfill({contentType:'application/javascript',body:fixture}));
    await page.goto('http://127.0.0.1:'+server.server.address().port+'/?grain=0'+(ff1?'&console=ff1':''));
    await page.waitForFunction(()=>window.frame);
    let full,previous;
    for(const [name,writing,third,peer,left,x] of [
      ['idle',false,false,false,1,0],['start',true,false,false,1,-.18],['moving',true,false,false,.35,-.3],
      ['third',true,true,false,.3,-.22],['peer',true,true,true,.25,-.21]]) {
      const row=await page.evaluate(s=>frame(s),{writing,third,peer,left,x});
      assert.equal(row.backend,ff1?'webgl2':'webgpu');
      if(peer) assert.equal(row.box,undefined);
      else {
        const image=PNG.sync.read(await page.screenshot()), bounds=await page.locator('#game').boundingBox();
        const {box,grid}=row;
        let matches=0;
        for(const [x,y,w,ink] of row.sprite) {
          const px=Math.floor(bounds.x+(box.x+x+.5)*bounds.width/grid.width);
          const py=Math.floor(bounds.y+(box.y+box.h-y-.5)*bounds.height/grid.height);
          if(image.data.readUIntBE(4*(py*image.width+px),3)===ink) matches+=w;
        }
        assert(matches>40,'actual HUD pixels '+matches);
        if(name==='idle') full=matches;
        if(name==='moving') assert(matches<full*.8,'worn chalk loses visible pixels');
      }
      if(writing) {
        assert(Math.hypot(row.nib[0]-x,row.nib[1]-.018,row.nib[2]-.54)<.12,
          JSON.stringify({name,nib:row.nib}));
        if(name==='moving') assert(row.dust>0,'dust appears while the tip travels');
      } else assert(row.dust===0 && row.drawn.y>.6);
      if(name==='start') assert(row.drawn.y<previous.drawn.y-.25,'first-person hand reaches toward the floor');
      previous=row;
      if(process.env.RAX_CHALK_DRAW_CAPTURE) await page.screenshot({path:join(process.env.RAX_CHALK_DRAW_CAPTURE,(ff1?'ff1':'desktop')+'-'+name+'.png')});
    }
    await page.close();
  }
  console.log('First-person, third-person and peer chalk reach, stroke dust and HUD wear passed on WebGPU and FF1 WebGL2.');
}finally{await browser?.close();await server.close();}
