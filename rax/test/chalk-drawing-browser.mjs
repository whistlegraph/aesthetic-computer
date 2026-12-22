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
import {chalkForm,chalkSprite,CHALK_SCALE,CHALK_AXIS_Y} from './chalk-tool.mjs';
import {Projector} from './project.mjs';
import {wingModel, IRID_BINS} from './wings.mjs';
import {model,boxesOf} from './paint.mjs';
import {gripPoint} from './sights.mjs';
import {spawn,STAGE,STAGE_HALF} from './world.mjs';
const canvas=document.querySelector('#game'),view=await createView(canvas);
const object=${JSON.stringify(chalkFor(STAGE)[0])}, vertices=sourceFrame(object.geometry).vertices, p={...spawn(0),x:0,y:1.7,z:0,yaw:0,pitch:-63};
let form,drawn,dust=0, diagnose=false, projected=[], headEyes=[];
const wings=new Set(), masks=new WeakMap();
for(const side of [-1,1]) for(const part of ['upper','lower']) for(const cheap of [true,false])
  for(let bin=0;bin<IRID_BINS;bin++) wings.add(wingModel(model,part,side,0,bin,cheap));
function solidColor(mesh,r,g,b) {
  if(masks.has(mesh)) return masks.get(mesh);
  const mask=new Float32Array(mesh);
  for(let i=3;i<mask.length;i+=6){mask[i]=r;mask[i+1]=g;mask[i+2]=b;}
  masks.set(mesh,mask);return mask;
}
const draw=Projector.prototype.draw;
Projector.prototype.draw=function(m,x,y,z,yaw,pitch,scale,...rest){
  // Track the avatar's head hull separately for each camera, including reflections.
  const hull=boxesOf(m)?.[0];
  if(hull?.y===1.59 && hull.w===.42 && hull.d===.36) headEyes.push({...this.eye});
  if(form && m?.length===form.vertices.length && Math.abs(m[3]-form.vertices[3])<.0001) drawn={x,y,z,yaw,pitch,scale};
  if(m?.length===216 && Math.abs(m[3]-0x55/255)<.001 && Math.abs(m[4]-0xdf/255)<.001 && Math.abs(m[5]-0x95/255)<.001) dust++;
  if(diagnose && wings.has(m)) m=solidColor(m,1,0,1);
  if(diagnose && form && m?.length===form.vertices.length && Math.abs(m[3]-form.vertices[3])<.0001) {
    const pose={x,y,z,yaw,pitch}, screen=z=>this.project(...gripPoint(pose,[0,CHALK_AXIS_Y*CHALK_SCALE,z*CHALK_SCALE]));
    projected.push({eye:{...this.eye},nib:screen(form.nibZ),grip:screen(-.133)});
    m=solidColor(m,0,1,0);
  }
  return draw.call(this,m,x,y,z,yaw,pitch,scale,...rest);
};
window.compareChalk=()=>{
  const photo=document.createElement('canvas');photo.width=490;photo.height=306;
  const c=photo.getContext('2d');
  c.fillStyle='#171922';c.fillRect(0,0,photo.width,photo.height);
  for(const [row,amount,label] of [[0,1,'Full'],[1,.5,'Half'],[2,.015,'Nearly spent']]){
    const top=row*99+5;
    c.fillStyle='#f2ebdd';c.font='19px monospace';c.fillText(label,12,top+55);
    for(const [x,y,w,ink] of chalkSprite(chalkForm(vertices,amount))){
      c.fillStyle='#'+ink.toString(16).padStart(6,'0');
      c.fillRect(169+x*5,top+91-y*5,w*5,5);
    }
  }
  return photo.toDataURL('image/png').split(',')[1];
};
window.frame=async ({writing,third=false,peer,left,x,wing=false,diagnostic=false,wrist=third})=>{
  diagnose=diagnostic; p.wrist=wrist;
  if(wing) p.wings=3; else delete p.wings;
  dust=0; const chalkColor=0x55df95; form=chalkForm(vertices,left,chalkColor);
  const tip={x,y:.018,z:.54}, holder=peer?1:0;
  const prop={id:object.id,kind:'chalk',x:0,y:.01,z:0,holder,chalkLeft:left,chalkColor,
    ...(writing&&peer?{chalkTip:tip}:{})};
  const players=peer?[null,{...p,seat:1}]:[p];
  const camera=third||peer?{x:-2.6,y:1.35,z:1.7,yaw:122,pitch:-12}:null;
  let headFrames=0;
  for(let i=0;i<22;i++) {
    headEyes=[];
    projected=[];
    view.render({me:peer?null:p,players,seat:peer?-1:0,third,wheelDevice:third?1:0,camera,half:STAGE_HALF,roomKey:STAGE,roof:true,
      stageScheme:'practice',objects:[object],items:[prop],chalk:writing?Array.from({length:holder+1},(_,i)=>i===holder?[[{x:x-.65,y:.018,z:.54},tip]]:[]):[],
      chalkLocal:writing&&!peer?[tip]:[],
      // Use the same light for the green chalk and magenta wing pixel checks at any hour.
      shadows:false,sunAt:.34,stats:true,worldTime:performance.now()/1000});
    const lens=view.aimOrigin();
    if(headEyes.some(e=>Math.hypot(e.x-lens.x,e.y-lens.y,e.z-lens.z)<.02)) headFrames++;
    await new Promise(requestAnimationFrame);
  }
  const nib=gripPoint(drawn,[0,CHALK_AXIS_Y*CHALK_SCALE,form.nibZ*CHALK_SCALE]);
  const eye=view.aimOrigin(),ray=view.aimForward();
  const mark=projected.find(p=>Math.hypot(p.eye.x-eye.x,p.eye.y-eye.y,p.eye.z-eye.z)<.02);
  return {drawn,nib,dust,eye,ray,mark,headFrames,sprite:chalkSprite(form),grid:canvas.raxStats.grid,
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
    // This fixture replaces the client that dismisses the console boot screen.
    if (ff1) await page.evaluate(()=>document.documentElement.classList.remove('rax-boot'));
    let full,previous;
    for(const [name,writing,third,peer,left,x] of [
      ['idle',false,false,false,1,0],['start',true,false,false,1,-.18],['moving',true,false,false,.35,-.3],
      ['third',true,true,false,.3,-.22],['peer',true,true,true,.25,-.21],['peer-moving',true,true,true,.25,-.39]]) {
      const row=await page.evaluate(s=>frame(s),{writing,third,peer,left,x});
      assert.equal(row.backend,ff1?'webgl2':'webgpu');
      if(third) assert(row.headFrames>0,'external camera sees the writer’s head');
      else assert.equal(row.headFrames,0,'bare first-person view stays clear');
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
        if(name==='moving' || name==='peer-moving') assert(row.dust>=3,'several crumbs match the moving stick pigment '+JSON.stringify({name,dust:row.dust}));
      } else assert(row.dust===0 && row.drawn.y>.6);
      if(name==='start') assert(row.drawn.y<previous.drawn.y-.25,'first-person hand reaches toward the floor');
      previous=row;
      if(process.env.RAX_CHALK_DRAW_CAPTURE) await page.screenshot({path:join(process.env.RAX_CHALK_DRAW_CAPTURE,(ff1?'ff1':'desktop')+'-'+name+'.png')});
    }
    for(const x of [-.25,.25]) {
      const capture=async(writing,diagnostic=true)=>{
        const state=await page.evaluate(s=>frame(s),{x,writing,left:1,wing:true,diagnostic,wrist:true});
        assert.equal(state.headFrames,0,'wrist equipped: head stays hidden through the stroke and recovery');
        const img=PNG.sync.read(await page.screenshot());
        let wings=0, nibPixels=0, crossed=0;
        const norm=q=>[(1+q.x)*img.width/2,(1-q.y)*img.height/2];
        const a=state.mark && norm(state.mark.grip),b=state.mark && norm(state.mark.nib);
        for(let y=0;y<img.height-44;y++) for(let x=0;x<img.width;x++) {
          const i=4*(y*img.width+x),r=img.data[i],g=img.data[i+1],blue=img.data[i+2];
          const membrane=r>160 && blue>160 && g<65;
          if(membrane) wings++;
          if(!a || !b) continue;
          const dx=b[0]-a[0],dy=b[1]-a[1];
          const t=Math.max(0,Math.min(1,((x-a[0])*dx+(y-a[1])*dy)/(dx*dx+dy*dy||1)));
          if(Math.hypot(x-a[0]-t*dx,y-a[1]-t*dy)>8) continue;
          if(membrane) crossed++;
          if(g>130 && r<60 && blue<80) nibPixels++;
        }
        return {state,wings,nibPixels,crossed};
      };
      const idle=await capture(false), busy=await capture(true);
      assert(idle.wings>80,'both shoulder wings remain visible on a downward glance '+idle.wings);
      assert(busy.state.eye.y<idle.state.eye.y-.45 && busy.state.eye.z>idle.state.eye.z+.48,'wearer lowers and leans forward');
      for(const k of ['x','z']) {
        const at=({eye,ray})=>eye[k]+ray[k]*(.018-eye.y)/ray.y;
        assert(Math.abs(at(busy.state)-at(idle.state))<.045,'centre aim stays on the same mark while kneeling');
      }
      assert(busy.state.mark?.nib && busy.state.mark?.grip && busy.nibPixels>35,'chalk is visible in the work area '+JSON.stringify([x,busy.nibPixels,busy.state.mark]));
      assert(busy.crossed<5,'folded wing stays clear of the hand and stick '+busy.crossed);
      if(process.env.RAX_CHALK_DRAW_CAPTURE){
        await capture(true,false);
        await page.screenshot({path:join(process.env.RAX_CHALK_DRAW_CAPTURE,(ff1?'ff1':'desktop')+'-wings-'+(x<0?'right':'left')+'.png')});
      }
      const released=await capture(false);
      assert(Math.abs(released.state.eye.y-idle.state.eye.y)<.035 && released.wings>80,'wearer stands and the ordinary glance returns');
    }
    if(!ff1 && process.env.RAX_CHALK_DRAW_CAPTURE) {
      const {writeFile}=await import('node:fs/promises');
      await writeFile(join(process.env.RAX_CHALK_DRAW_CAPTURE,'wear.png'),Buffer.from(await page.evaluate(()=>compareChalk()),'base64'));
    }
    await page.close();
  }
  console.log('Equipped wings clear the drawing hand, the first-person eye bends and recovers, and third-person and peer chalk poses reach their marks on WebGPU and FF1 WebGL2.');
}finally{await browser?.close();await server.close();}
