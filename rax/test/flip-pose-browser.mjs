// Sample what the renderer actually submitted at fixed points in a flip.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { houseSmg, nadesFor, chalkFor, sprayFor } from '../armory.mjs';
import { STAGE } from '../world.mjs';

const objects = [
  houseSmg({id:'test-smg',x:0,z:0}), nadesFor(STAGE)[0], chalkFor(STAGE)[0], sprayFor(STAGE)[0],
  {id:'box-built',item:'poke',x:0,z:0,geometry:{boxes:[{x:0,y:.08,z:.14,w:.123,h:.08,d:.25,color:0xff9140}]}},
];
const fixture = `
import {createView} from './view.mjs';
import {spawn, STAGE, STAGE_HALF, playerTurn} from './world.mjs';
import {gripPoint} from './sights.mjs';
import {Projector} from './project.mjs';
import {sourceFrame} from './object-language.mjs';
import {boxesOf} from './paint.mjs';
const view = await createView(document.querySelector('#game'));
const objects = ${JSON.stringify(objects)};
const base = {...spawn(0),x:1,y:5,z:-2,yaw:23,pitch:-64,onGround:false,wrist:true,alive:true};
// Start each sample with a fresh gait and no movement between frames.
const sprayMesh=sourceFrame(objects.find(o=>o.item==='spraypaint').geometry,0).vertices;
let heads, spray, loosePart, clock=1000;
performance.now=()=>clock;
const draw = Projector.prototype.draw;
Projector.prototype.draw = function(mesh,x,y,z,yaw,pitch,scale,roll,...args) {
  if(mesh.length === sprayMesh.length && sprayMesh.every((v,k)=>v === mesh[k])) spray={x,y,z,yaw,pitch,roll};
  const hull = boxesOf(mesh)?.[0];
  if (hull?.w === .123 && hull.d === .25) loosePart = {x,y,z,yaw,pitch,roll};
  if (hull?.y === 1.59 && hull.w === .42 && hull.d === .36)
    heads.push({eye:{...this.eye},at:gripPoint({x,y,z,yaw,pitch,roll},[0,1.59,0])});
  return draw.call(this,mesh,x,y,z,yaw,pitch,scale,roll,...args);
};
window.frame = async ({pose, index, outside}) => {
  const p = {...base,...pose}, object=objects[index];
  const item = {id:object.id,kind:object.item,x:1,y:4,z:-2,holder:0,ammo:10,chalkLeft:1};
  const filmSample = {actors:[], room:[]};
  clock += 500;
  heads = [];
  spray = loosePart = null;
  view.render({me:p,players:[p],seat:0,third:outside,wheelDevice:outside?1:0,
    camera:outside?{x:-.5,y:4.8,z:-.5,yaw:135,pitch:-15}:null,
    roomKey:STAGE,half:STAGE_HALF,roof:true,stageScheme:'practice',objects:[object],items:[item],
    filmSample,worldTime:1,shadows:false,sunAt:.34,bare:true});
  const [,x,y,z,yaw,pitch,,roll] = filmSample.actors.find(([mesh])=>mesh.indices);
  const inverse=playerTurn(p)?.inverse();
  const point = v => inverse ? inverse.point(...v) : v;
  const dir = v => inverse ? inverse.vector(...v) : v;
  const vector = ({x,y,z})=>[x,y,z];
  const gun = object.item==='spraypaint' ? spray : object.item==='poke' ? loosePart : view.gunPose(object.id);
  // Bank reflections draw the complete head from a different camera.
  const lens = view.aimOrigin();
  const head = heads.find(({eye})=>Math.hypot(eye.x-lens.x,eye.y-lens.y,eye.z-lens.z)<.02)?.at;
  const result = {
    eye:point(vector(view.aimOrigin())), forward:dir(vector(view.aimForward())), up:dir(view.cameraUp()),
    torso:point([x,y,z]), neck:point(gripPoint({x,y,z,yaw,pitch,roll},[0,1.5,0])),
    wrist:point(vector(view.wristSpeaker())),
    grip:gun && point(vector(gun)), tip:gun && point(gripPoint(gun,[0,.1,.4])),
    head:head ? point(head) : null, camera:vector(view.aimOrigin())
  };
  await new Promise(requestAnimationFrame);
  return result;
};`;
const app = createRaxServer({guests:false,listHandles:async()=>[]});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  browser = await chromium.launch({channel:existsSync('/Applications/Google Chrome.app')?'chrome':undefined,
    args:['--enable-unsafe-swiftshader']});
  const page = await browser.newPage({viewport:{width:640,height:400},reducedMotion:'reduce'});
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  await page.route('**/client.mjs*', r=>r.fulfill({contentType:'application/javascript',body:fixture}));
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/?gl=1&grain=0');
  await page.waitForFunction(()=>window.frame);
  const close = (a,b,what) => assert.ok(a && b && Math.hypot(...a.map((x,i)=>x-b[i]))<.045,
    what+' changed in body coordinates: '+a+' vs '+b);
  for (const outside of [false,true]) for (let index=0; index<objects.length; index++) {
    const render = pose => page.evaluate(options=>window.frame(options),{pose,index,outside});
    const rest=await render({});
    for (const [name,pose] of Object.entries({
      front:{footTrick:'frontflip',footFrames:8}, back:{footTrick:'backflip',footFrames:15},
      side:{footTrick:'sideflip',flipSide:-1,footFrames:10},
      twist:{footTrick:'frontflip',flipHeading:.93,flipOpen:{at:7,t0:.29,twist:1},footFrames:16,layoutT:.3},
      end:{footTrick:'frontflip',footFrames:30},
    })) {
      const frame=await render({...pose,flipTicks:30});
      if (process.env.FLIP_CAPTURE) await page.screenshot({path:join(process.env.FLIP_CAPTURE,
        [outside?'third':'first',objects[index].item,name].join('-')+'.png')});
      if(!outside) assert.equal(frame.head,null,'the first-person lens stays inside the head');
      const keys=outside ? ['camera','head'] : ['eye','forward','up'];
      for (const k of [...keys,'grip','tip','torso','neck','wrist']) close(frame[k],rest[k],objects[index].item+' '+name+' '+k);
    }
  }
  assert.deepEqual(errors,[]);
  console.log('First-person and outside views keep the body, head, wrist and props together through flips.');
} finally {
  await browser?.close();
  await app.close();
}
