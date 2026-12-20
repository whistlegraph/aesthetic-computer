// Run the flower finishes through the actual shadow stencil and court lights.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { createRaxServer } from '../server.mjs';
import { launchChrome, finishRenderPage } from './render-fixture.mjs';

async function render(backend) {
  const {PETAL_SURFACE,STEM_SURFACE,EYE_SURFACE,FACE_SURFACE,FLOWER_INK_SURFACE,FLOWER_GLOW_SURFACE}=await import('./skin.mjs');
  const swatches={
    petal:[PETAL_SURFACE,[180,48,72]],
    stem:[STEM_SURFACE,[48,142,64]],
    face:[FACE_SURFACE,[160,160,160]],
    eye:[EYE_SURFACE,[6,6,6],.2,.2],
    glint:[EYE_SURFACE,[6,6,6],.68,.76],
    grass:[FLOWER_INK_SURFACE,[90,170,115]],
    fire:[FLOWER_GLOW_SURFACE,[255,128,16]],
    dark:[PETAL_SURFACE,[23,32,44]],
    pale:[PETAL_SURFACE,[242,210,180]],
    ground:[-1,[160,160,160]],
  };
  const canvas=document.querySelector('canvas'), width=32*Object.keys(swatches).length, height=64;
  let host;
  if (backend==='WebGPU') {
    const {LensScene3D}=await import('./lens-host.mjs');
    const adapter=await navigator.gpu.requestAdapter();
    host=new LensScene3D(canvas,await adapter.requestDevice(),{shadows:true});
    await host.ready;
  } else host=await (await import('./lens-host-gl.mjs')).LensScene3DGL.create(canvas,{shadows:true});
  host.resize(width,height);
  const ctx=document.createElement('canvas').getContext('2d',{willReadFrequently:true});
  ctx.canvas.width=width;
  ctx.canvas.height=height;
  const {scene}=host;
  function strip(x,end,z,rgb) {
    scene.triangle(x,0,z,end,0,z,x,height,z,...rgb,width,height);
    scene.triangle(x,height,z,end,0,z,end,height,z,...rgb,width,height);
  }
  function frame(shaded,night=false,shift=0) {
    host.beginFrame();
    Object.values(swatches).forEach(([tag,rgb,u=.25,v=.25],i)=>{
      const at=scene.triangleCount*12;
      strip(i*32,i*32+32,0,rgb);
      for(let j=at;j<at+24;j+=4) scene.uvs.set([(u+shift)/4,(v-shift)/4,1/4,tag],j);
    });
    const shadow=shaded ? {first:scene.triangleCount,count:2,shade:[.3,.3,.3]} : null;
    if (shaded) strip(0,width,1,[0,0,0]);
    const metal={layer:-1,up:[0,1,0],lamp:[0,.6,-.8],power:night ? .35 : 1,seaEye:[0,0,0],shift:[0,0]};
    const lens={lit:true,sx:4,sy:4,wide:1,lens:0,fovea:.45,over:1,glaze:0,dof:0,mist:0,time:1,unit:1/width};
    const lights=[night ? 1 : .78,.88,0,1,.25,.45,-1];
    host.present({clear:night ? [.05,.04,.16,1] : [.42,.68,.9,1],lights,metal,lens,shadow});
    ctx.drawImage(canvas,0,0);
    const pixels=ctx.getImageData(0,height/2,width,1).data;
    return Object.fromEntries(Object.keys(swatches).map((name,i)=>{
      const x=4*(i*32+16);
      return [name,Array.from(pixels.slice(x,x+3))];
    }));
  }
  const result={sun:frame(false),shade:frame(true),night:frame(true,true)};
  // Move the same strokes through the drawing. Only eye reflections use UVs.
  const moved=frame(false,false,.73);
  for (const name of ['petal','stem','face','dark','pale']) {
    if (moved[name].some((c,i)=>Math.abs(c-result.sun[name][i])>1))
      throw new Error(name+' picked up a pattern from the drawing coordinates');
  }
  if (moved.glint[1]>=result.sun.glint[1]-100) throw new Error('Missing eye reflection');
  if (host.device) await host.device.queue.onSubmittedWorkDone();
  if (host.gl?.getError()) throw new Error('WebGL error');
  return result;
}

const app=createRaxServer({guests:true,listHandles:async()=>[]});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  browser=await launchChrome();
  let reference;
  for (const backend of ['WebGPU','WebGL']) {
    const page=await browser.newPage();
    const errors=[];
    page.on('pageerror',e=>errors.push(e.message));
    page.on('console',m=>{
      if (/validation error|error while parsing WGSL|INVALID_OPERATION/i.test(m.text())) errors.push(m.text().slice(0,360));
    });
    await page.route('**/flower-light',r=>r.fulfill({contentType:'text/html',body:'<canvas></canvas>'}));
    await page.goto('http://127.0.0.1:'+app.server.address().port+'/flower-light');
    const frames=await page.evaluate(render,backend);
    const {sun,shade,night}=frames;
    assert.deepEqual(errors,[]);
    const details=backend+' '+JSON.stringify(frames);
    // The stencil must actually darken the ground. The flowers lose only
    // direct sun, with enough change left to see the folds as they turn.
    assert.ok(shade.ground[0]<.65*sun.ground[0],details);
    for (const [name,c] of [['petal',0],['face',0],['stem',1],['grass',1]]) {
      assert.ok(shade[name][c]>.68*sun[name][c] && shade[name][c]<sun[name][c]-8,details);
      assert.ok(night[name][c]>100,details);
    }
    for (const frame of Object.values(frames)) {
      assert.ok(frame.petal[0]>2*frame.petal[1],details);
      assert.ok(frame.dark[2]>64 && frame.pale[0]>frame.pale[2]+10 && frame.pale[0]<255,details);
      assert.ok(frame.glint[1]>175 && frame.eye[1]<25,details);
      assert.ok(frame.fire[0]>230 && frame.fire[1]>110 && frame.fire[2]<24,details);
    }
    const rgb=Object.values(frames).flatMap(frame=>Object.values(frame).flat());
    if (reference) assert.ok(rgb.every((c,i)=>Math.abs(c-reference[i])<=3),details);
    reference=rgb;
    console.log(backend,'passed flower colour, sun, shadow, night, catchlight and fire checks');
    await finishRenderPage(page);
  }
} finally {
  await browser?.close();
  await app.close();
}
