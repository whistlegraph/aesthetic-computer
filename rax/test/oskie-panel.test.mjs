import test from 'node:test';
import assert from 'node:assert/strict';
import { oskiePad } from '../pieces/oskie-panel.mjs';
import { createPanelScene } from '../pieces/oskie-scene.mjs';
import { packPicture, readPicture } from '../oskie-stream.mjs';
import { panelAxes, panelHit } from '../panel.mjs';
import { OSKIE_PANEL, POOL_PANEL, WALK } from '../bowl-walk.mjs';
import { jukebox, jukeboxAt, gameAddress, nextGame, jukeboxStepAt, allCabinets, railGlass } from '../rail-bank.mjs';
import { bowlRay } from '../skate-bowl.mjs';
import { bowlLevel, DRAIN_AT } from '../bowl-ship.mjs';

test('eleven games rotate on the room clock and can be stepped in both directions',()=>{
  assert.equal(new Set(jukebox).size,11);
  for (const [i,slug] of jukebox.entries()) {
    assert.ok(gameAddress(slug));
    assert.equal(jukeboxAt(12000*i),slug);
    assert.equal(jukeboxAt(12000*i+11999),slug);
    assert.equal(nextGame(slug,1),jukeboxAt(12000*(i+1)));
    assert.equal(nextGame(nextGame(slug,1),-1),slug);
  }
  assert.equal(jukeboxAt(120000),'flower-eater');
  assert.equal(gameAddress('flower-eater'),'oskie-panel');
  assert.equal(jukeboxAt(132000),jukebox[0]);
  assert.equal(gameAddress('drift-carts-2'),'drift-carts-2');
  assert.equal(gameAddress('nopaint'),undefined);
});

test('one southwest glass and two switches clear the water and the bank', () => {
  const p = OSKIE_PANEL, {across,up,through} = panelAxes(p);
  assert.ok(p.x < 0 && p.z < 0);
  assert.ok(Math.hypot(p.x-POOL_PANEL.x,p.z-POOL_PANEL.z) > 20);
  for (const {face} of allCabinets) for (const key of Object.keys(p)) assert.equal(face[key],p[key]);
  const dir = {x:through[0],y:through[1],z:through[2]};
  const eyeAt = ([x,y,z]) => ({x:x-dir.x,y:y-dir.y,z:z-dir.z});
  railGlass((a,b,c,ink,{uv,texture})=>{
    assert.equal(texture,23);
    for (const [i,v] of [a,b,c].entries()) {
      assert.ok(v[1]>bowlLevel(DRAIN_AT));
      assert.ok(uv[i].every(t=>t>0 && t<1));
      assert.ok(bowlRay(eyeAt(v),dir,1.4,WALK.inner).t>1);
    }
  },p,23);
  for (const [col,row,inside,step] of [[128,128,true,0],[6,6,false,0],[14,2,true,0],
      [-28,128,false,-1],[284,128,false,1],[283,180,false,0],[257,10,false,0]]) {
    const eye = eyeAt([p.x,p.y,p.z].map((n,i) => n+up[i]*(.5-row/p.rows)*p.h+across[i]*(.5-col/p.cols)*p.w));
    assert.equal(!!panelHit(p,eye,dir),inside);
    assert.equal(jukeboxStepAt(eye,dir,1.5),step);
    assert.equal(jukeboxStepAt(eye,dir,.5),0);
    if (inside || step) {
      assert.ok(bowlRay(eye,dir,1.3,WALK.inner).t>1);
      assert.equal(panelHit(POOL_PANEL,eye,dir),null);
    }
  }
});

test('Oskie receives gamepad axes and buttons except host navigation', () => {
  const sticks = {LS:[-.3,.6],RS:[.8,-.4]};
  assert.deepEqual(oskiePad(sticks,Array(17).fill(true)), {
    connected:true, leftX:-.3, leftY:-.6, rightX:.8, rightY:.4,
    down:['A','B','X','Y','LeftShoulder','RightShoulder','LeftTrigger','RightTrigger',
      'Menu','LeftStick','RightStick','ArrowUp','ArrowDown','ArrowLeft','ArrowRight']
  });
  assert.deepEqual(oskiePad(sticks,{8:true}).down,[]);
});

test('the stream keeps every visible pixel and a filtering margin around the stone',()=>{
  const pixels=new Uint8ClampedArray(256*256*4), grid=new Uint16Array(65536);
  for (let y=0;y<256;y++) for (let x=0;x<256;x++)
    pixels.set([((x+y*5)>>5)&1 ? 255 : 0, y%16*17, 170, 255],4*(x+y*256));
  const full=packPicture(pixels,grid), shaped=packPicture(pixels,grid,OSKIE_PANEL.span);
  assert.ok(shaped.length<full.length);
  const received=new Uint8ClampedArray(pixels.length);
  assert.ok(readPicture(shaped,received));
  for (let y=0;y<256;y++) {
    const [start,end]=OSKIE_PANEL.span(y);
    if (start===end) continue;
    const left=4*(y*256+Math.max(0,start-4)), right=4*(y*256+Math.min(256,end+4));
    assert.deepEqual(received.subarray(left,right),pixels.subarray(left,right));
  }
});

test('the worker clips faces and keeps a depth sample at each corner of a panel pixel',()=>{
  const width=16,height=16;
  let image;
  const scene=createPanelScene({width,height,getContext:()=>({
    createImageData:(w,h)=>({data:new Uint8ClampedArray(w*h*4)}),
    putImageData:data=>{image=data;},
  })});
  const pixel=(x,y)=>[...image.data.slice(4*(y*width+x),4*(y*width+x+1))];
  scene.setLogicalSize(8,8);
  scene.beginFrame();
  const fill=(z,r)=>{
    // Opposite winding, a shared diagonal and coordinates outside the viewport.
    scene.triangle3d(-2,-2,z, 10,-2,z, 10,10,z, r,0,0);
    scene.triangle3d(-2,-2,z, -2,10,z, 10,10,z, r,0,0);
  };
  fill(0,255);
  scene.present();
  for (let y=0;y<height;y++) for (let x=0;x<width;x++) assert.deepEqual(pixel(x,y),[255,0,0,255]);
  scene.triangle3d(0,0,-1, 8,0,1, 0,8,-1, 0,255,0);
  fill(1,190);
  scene.present();
  assert.deepEqual(pixel(1,1),[0,255,0,255]);
  assert.deepEqual(pixel(12,1),[255,0,0,255]);
  assert.equal(scene.heavy,false);
  fill(0,160); fill(0,90);
  scene.present();
  assert.equal(scene.heavy,true);
  assert.deepEqual(pixel(12,1),[90,0,0,255]);
  scene.beginFrame();
  scene.triangle3d(4,4,0, 4,4,1, 6,6,0);
  scene.present();
  assert.ok(image.data.every(x=>x===0));
  assert.equal(scene.heavy,false);
});
