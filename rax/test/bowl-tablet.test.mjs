import test from 'node:test';
import assert from 'node:assert/strict';
import {tabletFace,tabletMeshes,tabletPlayer} from '../bowl-tablet.mjs';
import {BOWL_TABLET,GLASS,tabletFoot} from '../glass.mjs';
import {skinOf} from '../skin.mjs';

test('the tablet faces the mat, tilts up and stands clear of the mirror',()=>{
  const {screen}=tabletMeshes();
  assert.ok(tabletFoot.xMin>GLASS.x+GLASS.w/2);
  assert.ok(BOWL_TABLET.y>tabletFoot.yMax);
  assert.ok(screen[1]>screen[13] && screen[2]>screen[14]);
  assert.deepEqual([...skinOf(screen)].slice(1,7),[1,0,0,0,0,1]);
});

test('one nearby eight-second voice drives the pixels and disconnects when the bowl is left',async()=>{
  let clock=10000, frame, starts=[], stops=0, disconnected=0;
  const node=()=>({connect(n){return n;},disconnect(){disconnected++;}});
  const context={currentTime:20,createGain:()=>({...node(),gain:{setTargetAtTime(){},setValueAtTime(){},linearRampToValueAtTime(){},cancelAndHoldAtTime(){}}}),
    createBufferSource:()=>({...node(),playbackRate:{setValueAtTime(v){this.value=v}},start(at,offset){starts.push(offset);},stop(){stops++;}})};
  const mix={clock:()=>clock,ready:true,audio:context,positionedOutput:()=>node()};
  const clip={width:4,height:2,indexAt:t=>Math.floor(t*144),decode(i,pixels){frame=i;pixels.fill(255);}};
  const player=tabletPlayer(()=>mix,async()=>clip,async()=>({duration:8}));
  const pixels=new Uint8Array(4*2*4);
  player.update(true,1);await Promise.resolve();
  player.update(true,1);await Promise.resolve();
  context.currentTime=20.25;player.update(true,1);player.paint(pixels,4,2);
  assert.equal(frame,324);assert.deepEqual(starts,[2]);assert.equal(player.paint(pixels,4,2),false);
  const point = (name,x,y=72) => player.act({event:{pointer:1,x,y,is:q=>q===name}});
  point('touch',0);point('draw',170);
  const target = 170/(tabletFace.cols-1)*(8-1/144);
  point('draw',170,0);
  context.currentTime += .5;player.update(true,1);player.paint(pixels,4,2);
  assert.equal(frame, Math.floor((target+1)*144));
  point('lift',170);
  assert.ok(Math.abs(starts.at(-1)-(target+1))<1e-9);
  context.currentTime += .25;player.update(true,1);player.paint(pixels,4,2);
  assert.equal(frame, Math.floor((target+1.25)*144));
  assert.equal(player.singer,"bea");
  clock += 8000;player.update(true,1);assert.equal(player.singer,"june");
  for (const singer of ['ruth','ada','bea']) {
    await Promise.resolve();clock+=8000;player.update(true,1);
    assert.equal(player.singer,singer);
  }
  player.update(false,1);assert.ok(stops>=starts.length);assert.equal(disconnected,2+starts.length*2);
  assert.equal(player.paint(pixels,4,2),false);
});
