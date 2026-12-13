import test from 'node:test';
import assert from 'node:assert/strict';
import {tabletMeshes,tabletPlayer} from '../bowl-tablet.mjs';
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
  let frame, sources=0, stops=0, disconnected=0;
  const node=()=>({connect(n){return n;},disconnect(){disconnected++;}});
  const context={currentTime:20,createGain:()=>({...node(),gain:{setTargetAtTime(){}}}),
    createBufferSource:()=>({...node(),start(at,offset){sources++;assert.equal(offset,2);},stop(){stops++;}})};
  const mix={clock:()=>10000,ready:true,audio:context,positionedOutput:()=>node()};
  const clip={width:4,height:2,indexAt:t=>Math.floor(t*144),decode(i,pixels){frame=i;pixels.fill(255);}};
  const player=tabletPlayer(()=>mix,async()=>clip,async()=>({duration:8}));
  const pixels=new Uint8Array(4*2*4);
  player.update(true,1);await Promise.resolve();
  player.update(true,1);await Promise.resolve();
  context.currentTime=20.25;player.update(true,1);player.paint(pixels,4,2);
  assert.equal(frame,324);assert.equal(sources,1);assert.equal(player.paint(pixels,4,2),false);
  player.update(false,1); assert.equal(stops,1);assert.equal(disconnected,3);
  assert.equal(player.paint(pixels,4,2),false);
});
