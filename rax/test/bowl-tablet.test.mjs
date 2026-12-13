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
  const target = (2.25+170/(tabletFace.cols-1)*8)%8;
  point('draw',170,0);
  context.currentTime += .5;player.update(true,1);player.paint(pixels,4,2);
  assert.equal(frame, Math.floor((target+1)%8*144));
  point('lift',170);
  assert.ok(Math.abs(starts.at(-1)-(target+1)%8)<1e-9);
  context.currentTime += .25;player.update(true,1);player.paint(pixels,4,2);
  assert.equal(frame, Math.floor((target+1.25)%8*144));
  assert.equal(player.singer,"bea");
  clock += 8000;player.update(true,1);assert.equal(player.singer,"june");
  for (const singer of ['ruth','ada','bea']) {
    await Promise.resolve();clock+=8000;player.update(true,1);
    assert.equal(player.singer,singer);
  }
  player.update(false,1);assert.ok(stops>=starts.length);assert.equal(disconnected,2+starts.length*2);
  assert.equal(player.paint(pixels,4,2),false);
});

test('the singer texture carries the two strands and its own seekable red timeline',async()=>{
  const w=256,h=144, pixels=new Uint8Array(w*h*4);
  const rgb=(x,y)=>Array.from(pixels.subarray((y*w+x)*4,(y*w+x)*4+3));
  const clip={width:1,height:1,indexAt:()=>0,decode(_i,rgba){rgba.set([0,0,0,255]);}};
  const player=tabletPlayer(()=>({clock:()=>4000}),async()=>clip);
  player.update(true,1);await Promise.resolve();player.update(true,1);
  player.paint(pixels,w,h);
  assert.deepEqual(rgb(0,138),[255,51,68]);assert.deepEqual(rgb(255,138),[255,51,68]);
  assert.deepEqual(rgb(128,143),[255,255,255]);
  assert.ok(rgb(128,10)[2]>70 && rgb(10,66)[0]>120);
  const input=(name,x,y)=>player.act({event:{x,y,pointer:1,is:test=>test===name}});
  input('touch',128,72);input('draw',160,45);player.paint(pixels,w,h);
  assert.ok(rgb(160,45)[0]>140,'the pink and cyan strings meet at the grip on the picture');
  input('lift',160,45);input('touch',64,142);player.paint(pixels,w,h);
  assert.deepEqual(rgb(64,143),[255,255,255]);
  player.leave();
});
