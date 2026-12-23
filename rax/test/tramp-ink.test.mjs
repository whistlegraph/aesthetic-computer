import test from 'node:test';
import assert from 'node:assert/strict';
import { createKidLispScreen } from '../../system/public/aesthetic.computer/lib/kidlisp-screen.mjs';
import { TRAMP_INK, createTrampInk, readTramp, matPoint, touchInk } from '../tramp-ink.mjs';
import { ALPHABET } from '../tramp-alphabet.mjs';
import { animalSprite } from '../tramp-animals.mjs';
import { TRAMP_BED as bed } from '../tramp-bowl.mjs';
import { TRAMP_SIDE as size, createVideotramp, TIDEPOOL, TRAMP_SOURCES } from '../videotramp.mjs';
import { bounceCounter } from '../trampoline-combo.mjs';
import { videotramp, trampInkLayer } from '../trampoline-props.mjs';
import { skinOf, SKIN_FLOATS } from '../skin.mjs';

const open = () => createKidLispScreen(TRAMP_INK,{width:size,height:size,logical:size});
const pixel = (p,x,y)=>[...p.slice((size*y+x)*4,(size*y+x+1)*4)];
const rider = (x,z,letters=1,phase='compress')=>({alive:true,life:2,x:x+bed.x,z:z+bed.z,
  trampolineBeat:{phase,letters,progress:.52}});

test('Tidepool moves on its own clock and stays out of the main mat rotation',async()=>{
  const pool=createVideotramp({},TIDEPOOL.code), main=createVideotramp({});
  assert.ok(!Object.values(TRAMP_SOURCES).includes(TIDEPOOL.source));
  for (let bell=0;bell<6;bell++) {
    pool.update(bell); main.update(bell);
    assert.equal(pool.code,'tidepool');
    assert.equal(main.code,['bop','roz','berz'][bell%3]);
  }
  pool.command('/tramp $berz',7);
  assert.equal(pool.code,'berz');
  pool.command('/tramp tidepool',7);
  assert.equal(pool.code,'tidepool');
  assert.equal(main.select('tidepool'),false);
  const screen=await createKidLispScreen(TIDEPOOL.source,{width:size,height:size,logical:size});
  const first=screen.step().slice();
  for (let i=0;i<12;i++) screen.step();
  assert.notDeepEqual(first,screen.pixels);
  assert.ok(new Set(new Uint32Array(first.buffer)).size>10);
});

test('only the centred animal is printed on the resting cloth for each letter',async()=>{
  let draw;
  const screen=await open(), art=createTrampInk({register(name,paint){draw=paint;}},async()=>screen);
  const layer=new Uint8ClampedArray(size*size*4);
  for (const [i,{animal}] of ALPHABET.entries()) {
    const p=rider(0,0,i+1,'rise');
    art.update([p],p,0,true);
    draw(layer,size,size);
    const sprite=animalSprite(animal);
    let area=0;
    sprite.draw((x,y,w,h)=>{area+=w*h;},64,64+sprite.height,2);
    let printed=0;
    for(let k=3;k<layer.length;k+=4) if(layer[k]) printed++;
    assert.equal(printed,area,animal);
  }
});

test('both feet reach one KidLisp piece and lift independently, even on a recycled seat',async()=>{
  const screen=await open(), events=[];
  const point=screen.point;
  screen.point=(...args)=>{events.push(args); point(...args);};
  const step=touchInk(screen), hand=(x,y,life=1)=>({x,y,life});
  assert.equal(step(new Map()),null);
  let ink=step(new Map([[0,hand(26,32)],[5,hand(92,32)]]));
  assert.deepEqual(events.splice(0),[['touch',26,32,0],['touch',92,32,5]]);
  assert.deepEqual(pixel(ink,56,32),[40,249,246,255]); // the chord
  assert.deepEqual(pixel(ink,56,33),[255,240,119,255]);
  for (const x of [26,92]) {
    assert.deepEqual(pixel(ink,x+3,28),[255,248,255,255]);
    assert.equal(pixel(ink,x+5,24)[0],0); // clear between rings
  }
  ink=step(new Map([[5,hand(84,64)]]));
  assert.deepEqual(events.filter(e=>e[0]==='lift'),[['lift',26,32,0]]);
  assert.deepEqual(events.at(-1),['draw',84,64,5]);
  assert.deepEqual(pixel(ink,26,16),[255,240,119,255]); // launch sparks
  assert.deepEqual(pixel(ink,84,64),[255,250,164,255]);
  step(new Map([[5,hand(70,44,2)]]));
  assert.deepEqual(events.slice(-2),[['lift',84,64,5],['touch',70,44,5]]);
  assert.ok(step(new Map()));
  for (let i=0;i<30;i++) ink=step(new Map());
  assert.equal(ink,null);
});

test('a delayed landing can join a fresh launch without holding the first pen down',async()=>{
  const screen=await open(), events=[], point=screen.point;
  screen.point=(...args)=>{events.push(args); point(...args);};
  const step=touchInk(screen);
  const contact=(id,x)=>new Map([[id,{x,y:32,life:1}]]);
  step(contact(0,24));
  step(new Map());
  for (let i=0;i<4;i++) step(new Map());
  let ink=step(contact(1,104));
  assert.deepEqual(events.map(([type,,,id])=>[type,id]),[
    ['touch',0],['draw',0],['lift',0],['touch',1],
  ]);
  assert.deepEqual(pixel(ink,64,32),[40,249,246,255]);
  step(new Map());
  for (let i=0;i<8;i++) step(new Map());
  ink=step(contact(2,24));
  assert.notDeepEqual(pixel(ink,64,32),[40,249,246,255]);
});

test('each rider sees their own letter, a spectator follows the first, the main mat contributes no pen',()=>{
  const a=rider(-2,-3,26), b=rider(1,2,4), me=rider(3,0,5);
  const people=[a,null,b,{...a,alive:false},{...b,trampolineBeat:{phase:'compress',rebounds:2}}];
  const local=readTramp(people,me,2);
  assert.equal(local.lesson.letter,'E');
  assert.deepEqual([...local.hands.keys()],[0,2]);
  assert.deepEqual(local.hands.get(2),{x:matPoint(me)[0],y:64,life:2});
  assert.equal(readTramp(people,null,-1).lesson.letter,'Z');
  me.trampolineBeat.phase='rise';
  assert.deepEqual([...readTramp(people,me,2).hands.keys()],[0]);
  assert.equal(readTramp([],null,-1).lesson.letter,'A');
});

test('the printed mat shares every sprung vertex and its UVs follow the riders',()=>{
  const edge=bed.half-bed.springs;
  assert.deepEqual(matPoint(rider(-edge,0)),[0,64]);
  assert.deepEqual(matPoint(rider(0,edge)),[64,127]);
  const cloth=videotramp([],8,bed), layer=trampInkLayer(cloth,9);
  assert.equal(layer.buffer,cloth.buffer);
  assert.equal(trampInkLayer(cloth,9),layer);
  const keys=skinOf(layer);
  for (let t=0;t<keys.length;t+=SKIN_FLOATS) {
    assert.equal(keys[t],9);
    assert.equal(skinOf(cloth)[t],8);
    for (let i=0;i<3;i++) {
      const j=18*t/SKIN_FLOATS+6*i;
      const [u,v]=matPoint(rider(cloth[j],cloth[j+2]));
      assert.ok(Math.abs(u/size-keys[t+1+2*i])<=1/size);
      assert.ok(Math.abs(v/size-keys[t+2+2*i])<=1/size);
    }
  }
});

test('each word has a distinct animal and the full lesson fits above the mat',()=>{
  const faces=new Set();
  for (const [i,{letter,animal,examples}] of ALPHABET.entries()) {
    assert.ok(examples.some(e=>e.word===animal));
    const sprite=animalSprite(animal), runs=[];
    sprite.draw((...a)=>runs.push(a),14,21,1);
    assert.ok(runs.length>30 && runs.every(r=>r.every(Number.isFinite)));
    faces.add(JSON.stringify(runs));
    for (const [w,h] of [[128,238],[195,422],[320,180],[480,280],[640,360]]) {
      const plan=bounceCounter(i+1,w,h,4,true);
      const [a,b]=plan.sides.map(s=>s.bounds), c=plan.bounds;
      assert.ok(a.x+a.w+2<=c.x && c.x+c.w+2<=b.x,letter+' '+w);
      assert.ok(a.x>=0 && b.x+b.w<=w && Math.max(a.y+a.h,b.y+b.h)<h/2,letter+' '+w);
    }
  }
  assert.equal(faces.size,26);
});

test('reduced motion keeps a steady picture, changes letters, and clears old ink on exit',async()=>{
  let paint;
  const screen=await open();
  const art=createTrampInk({register(name,p){paint=p;}},async()=>screen);
  const pixels=new Uint8ClampedArray(size*size*4);
  const render=(p,still=true)=>{
    art.update([p],p,0,still);
    paint(pixels,size,size);
    return pixels.slice();
  };
  const idle=render(null);
  await Promise.resolve();
  const a=rider(0,0,2,'rise'), b=render(a);
  assert.equal(art.status().animal,'bat');
  assert.notDeepEqual(b,idle);
  assert.deepEqual(render(rider(-3,1,2,'fall')),b);
  assert.notDeepEqual(render(a,false),b);
  const contact=render(rider(0,0,1),false);
  assert.deepEqual(pixel(contact,64,64),[255,255,255,255]);
  assert.ok(art.status().live && art.status().echo);
  assert.deepEqual(render(null),idle);
});
