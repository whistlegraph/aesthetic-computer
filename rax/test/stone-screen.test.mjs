import test from 'node:test';
import assert from 'node:assert/strict';
import {createPanel,createPanels} from '../panel.mjs';
import {stoneIdle,stoneScreensaver} from '../stone-screen.mjs';
import {noPaintDisplay} from '../no-paint-client.mjs';
import {paintCase} from '../no-paint-model.mjs';
import {railCases} from '../rail-bank.mjs';

test('the screens share one glint, but a wake gesture belongs to just one screen',()=>{
  let now=0;
  const saver=stoneScreensaver(()=>now), paint=stoneIdle(saver), games=stoneIdle(saver);
  const events=[];
  const a=createPanel({id:'painting',piece:{act:({event})=>events.push(event.name)}});
  const b=createPanel({id:'arcade',piece:{}});
  a.wake=()=>paint.wake(now);
  a.pixels[0]=32;
  paint.display(a,now,false);
  games.display(b,now,false);
  assert.equal(a.cover,saver);
  assert.equal(b.cover,saver);
  assert.equal(saver.frame,1);
  const [r,g,b0,alpha]=saver.pixels.subarray(0,4);
  assert.ok(r<b0 && b0<g && g-r<36 && alpha===255,'sleeping glass shares the tint of the active stones');
  a.act('touch',4,4,'touch',3);
  paint.display(a,++now,false);
  assert.equal(a.cover,null);
  a.act('draw',3,3,'touch',3);
  a.act('lift',3,3,'touch',3);
  assert.deepEqual(events,[]);
  assert.equal(a.pen.down,false);
  assert.equal(a.pixels[0],32,'the stone never replaces the picture');
  assert.equal(b.cover,saver);
  a.act('touch',4,4,'touch',3);
  a.act('lift',4,4,'touch',3);
  assert.deepEqual(events,['touch','lift']);
  paint.display(a,now+29999,false);
  assert.equal(a.cover,null);
  paint.display(a,now+30000,false);
  assert.equal(a.cover,saver);
});

test('a game change preserves focus and the eight-second grace period',()=>{
  const saver=stoneScreensaver(()=>0), games=stoneIdle(saver);
  const a=createPanel({id:'one',piece:{}}), b=createPanel({id:'two',piece:{}});
  games.display(a,0,true);
  games.display(b,80000,true);
  assert.equal(b.cover,null);
  games.display(b,90000,false);
  games.display(a,97999,false);
  assert.equal(a.cover,null);
  games.display(a,98000,false);
  assert.equal(a.cover,saver);
  games.display(b,102000,false);
  assert.equal(b.cover,saver,'idle rotation cannot wake the glass');
});

test('the glint stops off screen and holds still with reduced motion',t=>{
  const media={matches:false}, original=globalThis.matchMedia;
  globalThis.matchMedia=()=>media;
  t.after(()=>{if(original) globalThis.matchMedia=original; else delete globalThis.matchMedia;});
  const saver=stoneScreensaver(()=>3000);
  saver.step(0,true);
  saver.step(124,true);
  saver.step(1000,false);
  assert.equal(saver.frame,1);
  saver.step(1000,true);
  assert.equal(saver.frame,2);
  media.matches=true;
  saver.step(1125,true);
  saver.step(30000,true);
  assert.equal(saver.frame,3);
});

test('a cover pauses the cartridge without discarding its last picture',()=>{
  const panels=createPanels();
  let paints=0;
  const panel=panels.mount({id:'test',piece:{paint:({screen})=>{screen.pixels[0]=++paints;}}});
  const rest=stoneIdle(stoneScreensaver(()=>0));
  rest.display(panel,0,true);
  panels.frame(0);
  assert.equal(panel.pixels[0],1);
  rest.display(panel,1,false);
  rest.display(panel,8001,false);
  panels.frame(8001);
  assert.equal(panel.pixels[0],1);
  rest.display(panel,8002,true);
  panels.frame(8002);
  assert.equal(panel.pixels[0],2);
});

test('joining does not reveal No Paint, but another player making a choice does',()=>{
  const paint=noPaintDisplay({panels:createPanels(),sound:()=>({ready:false})});
  const saver=stoneScreensaver(()=>0), rest=stoneIdle(saver);
  paint.panel.wake=rest.wake;
  const score={round:1,age:200,turn:1,marks:[],limit:40,action:'no'};
  paint.receive(score);
  rest.display(paint.panel,performance.now(),false);
  assert.equal(paint.stats().sleeping,true);
  assert.equal(paint.input(),undefined);
  paint.receive({...score,turn:2});
  rest.display(paint.panel,performance.now(),false);
  assert.equal(paint.stats().sleeping,false);
});

test('both cases have a continuous light stripe between dark edges',()=>{
  for (const [build,sides] of [[paintCase,4],[railCases,8]]) {
    const collect=distant=>{
      const strips=[];
      build({quad:(a,b,c,d,ink)=>strips.push({a,b,c,d,ink})},distant);
      return strips;
    };
    const strips=collect(false), distant=collect(true);
    const width=strip=>Math.hypot(...strip.a.map((v,i)=>v-strip.d[i]));
    for (let i=0;i<sides;i++) {
      const inner=strips[i], rim=strips[i+sides], outer=strips[i+2*sides];
      assert.deepEqual(rim.a,inner.d);
      assert.deepEqual(rim.b,strips[sides+(i+1)%sides].a);
      assert.deepEqual(rim.d,outer.a);
      assert.ok((rim.ink>>16)>220 && (inner.ink>>16)<60 && (outer.ink>>16)<60);
      assert.deepEqual(outer,distant[i+2*sides],'the outer edge stays fixed');
      assert.ok(width(distant[i+sides])>width(rim)*2);
    }
  }
});
