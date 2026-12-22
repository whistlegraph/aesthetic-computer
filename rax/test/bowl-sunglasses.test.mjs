import test from 'node:test';
import assert from 'node:assert/strict';
import { Match } from '../match.mjs';
import { bowlSunglasses } from '../sky.mjs';
import { lenses, lensFor, paneRect, sunglassesOnFace, SUNGLASSES_COST } from '../sunglasses.mjs';
import { model } from '../paint.mjs';
import { sunglassView } from '../sunglass-lens.mjs';

test('bowl sunglasses cycle through five distinct glare-reducing lenses and back to clear', () => {
  let current = 'off';
  const inks = new Set();
  for (const name of ['rose', 'dark', 'blue', 'yellow', 'orange']) {
    const { lens } = bowlSunglasses('/shades', current);
    assert.equal(lens.name, name);
    assert.deepEqual(lens, bowlSunglasses('/sunglasses ' + name).lens);
    assert.ok(lens.opacity > 0 && lens.opacity < .5);
    assert.ok(Number.isInteger(lens.ink) && lens.ink >= 0 && lens.ink < 0xffffff);
    inks.add(lens.ink);
    current = lens.name;
  }
  assert.equal(inks.size, 5);
  assert.deepEqual(bowlSunglasses('/shades', current).lens, { name: 'off', opacity: 0 });
});

test('direct selection, clearing and invalid input preserve the selected lens', () => {
  const blue = bowlSunglasses(' /SHADES Blue ').lens;
  assert.equal(blue.name, 'blue');
  assert.ok((blue.ink & 255) > (blue.ink >> 16));
  assert.ok(bowlSunglasses('/shades dark').lens.opacity > blue.opacity);
  assert.equal(bowlSunglasses('/shades unknown', 'blue').lens, blue);
  assert.equal(bowlSunglasses('/shades off', 'blue').lens.opacity, 0);
  assert.equal(bowlSunglasses('/shades').lens.name, 'rose');
  assert.equal(bowlSunglasses('nice sunglasses'), null);
  assert.equal(bowlSunglasses('/shadesmore'), null);
});

test('one pair costs 16 banked bops in the shop for this life, never pending or lifetime bops', () => {
  const m=new Match(), i=m.join(), s=m.seats[i], {life}=s.player;
  const buy=(lens='blue')=>m.buySunglasses(i,life,lens);
  assert.equal(SUNGLASSES_COST,16);
  m.earnBops(s,16);
  s.pending=8;
  assert.equal(buy(),false);
  m.shop=true;
  s.player.alive=false;
  assert.equal(buy(),false);
  s.player.alive=true;
  s.trial=true;
  assert.equal(buy(),false);
  s.trial=false;
  assert.equal(m.buySunglasses(i,life-1,'blue'),false);
  for (const value of ['off','purple',1,null,{},['rose']]) assert.equal(buy(value),false);
  assert.equal(s.bops,16);
  s.bops=15;
  assert.equal(buy(),false);
  s.bops=16;
  assert.equal(buy(),true);
  assert.deepEqual([s.bops,s.pending,s.earnedBops],[0,8,16]);
  assert.equal(m.snapshot().players[i].sunglasses,'blue');
  s.player=m.fresh(i,life+1);
  s.bops=16;
  for (const lens of ['blue','off']) {
    s.sunglasses=lens;
    assert.equal(m.buySunglasses(i,life+1,'yellow'),false);
    assert.equal(m.snapshot().players[i].sunglasses,lens);
    assert.equal(s.bops,16);
  }
  m.leave(i);
  assert.equal(m.join(),i);
  assert.equal(m.snapshot().players[i].sunglasses,undefined);
});

test('all five frames sit over the eyes and leave the face clear when taken off', () => {
  for (const lens of [...lenses,lensFor('off'),undefined]) {
    const colors=new Set(), arms=[];
    sunglassesOnFace((x,y,z,w,h,ink)=>{
      assert.ok(y>1.56 && y+h<1.69 && z>.192 && w>0 && h>0);
      colors.add(ink);
    },lens,(x,...rest)=>arms.push(x));
    if (lens?.opacity) {
      assert.ok(colors.has(lens.color) && colors.has(lens.ink));
      assert.ok(arms.some(x=>x>0) && arms.some(x=>x<0));
    } else assert.equal(colors.size+arms.length,0);
  }
});

test('each rose pupil has one translucent pane above it and no solid backing', () => {
  for (const lens of lenses) {
    const seen=[[],[]];
    sunglassesOnFace((x,y,z,w,h,ink,coverage)=>{
      for (const [i,eye] of [-.095,.095].entries()) {
        if(x<eye && eye<x+w && y<1.625 && 1.625<y+h) seen[i].push([ink,coverage]);
      }
    },lens);
    for(const layers of seen) assert.deepEqual(layers,[[lens.color,lens.name==='rose'?3:0]]);
  }
  const shape=model(mesh=>{
    const rect=paneRect(mesh);
    rect(0,0,.19,1,1,0x181818);
    rect(0,0,.2,1,1,0xff5594,3);
    rect(0,0,.21,1,1,0xffffff);
  });
  for(let i=3;i<shape.length;i+=6)
    assert.equal(Math.floor(shape[i]*.5+.25),i>=36 && i<72 ? 4 : 0);
});

test('the glasses settle into focus and reflect the light direction unless motion is reduced', () => {
  const lamp={x:1,y:0,z:0}, rose=lensFor('rose'), face={};
  const through=(x,age,still=false)=>sunglassView(rose,face,[x,0,0],still,lamp,age);
  assert.equal(through(1,0).picture,face);
  assert.deepEqual(through(1,0).tint,[1,85/255,148/255,rose.opacity]);
  assert.deepEqual(through(1,0).fit,[1,0,1,0]);
  assert.deepEqual(through(-1,190).fit,[-1,0,0,.5]);
  assert.deepEqual(through(-1,600).fit,[-1,0,0,1]);
  assert.deepEqual(through(-1,0,true).fit,[0,0,.5,1]);
  assert.deepEqual(through(1,600,true),through(-1,0,true));
});
