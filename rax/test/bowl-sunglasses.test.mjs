import test from 'node:test';
import assert from 'node:assert/strict';
import { Match } from '../match.mjs';
import { bowlSunglasses } from '../sky.mjs';
import { lenses, lensFor, sunglassesOnFace, SUNGLASSES_COST } from '../sunglasses.mjs';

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
