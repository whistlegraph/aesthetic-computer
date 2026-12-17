import assert from 'node:assert/strict';
import test from 'node:test';
import { Match } from '../match.mjs';
import { product } from '../gib-t-product.mjs';
import { POP_COST, popOnFace } from '../pop.mjs';

test('Pop spends eight landed bops only in the current Gib Room',()=>{
  assert.equal(POP_COST,8);
  assert.equal(product('pop'),undefined);
  const m=new Match(), i=m.join(), s=m.seats[i], p=s.player;
  s.bops=9;
  assert.equal(m.buyPop(-1,p.life),false);
  assert.equal(m.buyPop(i,p.life),false);
  p.midlife={phase:'fall'};
  assert.equal(m.buyPop(i,p.life),false);
  p.midlife.phase='hall';
  assert.equal(m.buyPop(i,p.life-1),false);
  assert.equal(s.bops,9);
  s.bops=7;
  s.pending=10;
  assert.equal(m.buyPop(i,p.life),false);
  assert.equal(s.bops,7);
  s.bops=16;
  assert.equal(m.buyPop(i,p.life),true);
  assert.equal(m.buyPop(i,p.life),false);
  assert.equal(s.bops,8);
  assert.equal(s.pending,10);
  assert.equal(m.snapshot().players[i].pop,true);
  s.player=m.fresh(i,p.life+1);
  assert.equal(m.snapshot().players[i].pop,true);
  m.leave(i);
  assert.equal(m.join(),i);
  assert.equal(m.snapshot().players[i].pop,undefined);
});

test('Pop sits in front of the mouth, below the eyes',()=>{
  const colors=new Set();
  popOnFace((x,y,z,w,h,color)=>{
    assert.ok(z>.192 && y+h<1.59 && w>0 && h>0);
    colors.add(color);
  });
  assert.equal(colors.size,4);
});
