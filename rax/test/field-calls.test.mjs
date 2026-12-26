import test from 'node:test';
import assert from 'node:assert/strict';
import { FIELD_CALLS, FieldCalls } from '../field-calls.mjs';
import { FRAG_LIMIT, HZ } from '../world.mjs';
import { Match } from '../match.mjs';
import { FOUNDRY, SILT } from '../partitions.mjs';
import { battlefield } from '../battlefields.mjs';

test('the announcer plays the current wave once and skips stale events',()=>{
  for(const name of ['foundry','silt','blackout']) {
    const calls=new FieldCalls(), queue=[];
    function say(phase,wave,until=0) {
      const cue=calls.read(name,{survival:{phase,wave,until}},0);
      if(cue) { assert.ok(FIELD_CALLS[cue]); queue.push(cue); }
    }
    say('ready',0);
    say('ready',0,123);
    for(let i=1;i<=5;i++) {
      say('fight',i);say('fight',i);
      const result=i===5 ? 'won' : 'break';
      say(result,i);say(result,i);
    }
    assert.deepEqual(queue,[name+'Team','wave1','clear','wave2','clear','wave3','clear','wave4','clear','wave5','won']);
    const late=new FieldCalls();
    assert.equal(late.read(name,{survival:{phase:'fight',wave:4}},0),'wave4');
    assert.equal(late.read(name,{survival:{phase:'lost',wave:4}},0),'lost');
    assert.equal(late.read(name,{survival:{phase:'lost',wave:4}},0),undefined);
  }
});

test('PvP calls the score milestones once, then the right result on both clients',()=>{
  for(const {name,key} of [FOUNDRY,SILT]) {
    const m=new Match();
    m.setWalls(battlefield(key).boxes);
    m.join(); m.join();
    const a=new FieldCalls(), b=new FieldCalls();
    const score=n=>{
      m.seats[0].player.score=n;
      return a.read(name,m.snapshot(),0);
    };
    assert.equal(score(0),name);
    assert.equal(score(1),'first');
    assert.equal(score(2),undefined);
    assert.equal(score(5),'halfway');
    assert.equal(score(4),undefined);
    assert.equal(score(5),undefined);
    assert.equal(score(FRAG_LIMIT-1),'point');
    m.damage(1,100,0);
    assert.equal(a.read(name,m.snapshot(),0),'win');
    assert.equal(b.read(name,m.snapshot(),1),'loss');
    assert.equal(b.read(name,m.snapshot(),1),undefined);
    const until=m.fieldReturnAt;
    assert.equal(until,m.tick+5*HZ);
    m.leave(0);
    for(let i=0;i<=5*HZ;i++) m.step();
    assert.equal(m.fieldReturnAt,until);
    assert.equal(m.phase,'finished');
    m.leave(1);
    assert.equal(m.fieldReturnAt,0);
    assert.equal(m.phase,'waiting');
  }
});

test('the last zombies of a wave are counted down',()=>{
  const calls=new FieldCalls(), queue=[];
  const say=(left,wave=4,phase='fight')=>{
    const cue=calls.read('foundry',{survival:{phase,wave,foes:Array(left)}},0);
    if(cue) { assert.ok(FIELD_CALLS[cue]); queue.push(cue); }
  };
  for(const left of [12,12,11,10,10,9,6,5,3,2,1]) say(left);
  say(0,4,'break');
  say(14,5);
  assert.deepEqual(queue,['wave4','left10','left5','left3','left2','left1','clear','wave5']);
});
