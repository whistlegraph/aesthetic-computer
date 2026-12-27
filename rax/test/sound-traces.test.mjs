import { test, afterEach } from 'node:test';
import assert from 'node:assert/strict';
import { heard, heardBodies, sightBus, sightDrop, sightFrame, sightMarks, sightSubjects, drawSightWaves } from '../sound-sight.mjs';
import { Sfx } from '../sfx.mjs';

const at = { x:0, y:0, z:4 };
const project = (x,y,z) => z > 0 ? { x:x/8, y:y/8 } : null;
const marks = () => sightMarks(project, 320, 180);
afterEach(()=>sightFrame(false));

function branch() {
  const links = new Set(), speaker = {};
  const context = {
    currentTime:0,
    createGain:()=>node,
    createAnalyser:()=>({ getFloatTimeDomainData(data) {
      data.fill(0);
      if (!node.quiet) { data[48]=.5; data[92]=-.5; }
    } }),
  };
  const node = {context, speaker, links, gain:{setTargetAtTime(){}},
    connect(to) { links.add(to); },
    disconnect(to) { assert(to,'never disconnect the entire bus'); links.delete(to); },
  };
  return node;
}

test('a bus keeps its speaker, samples real positive and negative peaks, and drops its tap when hidden', () => {
  const node = branch(), id = 'eye:2';
  sightBus(node.context, id, node.speaker);
  try {
    sightFrame(true);
    heard(id,'drone',at,.8);
    const [first] = marks();
    assert(!first.meter && Math.min(...first.wave) < 0 && Math.max(...first.wave)>0);
    assert.equal(node.links.size,2);
    node.quiet = true;
    assert(marks()[0].wave.every(v=>v===0),'silence is flat');
    assert.equal(node.links.size,2);
    sightFrame(true);
    heard(id,'drone',{...at,z:-1},.8);
    assert.equal(marks().length,0);
    assert.deepEqual(node.links,new Set([node.speaker]));
    sightFrame(true);
    heard(id,'drone',at,.8);
    marks();
    sightFrame(false);
    assert.deepEqual(node.links,new Set([node.speaker]));
  } finally { sightDrop(id); }
});

test('a one-shot keeps its last trace without reading the next sound on a recycled panner', () => {
  const node = branch(), out = branch();
  const effect = Sfx.prototype.effectOutput.bind({spatial:{effect:()=>node}});
  sightFrame(true, null, 100);
  heard(null, 'shot', at, 1, {now:100});
  effect(at, .8, 2, out);
  const [shot] = marks();
  assert.equal(shot.tag,'shot');
  assert(!shot.meter);
  assert.equal(node.links.size,1);
  const hit=shot.wave.slice();
  node.context.currentTime = 1;
  node.quiet = true;
  assert.deepEqual(marks()[0].wave,hit);
  assert.equal(node.links.size,0);
  sightFrame(true, null, Infinity);
  assert.deepEqual(marks(),[]);
  assert.equal(out.links.size,0);
});

test('anonymous shared output and other players’ headphones never get an analyser', () => {
  const out = branch();
  sightFrame(true);
  Sfx.prototype.effectOutput.call({spatial:{effect:()=>out}},at,2,2,out);
  const [effect] = marks();
  assert(effect.meter && !effect.tag && !effect.name);
  assert.equal(out.links.size,0);
  for (const loud of [0,25,75]) {
    sightFrame(true);
    heardBodies([{...at,alive:true,phones:1,loud}]);
    const phones=marks().find(m=>m.id==='phones:0');
    assert(phones.meter && phones.wave.at(-1)===loud/100);
    if (loud===75) assert.deepEqual(Array.from(phones.wave.slice(-3)),[0,.25,.75]);
  }
});

test('a busy room keeps the aimed voice and releases abandoned taps', () => {
  const nodes=Array.from({length:30},branch);
  sightFrame(true);
  nodes.forEach((node,i)=>heard('head:'+i,'enemy',{...at,x:(29-i)/5},.8,{node}));
  const chosen=marks();
  assert.equal(chosen.length,12);
  assert.equal(chosen[0].id,'head:29');
  assert(chosen[0].hot);
  assert.equal(nodes.filter(n=>n.links.size).length,12);
  sightFrame(true);
  sightFrame(true);
  assert(nodes.every(n=>!n.links.size));
});

test('subject ids follow a rider, headphones and the nearest shooter without marking a bystander', () => {
  const players = [0,.5,2,4].map(x=>({...at,x,alive:true}));
  players[3].phones=1;
  sightFrame(true);
  heardBodies(players);
  heard('board:77','board',at,1,{owner:77});
  heard('eye:17','drone',at);
  heard('head:4','enemy',at);
  heard(null,'shot',at);
  heard(null,'sound',players[1]);
  const ids = sightSubjects(players,[[77,0,0,0,0,2]]);
  for (const id of ['board:77','eye:17','head:4','seat:0','seat:2','seat:3']) assert(ids.has(id),id);
  assert(!ids.has('seat:1') && !ids.has('seat:77'));
});

test('projected strokes fit inside the first clear slot and skip fully obstructed marks', () => {
  sightFrame(true);
  heard('eye:1','drone',at,1,{node:branch()});
  let reserved, attempts=0;
  const strokes=[];
  drawSightWaves(marks(),320,180,1,(...args)=>strokes.push(args), box=>{
    if (++attempts === 1) return false;
    return reserved=box;
  });
  assert(reserved && strokes.length>32);
  for (const [x,y,,w,h] of strokes) {
    assert(x+160>=reserved.x && x+160+w<=reserved.x+reserved.w);
    assert(90-y-h>=reserved.y && 90-y<=reserved.y+reserved.h);
  }
  drawSightWaves(marks(),320,180,1,()=>assert.fail('blocked'),()=>false);
});
