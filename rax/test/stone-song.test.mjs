import test from 'node:test';
import assert from 'node:assert/strict';
import { flagstones, holed, stoneBand, flagstoneGround } from '../flagstones.mjs';
import { bowlHeight, BOWL_COURT } from '../skate-bowl.mjs';
import { BANK_INSETS, WALK } from '../bowl-walk.mjs';
import { BOWL_TRAMPOLINE } from '../trampoline.mjs';
import { BOWL_MAT_SIDES } from '../trampoline-props.mjs';
import { SERVE } from '../bowl-soccer.mjs';
import { OBBY_BUTTON } from '../obby.mjs';
import { FLOWER_BUTTON, HEADS_BUTTON } from '../bank-stone.mjs';
import { RACK, ROCKET_BUTTON } from '../raxette.mjs';
import { JUNGLE_STONE } from '../jungle-door.mjs';
import { StoneSong, stoneLevel, stoneMidi } from '../stone-song.mjs';
import { glowStones, singingStone, underLight } from '../glow-stones.mjs';
import { Sfx } from '../sfx.mjs';

const height=(x,z)=>bowlHeight(x,z,WALK.inner);
const foot=(x,z)=>({x,z,y:height(x,z)+1.7,onGround:true,alive:true,life:1});
const sockets=[SERVE,OBBY_BUTTON,FLOWER_BUTTON,RACK,HEADS_BUTTON,ROCKET_BUTTON,JUNGLE_STONE];
const hole=BOWL_TRAMPOLINE.half+BOWL_TRAMPOLINE.ring;
const floor=(song,bevel=true)=>flagstones(WALK.inner,height,{
  court:BOWL_COURT, bankInset:BANK_INSETS, bowlPaint:true, song, socket:sockets, bevel,
});

test('every visible face, including folded joints, has its own cell and the same spray coordinates',()=>{
  const song=new StoneSong(), full=floor(song), plain=floor(null);
  const visible=holed(full,0,0,hole,BOWL_MAT_SIDES), keys=new Set(), steps=new Set();
  for (const [a,b,c,,uv] of visible) {
    const x=(a[0]+b[0]+c[0])/3, z=(a[2]+b[2]+c[2])/3;
    const cell=song.under(foot(x,z));
    assert.ok(cell,'missing stone at '+[x,z]);
    keys.add(cell.id);
    steps.add(cell.step);
    assert.equal(Math.round(uv[0][1]/32),stoneBand(cell.id));
  }
  for (let i=0;i<full.length;i+=7) {
    const a=flagstoneGround(...full[i][4][1]), b=flagstoneGround(...plain[i][4][1]);
    assert.ok(Math.hypot(a[0]-b[0],a[1]-b[1])<1e-9);
  }
  assert.ok(keys.size>450);
  assert.equal(steps.size,24);
  for (const step of steps) assert.ok([7,9,11,2,4].includes(stoneMidi(step)%12));
  assert.equal(stoneMidi(0),31);
  assert.equal(stoneMidi(23),86);
  const mirror=new StoneSong();
  floor(mirror,false);
  assert.deepEqual(mirror.cells.map(c=>c.step),song.cells.map(c=>c.step));
  for (const p of sockets) assert.ok(song.under(foot(p.x,p.z)));
  for (let j=0;j<180;j++) {
    const a=j*Math.PI/90;
    for (const r of [hole+.001,10.6,13.59,13.64,WALK.inner-.001])
      assert.ok(song.under(foot(r*Math.sin(a),r*Math.cos(a))));
  }
  assert.equal(song.under(foot(0,hole-.05)),null);
  assert.equal(song.under(foot(0,WALK.inner)),null);
});

test('local and remote crossings play once, landing accents, a retraced route repeats and light outlasts release',()=>{
  const song=new StoneSong(), heard=[];
  const a=foot(0,5), b=foot(0,6.5), c=foot(0,-5), d=foot(0,-6.5);
  const tick=(t,...people)=>song.step(t,new Map(people.map((p,id)=>[id,p])),
    (cell,power,id)=>heard.push([cell.id,power,id]));
  tick(-.1,a,c);
  floor(song);
  const first=song.under(a), next=song.under(b), other=song.under(d);
  tick(0,a,c);
  tick(.1,a,c);
  assert.deepEqual(heard,[]);
  tick(.3,b,d);
  assert.deepEqual(heard,[[next.id,.54,0],[other.id,.54,1]]);
  assert.equal(first.held,0);
  assert.equal(next.held,1);
  tick(.4,{...b,onGround:false},d);
  tick(.7,b,d);
  assert.deepEqual(heard[2],[next.id,1,0]);
  tick(.9,a,d);
  tick(1.3,b,d);
  assert.deepEqual(heard[4],heard[0]);
  tick(1.4,b,{...d,life:2});
  tick(1.5,b,b);
  assert.equal(next.held,2);
  assert.equal(heard.length,5);
  tick(1.6,b);
  assert.equal(stoneLevel(next,1.7),1);
  tick(2);
  assert.ok(stoneLevel(next,3)>.2 && stoneLevel(next,3)<1);
  assert.equal(tick(5.3).size,0);
  tick(6,a);
  tick(6.2,{...b,life:2});
  assert.equal(heard.length,5);
  song.reset();
  assert.equal(song.trail.size,0);
  assert.equal(song.feet.size,0);
});

test('a crowded trail keeps every note separate in the shared light buffer',()=>{
  const song=new StoneSong();
  floor(song);
  const light=glowStones(), out=new Float32Array(4);
  const cells=new Set(song.cells.filter(c=>c.id%5!==1));
  for (const c of cells) Object.assign(c,{held:1,fx:c.x,fy:c.y,fz:c.z});
  const p=Array.from(cells).find(c=>Math.hypot(c.x,c.z)>hole && Math.hypot(c.x,c.z)<8);
  const data=light(2,null,7,null,null,null,cells,p);
  for (const c of song.cells) {
    assert.equal(singingStone(out,data,c.id),cells.has(c));
    if (cells.has(c)) assert.equal(out[3],1);
  }
  assert.ok(underLight(out,data,p.x,p.y+.25,p.z));
  assert.ok(out[0]+out[1]+out[2]>100);
  assert.equal(underLight(out,data,p.x,p.y+3,p.z),false);
  assert.equal(singingStone(out,light(2,null,12),p.id),false);
});

test('stone partials follow the struck position and a crowd cannot cut off the walkway',()=>{
  const sfx=new Sfx(), sounds=[], places=[], stops=[];
  sfx.audio={state:'running',currentTime:0,createGain:()=>({connect(){},disconnect(){},gain:{setTargetAtTime(){}}})};
  sfx.instrumentOutput=()=>({});
  sfx.positionedOutput=(pos,r,out,type)=>{ places.push([pos,r,type]); return out; };
  sfx.voice=(hz,seconds,options)=>{ sounds.push([hz,seconds,options.volume]); return {stop:t=>stops.push(t)}; };
  const low={step:0,x:3,y:0,z:4};
  sfx.stone(low,1,true);
  assert.deepEqual(places[0],[low,4,'equalpower']);
  assert.ok(Math.abs(sounds[0][0]-49)<.01);
  assert.equal(sounds[1][0],2*sounds[0][0]);
  assert.equal(sounds[2][0],3*sounds[0][0]);
  assert.ok(sounds[2][1]<sounds[1][1] && sounds[1][1]<sounds[0][1]);
  for (let n=1;n<24;n++) sfx.stone({...low,step:n},.7);
  assert.ok(Math.abs(sounds.at(-3)[0]-1174.66)<.01);
  assert.equal(sfx.stoneNotes.size,9);
  assert.ok(stops.length>0);
  assert.ok([...sfx.stoneNotes].some(n=>n.local));
  assert.equal(sfx.strikes,undefined);
  for (const n of sfx.stoneNotes) n.tones[0].onended();
  assert.equal(sfx.stoneNotes.size,0);
});
