import test from 'node:test';
import assert from 'node:assert/strict';
import { fieldDoors, fieldDoor, facingField, makeFieldStones } from '../battlefield-stones.mjs';
import { fieldCommand } from '../battlefields.mjs';
import { CFG, STAGE, STAGE_HALF } from '../world.mjs';
import { doorHint } from '../hud.mjs';
import { flagstones } from '../flagstones.mjs';
import { bowlHeight, BOWL_COURT } from '../skate-bowl.mjs';
import { BANK_INSETS, POOL_PANEL, OSKIE_PANEL } from '../bowl-walk.mjs';
import { paintScreen } from '../no-paint.mjs';
import { SERVE } from '../bowl-soccer.mjs';
import { OBBY_BUTTON, FIRE_BUTTON } from '../obby.mjs';
import { FLOWER_BUTTON, HEADS_BUTTON } from '../bank-stone.mjs';
import { RACK, ROCKET_BUTTON } from '../raxette.mjs';
import { JUNGLE_STONE } from '../jungle-door.mjs';
import { DRAWING_STONE } from '../fungus-stone.mjs';
import { model } from '../paint.mjs';
import { signOf } from '../neon.mjs';
import { bankGlass } from '../glass.mjs';

test('east and northwest bank stones enter the same rooms as the commands',()=>{
  assert.deepEqual(fieldDoors.map(d=>d.id),['foundry-zombies','silt-zombies','blackout']);
  assert.equal(new Set(fieldDoors.map(d=>d.to)).size,3);
  for (const door of fieldDoors) {
    const {id,site,to,label}=door;
    assert.equal(fieldDoor(id),door);
    assert.equal(to,fieldCommand('/'+id,STAGE,STAGE));
    if (id==='blackout') assert.ok(site.x<0 && site.z>0);
    else assert.ok(site.x>0);
    for(const screen of [POOL_PANEL,OSKIE_PANEL,paintScreen])
      assert.ok(Math.hypot(site.x-screen.x,site.z-screen.z)>2.5, label+' must clear the screen at '+screen.yaw);
    const ready={label,action:'enter'};
    assert.equal(doorHint('keys',ready),'Click or {F} for '+label);
    assert.equal(doorHint('touch',ready),'Tap for '+label);
    assert.equal(doorHint('pad',ready),'[RT] for '+label);
    assert.match(doorHint('keys',{label,action:'drop'}),/drop item/);
    assert.match(doorHint('touch',{label,action:'handle'}),/handle/);
    const k=1-2.5/Math.hypot(site.x,site.z), x=site.x*k, z=site.z*k;
    const p={alive:true,x,z,y:CFG.eyeHeight+bowlHeight(x,z,STAGE_HALF)};
    assert.equal(facingField(p,site),id);
    assert.equal(facingField({...p,swimming:true,y:4},site),id);
    assert.equal(facingField(p,{x:-x,z:-z}),null);
    assert.equal(facingField({...p,skyEntry:true},site),null);
    assert.equal(facingField({...p,frozen:true},site),null);
    assert.equal(facingField({...p,x:0,z:0},site),null);
  }
});

test('travel sockets fit both banks without displacing a game or a screen',()=>{
  const games=[SERVE,OBBY_BUTTON,FIRE_BUTTON,FLOWER_BUTTON,RACK,HEADS_BUTTON,ROCKET_BUTTON,JUNGLE_STONE,DRAWING_STONE];
  const sites=fieldDoors.map(d=>d.site);
  function bank(stones,open) {
    const edges=[],panels=[],glass=bankGlass();
    const socket=stones.map((site,i)=>({...site,capture(_,edge){edges[i]=edge;}}));
    flagstones(STAGE_HALF,(x,z)=>bowlHeight(x,z,STAGE_HALF),{
      court:BOWL_COURT,socket,bankInset:open && BANK_INSETS,bowlPaint:true,
      bankFace(a,b,c,panel,center){
        if(panel) panels.push([a,b,c]);
        glass.face(a,b,c,center);
      },
    });
    return {edges,panels,mirror:glass.mesh()};
  }
  const before=bank(games,true), after=bank([...sites,...games],true);
  assert.ok(before.panels.length);
  assert.ok(before.mirror.length);
  assert.deepEqual(after.mirror,bank([],true).mirror,'every north mirror panel stays intact');
  // A neighbour cut in another order differs in the last bit.
  const near=(a,b)=>Array.isArray(a) ? a.length===b.length && a.every((v,i)=>near(v,b[i])) : Math.abs(a-b)<1e-9;
  assert.ok(near(after.panels,before.panels));
  assert.ok(near(after.edges.slice(sites.length),before.edges));
  assert.deepEqual(after.edges.slice(0,sites.length),sites.map(s=>s.edge));
  assert.deepEqual(bank(sites,false).edges,sites.map(s=>s.edge));
});

test('the inlays sit below the skating surface and light up at night',()=>{
  let now=100;
  function inset(mesh) {
    assert.ok(mesh.length && mesh.every(Number.isFinite));
    for(let i=0;i<mesh.length;i+=6)
      assert.ok(mesh[i+1]<=bowlHeight(mesh[i],mesh[i+2],STAGE_HALF)+1e-5);
  }
  for(const stone of makeFieldStones(null)) {
    inset(model(stone.socket));
    for(const ready of [false,true]) {
      let lamp;
      stone.draw(mesh=>{ inset(mesh); lamp??=signOf(mesh); },ready);
      assert.equal(lamp.name,stone.id);
      assert.equal(lamp.frame(0,now++,true,false),null);
      const near=lamp.frame(1,now++,true,false), far=lamp.frame(1,now++,true,true);
      assert.ok(near.length/18<500 && far.length<near.length);
      inset(near);
    }
  }
});
