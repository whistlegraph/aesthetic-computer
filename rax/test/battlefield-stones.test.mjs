import test from 'node:test';
import assert from 'node:assert/strict';
import { fieldDoors, fieldDoor } from '../battlefield-stones.mjs';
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
import { bankGlass } from '../glass.mjs';
import { boardKeys, boardReach, boardIds, boardApproach, boardHit, boardEnabled, travelKey } from '../stone-board.mjs';
import { stoneBoard } from '../stone-board-art.mjs';

test('travel stones enter the same rooms as the commands',()=>{
  assert.deepEqual(fieldDoors.map(d=>d.id),['foundry-zombies','foundry','silt-zombies','silt','blackout']);
  assert.equal(new Set(fieldDoors.map(d=>d.to)).size,5);
  for (const door of fieldDoors) {
    const {id,site,to,label}=door;
    assert.equal(fieldDoor(id),door);
    assert.equal(to,fieldCommand('/'+id,STAGE,STAGE));
    assert.equal(site,boardKeys[id]);
    for(const screen of [POOL_PANEL,OSKIE_PANEL,paintScreen])
      assert.ok(Math.hypot(site.x-screen.x,site.z-screen.z)>2.5, label+' must clear the screen at '+screen.yaw);
    const ready={label,action:'enter'};
    assert.equal(doorHint('keys',ready),'Click or {F} for '+label);
    assert.equal(doorHint('touch',ready),'Tap for '+label);
    assert.equal(doorHint('pad',ready),'[RT] for '+label);
    assert.match(doorHint('keys',{label,action:'drop'}),/drop item/);
    assert.match(doorHint('touch',{label,action:'handle'}),/handle/);
  }
});

test('fourteen distinct stones in reach from a single stop, on foot or afloat',()=>{
  assert.equal(new Set(boardIds).size,14);
  for (const seat of [0,1]) for (const id of boardIds) for (const swimming of [false,true]) {
    const p={...boardApproach(seat,id),alive:true,swimming,y:swimming ? 3.4 : CFG.eyeHeight};
    assert.ok(boardReach(p));
    for (const other of boardIds) {
      const site=boardKeys[other];
      for (const [u,v] of [[0,0],[.27,.27],[-.27,-.27]]) {
        const [x,y,z]=site.point(u,v);
        assert.equal(boardHit(p,{x:x-p.x,y:y-p.y,z:z-p.z}),other);
      }
    }
    assert.equal(boardHit(p,{x:-p.x,y:0,z:-p.z}),null);
    assert.equal(boardReach({...p,skyEntry:true}),false);
    assert.equal(boardReach({...p,frozen:true}),false);
    assert.equal(boardReach({...p,x:0,z:0}),false);
    assert.equal(boardEnabled(id,true,null),travelKey(id));
  }
  assert.equal(boardEnabled('rocket',false,'saber'),false);
  assert.equal(boardEnabled('saber',false,'saber'),true);
  assert.equal(boardEnabled('blackout',false,'saber'),true);
});

test('the bank mirror has every panel and the board clears all screens',()=>{
  function reflection(socket) {
    const glass=bankGlass();
    flagstones(STAGE_HALF,(x,z)=>bowlHeight(x,z,STAGE_HALF),{
      court:BOWL_COURT,socket,bankInset:BANK_INSETS,bowlPaint:true,
      bankFace(a,b,c,_,center){glass.face(a,b,c,center);},
    });
    return glass.mesh();
  }
  const whole=reflection([]);
  assert.ok(whole.length);
  assert.deepEqual(reflection([SERVE,OBBY_BUTTON,FIRE_BUTTON,FLOWER_BUTTON,RACK,HEADS_BUTTON,ROCKET_BUTTON]),whole);
  const draw=stoneBoard(null);
  for(const focused of [true,false]) for(const key of boardIds) {
    let count=0;
    draw(mesh=>{
      count++;
      assert.ok(mesh.length && mesh.every(Number.isFinite));
      for(let i=0;i<mesh.length;i+=6) assert.ok(mesh[i]<-9 && mesh[i+2]<9);
    },focused,null,key,.04,0);
    assert.ok(count>5);
  }
});
