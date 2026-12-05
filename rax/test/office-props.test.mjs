import test from 'node:test';
import assert from 'node:assert/strict';
import { boxesOf } from '../paint.mjs';
import { CFG,HZ,TOWER_OFFICE,towerOfficeBoxes } from '../world.mjs';
import { drawOffice,drawOfficeSoldier,officeInterior,officeStairs,sampleOfficePatrol } from '../office-props.mjs';

test('the stair treads and furniture models sit exactly on their colliders', () => {
  const equals = (a,b) => Math.abs(a-b)<1e-5;
  for (const b of towerOfficeBoxes().filter(b=>['step','bridge','landing','rail','furniture'].includes(b.office))) {
    const made=b.office==='furniture' ? officeInterior : officeStairs;
    assert(boxesOf(made).some(s=>equals(s.x-s.w/2,b.xMin) && equals(s.x+s.w/2,b.xMax)
      && equals(s.y-s.h/2,b.yMin) && equals(s.y+s.h/2,b.yMax)
      && equals(s.z-s.d/2,b.zMin) && equals(s.z+s.d/2,b.zMax)),b.office);
  }
  const models = (eye) => {
    const drawn=[];
    drawOffice(m=>drawn.push(m),eye);
    return drawn;
  };
  assert(models({x:0,y:CFG.eyeHeight,z:0}).includes(officeStairs));
  assert(!models({x:0,y:CFG.eyeHeight,z:0}).includes(officeInterior));
  assert(models({x:0,y:TOWER_OFFICE.floor+CFG.eyeHeight,z:0}).includes(officeInterior));
});

test('a guard interpolates across yaw wrap; damage and disappearance follow the latest snapshot', () => {
  const guard=(x,yaw,hp)=>({id:'1-1',x,y:TOWER_OFFICE.floor+CFG.eyeHeight,z:0,yaw,hp,max:3});
  const state=(tick,...soldiers)=>({tick,officePatrol:{run:1,phase:'active',soldiers}});
  const h=[state(10,guard(0,350,3)),state(14,guard(2,10,2))];
  const p=sampleOfficePatrol(h,12).soldiers[0];
  assert.equal(p.x,1); assert.equal(p.yaw,360); assert.equal(p.hp,2);
  assert.equal(p.speed,HZ/2);
  assert.equal(sampleOfficePatrol(h,17).soldiers[0].x,2);
  assert.equal(sampleOfficePatrol([...h,state(16)],12).soldiers.length,0);
  assert.equal(sampleOfficePatrol([...h,{tick:16}],12),null);
});

test('guard feet, opposite gait and reaching arm use the same world pose', () => {
  const p={x:2,y:TOWER_OFFICE.floor+CFG.eyeHeight,z:2,yaw:90,speed:2};
  const pose=(time,strike)=>{const out=[];drawOfficeSoldier((...args)=>out.push(args),p,time,strike);return out;};
  const rest=pose(.2,0), strike=pose(.2,1);
  assert.equal(rest.length,5);
  assert.equal(rest[1][5],-rest[3][5]);
  assert.notEqual(rest[1][5],pose(.5,0)[1][5]);
  assert(strike[4][5]<rest[4][5]-.8);
  assert(Math.abs(rest[1][1]-rest[3][1]) < 1e-6);
  assert(Math.abs(rest[1][3]-rest[3][3]) > .29);
});
