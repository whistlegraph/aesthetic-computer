import test from 'node:test';
import assert from 'node:assert/strict';
import { Match } from '../match.mjs';
import { cameraLenses, guestShot, sharedZoom, sprayEye } from '../flyover.mjs';
import { HZ, DRONE_RESPAWN_MS, STAGE_HALF } from '../world.mjs';
import { shotContact } from '../hitboxes.mjs';
import { houseSmg } from '../armory.mjs';

const down = {x:0,y:-1,z:0};
function court() {
  const m = new Match();
  m.now = () => 0;
  m.half = STAGE_HALF;
  const seat = m.join(), p = m.seats[seat].player;
  Object.assign(p,{x:0,y:1.6,z:0,yaw:0,pitch:0});
  const guests = ['chase','chase','orbit'].map(mode=>({seat:-1,guestView:{mode,subject:seat}}));
  m.guestSessions = () => guests;
  const lens = guestShot('chase',p,0,m.half);
  return {m,p,seat,guests,lens};
}

test('one shared camera goes dark, stops taking hits, then returns for everyone',()=>{
  const {m,p,seat,guests,lens} = court();
  const origin = {...lens,y:lens.y+1};
  const lenses = cameraLenses(guests,()=>p,0,m.half);
  assert.equal(lenses.length,2);
  const contact = shotContact(origin,down,{objects:[],time:0,half:m.half,players:[p],seat,
    actors:lenses.map(lens=>({id:'lens:'+lens.key,lens})),identify:true});
  assert.equal(contact.actorId,'lens:chase0');
  const hit = m.railShot(origin,down,seat);
  assert.equal(hit.y,contact.y);
  m.railShot(origin,down,seat);
  assert.equal(m.events.filter(e=>e.type==='downed').length,1);
  assert.deepEqual(m.snapshot().offlineEyes,['chase0']);
  assert.deepEqual(cameraLenses(guests,()=>p,0,m.half,m.offlineEyes).map(l=>l.key),['orbit0']);
  assert.equal(p.health,100);
  for(let i=1;i<Math.ceil(DRONE_RESPAWN_MS*HZ/1000);i++) m.step();
  assert.deepEqual(m.snapshot().offlineEyes,['chase0']);
  m.step();
  assert.equal(m.snapshot().offlineEyes,undefined);
  assert.equal(cameraLenses(guests,()=>p,0,m.half,m.offlineEyes).length,2);
});

test('a moving round knocks out a live camera without changing the player or the guest view',()=>{
  const {m,seat,p} = court();
  const gear=houseSmg({id:'house-smg-stage',x:1,z:0});
  m.setObjects([gear]);
  const it=m.items.get(gear.id);
  it.holder=seat;
  m.liveLens=()=>({x:0,y:p.y,z:3});
  m.fireGun(p,it,{});
  for(let i=0;i<12 && m.bullets.length;i++) m.stepBullets();
  assert.deepEqual(m.snapshot().offlineEyes,['live']);
  assert.equal(m.bullets.length,0);
  assert.equal(p.score,0);
  assert.equal(p.alive,true);
});

test('a wall blocks the hit and missing the gold sphere leaves the shot live',()=>{
  const {m,seat,lens}=court();
  m.setWalls([{xMin:-1,xMax:1,yMin:lens.y+.4,yMax:lens.y+.5,zMin:lens.z-1,zMax:lens.z+1}]);
  m.railShot({...lens,y:lens.y+1},down,seat);
  m.setWalls([]);
  m.railShot({...lens,y:lens.y+1,x:lens.x+.21},down,seat);
  assert.equal(m.offlineEyes.size,0);
});

test('the largest zoom on a shared shot sets one radius for aim and paint', () => {
  const {m,p,seat,guests,lens} = court();
  const size = list => cameraLenses(list,()=>p,0,m.half).find(l=>l.key==='chase0').r;
  const base = size(guests);
  guests[1].guestView.zoom = sharedZoom(9);
  assert.equal(size(guests),base*2);
  assert.equal(size(guests.slice().reverse()),base*2);
  const from = {...lens,x:lens.x+base*1.5,y:lens.y+1};
  const contact = m.lensContact(from,down,2);
  assert.equal(contact.lens.key,'chase0');
  const hit = sprayEye(from,{...from,y:lens.y-1},guests,()=>p,0,m.half);
  assert.ok(Math.abs(Math.hypot(hit.tip.x-lens.x,hit.tip.y-lens.y,hit.tip.z-lens.z)-base*2)<1e-6);
  guests[1].guestView.zoom = sharedZoom(0);
  assert.equal(size(guests),base);
  assert.ok(size(guests.slice(1)) < base);
  assert.equal(sharedZoom('4'),1);
  assert.equal(sharedZoom(1.49),1.5);
});
