// The landing and its doorways are not part of the game: Origin is one bowl
// again, with its stones. These modules stay in the tree, unloaded, because a
// Rax-only release cannot take a file away. This keeps their geometry honest.
import test from 'node:test';
import assert from 'node:assert/strict';

const context=process.env.NODE_TEST_CONTEXT;
delete process.env.NODE_TEST_CONTEXT;
const { STAGE }=await import('../world.mjs');
const { COURTS,LANDING,PLAYROOMS }=await import('../world-paths.mjs');
const { crossing,walks,walkFrom,walkArrival,walkAllowed,east }=await import('../world-walk.mjs');
if(context!==undefined) process.env.NODE_TEST_CONTEXT=context;

test('each doorway has two physical ends and a return that faces away from it',()=>{
  assert.equal(walks.length,13);
  for (const link of walks) for (const back of [false,true]) {
    const room=back?link.to:link.from, {centre:c,nx,nz,out}=walkFrom(room).find(g=>g.link===link);
    const p={x:c.x-.06*nx,z:c.z-.06*nz,y:c.y,alive:true,vx:5*nx,vz:5*nz,yaw:Math.atan2(nx,nz)*180/Math.PI};
    const stride={yaw:p.yaw,fwd:1,right:0};
    const gate=crossing(room,p,stride);
    assert.equal(gate?.out,out,link.id);
    assert.equal(crossing(room,p,{yaw:p.yaw}),null);
    assert.equal(crossing(room,p,{yaw:p.yaw,right:1}),null);
    assert.equal(crossing(room,{...p,x:p.x-nx*2,z:p.z-nz*2},stride),null);
    const at=walkArrival(gate,p);
    assert.equal(crossing(out,{...at,alive:true},{...stride,yaw:at.yaw}),null);
    assert.ok(Math.abs(Math.hypot(at.vx,at.vz)-5)<1e-5);
  }
  const p={x:east.site.x,y:1.8,z:0,vx:2,vz:11,alive:true};
  assert.equal(crossing(STAGE,p,{yaw:90,fwd:1}),null,'a passing board keeps its line');
  for(const gate of walkFrom(LANDING)){
    const room={match:{seats:[{trial:true}]}};
    assert.equal(walkAllowed(room,0,gate),gate.back || !gate.link.part &&
      [PLAYROOMS,...Object.values(COURTS)].includes(gate.out));
  }
});
