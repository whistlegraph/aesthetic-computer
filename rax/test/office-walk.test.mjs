import test from 'node:test';
import assert from 'node:assert/strict';

// Exercise the shipped round roof. The historical city is the default in tests.
const runner = process.env.NODE_TEST_CONTEXT;
delete process.env.NODE_TEST_CONTEXT;
const {CFG, DT, STAGE, STAGE_HALF, PLATFORM_DEPTH, TOWER_OFFICE, inTowerOffice, move, roofBoxes, spawn} = await import('../world.mjs');
if (runner !== undefined) process.env.NODE_TEST_CONTEXT = runner;
const {bowlHeight} = await import('../skate-bowl.mjs');
const {Trampoline,trampolineGeometry} = await import('../trampoline.mjs');

for (const mode of ['practice','flying-heads','tower-trampoline']) {
  test(mode + ': a walking player descends into the office and returns to the same roof', () => {
    const solid = roofBoxes(STAGE_HALF,STAGE,mode,2,60);
    const bed = mode === 'flying-heads' ? null : new Trampoline([],trampolineGeometry(mode));
    const start = {x:9.7,z:-6.6};
    const floor = mode === 'tower-trampoline' ? bed.geometry.height : bowlHeight(start.x,start.z,STAGE_HALF);
    let p = {...spawn(0),...start,y:floor+CFG.eyeHeight,onGround:true}, tick=0;
    const {stairZ,bridgeX} = TOWER_OFFICE, bridge = bridgeX+.82;
    function walk(x,z) {
      for (let n=0;n<360;n++) {
        const dx=x-p.x, dz=z-p.z, distance=Math.hypot(dx,dz);
        if (distance<.12) return;
        const c={seq:++tick,buttons:0,right:0,fwd:Math.min(1,distance*2),yaw:Math.atan2(dx,dz)*180/Math.PI,pitch:0};
        p=move(p,c,[],tick*DT,solid,false,null,STAGE_HALF,null,bed);
        bed?.step([p],DT);
        assert(p.y >= TOWER_OFFICE.floor+CFG.eyeHeight-.01);
      }
      assert.fail('walk stopped before waypoint '+[x,z]+' at '+[p.x,p.y,p.z]);
    }
    walk(bridge,-7.4);
    walk(bridge,stairZ);
    walk(-.65,stairZ);
    assert.equal(inTowerOffice(p),false,'a player on the street-facing landing is outside');
    walk(-.65,-10.5);
    assert(inTowerOffice(p));
    assert(Math.abs(p.y-CFG.eyeHeight-TOWER_OFFICE.floor)<.01);
    walk(-.65,stairZ);
    walk(bridge,stairZ);
    walk(bridge,-7.4);
    walk(start.x,start.z);
    assert(p.onGround && !inTowerOffice(p));
    assert(p.y>CFG.eyeHeight);
  });
}

test('the office ceiling, facade, desks and staircase rails register as solids', () => {
  const fixed=roofBoxes(STAGE_HALF,STAGE);
  const command={yaw:0,pitch:0,right:0,fwd:0,buttons:0};
  const base={...spawn(0),x:0,z:-1,y:-.8,onGround:false,vy:18};
  let p=base;
  for (let i=0;i<16;i++) {
    p=move(p,command,[],i*DT,fixed,false,null,STAGE_HALF);
    assert(p.y <= -PLATFORM_DEPTH-.15+.001);
    assert(Math.hypot(p.x,p.z)<2,'jump stays inside the chamber');
  }
  function march(x,z,y,yaw) {
    let q={...spawn(0),x,z,y:y+CFG.eyeHeight,onGround:true};
    for(let i=0;i<150;i++) q=move(q,{...command,fwd:1,yaw},[],i*DT,fixed,false,null,STAGE_HALF);
    return q;
  }
  assert(march(0,10,TOWER_OFFICE.floor,0).z < TOWER_OFFICE.radius-.3,'north facade seals the floor');
  assert(march(-4,-3,TOWER_OFFICE.floor,270).x > -6,'desk blocks its footprint');
  assert(march(7,TOWER_OFFICE.stairZ,TOWER_OFFICE.floor+25*(TOWER_OFFICE.bridgeTop-TOWER_OFFICE.floor)/TOWER_OFFICE.steps,180).z > TOWER_OFFICE.stairZ-1,'south rail catches the walker');
});
