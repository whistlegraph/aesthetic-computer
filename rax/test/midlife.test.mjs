import test from 'node:test';
import assert from 'node:assert/strict';
import {descent,falling,swim,drop,warning,gate,showroom,tables,pullSeconds,pullPose} from '../midlife.mjs';
import {drawMidlife} from '../midlife-view.mjs';
import {LOOK_LENS,Projector} from '../project.mjs';
const dt=1/60;
const close=(actual,expected)=>assert.ok(Math.abs(actual-expected)<1e-6,actual+' vs '+expected);
function run(s,cmd,seconds) {
  for (let i=0;i<Math.round(seconds/dt);i++) s=swim(s,cmd,dt);
  return s;
}
const forward={fwd:1}, idle={fwd:0};

test('the holes complete gib shop on entry and rax bowl on the way back',()=>{
  const p=new Projector();
  p.lens=LOOK_LENS;
  function sign(state,hole,aspect,out=false) {
    const parts=new Set();
    p.draw=(mesh,x,y,z,yaw,pitch,scale)=>{
      if(x!==-hole.x || z!==hole.z) return;
      close(y,hole.y??0);
      close(yaw,!out ? 0 : Math.atan2(-(hole.x-state.x),hole.z-state.z));
      close(pitch,hole===gate ? 0 : Math.PI/2);
      close(scale,hole.radius);
      let left=0,right=0;
      for(let i=0;i<mesh.length;i+=18) {
        const face=[i,i+6,i+12];
        // Each triangle must lie wholly above, left or right of the opening.
        if(face.every(j=>mesh[j+1]>1)) parts.add('above');
        else if(face.every(j=>mesh[j]>1)) parts.add('left');
        else if(face.every(j=>mesh[j]< -1)) parts.add('right');
        else assert.fail('lettering covers the opening');
        for(const j of face) {
          const u=mesh[j], v=mesh[j+1], d=mesh[j+2];
          left=Math.max(left,u);
          right=Math.max(right,-u);
          const ahead=pitch?v:d;
          const point=p.project(x+scale*(Math.cos(yaw)*u+Math.sin(yaw)*ahead),
            y+scale*(pitch?-d:v),z+scale*(Math.cos(yaw)*ahead-Math.sin(yaw)*u));
          assert.ok(point && Math.max(Math.abs(point.x),Math.abs(point.y))<1,'lettering fits the approach');
        }
      }
      assert.ok(out ? right>left : left>right,'sh is wider than p, wl is wider than b');
    };
    drawMidlife(p,state,aspect,0,true);
    return parts;
  }
  const words=new Set(['above','left','right']);
  const {exit}=showroom;
  for(const start of [descent(),falling(0)]) {
    for(const aspect of [9/16,4/3,16/9]) {
      for(const state of [start,run(start,idle,.7)])
        assert.deepEqual(sign(state,gate,aspect),words);
      const landed=run(start,forward,start.kind ? 1 : 2.6);
      assert.equal(sign(landed,gate,aspect).size,0);
      assert.equal(sign(start,exit,aspect).size,0);
      for(const side of [-1,1]) {
        const approach={...landed,x:exit.x,z:exit.z+side*3,yaw:side>0?180:0};
        assert.deepEqual(sign(approach,exit,aspect,true),new Set(['left','right']));
      }
      assert.equal(sign({...landed,phase:'exit',y:exit.y-.1},exit,aspect).size,0);
    }
  }
});

test('held movement works on the first tick, while idle or stale input cannot enter',()=>{
  close(swim(descent(),forward,dt).z,5*dt);
  close(swim(descent(),{right:-1},dt).x,-5*dt);
  close(swim(descent(),{buttons:1},dt).y,5*dt);
  assert.equal(run(descent(),forward,3).phase,'hall');
  for (const input of [idle,{buttons:1},{buttons:2},null]) {
    const s=run(descent(),input,drop+.05);
    assert.equal(s.phase,'return');
    assert.equal(s.z,0);
  }
  const s=run(swim(descent(),idle,dt),forward,1);
  const gap=run(s,null,.3);
  close(gap.y,s.y);
  close(gap.z,run(s,null,.27).z);
  close(run(s,null,drop+1).z,gap.z);
  assert.equal(run(s,null,drop+.4).phase,'return');
  assert.equal(run(s,idle,drop).phase,'return');
});
test('the four seconds include the swim to the opening',()=>{
  const late=run(descent(),idle,1.7);
  const level=run(late,forward,2.6);
  assert.equal(level.phase,'return');
  assert.ok(level.z<gate.z);
  const towardGate={fwd:1,pitch:8};
  const near=run(late,towardGate,2);
  assert.ok(near.y>late.y && near.z<gate.z);
  assert.equal(run(near,towardGate,.25).phase,'hall');
  const tooLate=run(descent(),idle,2);
  assert.equal(run(tooLate,{fwd:1,pitch:10},2).phase,'return');
});
test('both portals lead to the same walk past every table, even after turning back or resting',()=>{
  for(const start of [descent(),falling(0)]) {
    const inside=run(start,forward,start.kind ? 1 : 2.6);
    assert.equal(inside.phase,'hall');
    const rest=run(inside,idle,30);
    assert.equal(rest.phase,'hall');
    close(rest.z,inside.z);
    assert.ok(rest.grounded);
    for(const reverse of [{fwd:-1},{fwd:1,yaw:180}]) {
      const back=run(rest,reverse,3);
      assert.equal(back.phase,'hall');
      assert.ok(back.z>gate.z && back.z<gate.z+.5);
    }
    const jump=run(rest,{buttons:1},.25);
    assert.ok(jump.y>rest.y+.5);
    assert.ok(run(jump,{buttons:1},2).grounded);
    let walking=rest;
    for(const table of tables) {
      while(walking.z<table.z+table.depth/2) {
        const last=walking;
        walking=swim(walking,forward,dt);
        assert.equal(walking.phase,'hall');
        assert.ok(walking.z>last.z);
        close(walking.x,0);
      }
    }
    const lip=run(walking,forward,(showroom.exit.z-showroom.exit.radius-walking.z)/5);
    assert.equal(lip.phase,'hall');
    const out=run(lip,forward,.1);
    assert.equal(out.phase,start.kind?'exit':'pull');
    assert.equal(run(out,forward,2).phase,'return');
  }
});

test('tables block from all sides and the end wall has no second exit',()=>{
  const inside=run(descent(),forward,2.45);
  for(const table of tables) {
    const front={...inside,x:table.x,z:table.z-1.8};
    const hit=run(front,forward,.7);
    assert.ok(hit.z<table.z-table.depth/2);
    const rear=run({...front,z:table.z+1.8},{fwd:-1},.7);
    assert.ok(rear.z>table.z+table.depth/2);
    const inner=run({...inside,z:table.z},{right:table.side},.4);
    assert.ok(Math.abs(inner.x)<Math.abs(table.x)-table.width/2);
    const slide=run(inner,{right:table.side,fwd:1},.18);
    assert.ok(slide.z>table.z+.5);
    close(slide.x,inner.x);
  }
  const beyond={...inside,z:tables.at(-1).z+1.5,x:3};
  const wall=run(beyond,forward,5);
  assert.equal(wall.phase,'hall');
  assert.ok(wall.z>showroom.exit.z && wall.z<showroom.end);
  const aimed=run(wall,{right:-1},.6);
  assert.equal(run(aimed,{fwd:-1},.6).phase,'pull');
});

test('the water exit is steerable, confined to the hole and accelerates until sky entry',()=>{
  const {exit}=showroom;
  const start={...descent(),phase:'hall',grounded:true,z:exit.z};
  const out=swim(start,idle,dt);
  assert.equal(out.phase,'pull');
  const early=run(out,null,.4),late=run(early,null,.4);
  assert.ok(early.y<out.y && early.y-late.y>2*(out.y-early.y));
  const steered=run(early,{buttons:1,right:1},.4);
  assert.ok(steered.x>late.x+1 && steered.x<exit.radius);
  assert.ok(run(early,{fwd:-1},.4).z<late.z-1);
  const between=pullPose(early,.425), next=pullPose(late,.425);
  assert.ok(between.y<early.y && between.y>late.y);
  close(between.y,next.y); close(between.z,next.z);
  const last=run(out,null,pullSeconds-dt);
  assert.equal(last.phase,'pull');
  const back=swim(last,null,dt);
  assert.equal(back.phase,'return');
  assert.ok((last.y-back.y)/dt>21);
});

test('each axis moves independently from entry, diagonals share one speed',()=>{
  const start=swim(descent(),idle,dt);
  for(const sign of [-1,1]) {
    const side=run(start,{right:sign},.5);
    close(side.x,sign*2.5); close(side.y,start.y); close(side.z,0);
    const along=run(start,{fwd:sign},.5);
    close(along.z,sign*2.5); close(along.y,start.y); close(along.x,0);
    const vertical=run(start,{buttons:sign>0?1:2},.5);
    close(vertical.y-start.y,sign*2.5); close(vertical.z,0); close(vertical.x,0);
  }
  const diagonal=run(start,{fwd:-1,right:1,buttons:1},.5);
  assert.ok(diagonal.x>0 && diagonal.y>0 && diagonal.z<0);
  close(Math.hypot(diagonal.x,diagonal.y-start.y,diagonal.z),2.5);
  const analog=run(start,{right:.1,fwd:.4},.5);
  close(analog.x,.25); close(analog.z,1);
  assert.equal(run(start,{buttons:2},2).phase,'sink');
  const raised=run(start,{buttons:1},.5);
  assert.ok(run(raised,idle,1).y<raised.y);
  assert.equal(run(raised,idle,drop).phase,'return');
});
test('the camera, stroke and strafe agree when looking away from the gate',()=>{
  const start=swim(descent(),idle,dt);
  const right=run(start,{yaw:270,fwd:1},.5);
  close(right.x,2.5); close(right.z,0);
  const strafe=run(start,{yaw:270,right:1},.5);
  close(strafe.x,0); close(strafe.z,-2.5);
  const turn={yaw:155,pitch:-30};
  const moved=run(start,{...turn,fwd:1},.5);
  close(moved.y-start.y,-1.25);
  assert.ok(moved.x<0 && moved.z<0);
  const camera=(eye,aim)=>{
    close(aim.x-eye.x,-moved.x/2.5);
    close(aim.y-eye.y,(moved.y-start.y)/2.5);
    close(aim.z-eye.z,moved.z/2.5);
  };
  drawMidlife({look(){},camera,draw(){}},start,1,0,true,turn);
  const back=run(moved,{...turn,fwd:-1},.5);
  close(back.x,0); close(back.y,start.y); close(back.z,0);
});

test('forward against the wall cannot extend the deadline',()=>{
  const start=swim(descent(),idle,dt);
  const wide=run(start,{right:-1},.6);
  const wall=run(wide,forward,drop-.6-2*dt);
  assert.equal(wall.phase,'sink');
  assert.ok(wall.elapsed>=warning && wall.z<gate.z);
  assert.equal(swim(wall,forward,dt).phase,'return');
  const atHole={...wall,x:gate.x,z:gate.z-.01};
  assert.equal(swim(atHole,forward,dt).phase,'return');
  const justInTime={...atHole,elapsed:drop-2*dt};
  assert.equal(swim(justInTime,forward,dt).phase,'hall');
});
test('the opening stays reachable at five input packets per second',()=>{
  let s=run(descent(),idle,.6);
  for(let tick=0;tick<180;tick++) s=swim(s,tick%12===0?forward:null,dt);
  assert.equal(s.phase,'hall');
});

test('only forward crosses the ring from outside',()=>{
  const start=swim(descent(),idle,dt);
  for (const cmd of [{right:1},{right:-1},{fwd:-1},{buttons:1},{buttons:2},
                     {fwd:.1,right:1},{yaw:180,fwd:-1},{yaw:90,right:1}]) {
    assert.equal(run(start,cmd,drop).phase,'return',JSON.stringify(cmd));
  }
  const near={...start,z:gate.z-.5};
  const backward=run(near,{yaw:180,fwd:-1},1);
  assert.equal(backward.phase,'sink');
  assert.ok(backward.z<gate.z);
  assert.equal(run(backward,{fwd:.5},.25).phase,'hall');
  const diagonal=run(start,{fwd:1,right:1},drop+1);
  assert.equal(diagonal.phase,'return');
});
