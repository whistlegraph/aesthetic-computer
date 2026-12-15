import assert from 'node:assert/strict';
import test from 'node:test';
import { Projector } from '../project.mjs';
import { LensWater, sprayContact } from '../lens-water.mjs';

const eye={x:0,y:2,z:0};
const aimed=(aspect=1.6,roll=0)=>{
  const camera=new Projector();
  camera.camera(eye,{x:0,y:2,z:1},aspect,roll);
  camera.lens=.75;
  return camera;
};
const water=()=>{
  let seed=275;
  return new LensWater(()=> (seed=seed*16807%2147483647)/2147483647);
};
const shot=()=>({fromX:-.13,fromY:2.06,fromZ:.29,x:-.13,y:2.06,z:.05,
  vx:0,vy:0,vz:-6,size:.023,life:.25});
const coverage=({pixels},a=0,b=1)=>{
  const region=pixels.subarray(a*pixels.length,b*pixels.length);
  return region.reduce((n,p)=>n+(p>0),0)/region.length;
};

test('spray hits the rendered position, including camera motion, roll and a curved lens',()=>{
  for (const aspect of [.65,1.6]) {
    const c=aimed(aspect,.23);
    c.shiftX=.045;
    c.shiftY=-.03;
    const p=shot();
    p.fromX=-.02;
    const [u,v]=sprayContact(p,{...eye,x:.11},eye,c);
    const point=c.project(p.x,p.y,.17);
    assert.ok(Math.abs(u-(1+point.x)/2)<1e-6 && Math.abs(v-(1-point.y)/2)<1e-6);
    for(const miss of [{fromZ:-.3},{z:.4},{fromX:3,x:3}])
      assert.equal(sprayContact({...p,...miss},eye,eye,c),undefined);
  }
});

test('a flying drop leaves fine spray where it hit, fixed to the glass when turning',()=>{
  const lens=water(), p=shot(), camera=aimed();
  const frame=(t,particles=[])=>lens.frame('eye',t,eye,camera,0,null,null,particles);
  frame(0);
  const bubble={...shot(),air:true};
  frame(.04,[p,bubble]);
  assert.equal(p.life,0);
  assert.ok(bubble.life>0);
  assert.ok(lens.drops.length>30 && lens.drops.every(d=>d.size<.009));
  assert.ok(!lens.sheet);
  camera.camera(eye,{x:1,y:2,z:0},1.6);
  const {width,pixels}=frame(.1);
  assert.ok(pixels.some(v=>v>0));
  assert.ok(pixels.every((v,i)=>!v || i%width>width/2));
  assert.equal(lens.draw(5),undefined);
});

test('surfacing coats the glass, drains from the top and leaves running beads',()=>{
  const lens=water(), camera=aimed();
  const frame=(t,y)=>lens.frame('eye',t,{...eye,y},camera,1,null,null,[]);
  assert.equal(frame(0,.7),undefined);
  assert.equal(frame(.01,1.01),undefined);
  frame(.06,1.1);
  assert.ok(coverage(frame(.30,1.2))>.95);
  const sheet=frame(.74,1.2);
  assert.ok(coverage(sheet,0,.25)<.2 && coverage(sheet,.75,1)>.65);
  const beads=frame(1.18,1.2);
  assert.ok(coverage(beads)>0 && coverage(beads)<.22);
  assert.ok(lens.drops.some(d=>d.speed>.3));
  assert.equal(frame(1.25,.92),undefined);
  assert.equal(lens.drops.length,0);
});

test('mist on one side builds into a single sheet and clears on a camera cut',()=>{
  const camera=aimed(), course={wash:{angle:Math.PI/2}}, lens=water();
  const frame=(t,strength,room='eye')=>lens.frame(room,t,eye,camera,0,course,[t,strength,21],[]);
  frame(0,.23);
  assert.ok(!lens.sheet && lens.drops.length);
  assert.ok(lens.drops.every(d=>d.x<.3));
  frame(.08,.59);
  assert.ok(lens.sheet.x<.05);
  const sheet=lens.sheet;
  frame(.14,.9);
  assert.equal(lens.sheet,sheet);
  assert.equal(frame(.39,.9,'other'),undefined);
});

test('pigment travels with the film, the running beads and isolated impacts',()=>{
  const lens=water(), camera=aimed(), ink=0x18a8cf;
  lens.dye={pigment:()=>ink};
  const frame=(t,y,room='a',particles=[])=>lens.frame(room,t,{...eye,y},camera,1,null,null,particles);
  const check=(texture,expected)=>{
    assert.ok(texture.pixels.some(Boolean));
    for(let i=0;i<texture.pixels.length;i++) {
      const j=i*4, c=texture.rgba;
      const color=(c[j+1]<<16)|(c[j+2]<<8)|c[j+3];
      if(c[j]!==texture.pixels[i] || (c[j] && color!==expected)) assert.fail('wrong thickness or ink');
    }
  };
  frame(0,.5);
  frame(.1,1.2);
  check(frame(.35,1.3),ink);
  frame(.73,1.3);
  check(frame(1.16,1.3),ink);
  assert.equal(frame(1.2,2,'b'),undefined);
  frame(1.22,2,'b',[{...shot(),ink:0xfe230a}]);
  check(frame(1.29,2,'b'),0xfe230a);
  frame(1.34,2,'c');
  frame(1.38,2,'c',[shot()]);
  check(frame(1.44,2,'c'),0);
});
