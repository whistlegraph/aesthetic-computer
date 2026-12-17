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

// Measure the actual wet pixels, including the first expanding edge.
test('surfacing stays round and reaches the corners across aspect ratios',()=>{
  for(const aspect of [9/16,1,16/9,32/9,5]) {
    const lens=water(), camera=aimed(aspect);
    const frame=(t,y=1.2)=>lens.frame('eye',t,{...eye,y},camera,1,null,null,[]);
    frame(0,.7);
    const {width:w,height:h,pixels}=frame(.06);
    assert.ok(Math.abs(w/h/aspect-1)<.01);
    let left=w,right=0,top=h,bottom=0;
    for(let j=0;j<h;j++) for(let i=0;i<w;i++) if(pixels[i+j*w]) {
      left=Math.min(left,i);right=Math.max(right,i);
      top=Math.min(top,j);bottom=Math.max(bottom,j);
    }
    assert.ok(right>left && Math.abs((right-left)-(bottom-top))<=3,
      `${aspect}: ${right-left} by ${bottom-top}`);
    assert.ok(coverage(frame(.30))>.99);
    const draining=frame(.74);
    assert.ok(coverage(draining,0,.25)<.2 && coverage(draining,.75,1)>.65);
    const beads=coverage(frame(1.18));
    assert.ok(beads>.02 && beads<.09,`${aspect}: ${beads} wet`);
  }
});

test('rotating a wet screen keeps the film and round drops at the same scale',()=>{
  const lens=water(), frame=(t,y,a)=>lens.frame('eye',t,{...eye,y},aimed(a),1,null,null,[]);
  frame(0,.7,9/16);
  const portrait=frame(.06,1.2,9/16), sheet=lens.sheet;
  const wide=frame(.3,1.2,16/9);
  assert.equal(lens.sheet,sheet);
  assert.equal(wide.width,portrait.height);
  assert.equal(wide.height,portrait.width);
  assert.ok(coverage(wide)>.99);
  // The mean waterline moves with height, the scallops do not stretch.
  frame(.70,1.2,16/9);
  const edge=lens.edge.slice();
  frame(.70,1.2,9/16);
  for(let i=0;i<lens.width;i++)
    assert.ok(Math.abs((edge[i]-edge[0])-(lens.edge[i]-lens.edge[0]))<.01);
  lens.sheet=null;
  lens.drops.length=0;
  lens.scatter(.5,.5,0,1,.7,true);
  const bead=coverage(frame(.78,1.2,16/9));
  assert.ok(bead>0);
  assert.equal(coverage(frame(.78,1.2,9/16)),bead);
});

// Turn toward screen right for positive yaw, and look up for positive pitch.
function turnLens(aspect=1.6) {
  const lens=water(), camera=aimed(aspect);
  const frame=(t,yaw=0,pitch=0,room='eye')=>{
    camera.camera(eye,{x:-Math.sin(yaw)*Math.cos(pitch),y:2+Math.sin(pitch),z:Math.cos(yaw)*Math.cos(pitch)},aspect);
    return lens.frame(room,t,{...eye,y:t<0?.7:1.2},camera,1,null,null,[]);
  };
  frame(-.05);
  frame(0);
  frame(.15);
  return {lens,frame};
}

test('flicks throw water opposite the turn and uncover the leading edge',()=>{
  for(const aspect of [9/16,16/9]) {
    for(const [yaw,pitch] of [[.55,0],[-.55,0],[0,.55],[0,-.55]]) {
      const {lens,frame}=turnLens(aspect);
      const before=lens.drops.length;
      frame(.21,yaw,pitch);
      const {width:w,height:h,pixels}=frame(.32,yaw,pitch);
      const wet=(x,y)=>pixels[Math.floor(y*h)*w+Math.floor(x*w)];
      assert.ok(!wet(.5+.45*Math.sign(yaw),.5-.45*Math.sign(pitch)));
      assert.ok(wet(.5-.45*Math.sign(yaw),.5+.45*Math.sign(pitch)));
      assert.ok(lens.drops.length<before);
    }
  }
});

test('slow head motion leaves water alone, a quick reversal cannot recover shed drops',()=>{
  const steady=turnLens(),slow=turnLens();
  for(let i=1;i<=10;i++) {
    const t=.15+.04*i;
    assert.deepEqual(slow.frame(t,.025*i).pixels,steady.frame(t).pixels);
  }
  const {lens,frame}=turnLens();
  const count=lens.drops.length;
  frame(.21,.55);
  frame(.31,.55);
  const first=lens.drops.length;
  const remaining=new Set(lens.drops);
  frame(.41,-.4);
  frame(.52,-.4);
  assert.ok(lens.drops.every(d=>remaining.has(d)));
  assert.ok(first<count && lens.drops.length<first);
  assert.equal(frame(.53,0,0,'cut'),undefined);
  assert.equal(lens.drops.length,0);
});

test('beads keep sliding after a flick, with the same throw at 30 and 120 fps',()=>{
  function throwAt(fps) {
    const {lens,frame}=turnLens();
    lens.sheet=null;
    lens.drops.length=0;
    lens.scatter(.7,.55,0,1,0,true);
    const bead=lens.drops[0];
    for(let i=1;i<=fps/10;i++) frame(.15+i/fps,4*i/fps);
    const atStop=bead.x;
    for(let i=1;i<=fps/5;i++) frame(.25+i/fps,.4);
    assert.ok(atStop<.68 && bead.x<atStop-.015);
    return bead.x;
  }
  assert.ok(Math.abs(throwAt(30)-throwAt(120))<.001);
});
