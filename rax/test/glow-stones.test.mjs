import test from 'node:test';
import assert from 'node:assert/strict';
import { PAD, padMounts, padUnder } from '../bell-grip.mjs';
import { WALK } from '../bowl-walk.mjs';
import { LocalBowlPaint } from '../bowl-paint.mjs';
import { musicPads } from '../pool-view.mjs';
import { glassTexture, glowStones, noStones, padLevel, stonePixel, underLight } from '../glow-stones.mjs';

const mounts=padMounts();
const foot=(k,dr=0,turn=0)=>{
  const a=mounts[k].yaw+turn*PAD.turn;
  return {x:(PAD.r+dr)*Math.sin(a),z:(PAD.r+dr)*Math.cos(a),y:WALK.y+1.7,onGround:true};
};

test('the last foot releases the light, including a silent join and a disappearing seat',()=>{
  const step=musicPads(), notes=[], release=[], ring=(place,key,power,k,id)=>notes.push([k,id]);
  const bodies=new Map([[1,foot(4)]]);
  const tick=t=>step(t,bodies,ring,id=>release.push(id));
  assert.equal(padLevel(tick(1)[4],1),1);
  assert.deepEqual(notes,[]);
  bodies.set(2,foot(3));
  tick(2);
  bodies.set(2,foot(4));
  assert.equal(tick(3)[4].held,2);
  bodies.delete(2);
  assert.equal(padLevel(tick(9)[4],9),1);
  bodies.set(1,{...foot(4),onGround:false});
  const old=tick(10)[4];
  assert.equal(old.held,0);
  assert.equal(padLevel(old,10),1);
  assert.ok(padLevel(old,10.12)>padLevel(old,10.33) && padLevel(old,10.33)>0);
  assert.equal(padLevel(old,10.6),0);
  assert.deepEqual(notes,[[4,2]]);
  assert.deepEqual(release,[2,2,1]);
  bodies.set(1,foot(5));
  tick(11);
  bodies.clear();
  assert.equal(padLevel(tick(22)[5],22.6),0);
});

test('all the glass panels share the piano hit boundary from the lip to the outside edge',()=>{
  const light=glowStones(), out=new Float32Array(4), grain=[225,230,235];
  for (const {k} of mounts.filter(m=>m.key)) {
    const pads=musicPads()(6,new Map([[1,foot(k)]]));
    const stones=light(7,pads,6);
    const strength=(r,t)=>{
      const p=foot(k,r-PAD.r,t);
      const under=(k+Math.round(t)+PAD.count)%PAD.count;
      assert.equal(padUnder(p),mounts[under].key ? under : -1);
      stonePixel(out,stones,p.x,p.z,grain,0);
      return out[3];
    };
    for (const r of [WALK.inner+.08,PAD.r,WALK.outer-.08]) {
      for (const sign of [-1,1]) {
        assert.ok(strength(r,sign*.46)>.65);
        assert.ok(strength(r,sign*.54)<.12);
      }
    }
  }
});

test('the glass by the bells is one still pane with no joints, and no foot lights it',()=>{
  const light=glowStones(), out=new Float32Array(4), grain=[225,230,235];
  const pads=musicPads()(6,new Map([[1,foot(28)]])), stones=light(7,pads,6);
  for (const k of [20,28,36]) for (const t of [0,.5]) {
    const p=foot(k,0,t);
    stonePixel(out,stones,p.x,p.z,grain,0);
    assert.ok(Math.abs(out[3]-.105)<.001);
  }
  assert.equal(padLevel(pads[28],6),0);
});

test('a shared spray pass recolours only light passing through the painted stones',()=>{
  const active=musicPads()(0,new Map([[1,foot(0)],[2,foot(1)],[3,foot(55)]]));
  const paint=new LocalBowlPaint(), light=glowStones(), volumes=[];
  const draw=()=>light(2,active,3,paint,null,{line:(...args)=>volumes.push(args)}).slice();
  const clear=draw(), tint=(stones,k)=>stones.slice(4+4*k,7+4*k);
  assert.equal(volumes.length,3);
  const spill=(stones,k,h)=>{
    const {x,z}=foot(k), c=[0,0,0];
    underLight(c,stones,x,WALK.y+h,z);
    return c;
  };
  assert.ok(spill(clear,0,.15)[0]>spill(clear,0,1.6)[0]);
  for (const h of [-.1,0,2.5]) assert.deepEqual(spill(clear,0,h),[0,0,0]);
  assert.deepEqual(spill(clear,10,.5),[0,0,0]);
  // The lowest C lies in the negative extension of the paint map.
  for (let j=0;j<6;j++) paint.spray(foot(0,-.8),foot(0,.8),0x1030ff,j,1.6);
  const painted=draw();
  assert.ok(spill(painted,0,.5)[2] > spill(clear,0,.5)[2]+15);
  assert.deepEqual(tint(clear,1),tint(painted,1));
  assert.deepEqual(tint(clear,55),tint(painted,55));
  assert.deepEqual(draw(),painted);
  // Cross the seam between key zero and the last key.
  for (let j=0;j<6;j++) paint.spray(foot(0,0,-.2),foot(55,0,.2),0xff1199,j,1.6);
  const crossed=draw();
  assert.notDeepEqual(tint(crossed,55),tint(painted,55));
  assert.deepEqual(tint(crossed,1),tint(painted,1));
  paint.clear();
  assert.deepEqual(draw(),clear);
  assert.equal(light(-1,active,3,paint),noStones);
  assert.equal(light(2,null,4,paint)[1],0);
});

test('the glass has stable facets and transmits pigment without holes',()=>{
  const a=new Uint8ClampedArray(64*64*4), b=a.slice();
  glassTexture(a,64,64); glassTexture(b,64,64);
  assert.deepEqual(a,b);
  const transmission=a.filter((_,k)=>k%4===3);
  assert.ok(Math.min(...transmission)>127 && new Set(transmission).size>60);
});

test('the notes turn in the glass without moving its joints, light or edges',()=>{
  const light=glowStones(), grain=[224,224,224], out=new Float32Array(4);
  for (const {k,x,z} of mounts.filter(p=>p.key)) {
    const pads=musicPads()(6,new Map([[1,foot(k)]]));
    const read=(yaw)=>{
      pads[k].face=yaw;
      const stones=light(1,pads,6), rows=[];
      for (let j=-3;j<=3;j++) {
        let row='';
        for (let i=-2;i<=2;i++) {
          stonePixel(out,stones,x-.13*(i*Math.cos(yaw)+j*Math.sin(yaw)),
            z+.13*(i*Math.sin(yaw)-j*Math.cos(yaw)),grain,0);
          assert.ok(out[3]>.8);
          row+=out[0]===9 ? '#' : '.';
        }
        rows.push(row);
      }
      return rows;
    };
    const upright=read(0);
    assert.deepEqual(read(Math.PI/4),upright);
    assert.deepEqual(read(Math.PI/2),upright);
    assert.ok(upright.join('').includes('#'));
    if (k%7===0) assert.deepEqual(upright,['.###.','#...#','#....','#....','#....','#...#','.###.']);
  }
});
