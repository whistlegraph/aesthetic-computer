// The same clock as the breakers. Joining halfway through a shower needs
// no history, and the rocks never enter the bowl's collision simulation.
import { APPROACH, SEA_PERIOD, WASH_END, openWater } from './bowl-ship.mjs';
import { model } from './paint.mjs';

const interval = (SEA_PERIOD - APPROACH - WASH_END) / 4;
const rocks = [
  // Seconds after the first strike, lateral offset, distance offshore, radius.
  [0, -14, 47, .58], [.46, 9, 55, .42], [1.38, 19, 36, .8],
  [2.64, -9, 38, .54], [3.35, 4, 29, 1.65],
];
const turn = Math.PI * (3 - Math.sqrt(5));

export function shower(course) {
  const {cycle, age} = course.wash;
  if (age < WASH_END || age >= SEA_PERIOD - APPROACH) return;
  const slot = Math.floor((age - WASH_END) / interval);
  const id = cycle * 4 + slot;
  const t = age - WASH_END - slot * interval - 12 - 5 * Math.sin(id * 3.83);
  if (t < -3 || t > 6) return;
  const bearing = id * turn, dx = Math.sin(bearing), dz = Math.cos(bearing);
  const falling = [];
  for (const [delay, side, distance, radius] of rocks) {
    const dt = t - delay;
    if (dt <= -3 || dt >= 2.5) continue;
    const x = distance * dx + side * dz, z = distance * dz - side * dx;
    falling.push({dt,x,y:openWater(course,x,z),z,radius});
  }
  return {id,dx,dz,falling};
}

const core = model(({tri}) => {
  const ring = Array.from({length:9},(_,i)=>{
    const a = i * Math.PI * 2 / 9, r = 1 + .16 * Math.sin(i * 4);
    return [r*Math.cos(a), .28*Math.cos(i*3), r*Math.sin(a)];
  });
  const crust = [0x522139,0xd94324,0x802539,0x321d35,0xff8832];
  ring.forEach((p,i)=>{
    const q = ring[(i+1)%ring.length];
    tri(p,q,[.2,1,0], [0xffce54,0xff7722,crust[i%5]]);
    tri(q,p,[-.2,-.88,.1], [crust[i%5],crust[(i+1)%5],0xff471b]);
  });
});

// A tapered wake of nested flames. Local +x is the direction of travel.
const flame = model(({tri})=>{
  for (let i=0;i<11;i++) {
    const a=i*turn, y=Math.sin(a), z=Math.cos(a);
    const length=i===0 ? 19 : 5 + 7*(.5+.5*Math.sin(17*i));
    const tip=[-length,.65*length+y*1.15,z*1.45];
    const hot=i%3 ? 0xfff4aa : 0xffffff;
    tri([0,y,z],[-1,-z,y],tip,[hot,0xffb628,0xe83629]);
    tri([0,y,z],[-1,z,-y],tip,[hot,0xffe36a,0xff5221]);
    tri([-length-1,tip[1]+1,z*2],[-length-.7,tip[1]+1.1,z*2],
      [-length-2.6,tip[1]+2.1,z*2],0xff972b);
  }
});

function plume({tri}, t, radius) {
  const k = Math.sqrt(radius), fade = 1 - t/2.5;
  for (let i=0;i<24;i++) {
    const a=i*turn, dx=Math.sin(a), dz=Math.cos(a);
    const rise=(14+6*Math.sin(i*13))*k;
    const h=t*(rise-10.5*t);
    if (h<=0) continue;
    const r=t*(3.6+2.9*Math.cos(i*7))*k, w=1.7*radius*fade;
    const point=(d,y,s)=>[dx*d+dz*s,y,dz*d-dx*s];
    const foot=r*.68, base=Math.min(.1,h*.1);
    const left=point(foot,base,-w), right=point(foot,base,w);
    const lip=point(r*.87,h*.64,-w*.44), edge=point(r*.87,h*.64,w*.44);
    tri(left,right,lip,[0x187fae,0x46d5ee,0x88faff]);
    tri(lip,right,edge,[0x88faff,0x46d5ee,0xc5ffff]);
    tri(lip,edge,point(r,h,0),[0x88faff,0xc5ffff,0xffffff]);
    tri(point(r,h+.3,0),point(r,h+.9*fade,w*.26),point(r,h+1.7*fade,0),0xfffdeb);
  }
}

export function drawMeteors(course, draw) {
  const event = shower(course);
  if (!event) return;
  const {dx,dz,falling} = event;
  const yaw = Math.atan2(dx,dz);
  for (const {x,y,z,dt,radius} of falling) {
    if (dt < 0) {
      const d = dt * 36, h = y - d * .65;
      const size = radius * Math.min(1,(dt+3)*3);
      draw(flame,x+d*dz,h,z-d*dx,yaw,0,size,0,false);
      draw(core,x+d*dz,h,z-d*dx,dt*4,dt*3,size,dt*5,false);
    } else {
      const spray = model(mesh=>plume(mesh,dt,radius));
      if (spray.length) draw(spray,x,y,z,0,0,1,0,false);
    }
  }
}
