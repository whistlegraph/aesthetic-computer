// A hot seed. The little sparks pull inward on the inhale and peel off
// behind the same seed in flight. The nose points along the actual shot.
import { model } from './paint.mjs';
import { glowFlower } from './flower-finish.mjs';
import { WINDUP } from './flower-rig.mjs';
import { fireDirections, fireballAt, flowerVolley, FIRE_RADIUS } from './freaky-flower.mjs';

function seed(draw, from, dir, time, heat, flying, size=FIRE_RADIUS) {
  const {x,y,z} = from;
  const side = Math.hypot(dir.x,dir.z);
  const a = side ? -dir.z/side : 1, b = side ? dir.x/side : 0;
  const radius = size*(.28+.72*heat);
  const at = (i,r,d) => {
    const angle = time*5+i*Math.PI/5;
    const u = r*Math.cos(angle), v = r*Math.sin(angle);
    return [a*u-b*dir.y*v+d*dir.x, side*v+d*dir.y, b*u+a*dir.y*v+d*dir.z];
  };
  const mesh = model(({tri,quad}) => {
    const tip = at(0,0,1.12), tail = at(0,0,flying ? -3.5 : -.68);
    for (let i=0;i<10;i++) {
      const inner = at(i,.61,.8), next = at(i+1,.61,.8);
      const rim = at(i,1,0), edge = at(i+1,1,0);
      const flick = Math.sin(time*19+i*4);
      const plume = at(i+.5,1.32+.19*flick,flying ? -2.5-flick : -.25);
      tri(tip,inner,next,0xffffcc);
      quad(inner,rim,edge,next,[0xffff83,0xff7810,0xff5111,0xffee32]);
      tri(rim,plume,edge,[0xff9a17,0xff1e12,0xffcd19]);
      tri(edge,tail,rim,i%2 ? 0xff460c : 0xff9818);
      const age = (time*2.25+i*.38)%1, h = flying ? age : 1-age;
      const r = 1.35+h*(flying ? .78 : 3);
      const d = flying ? -h*5 : .1;
      tri(at(i-.12,r,d),at(i+.12,r,d),at(i,r+.38,d+(flying ? -.85 : 0)),i%2 ? 0xff6424 : 0xffed65);
    }
  });
  glowFlower(mesh);
  draw(mesh,x,y,z,0,0,radius,0,false);
}

export function drawFlowerFire(draw,f,time,mouth) {
  const c = f.charge;
  if (mouth && c) {
    const heat=Math.min(1,Math.max(0,(time-c.at)/(c.windup ?? WINDUP)));
    const shot=flowerVolley(f,c,mouth,time);
    seed(draw,mouth,shot.dir,time,heat,false,c.radius);
    // Show the side of the coming spread as two smaller sparks at the lips.
    for (const dir of shot.flanks || []) {
      const dx=dir.x-shot.dir.x, dz=dir.z-shot.dir.z;
      const distance=(.3+.35*heat)/(Math.hypot(dx,dz)||1);
      const lip={x:mouth.x+dx*distance,y:mouth.y,z:mouth.z+dz*distance};
      seed(draw,lip,dir,time,.42*heat,false,c.radius);
    }
  }
  function flight(ball) {
    for (const dir of fireDirections(ball)) seed(draw,fireballAt(ball,time,dir),dir,time,1,true,ball.radius);
  }
  if (f.ball) flight(f.ball);
  f.older?.forEach(flight);
}
