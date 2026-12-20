// A hot seed. The little sparks pull inward on the inhale and peel off
// behind the same seed in flight. The nose points along the actual shot.
import { model } from './paint.mjs';
import { glowFlower } from './flower-finish.mjs';
import { WINDUP } from './flower-rig.mjs';
import { fireDirections, fireballAt, flowerVolley, FIRE_RADIUS } from './freaky-flower.mjs';
import { fireColumn } from './smoke.mjs';
import { rocketCloud, FIRE, GLARE } from './rocket-fire.mjs';

// Anchor a plume to the posed stroke, even on a spinning fragment.
// The same fire as the burning sea, with a white-hot foot and sparks
// that rise through the slower smoke. Sort it with the room's clouds.
export function flowerBurn(clouds,eye,forward,time,cheap,still) {
  const clock=still ? 0 : time;
  return (x,y,z,heat,seed)=>{
    if (heat<.07) return;
    const far=(x-eye.x)*forward[0]+(y-eye.y)*forward[1]+(z-eye.z)*forward[2];
    if (far<.35) return;
    const scale=Math.min(1,far*.55)*(.16+.84*heat);
    const phase=seed*3.883, flick=clock*9+phase;
    const height=scale*(2.62+.26*Math.sin(flick));
    clouds.push([far,fireColumn(clock*1.6+phase,.55),x,y-.13*scale,z,height,.12*Math.sin(phase)]);
    clouds.push([far,rocketCloud(FIRE,.22+.09*Math.cos(flick),.87),x,y,z,.31*scale,flick*.31]);
    clouds.push([far,rocketCloud(GLARE,0,.55),x,y+.14*scale,z,.94*scale,0]);
    if (still || cheap) return;
    for (let j=0;j<5;j++) {
      const a=phase+j*2.4, t=(clock*(.83+.14*Math.sin(a))+j*.618+seed*.173)%1;
      const dx=.23*Math.cos(a)+.25*t*Math.sin(flick-4*t), dz=.23*Math.sin(a);
      const h=t*(1.75+.34*Math.sin(a));
      const depth=far+scale*(dx*forward[0]+h*forward[1]+dz*forward[2]);
      clouds.push([depth,rocketCloud(GLARE,0,1-t*t),x+dx*scale,y+h*scale,z+dz*scale,
        scale*(.071+.026*Math.sin(a)),a]);
    }
  };
}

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
