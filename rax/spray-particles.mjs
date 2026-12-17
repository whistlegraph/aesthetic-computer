// Visual spray only. The room still owns the paint deposited on the bowl.
import { bowlHeight, sprayWidth, fanTurn } from './skate-bowl.mjs';
import { sprayGravity } from './spray-flight.mjs';

export const sprayPeriod = pressure => 1000 / (180 + 320 * pressure);

function sprayReticleRadius(tip, now, reducedMotion) {
  const pressure = tip ? Math.max(0, Math.min(1, tip.pressure ?? 1)) : 0;
  const pulse = reducedMotion ? 0 : Math.sin(now * Math.PI / 250);
  return 8 + Math.round(pressure * (3 + pulse));
}

// A one-pixel circle on the local HUD grid, independent of surface and range.
export function drawSprayReticle(rect, x, y, ink, edge, tip, now, reducedMotion = false, cap = {}) {
  const radius = Math.round(sprayReticleRadius(tip, now, reducedMotion)*Math.sqrt(sprayWidth(cap.size)));
  if (cap.fan) {
    const angle=fanTurn(cap.fan), c=Math.cos(angle), s=Math.sin(angle);
    for (let i=0;i<radius*8;i++) {
      const a=i*Math.PI/(radius*4);
      const u=Math.cos(a)*radius, v=Math.sin(a)*radius/3;
      rect(x+Math.round(c*u-s*v),y+Math.round(s*u+c*v),0,1,1,i%(2*radius) ? ink : edge);
    }
  } else for (let dx = 0; dx <= radius; dx++) {
    const dy = Math.round(Math.sqrt(radius * radius - dx * dx));
    if (dy < dx) break;
    const color = dx === 0 ? edge : ink;
    for (const sign of [-1, 1]) {
      for (const side of dx === 0 ? [1] : [-1, 1]) {
        rect(x + side * dx, y + sign * dy, 0, 1, 1, color);
        if (dx !== dy) rect(x + sign * dy, y + side * dx, 0, 1, 1, color);
      }
    }
  }
  if (cap.adjusting) for(let i=-2;i<=2;i++) {
    const h=cap.size===i ? 4 : 2;
    rect(x+4*i-2,y-radius-8,.000002,4,h+2,edge);
    rect(x+4*i-1,y-radius-7,0,2,h,cap.size===i?0xffffff:ink);
  }
  rect(x, y, 0, 1, 1, ink === 0 ? 0 : 0xffffff);
}

export class SprayCloud {
  constructor(random = Math.random) {
    this.random = random;
    this.nozzles = new Map();
    this.grains = [];
  }

  clear() {
    this.nozzles.clear();
    this.grains.length = 0;
  }

  emit(now, id, start, tip, radius, ink, wind, half) {
    const random = this.random;
    const pressure = Math.max(0, Math.min(1, tip.pressure ?? 1));
    if (!pressure) return;
    const prev = this.nozzles.get(id);
    const continuous = prev && now >= prev.time && now - prev.time <= 200;
    const from = continuous ? prev.start : start;
    const air = !!tip.air;
    const aim = continuous && !!prev.tip.air === air ? prev.tip : tip;
    let born = continuous ? prev.next : now - 16;
    const arc=tip.arc;
    const period = Math.max(sprayPeriod(pressure),(arc?.seconds || 0)*1000/360);
    const turn=tip.fan ? -fanTurn(tip.fan) : 0;
    const cos=Math.cos(turn), sin=Math.sin(turn);
    // Distribute births between frames. Once released, each grain keeps its
    // own launch point and direction even if the hand turns or drops the can.
    for (; born <= now; born += period) {
      const k = continuous && now > prev.time ? (now - born) / (now - prev.time) : 0;
      const x = start[0] + k * (from[0] - start[0]);
      const y = start[1] + k * (from[1] - start[1]);
      const z = start[2] + k * (from[2] - start[2]);
      const dx = tip.x + k * (aim.x - tip.x) - x;
      const dy = tip.y + k * (aim.y - tip.y) - y;
      const dz = tip.z + k * (aim.z - tip.z) - z;
      const range = Math.hypot(dx, dy, dz);
      if (range < .001) continue;
      // A disk perpendicular to the stream, including straight up or down.
      const yaw = Math.atan2(dx, dz), s = Math.sin(yaw), c = Math.cos(yaw);
      const a = random() * 2 * Math.PI, r = radius * random() ** .7;
      const wide=r*Math.cos(a), narrow=r*Math.sin(a)/(tip.fan?3:1);
      const u = wide*cos-narrow*sin, v = wide*sin+narrow*cos;
      if (arc) {
        // Each droplet keeps its launch point, flight time and landing
        // spot. Gusts bend the flight without shifting the server's mark.
        const spread=arc.paint ? r : Math.min(.06,r);
        const angle=tip.angle ?? 0, ca=Math.cos(angle), sa=Math.sin(angle);
        const tx=arc.x+spread*(ca*Math.cos(a)-sa*Math.sin(a)/(tip.fan?3:1));
        const tz=arc.z+spread*(sa*Math.cos(a)+ca*Math.sin(a)/(tip.fan?3:1));
        const ty=arc.paint && Math.hypot(tx,tz)<=half ? bowlHeight(tx,tz,half) : arc.y;
        this.grains.push({born, flight:arc.seconds, tail:0, arc:true, x,y,z,ink,
          dx:tx-x,dy:ty-y,dz:tz-z, size:(.015+.018*random())*(.7+.3*pressure),
          vx:wind.x*.25+Math.cos(a)*.45, vz:wind.z*.25+Math.sin(a)*.45});
        continue;
      }
      const reach = air ? .58 + .42 * random() : 1;
      const travelX = (dx + c*u - s*v*dy/range) * reach;
      const travelZ = (dz - s*u - c*v*dy/range) * reach;
      const travelY = air ? (dy + v*Math.hypot(dx,dz)/range) * reach
        : tip.water ? dy : bowlHeight(x + travelX, z + travelZ, half) - y;
      const flight = (.045 + range / (18 + random() * 12)) * reach;
      const tail = air ? 0 : random() < .24 ? .13 + random() * .24 : 0;
      this.grains.push({
        born, flight, tail, air, x, y, z, ink, water:tip.water,
        dx: travelX, dy: travelY, dz: travelZ,
        size: (.008 + .014 * random()) * (.7 + .3 * pressure),
        vx: wind.x * .32 + Math.cos(a) * .62,
        vy: .55 + random() * .65 + wind.y * .08,
        vz: wind.z * .32 + Math.sin(a) * .62,
      });
    }
    if (this.grains.length>2400) this.grains.splice(0,this.grains.length-2400);
    this.nozzles.set(id, { time: now, next: born, start, tip });
  }

  // Sample ballistic paths by age so low frame rates and stereo views see
  // the same motion. Return the live count and retire spent grains in place.
  draw(now, half, box) {
    for (const [id, nozzle] of this.nozzles) {
      if (nozzle.time !== now) this.nozzles.delete(id);
    }
    let live = 0;
    for (const g of this.grains) {
      const age = (now - g.born) / 1000;
      if (age < 0 || age >= g.flight + g.tail) continue;
      const t = Math.min(1, age / g.flight);
      const bounce = Math.max(0, age - g.flight);
      const drift = g.arc ? age*(1-t) : g.air ? age * t : bounce;
      const x = g.x + g.dx*t + g.vx*drift;
      const z = g.z + g.dz*t + g.vz*drift;
      let y = g.y + g.dy*t;
      let size = g.size * (.68 + 1.15*t);
      if (g.arc) {
        y += .5*sprayGravity*age*(g.flight-age);
      } else if (g.air) {
        y += (g.vy - .85) * drift - 2.4 * age * age;
        size *= 1 - t*t;
      } else if (bounce) {
        const lift = bounce * (g.vy - 3.4*bounce);
        if (lift <= 0) continue;
        y = (g.water ? g.y+g.dy : bowlHeight(x, z, half)) + lift;
        size *= 1 - bounce/g.tail;
      } else {
        y += 2.4*g.flight*g.flight*t*(1-t);
      }
      this.grains[live++] = g;
      // The coarsest flakes flash once as they turn on the way down.
      // Keep a coloured side and the same path in both eyes.
      const glint = g.size > .019 && Math.abs(t - (.25 + .5*Math.sin(g.dx*47+g.dz*23)**2)) < .09;
      if (glint) size *= 1.32;
      box(x, y, z, size, size, size, glint ? 0xfff9e4 : g.ink.color, g.ink.side, glint ? 0xffffff : g.ink.top);
    }
    this.grains.length = live;
    return live;
  }
}
