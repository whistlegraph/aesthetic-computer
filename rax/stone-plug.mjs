import { model, tint } from './paint.mjs';
import { bowlRay } from './skate-bowl.mjs';
import { STAGE_HALF } from './world.mjs';
import { FLOWER_BUTTON } from './bank-stone.mjs';
import { sculpture } from './flower-cast.mjs';
import { resetAt } from './freaky-flower.mjs';

// A locked carving keeps its relief. Its stone and inlay share one matte
// gray finish. Cache a separate mesh without the colored texture so the
// original comes back intact and switching costs no work on later frames.
const muted = new WeakMap();
export function mutedStone(mesh) {
  let gray = muted.get(mesh);
  if (gray) return gray;
  gray = mesh.slice();
  for (let i = 3; i < gray.length; i += 6) {
    const light = .055 + .46 * (.213 * gray[i] + .715 * gray[i+1] + .072 * gray[i+2]);
    gray[i] = gray[i+1] = gray[i+2] = light;
  }
  muted.set(mesh, gray);
  return gray;
}

export function band(quad, a, b, ink) {
  for (let i=0; i<a.length; i++) {
    const j = (i+1)%a.length;
    quad(a[i],a[j],b[j],b[i],typeof ink === 'function' ? ink(i) : ink);
  }
}

// Fit a flat inlay to the actual slope at the centre of this cell. Measure
// from the bank even when the interaction point sits in front of it (the
// ball goal). Positive depth points into the bowl, zero is the tangent.
export function stonePlane({x,y,z,edge}) {
  const radius = Math.hypot(x,z), nx = x/radius, nz = z/radius;
  const {t,normal} = bowlRay({x:0,y,z:0},{x:nx,y:0,z:nz},STAGE_HALF,STAGE_HALF);
  const bx = nx*t, bz = nz*t, s = normal.y, c = Math.hypot(normal.x,normal.z);
  const point = (u,v,d) => [bx+nz*u+nx*(s*v-c*d), y+c*v+s*d, bz-nx*u+nz*(s*v-c*d)];
  const local = ([a,b,f]) => {
    const h = (a-bx)*nx+(f-bz)*nz;
    return [(a-bx)*nz-(f-bz)*nx, (b-y)*c+h*s, (b-y)*s-h*c];
  };
  const outline = edge.map(local);
  const rim = (scale,d) => outline.map(([u,v]) => point(u*scale,v*scale,d));
  return {point,local,rim,normal};
}

export function stonePlug(button, trim = 0xeac392) {
  const {point,rim,normal} = stonePlane(button);
  // Leave the entire carving below the bank, including both crossed blades.
  const face = (u,v,relief=0) => point(u,v,-.055+relief);
  function socket({quad,tri}) {
    const lip = rim(.96,-.03), back = rim(.96,-.28);
    band(quad,button.edge,lip,i=>tint(0x847268,.82+.16*Math.sin(i)));
    band(quad,lip,back,0x27202d);
    for (let i=0; i<back.length; i++) tri(point(0,0,-.28),back[i],back[(i+1)%back.length],0x191620);
  }

  function plug(texture, carve) {
    return model(({quad,tri}) => {
      const base = rim(.93,-.18), shoulder = rim(.93,-.042), top = rim(.88,-.055);
      band(quad,base,shoulder,i=>tint(0x776054,.85+.22*Math.cos(i*.9)));
      band(quad,shoulder,top,i=>tint(trim,.87+.17*Math.cos(i*.55+2)));
      for (let i=0; i<top.length; i++) {
        const pts = [face(0,0),top[i],top[(i+1)%top.length]];
        tri(...pts,[0x74645d,0x594a46,0x66524a],{texture,uv:pts.map(([x,y])=>[x/1.7,y/1.7])});
      }
      carve?.({quad,tri,face});
    });
  }
  function press(draw,mesh,amount) {
    const depth = -.065*amount;
    draw(mesh,normal.x*depth,normal.y*depth,normal.z*depth);
  }
  return {socket,plug,press,face};
}

const south = stonePlug(FLOWER_BUTTON,0xf79ac6);
export const flowerSocket = south.socket;

export function flowerStone(texture) {
  // FF 0 is the title sign. Flatten the original lettering onto the button.
  const relief = south.plug(texture, ({tri,face}) => {
    for (const {color,points,indices} of sculpture(0).sign) {
      const ink=color.reduce((a,c)=>(a<<8)|Math.round(c*255),0);
      const v=points.map(([x,y,z])=>face(-1.84*x+.05,1.84*y+.025,.026+z*.062));
      for (let i=0;i<indices.length;i+=3)
        tri(v[indices[i]],v[indices[i+1]],v[indices[i+2]],ink);
    }
  });
  return (draw,flower,time,enabled = true) => {
    if (!enabled) return south.press(draw,mutedStone(relief),.6);
    const t = flower ? Math.max(0, Math.min(1,(time-flower.startedAt)*6,(resetAt(flower)-time)*4)) : 0;
    south.press(draw,relief,t);
  };
}
