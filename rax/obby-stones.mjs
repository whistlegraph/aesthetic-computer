import { HZ } from './world.mjs';
import { model, tint } from './paint.mjs';
import { OBBY_BUTTON, STONES, SPIRAL, buttonDepth, stoneRise } from './obby.mjs';

const gold = 0xffcb55, light = 0xffef9e, shadow = 0x392937;
const turn = Math.PI*2;
const c = Math.cos(.34), s = Math.sin(.34);
const {x:bx, y:by, z:bz, edge, bearing} = OBBY_BUTTON;
const nx = Math.sin(bearing), nz = Math.cos(bearing);
const face = (u,v,d) => [bx+nz*u+nx*(s*v-c*d), by+c*v+s*d, bz-nx*u+nz*(s*v-c*d)];
const rim = (scale,d) => edge.map(([x,y,z]) => {
  const u = (x-bx)*nz-(z-bz)*nx;
  const v = (y-by)*c+((x-bx)*nx+(z-bz)*nz)*s;
  return face(u*scale,v*scale,d);
});

function band(quad, a, b, ink) {
  for (let i=0; i<a.length; i++) {
    const j = (i+1)%a.length;
    quad(a[i],a[j],b[j],b[i],typeof ink === 'function' ? ink(i) : ink);
  }
}

// The socket stays in the bank. The whole plug, including its sides, slides
// in along the normal. Its outline follows the split grout of the actual cell.
export function obbySocket({quad,tri}) {
  const lip = rim(.96,.18), back = rim(.91,-.61);
  band(quad,edge,lip,i=>tint(0x847268,.82+.16*Math.sin(i)));
  band(quad,lip,back,0x27202d);
  for (let i=0; i<back.length; i++) tri(face(0,0,-.61),back[i],back[(i+1)%back.length],0x191620);
}

// Inlaid spiral on the switch and its matching landing.
function spiral(quad, project, ink) {
  const point = (i,w,h) => {
    const a = i*turn/32, r = .08+.0086*i+w;
    return project(r*Math.cos(a), r*Math.sin(a), h);
  };
  for (const [width,h,color] of [[.087,.005,shadow],[.054,.013,ink]]) {
    for (let i=0; i<57; i++)
      quad(point(i,-width,h),point(i+1,-width,h),point(i+1,width,h),point(i,width,h),color);
  }
}

function button(texture, ink) {
  return model(({quad,tri}) => {
    const base = rim(.86,-.05), shoulder = rim(.88,.69), top = rim(.77,.8);
    band(quad,base,shoulder,i=>tint(0x776054,.85+.22*Math.cos(i*.9)));
    band(quad,shoulder,top,i=>tint(0xeac392,.87+.17*Math.cos(i*.55+2)));
    for (let i=0; i<top.length; i++) {
      const pts = [face(0,0,.8),top[i],top[(i+1)%top.length]];
      tri(...pts,[0x74645d,0x594a46,0x66524a],{texture,uv:pts.map(([x,y])=>[x/1.7,y/1.7])});
    }
    spiral(quad,(u,v,h)=>face(-u,v+.15,.8+h),ink);
  });
}

function slab(stone, i, texture) {
  const {radius:r, summit} = stone;
  const accents = [0xf3ba57,0x7bd8c2,0x95c9e2,0xd7b2e7];
  const seam = summit ? light : accents[Math.floor(i/6)%4];
  const stoneInk = summit ? 0xf9d577 : [0xd6bf9e,0xdac7ac,0xc5bdad][i%3];
  // A broken arris above a vein of colour. Keep the walkable surface flat.
  const corner = .12+.035*(i%3);
  const outline = [[-1+corner,-1],[.79,-1],[1,-.78],[1,1-corner],
    [.85,1],[-.82,1],[-1,.82],[-1,-1+corner]];
  const ring = (scale,y,rough=0) => outline.map(([x,z],j) =>
    [x*r*scale,y+rough*Math.sin(i*3+j*5),z*r*scale]);
  return model(({quad,tri}) => {
    const top = ring(.94,0), edge = ring(1,-.074);
    const vein = ring(.99,-.19,.024), line = ring(.99,-.234,.024), low = ring(.91,-.36,.047);
    band(quad,top,edge,k=>tint(stoneInk,.8+.22*Math.cos(k*.78)));
    band(quad,edge,vein,k=>tint(0x8d7569,.85+.24*Math.cos(k*.78)));
    band(quad,vein,line,seam);
    band(quad,line,low,k=>tint(0x615365,.85+.2*Math.cos(k*.78)));
    for (let j=0; j<top.length; j++) {
      const k = (j+1)%top.length;
      const pts = [[0,0,0],top[j],top[k]];
      tri(...pts,[stoneInk,tint(stoneInk,.9),tint(stoneInk,.93)],
        {texture,uv:pts.map(([x,,z])=>[(x+i*.4)/1.7,z/1.7])});
      tri([0,-.42,0],low[k],low[j],tint(0x493f53,.95+.14*Math.cos(j)));
    }
    if (summit) spiral(quad,(u,v,h)=>[u*2,h,v*2],light);
    else {
      // Cut one chevron towards the next foothold, even on the bends.
      const next = STONES[i+1];
      const a = Math.atan2(next.x-stone.x,next.z-stone.z), dx = Math.sin(a), dz = Math.cos(a);
      const at = (x,z,h) => [r*(dz*x+dx*z),h,r*(dx*x-dz*z)];
      for (const [b,h,color] of [[.07,.006,0x4b3840],[0,.014,light]]) for (const sign of [-1,1]) {
        const x = (.33+b)*sign;
        quad(at(0,.76+b,h),at(x,.5+b,h),at(x,.35-b,h),at(0,.61-b,h),color);
      }
    }
  });
}

function crystal() {
  return model(({tri}) => {
    const at = i => [.28*Math.sin(i*turn/6),0,.28*Math.cos(i*turn/6)];
    const hues = [light,0xffb02d,0xfffbd0,gold,0xff9948,0xffe887];
    for (let i=0; i<6; i++) {
      tri(at(i),at(i+1),[0,.54,0],hues[i]);
      tri(at(i+1),at(i),[0,-.4,0],tint(hues[i],.73));
    }
  });
}

export function obbyStones(texture) {
  const ready = button(texture,light), pressed = button(texture,0x7fffe1);
  const gem = crystal();
  let slabs;
  return (draw,run,tick,still) => {
    const depth = .53*buttonDepth(run,tick);
    draw(run ? pressed : ready,nx*c*depth,-s*depth,nz*c*depth);
    if (!run) return;
    slabs ??= STONES.map((stone,i)=>slab(stone,i,texture));
    for (let i=0; i<STONES.length; i++) {
      const t = stoneRise(run,tick,i);
      if (t<=0 || (still && t<1)) break;
      const {x,y,z,angle,summit} = STONES[i];
      if (t===1) draw(slabs[i],x,y,z);
      else {
        const a = angle+.48*(1-t), r = SPIRAL.radius*(.67+.33*t);
        draw(slabs[i],SPIRAL.x+r*Math.sin(a),y-Math.min(y+.38,4.5)*(1-t),
          SPIRAL.z+r*Math.cos(a),a-angle,0,.22+.78*t);
      }
      if (!summit || t<1) continue;
      const age = (tick-run.summitAt)/HZ;
      if (!still && age>=0 && age<1.6) {
        for (let j=0; j<12; j++) {
          const a = turn*j/12+age, r = .4+age*2.3;
          draw(gem,x+r*Math.sin(a),y+1.4+age*(5-age*3.4),z+r*Math.cos(a),a,age,.33*(1-age/1.6));
        }
      } else if (!run.steps.some(([,n])=>n===STONES.length)) {
        // Keep the summit clear at eye level until the last climber leaves.
        draw(gem,x,y+1.4+(still ? 0 : .1*Math.sin(tick/22)),z,still ? 0 : tick/45);
      }
    }
  };
}
