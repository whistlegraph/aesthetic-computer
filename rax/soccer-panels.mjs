import { model } from './paint.mjs';
import { BALL } from './ball.mjs';
import { SERVE, wallPoint } from './bowl-soccer.mjs';

const plum = 0x321452, citrus = 0xffed65, mint = 0x5affde, flame = 0xff5124;
const letter = ['#####.','##..##','##..##','#####.','####..','##.##.','##..##'];
const grin = [
  '..oo...oo..',
  '..oo...oo..',
  '..oo...oo..',
  '...........',
  '#.........#',
  '.##.....##.',
  '..#######..',
  '....###....',
];
function mark(quad, project, ink, rows = letter) {
  const at = (x,y) => {
    const v = rows.length/2-y;
    return project(x-rows[0].length/2+(rows===letter ? .15*v : 0),v);
  };
  rows.forEach((row,y) => {
    for (let x=0; x<row.length; x++) if (row[x]!=='.')
      quad(at(x,y),at(x+1,y),at(x+1,y+1),at(x,y+1),row[x]==='o' ? mint : ink);
  });
}

// Four swept ribbons join the two end caps. Keep their boundaries on the
// sphere so a change of ink never changes the surface normal.
export function raxBall() {
  const r = BALL.r, half = Math.PI/2;
  const cuts = [0,.07,.18,.22,.39,.56,.73,.9,1];
  const inks = [plum,mint,plum,flame,flame,flame,flame,citrus];
  const rings = [0,.14,.28,.42,.56,.6,.65,.7,.84,.98,1.12,1.27,1.42,half];
  const cap = [plum,plum,plum,plum,citrus,flame,plum];
  return model(({quad,tri}) => {
    for (const side of [-1,1]) {
      const at = (a,b) => {
        const t = b*half + .83*Math.cos(a)*side;
        return [side*r*Math.cos(a),r*Math.sin(a)*Math.cos(t),r*Math.sin(a)*Math.sin(t)];
      };
      for (let q=0; q<4; q++) for (let j=0; j<inks.length; j++) {
        const u=q+cuts[j], v=q+cuts[j+1];
        tri(at(0,u),at(rings[1],u),at(rings[1],v),plum);
        for (let k=1; k<rings.length-1; k++) {
          const a=rings[k], b=rings[k+1];
          quad(at(a,u),at(b,u),at(b,v),at(a,v),cap[k] ?? inks[j]);
        }
      }
      // The smile faces into the bowl when the hatch opens.
      const pixel = side>0 ? .083 : .098;
      mark(quad,(h,v) => {
        const y=v*pixel, z=-side*h*pixel;
        return [side*r*Math.sqrt(1.015-y*y-z*z),r*y,r*z];
      },citrus,side>0 ? grin : letter);
    }
  });
}

// Carry the three local axes through turns and stops. Lighting stays in world space.
export function rollingBall(base) {
  const axes = [[1,0,0],[0,1,0],[0,0,1]], lit = base.slice();
  return ({x,y,z,vx=0,vz=0}, dt, eye, lamp, day) => {
    const speed = Math.hypot(vx,vz);
    if (speed && dt) {
      const a=vz/speed, b=-vx/speed, angle=speed*dt/BALL.r;
      const c=Math.cos(angle), s=Math.sin(angle);
      for (const axis of axes) {
        const [u,v,w]=axis, along=(1-c)*(a*u+b*w);
        axis[0]=c*u-s*b*v+a*along;
        axis[1]=c*v+s*(b*u-a*w);
        axis[2]=c*w+s*a*v+b*along;
      }
    }
    const [i,j,k]=axes;
    const dist=Math.hypot(eye.x-x,eye.y-y,eye.z-z)||1;
    const ex=(eye.x-x)/dist, ey=(eye.y-y)/dist, ez=(eye.z-z)/dist;
    const {x:lx,y:ly,z:lz}=lamp || {x:0,y:1,z:0};
    const hx=ex+lx, hy=ey+ly, hz=ez+lz, h=Math.hypot(hx,hy,hz)||1;
    for (let n=0; n<base.length; n+=6) {
      const u=base[n], v=base[n+1], w=base[n+2];
      const nx=(lit[n]=u*i[0]+v*j[0]+w*k[0])/BALL.r;
      const ny=(lit[n+1]=u*i[1]+v*j[1]+w*k[1])/BALL.r;
      const nz=(lit[n+2]=u*i[2]+v*j[2]+w*k[2])/BALL.r;
      const diffuse=Math.max(0,nx*lx+ny*ly+nz*lz);
      const light=.69+.24*ny+.07*day+.47*diffuse;
      const rim=1-Math.abs(nx*ex+ny*ey+nz*ez);
      const gloss=.48*Math.max(0,(nx*hx+ny*hy+nz*hz)/h)**24+.12*rim**3;
      for (let channel=n+3;channel<n+6;channel++) lit[channel]=base[channel]*light+gloss;
    }
    return lit;
  };
}

// Trace the actual bank, including the change in slope across the stone.
const {edge,s,c,x,y,z} = SERVE;
const center = -.23, face = -.24;
const rim = (scale,offset,flat=false) => edge.map(([a,b,f]) => {
  const u=(a-x)*c-(b-y)*s, depth=(a-x)*s+(b-y)*c;
  return wallPoint(center+(u-center)*scale,flat ? offset : depth+offset,(f-z)*scale);
});
function band(quad,outer,inner,ink,texture) {
  outer.forEach((p,i) => {
    const j=(i+1)%outer.length, pts=[p,outer[j],inner[j],inner[i]];
    quad(...pts,ink,texture == null ? null : {texture,uv:pts.map(([,y,z])=>[y/1.7,z/1.7])});
  });
}

export function stoneSocket({quad}) {
  band(quad,edge,rim(.965,-.05),0x4a413e);
  band(quad,rim(.965,-.05),rim(.96,-.12),0x231934);
  band(quad,rim(.96,-.12),rim(.96,-.16),flame);
  band(quad,rim(.96,-.16),rim(.96,-1.3,true),[0x483d44,0x483d44,0x100e20,0x100e20]);
  band(quad,rim(.96,-1.3,true),rim(0,-1.3,true),0x100e20);
}

export function stoneCover(texture) {
  const lid = model(({quad}) => {
    band(quad,rim(.951,-.073),rim(.89,-.015),0x766960,texture);
    band(quad,rim(.89,-.015),rim(.56,face,true),[0x948b82,0x948b82,0xaaa08e,0xaaa08e],texture);
    band(quad,rim(.56,face,true),rim(0,face,true),0xaaa08e,texture);
    mark(quad,(h,v)=>wallPoint(center-v*.099+.013,face+.004,-h*.099),0x483634);
    mark(quad,(h,v)=>wallPoint(center-v*.091,face+.009,-h*.091),0xffad40);
  });
  const ends=edge.map(p=>p[2]), travel=Math.max(...ends)-Math.min(...ends)+.05;
  return (draw,panels) => {
    const open=panels?.serve || 0;
    if (open<1) {
      const recess=Math.min(1,open*4)*.98;
      draw(lid,-s*recess,-c*recess,Math.max(0,(open-.25)/.75)*travel);
    }
  };
}
