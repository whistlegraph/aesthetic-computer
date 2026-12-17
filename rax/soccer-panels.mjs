import { model } from './paint.mjs';
import { setSkin, skinOf, SKIN_FLOATS } from './skin.mjs';
import { BALL } from './ball.mjs';
import { SERVE, wallPoint } from './bowl-soccer.mjs';
import { engrave, L8LY } from './stone-glyphs.mjs';

const plum = 0x321452, citrus = 0xffed65, mint = 0x5affde, flame = 0xff5124;
const letter = ['#####.','##..##','##..##','#####.','####..','##.##.','##..##'];
function mark(quad, project, ink) {
  const at = (x,y) => {
    const v = letter.length/2-y;
    return project(x-letter[0].length/2+.15*v,v);
  };
  letter.forEach((row,y) => {
    for (let x=0; x<row.length; x++) if (row[x]!=='.')
      quad(at(x,y),at(x+1,y),at(x+1,y+1),at(x,y+1),ink);
  });
}

// 12x12 RGB332 swatches of the public works credited in ballGallery.
// Keep the chosen art on the shell while the full #painting loads or offline.
const swatches = {
  '283':'SWlpic6uaUVprPD01taysrLSsY1prPD0tZVxTnGVlZWVlLS01bWSTpK1tdXVtZFt+ta2jrLW+vr61o1p+vr21tbW1dXV9fTw9vb19fb20c3Nqa2s8vHRzY1piampqamFianNqYWlpampqaWlaYnNycGhpaWlpaWhzs3NycXBwaGhoaGhZWVlZWVlZWWlpYGB',
  'qpu':'bLHbsq5OLq6ptpIpUW26krJScq6StpZRlmmWtrKSkrK2traW16m2trKtrbK2tpHbsm22jY2ssI2Ntk2ysk62qIltcY2otm2prm2WqIlNUY2olonJrolyjY5ubY6tbqTO27K2to63tpK2tsnXlo22tq6tra62tsiWUYmyktKJiK6yssSNSaTJrrKNia6pyeDE',
  'nrh':'SUlISEhISSkpSUlJSUlISExMSS0pKUlJRUVIlLSUTTotKUlJRUVJtLi5UTsxKUlJRWWFrbB2VltNKUlJZaGhoal2VldNSUlJZaGhoYl2VlZNSUlJZaGhpY2RVlZNSUlJZaGhpY2RTU1JSUlJRYGBhY2NSUlJSUlJRUVFaY2NSUlJSUlJRUVFSWlJSUlJSUlJ',
  'bxb':'iYloaIiMjIhoaIiNbU1tjY2NjY2MbU2NUjJtjYxtbYyNbTJyLi5tbYiIjIhtbS5OSU1xcXFtbXFxcU1pLW1ycXJxbXJxUk1NLW1ycXJtbXFxUk1NSU1xcW1sbG1xcU1pLjJtbYiMjIhtbTJOUjJtjYxtbYyNbTJybU1tjYxtcYyMbU2NjYmIaIiMjGhoaIiN',
  '3sf':'SSlFSUlJKUhISUlJKSlFRUlJSUlISUlJSUlFRUlJKUlJSUlJSUlFSUVJSUlJSUlJSUlJSUVJSUlJRUlJSUlJSUlJSUlFRUlJSUlJSUlJSUlJRUlJSUlJSUlJSSkpSUlJSUlJSUlJSSkpKSlJSUlJSUlJSUkpKSlJSUlJSUlJSUlJSUlJSUlJSUlJSUlJSUlJ',
  'ugv':'t9vW1tvW29vb27fbt9bb29bb29vb29u3t9a3t7fb29vb29u317e3s9ay29vb29u327eyt9bW0tbb29u329ey1tbS1tvb27fb27e3sre329vb27fb29u3t7e3t7e3t9vb29vb29vb29vb29vb29vb29vb29vb29vb29vb29vb29vb29vb29vb29vb29vb29vb',
};
export function ballSwatch(code) {
  if (!Object.hasOwn(swatches,code)) return null;
  const cells = atob(swatches[code]);
  const paint = (pixels,w,h) => {
    for (let y=0;y<h;y++) for (let x=0;x<w;x++) {
      const color=cells.charCodeAt(Math.floor(y*12/h)*12+Math.floor(x*12/w));
      const n=(y*w+x)*4;
      pixels[n]=(color>>5)*255/7;
      pixels[n+1]=((color>>2)&7)*255/7;
      pixels[n+2]=(color&3)*85;
      pixels[n+3]=255;
    }
  };
  paint.still = true;
  return paint;
}

// Four swept ribbons join the two end caps. Keep their boundaries on the
// sphere so a change of ink never changes the surface normal.
export function raxBall(shellKey,paintingKey) {
  const r = BALL.r, half = Math.PI/2;
  const cuts = [0,.07,.18,.22,.39,.56,.73,.9,1];
  const inks = [plum,mint,plum,flame,flame,flame,flame,citrus];
  const rings = [0,.14,.28,.42,.56,.6,.65,.7,.84,.98,1.12,1.27,1.42,half];
  const cap = [plum,plum,plum,plum,citrus,flame,plum];
  const mesh = model(({quad,tri}) => {
    for (const side of [-1,1]) {
      const at = (a,b) => {
        const t = b*half + .83*Math.cos(a)*side;
        return [side*r*Math.cos(a),r*Math.sin(a)*Math.cos(t),r*Math.sin(a)*Math.sin(t)];
      };
      for (let q=0; q<4; q++) for (let j=0; j<inks.length; j++) {
        const u=q+cuts[j], v=q+cuts[j+1];
        const print = paintingKey!=null;
        tri(at(0,u),at(rings[1],u),at(rings[1],v),print ? 0xffffff : plum);
        for (let k=1; k<rings.length-1; k++) {
          const a=rings[k], b=rings[k+1];
          quad(at(a,u),at(b,u),at(b,v),at(a,v),print ? 0xffffff : cap[k] ?? inks[j]);
        }
      }
      // The hatch's Whistlegraph faces into the bowl as the ball leaves.
      if (side<0 && paintingKey!=null) continue;
      const pixel = side>0 ? .083 : .098;
      const project = lift => (h,v) => {
        const y=v*pixel, z=-side*h*pixel;
        return [side*r*Math.sqrt(lift-y*y-z*z),r*y,r*z];
      };
      if (side>0) engrave(quad,(u,v,h)=>project(1.009+.011*h)(u*11.7,v*11.7),L8LY,citrus,plum,true);
      else mark(quad,project(1.015),citrus);
    }
  });
  if (shellKey!=null) {
    const skin = new Float32Array(mesh.length/18*SKIN_FLOATS);
    for (let n=0,o=0;n<mesh.length;n+=18,o+=SKIN_FLOATS) {
      const print = paintingKey!=null && mesh[n+3]===1 && mesh[n+4]===1 && mesh[n+5]===1;
      skin[o] = print ? paintingKey : shellKey;
      // -64 identifies rubber in both lenses. The integer offset drops
      // out of the repeating texture lookup and its screen derivatives.
      for (let j=0;j<3;j++) {
        const i=n+6*j, y=mesh[i+1]/r, z=mesh[i+2]/r;
        const angle=Math.acos(Math.min(1,Math.abs(mesh[i])/r));
        // Mirror the painting at the equator so every shared edge samples
        // the same pixels, including where the two hemispheres meet.
        const scale=print ? .498*angle/(half*Math.max(.00001,Math.hypot(y,z))) : Math.max(.91,angle/(Math.max(.00001,Math.hypot(y,z))*1.1));
        skin[o+1+2*j] = -64+.5+z*scale;
        skin[o+2+2*j] = -64+.5-y*scale;
      }
    }
    setSkin(mesh,skin);
  }
  return mesh;
}

// Carry the three local axes through turns and stops. Lighting stays in world space.
export function rollingBall(base) {
  const axes = [[1,0,0],[0,1,0],[0,0,1]], original = base.slice();
  let printed;
  return ({x,y,z,vx=0,vz=0}, dt, eye, lamp, day, surface=base) => {
    const lit = surface===base ? original : (printed ??= surface.slice());
    if (skinOf(surface)) setSkin(lit,skinOf(surface));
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
    // The lens reserves RGB values above 1.5 for alpha and other flags.
    for (let n=0; n<surface.length; n+=6) {
      const u=surface[n], v=surface[n+1], w=surface[n+2];
      const nx=(lit[n]=u*i[0]+v*j[0]+w*k[0])/BALL.r;
      const ny=(lit[n+1]=u*i[1]+v*j[1]+w*k[1])/BALL.r;
      const nz=(lit[n+2]=u*i[2]+v*j[2]+w*k[2])/BALL.r;
      const diffuse=Math.max(0,nx*lx+ny*ly+nz*lz);
      const light=.69+.24*ny+.07*day+.47*diffuse;
      const rim=1-Math.abs(nx*ex+ny*ey+nz*ez);
      const gloss=.48*Math.max(0,(nx*hx+ny*hy+nz*hz)/h)**24+.12*rim**3;
      for (let channel=n+3;channel<n+6;channel++) lit[channel]=Math.min(1.4,surface[channel]*light+gloss);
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
    // Cut a V around the cap, enclosing the same sign as the ball.
    const outer = rim(.56,face,true);
    const rays = [];
    outer.forEach((p,i)=>{
      const next = outer[(i+1)%outer.length];
      const steps = Math.ceil(Math.hypot(...p.map((v,j)=>v-next[j]))/.045);
      for (let k=0;k<steps;k++) {
        const pt = p.map((v,j)=>v+(next[j]-v)*k/steps);
        const u = (pt[0]-x)*c-(pt[1]-y)*s-center;
        rays.push({pt,a:Math.atan2(pt[2]-z,u)});
      }
    });
    const ring = (r,cut=()=>0)=>rays.map(({a})=>
      wallPoint(center+r*Math.cos(a),face-cut(a),r*Math.sin(a)));
    const stone=0xaaa08e, dark=0x40342d;
    const bevel = (a,b,base) => {
      for (let i=0;i<a.length;i++) {
        const j=(i+1)%a.length;
        const depth=p=>face-((p[0]-x)*s+(p[1]-y)*c);
        const shade=p=>depth(p)>.005 ? dark : base;
        const pts=[a[i],a[j],b[j],b[i]];
        quad(...pts,pts.map(shade),texture==null ? null : {texture,uv:pts.map(([,y,z])=>[y/1.7,z/1.7])});
      }
    };
    const seams = shift=>a=>Math.abs(Math.cos(2*a+shift))<.16 ? .028 : 0;
    let prev = rays.map(r=>r.pt);
    for (const [r,cut,ink=stone] of [[.414],[.385,()=>.043,0xd5c4a3],[.364,()=>.043],[.34,seams(0),0x827365],[.311,seams(.14)],[.29,seams(.31)],
      [.265],[0]]) {
      const next = ring(r,cut);
      bevel(prev,next,ink);
      prev=next;
    }
    engrave(quad,(u,v,h)=>wallPoint(center-.51*v,face+.005+.007*h,-.51*u),L8LY,0xfff1be,dark);
  });
  const ends=edge.map(p=>p[2]), travel=Math.max(...ends)-Math.min(...ends)+.05;
  // The winning stone keeps its own irregular outline. The warm inner
  // edge stays visible as the lid slides back and when the pool fills.
  const trim = model(({quad}) => {
    band(quad,rim(1.09,.035),rim(1.04,.04),[0xc4470a,0xc4470a,0xff9d26,0xff9d26]);
    band(quad,rim(1.04,.04),rim(.956,.04),[0xffb319,0xffb319,0xfffaca,0xfffaca]);
    band(quad,rim(.956,.04),rim(.95,-.19),[0xffef80,0xffef80,flame,flame]);
  });
  return (draw,panels,game) => {
    if (game) draw(trim,0,0,0,0,0,1,0,false);
    const t = game?.pop;
    if (game?.play && !game.still && t>=0 && t<.76) {
      const scraps = model(({quad})=>{
        for (let i=0;i<36;i++) {
          const a=i*2.39996, reach=.32+(1+i%5*.59)*t;
          const d=t*(3+i%7*.75), u=center+reach*Math.cos(a)-t*2+4.9*t*t, v=reach*Math.sin(a);
          const width=.044*(1-t/.76), spin=a+t*(10+i%9);
          const point=(h,k)=>wallPoint(u+h*width*Math.cos(spin),d+h*width*Math.sin(spin),v+k*width*.59);
          quad(point(-1,-1),point(1,-1),point(1,1),point(-1,1),[mint,citrus,flame,0xff7dbf,0xffffff][i%5]);
        }
      });
      draw(scraps,0,0,0);
    }
    const open=panels?.serve || 0;
    if (open<1) {
      const recess=Math.min(1,open*4)*.98;
      draw(lid,-s*recess,-c*recess,Math.max(0,(open-.25)/.75)*travel);
    }
  };
}
