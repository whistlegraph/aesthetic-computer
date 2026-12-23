// The palm sign and the stonework around both sides of each window.
import { walkMouth } from './landing-art.mjs';
import { band, stoneMesh, stonePlane, stonePlug } from './stone-plug.mjs';
import { keyOf } from './texture-keys.mjs';
import { screen } from './project.mjs';
import { JUNGLE_STONE } from './jungle-door.mjs';
import { symbolSquares } from './symbols.mjs';
import { model } from './paint.mjs';
import { stoneSign } from './neon.mjs';

const plug = stonePlug(JUNGLE_STONE);
export const jungleSocket = plug.socket;
export function jungleStone(texture) {
  const plain = plug.plug(texture);
  const icon = (lit) => plug.plug(texture, ({ quad, mark }) => {
    symbolSquares('palm', 0x3fae4a, (x, y, ink) => {
      const s = 0.12, u = (x - 4) * s, v = (4 - y) * s, color = lit ? ink : 0x6c6c6c;
      quad(mark(u, v), mark(u + s, v), mark(u + s, v - s), mark(u, v - s), color);
    });
  });
  const idle = icon(false), ready = icon(true);
  stoneSign('jungle', plug.plane, [idle, ready], [ready], { pitch: 0.12 });
  return (draw, enabled, near, pressed) => (enabled ? plug.press(draw, near ? ready : idle, pressed ? 1 : 0) : draw(plain, 0, 0, 0));
}

// The outside follows every corner of the real flagstone. The inside
// rounds off in stages, with a pale mineral vein and a dark cut edge.
const mouths=new WeakMap();
export function windowMouth(w,back) {
  if (w.walk) return walkMouth(w,back);
  const key=back ? w.home : w.site;
  if (mouths.has(key)) return mouths.get(key);
  const plane=stonePlane(w.site);
  const point=back ? (u,v,d)=>[w.home.x-u,w.home.y+v,w.home.z+d] : plane.point;
  const size=w.id==='blackout' ? .55 : .68;
  const radius=back ? .73 : size;
  const loop=[];
  if (back) {
    for (let i=0;i<36;i++) loop.push(i*Math.PI/18);
  } else {
    const lip=plane.rim(.925,-.032).map(plane.local);
    for (let i=0;i<lip.length;i++) {
      const [x,y]=lip[i], [a,b]=lip[(i+1)%lip.length];
      for (let k=0;k<5;k++) {
        const u=x+(a-x)*k/5, v=y+(b-y)*k/5;
        loop.push(Math.atan2(v,u));
      }
    }
  }
  const ring=(r,d)=>loop.map(a=>point(r*Math.cos(a),r*Math.sin(a),d));
  const lip=back ? ring(radius+.2,-.04) : plane.rim(.926,-.032).flatMap((p,i,rim)=>{
    const q=rim[(i+1)%rim.length];
    return Array.from({length:5},(_,j)=>p.map((x,k)=>x+(q[k]-x)*j/5));
  });
  const paper=back && w.id==='drawing';
  const edge=back ? 0xffb23d : w.id==='blackout' ? 0xcd88ff : w.id==='drawing' ? 0xff90c4 :
    w.id==='jungle' ? 0x50ffbb : w.zombies ? 0x99ed66 : 0xff6a5f;
  const light=ring(radius+.081,.027), line=ring(radius+.054,.029);
  const backDepth=back ? .008 : -.136;
  const mouth=ring(radius,backDepth);
  const stone=stoneMesh(back ? null : keyOf('fn:flagstone:256'),({quad})=>{
    const outer=ring(radius+.115,back ? .045 : -.033);
    const bevel=ring(radius+.023,.012);
    band(quad,lip,outer,paper ? 0xfffaee : back ? 0x252e3a : 0x6e7779);
    band(quad,outer,light,i=>[0x484858,0x484858,0xabbab6,Math.sin(loop[i])>0 ? 0xe0e4ce : 0xbfc6bc]);
    band(quad,line,bevel,[0x253445,0x253445,0x131920,0x131920]);
    band(quad,bevel,mouth,i=>[i%3 ? 0x485161 : 0x515c6b,0x53596a,0x101219,0x131522]);
  });
  const seam=screen(model(({quad})=>band(quad,light,line,i=>i%9===0 ? 0xfff9d9 : edge)));
  const face=screen(model(({tri})=>{
    const c=point(0,0,backDepth);
    for (let i=0;i<mouth.length;i++) tri(c,mouth[i],mouth[(i+1)%mouth.length],0x102028);
  }));
  const frame={stone,seam,face,normal:plane.normal};
  mouths.set(key,frame);
  return frame;
}
