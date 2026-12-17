import { model, tint } from './paint.mjs';
import { FLOWER_BUTTON } from './bank-stone.mjs';
import { flowerRelief } from './flower-rig.mjs';
import { resetAt } from './freaky-flower.mjs';

export function band(quad, a, b, ink) {
  for (let i=0; i<a.length; i++) {
    const j = (i+1)%a.length;
    quad(a[i],a[j],b[j],b[i],typeof ink === 'function' ? ink(i) : ink);
  }
}

// The socket stays in the bank. The stone slides in along its normal.
// The outline follows the split grout of the actual flagstone cell.
export function stonePlug(button, trim = 0xeac392) {
  const c = Math.cos(.34), s = Math.sin(.34);
  const {x:bx, y:by, z:bz, edge, bearing} = button;
  const nx = Math.sin(bearing), nz = Math.cos(bearing);
  const face = (u,v,d) => [bx+nz*u+nx*(s*v-c*d), by+c*v+s*d, bz-nx*u+nz*(s*v-c*d)];
  const rim = (scale,d) => edge.map(([x,y,z]) => {
    const u = (x-bx)*nz-(z-bz)*nx;
    const v = (y-by)*c+((x-bx)*nx+(z-bz)*nz)*s;
    return face(u*scale,v*scale,d);
  });

  function socket({quad,tri}) {
    const lip = rim(.96,.18), back = rim(.91,-.61);
    band(quad,edge,lip,i=>tint(0x847268,.82+.16*Math.sin(i)));
    band(quad,lip,back,0x27202d);
    for (let i=0; i<back.length; i++) tri(face(0,0,-.61),back[i],back[(i+1)%back.length],0x191620);
  }

  function plug(texture, carve) {
    return model(({quad,tri}) => {
      const base = rim(.86,-.05), shoulder = rim(.88,.69), top = rim(.77,.8);
      band(quad,base,shoulder,i=>tint(0x776054,.85+.22*Math.cos(i*.9)));
      band(quad,shoulder,top,i=>tint(trim,.87+.17*Math.cos(i*.55+2)));
      for (let i=0; i<top.length; i++) {
        const pts = [face(0,0,.8),top[i],top[(i+1)%top.length]];
        tri(...pts,[0x74645d,0x594a46,0x66524a],{texture,uv:pts.map(([x,y])=>[x/1.7,y/1.7])});
      }
      carve({quad,tri,face});
    });
  }
  function press(draw,mesh,depth) {
    draw(mesh,nx*c*depth,-s*depth,nz*c*depth);
  }
  return {socket,plug,press};
}

const south = stonePlug(FLOWER_BUTTON,0xf79ac6);
export const flowerSocket = south.socket;

export function flowerStone(texture) {
  // Compress the same painted triangles into a shallow relief. Preserve
  // their front-to-back order, especially the eyes, teeth and motion marks.
  const relief = south.plug(texture, ({tri,face}) => {
    flowerRelief(mesh => {
      const point = i => face(.16*mesh[i]+.11,.16*mesh[i+1]-.64,.82+(8-mesh[i+2])*.013);
      for (let i=0;i<mesh.length;i+=18) {
        const rgb = k => Math.round(mesh[i+k]*255);
        tri(point(i),point(i+6),point(i+12),rgb(3)<<16 | rgb(4)<<8 | rgb(5));
      }
    });
  });
  return (draw,flower,time) => {
    const t = flower ? Math.max(0, Math.min(1,(time-flower.startedAt)*6,(resetAt(flower)-time)*4)) : 0;
    south.press(draw,relief,.53*t);
  };
}
