import { model } from './paint.mjs';
import { SERVE } from './bowl-soccer.mjs';

const sides = 40, turn = Math.PI * 2;
const point = (r, a, y) => [r*Math.sin(a), y, r*Math.cos(a)];
const dark = 0x10161f, white = 0xfff9e7;

function ring({quad}, r, y, outer, top, color) {
  for (let i = 0; i < sides; i++) {
    const a = i*turn/sides, b = (i+1)*turn/sides;
    quad(point(r,a,y), point(outer,a,top), point(outer,b,top), point(r,b,y),
      typeof color === 'function' ? color(i) : color);
  }
}

const outline = SERVE.corners.map(([x,z]) => [x-SERVE.x,z-SERVE.z]);
function band({quad}, inner, y, outer, top, ink, offset = false) {
  const at = ([x,z],s,h) => [x*s+(offset?SERVE.x:0),h,z*s+(offset?SERVE.z:0)];
  outline.forEach((a,i) => {
    const b = outline[(i+1)%outline.length];
    quad(at(a,inner,y),at(a,outer,top),at(b,outer,top),at(b,inner,y),ink);
  });
}

export function soccerSockets(mesh) {
  band(mesh,0,-1.14,1,-1.14,0x040b17,true);
  band(mesh,1,-1.14,1,-.38,[0x071226,0x24434d,0x24434d,0x071226],true);
  band(mesh,1,-.38,1,-.32,0xffb734,true);
  band(mesh,1,-.32,1,-.025,0x192b36,true);
  band(mesh,.94,.003,1,-.025,0x2b5558,true);
  band(mesh,.915,.004,.94,.003,0x6bffdc,true);
}

function football({tri, quad}) {
  const icon = {quad};
  ring(icon, 0,-.022, .65,-.022, white);
  ring(icon, .65,-.022, .71,-.022, dark);
  for (let i = 0; i < 5; i++) {
    const a = i*turn/5, next = a+turn/5;
    const at = (r, angle) => point(r, angle, -.016);
    tri([0,-.016,0], at(.26,a), at(.26,next), dark);
    quad(at(.19,a-.1), at(.45,a-.05), at(.45,a+.05), at(.19,a+.1), dark);
    const p = at(.41,a), left = at(.57,a-.35), right = at(.57,a+.35);
    const edge = at(.66,a);
    tri(p, left, edge, dark);
    tri(p, edge, right, dark);
    tri(left, at(.66,a-.26), edge, dark);
    tri(right, edge, at(.66,a+.26), dark);
  }
}

export function soccerCovers() {
  const lid = model(mesh => {
    band(mesh,0,-.036,1,-.036,[0x40968b,0x195960,0x195960,0x40968b]);
    band(mesh,.825,-.031,.85,-.031,0x9effe2);
    football(mesh);
  });
  const zs = outline.map(([,z]) => z);
  const travel = Math.max(...zs)-Math.min(...zs)+.05;
  return (draw, panels) => {
    const open = panels?.serve || 0;
    if (open < 1) draw(lid,SERVE.x,0,SERVE.z+open*travel);
  };
}
