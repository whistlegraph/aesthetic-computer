import { model } from './paint.mjs';
import { SERVE, wallPoint } from './bowl-soccer.mjs';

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

const outline = SERVE.corners;
function band({quad}, inner, y, outer, top, ink, grout = false) {
  const at = ([x,z],scale,h) => wallPoint(x*scale,h,z*scale);
  outline.forEach((a,i) => {
    const j = (i+1)%outline.length, b = outline[j];
    quad(at(a,inner,y),grout ? SERVE.edge[i] : at(a,outer,top),
      grout ? SERVE.edge[j] : at(b,outer,top),at(b,inner,y),ink);
  });
}

export function soccerSockets(mesh) {
  band(mesh,0,-1.14,.94,-1.14,0x040b17);
  band(mesh,.94,-1.14,.94,-.38,[0x071226,0x24434d,0x24434d,0x071226]);
  band(mesh,.94,-.38,.94,-.32,0xffb734);
  band(mesh,.94,-.32,.94,.003,0x192b36);
  band(mesh,.94,.003,1,0,0x2b5558,true);
  band(mesh,.915,.004,.94,.003,0x6bffdc);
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
    band(mesh,0,-.036,.94,-.036,[0x40968b,0x195960,0x195960,0x40968b]);
    band(mesh,.825,-.031,.85,-.031,0x9effe2);
    const transform = draw => (...args) => {
      const ink = args.pop();
      // Center the badge between the longer upper point and the low bevel.
      draw(...args.map(([u,d,v])=>wallPoint(u-.23,d,v)),ink);
    };
    football({tri:transform(mesh.tri),quad:transform(mesh.quad)});
  });
  const travel = Math.max(...outline.map(p=>p[1]))-Math.min(...outline.map(p=>p[1]))+.05;
  return (draw, panels) => {
    const open = panels?.serve || 0;
    if (open < 1) {
      const recess = Math.min(1,open*4)*.55;
      draw(lid,-SERVE.s*recess,-SERVE.c*recess,open*travel);
    }
  };
}
