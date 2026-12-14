import { model } from './paint.mjs';
import { SERVE, GOAL } from './bowl-soccer.mjs';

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

function socket(mesh, {x, z, r}, accent) {
  const local = {quad: (a,b,c,d,color) => {
    for (const p of [a,b,c,d]) { p[0] += x; p[2] += z; }
    mesh.quad(a,b,c,d,color);
  }};
  // The moving cover passes through a slot just under the paving.
  ring(local, 0,-1.12, r,-1.12, 0x050710);
  ring(local, r,-1.12, r,-.32, [0x050710,0x293344,0x293344,0x050710]);
  ring(local, r,-.32, r,-.27, accent);
  ring(local, r,-.27, r,0, 0x293344);
  ring(local, r,0, r+.04,.014, 0x121720);
  ring(local, r+.04,.014, r+.13,.014, i => i%5 ? accent : dark);
  ring(local, r+.13,.014, r+.18,.004, 0x313943);
}

export function soccerSockets(mesh) {
  socket(mesh, SERVE, 0x44f3ce);
  socket(mesh, GOAL, 0xffb438);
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
  const lid = (r, ink, logo) => model(mesh => {
    ring(mesh, 0,-.036, r,-.036, ink);
    ring(mesh, r-.11,-.03, r-.08,-.03, dark);
    if (logo) football(mesh);
  });
  const serve = lid(SERVE.r, 0x279b91, true);
  const goal = lid(GOAL.r, 0xe89428, false);
  return (draw, panels) => {
    for (const [at, cover, open] of [[SERVE, serve, panels?.serve || 0], [GOAL, goal, panels?.goal || 0]])
      if (open < 1) draw(cover, at.x, 0, at.z + open * at.r * 2.02);
  };
}
