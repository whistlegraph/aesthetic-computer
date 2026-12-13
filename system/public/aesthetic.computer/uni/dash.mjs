// The seat's console: a dark sill across the foot of the canopy with a screen
// under a hood in front of the pilot. The screen is the ship's own instrument:
// a scope that keeps the heading up, with Rax and the berth on it, beside the
// heading, the range to the berth, the speed and what the ship is doing.
// Drawn only from the seat, and only where the frame has room for it.
import { label } from "./atlas.mjs";
import { RAD, clamp, padPosition, rax, reading, speed } from "./flight.mjs";

const sill = [10,14,22], edge = [44,62,80], glass = [13,22,39], bezel = [28,44,59];
const mint = [166,214,198], dim = [148,170,187], peach = [255,191,153], paper = [236,242,238], grid = [43,61,78];
const TOP_SPEED = 11.2; // (flight.mjs tick: 4.2 at a push, 7 more on the boost)

// Where the console stands in a w by h frame, or null when the frame is too
// small to give the sky up to it. `top` is the sill's line, `screen` the glass.
export function dashLayout(w, h) {
  if (w < 260 || h < 150) return null;
  const rise = clamp(Math.round(h * .25), 50, 88), top = h - rise, hood = top - 8;
  const sw = clamp(Math.round(w * .36), 120, 196), x = Math.round((w - sw) / 2);
  return { top, rise, hood, screen: { x, y: hood + 4, w: sw, h: rise - 2 } };
}

// state: { inReach, entering } from the cockpit. Returns the layout it drew, or null.
export function drawDash(f, ship, w, h, state = {}) {
  const at = dashLayout(w, h);
  if (!at) return null;
  const { top, hood, screen: { x, y, w: sw, h: sh } } = at, right = x + sw;
  // The sill and the hood, each a convex piece, then the light along their tops.
  f.ink(...sill, 246);
  f.shape([0,top+10, x-14,top, right+14,top, w,top+10, w,h, 0,h]);
  f.shape([x-14,top, x-8,hood, right+8,hood, right+14,top]);
  f.ink(...edge);
  f.line(0,top+10,x-14,top); f.line(x-14,top,x-8,hood); f.line(x-8,hood,right+8,hood);
  f.line(right+8,hood,right+14,top); f.line(right+14,top,w,top+10);
  // The glass.
  f.ink(...glass, 250); f.box(x,y,sw,sh);
  f.ink(...bezel); f.box(x,y,sw,sh,0);

  // The scope: heading up, the ship in the middle, the far thing near the rim.
  const side = Math.max(24, Math.min(sh - 8, sw - 76)), sx = x + 4, sy = y + Math.round((sh - side) / 2);
  const cx = sx + side / 2, cy = sy + side / 2, rim = side / 2 - 3;
  const berth = padPosition(ship.pad), marks = [[rax.position, true], [berth, false]];
  const off = (p) => [p[0] - ship.position[0], p[2] - ship.position[2]];
  const reach = Math.max(4, ...marks.map(([p]) => Math.hypot(...off(p)) * 1.15));
  const yaw = ship.yaw * RAD, sin = Math.sin(yaw), cos = Math.cos(yaw);
  const spot = (p) => {
    const [dx, dz] = off(p), across = dx * cos - dz * sin, ahead = dx * sin + dz * cos;
    const k = rim / reach, far = Math.max(1, Math.hypot(across, ahead) * k / rim);
    return [Math.round(cx + across * k / far), Math.round(cy - ahead * k / far)];
  };
  f.ink(...grid); f.box(sx,sy,side,side,0);
  f.line(cx,sy+2,cx,sy+side-3); f.line(sx+2,cy,sx+side-3,cy);
  const [bx, by] = spot(berth), [rx, ry] = spot(rax.position);
  f.ink(...peach); if (!ship.docked) f.line(cx,cy,bx,by);
  f.ink(...mint); f.box(rx-2,ry-2,5,5,0);
  f.ink(...paper); f.box(bx-1,by-1,2,2);
  f.ink(...peach); f.tri(cx,cy-4,cx-3,cy+3,cx+3,cy+3);

  // The readings, a word and a number to a row.
  const nav = reading(ship), pace = speed(ship);
  const status = state.entering ? ["ENTERING", mint] : ship.docked ? ["MOORED", mint] : ship.course ? ["HOMING", peach]
    : state.inReach ? ["IN REACH", mint] : ["FLIGHT", paper];
  const rows = [
    ["HDG", ((Math.round(ship.yaw) % 360 + 360) % 360) + "°"],
    ["RNG", nav.range.toFixed(1) + "u"],
    ["SPD", pace.toFixed(1) + "u/s"],
  ];
  const tx = sx + side + 6, tw = right - 4 - tx, bar = sh - 8 >= 52;
  const step = Math.min(13, Math.floor((sh - 8 - (bar ? 6 : 0)) / 4));
  let ty = y + Math.round((sh - (step * 4 + (bar ? 6 : 0))) / 2);
  for (const [word, value] of rows) { label(f,word,tx,ty,dim); label(f,value,tx+24,ty,paper); ty += step; }
  label(f,status[0],tx,ty,status[1]); ty += step;
  // The speed again as a bar, full at the boost's top.
  if (bar) {
    f.ink(...grid); f.box(tx,ty+1,tw,3);
    f.ink(...(pace > 4.4 ? peach : mint)); f.box(tx,ty+1,Math.round(tw * clamp(pace / TOP_SPEED, 0, 1)),3);
  }
  return at;
}
