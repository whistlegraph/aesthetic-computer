// 🛹 The skateboard as drawn (2026-12-05, @jeffrey: "can the board have better
// modeling and wheels with actual sounds per wheel"): a concave deck with its
// nose and tail kicked up, grip on top and a painted underside (seen in a
// kickflip), two trucks that steer as it carves, and four wheels that spin.
// Built once; posed every frame with no allocation (`poseSkateboard`).
import { model } from './paint.mjs';
import { SKATE, TRICKS } from './skateboard.mjs';

export const DECK_UP = .175; // the deck's middle above the ground: what it turns over about
export const TRUCKS = [-.27, .27]; // tail, nose (along the board)
const TRACK = .125, AXLE = SKATE.wheel - DECK_UP, R = SKATE.wheel;
const GRIP = 0x2b2c33, RAIL_GRIP = 0x363741, PLY = 0xe2c48e;
const BELLY = [0x3fd0e0, 0xf05aa0, 0x9a6cf0, 0xf0c040]; // the QR card's four sides (rax-mark)

const ROWS = [-.47, -.445, -.41, -.36, -.3, -.15, 0, .15, .3, .36, .41, .445, .47];
const COLS = [-1, -.7, 0, .7, 1];
const kick = z => { const a = Math.abs(z); return a <= .3 ? 0 : ((a - .3) / .17) ** 1.4 * .075; };
const halfWidth = z => { const a = Math.abs(z); return a <= .36 ? .15 : .07 + .08 * Math.sqrt(Math.max(0, 1 - ((a - .36) / .11) ** 2)); };
const dish = u => .016 * u * u - .004; // the concave: rails up, middle down

let parts = null;
export function skateParts() {
  if (parts) return parts;
  const deck = model(({ quad }) => {
    const at = (i, j, side) => {
      const z = ROWS[i], x = COLS[j] * halfWidth(z), y = kick(z) + dish(COLS[j]) + side * .011;
      return [x, y, z];
    };
    for (let i = 0; i + 1 < ROWS.length; i++) {
      const belly = BELLY[Math.min(3, Math.floor(i / 3))];
      for (let j = 0; j + 1 < COLS.length; j++) {
        quad(at(i, j, 1), at(i, j + 1, 1), at(i + 1, j + 1, 1), at(i + 1, j, 1), j === 0 || j === 3 ? RAIL_GRIP : GRIP);
        quad(at(i + 1, j, -1), at(i + 1, j + 1, -1), at(i, j + 1, -1), at(i, j, -1), belly);
      }
      const last = COLS.length - 1;
      quad(at(i, last, -1), at(i + 1, last, -1), at(i + 1, last, 1), at(i, last, 1), PLY);
      quad(at(i + 1, 0, -1), at(i, 0, -1), at(i, 0, 1), at(i + 1, 0, 1), PLY);
    }
    const end = ROWS.length - 1;
    for (let j = 0; j + 1 < COLS.length; j++) {
      quad(at(end, j + 1, -1), at(end, j, -1), at(end, j, 1), at(end, j + 1, 1), PLY);
      quad(at(0, j, -1), at(0, j + 1, -1), at(0, j + 1, 1), at(0, j, 1), PLY);
    }
  });
  // A truck about its axle: baseplate up under the deck, gold bushings, the hanger and the axle through.
  const truck = model(({ box }) => {
    const plate = -.011 - AXLE;
    box(0, plate - .006, 0, .07, .012, .1, 0x9aa0aa);
    box(0, plate - .027, 0, .035, .03, .035, 0xf0c040);
    box(0, .03, 0, .19, .035, .042, 0xc4c9d2);
    box(0, .008, 0, .25, .02, .024, 0xb3b8c1);
    box(0, 0, 0, .3, .012, .012, 0x7d828c);
  });
  // A wheel about its axle (x): ten flats of urethane, one pink so its turning shows, and the bearing in each face.
  const wheel = model(({ tri, quad }) => {
    const n = 10, w = .026, ring = (r, k) => [Math.cos(k / n * 2 * Math.PI) * r, Math.sin(k / n * 2 * Math.PI) * r];
    for (let k = 0; k < n; k++) {
      const [ya, za] = ring(R, k), [yb, zb] = ring(R, k + 1);
      quad([-w, ya, za], [-w, yb, zb], [w, yb, zb], [w, ya, za], k === 0 ? 0xd36a8a : k % 2 ? 0xeee0bc : 0xe4d4ac);
      for (const s of [1, -1]) {
        const [yc, zc] = ring(.024, k), [yd, zd] = ring(.024, k + 1);
        const out = (a, b, c, d) => s > 0 ? quad(a, b, c, d, 0xd8c79c) : quad(d, c, b, a, 0xd8c79c);
        out([s * w, ya, za], [s * w, yc, zc], [s * w, yd, zd], [s * w, yb, zb]);
        s > 0 ? tri([s * w, 0, 0], [s * w, yd, zd], [s * w, yc, zc], 0x3a3a40) : tri([s * w, 0, 0], [s * w, yc, zc], [s * w, yd, zd], 0x3a3a40);
      }
    }
  });
  return (parts = { deck, truck, wheel });
}

// Where a point of the deck's frame is, with the deck at (x, y, z) turned by
// yaw, pitch and roll as the projector turns a model (roll, then pitch, then yaw).
const spot = [0, 0, 0];
function place(x, y, z, cy, sy, cp, sp, cr, sr, lx, ly, lz) {
  const rx = lx * cr - ly * sr, ry = lx * sr + ly * cr;
  const py = ry * cp - lz * sp, pz = ry * sp + lz * cp;
  spot[0] = x + rx * cy + pz * sy; spot[1] = y + py; spot[2] = z - rx * sy + pz * cy;
  return spot;
}

// `ride`: the rider's monowheel state (a parked board has only its type).
export function poseSkateboard(draw, x, ground, z, heading, slope, ride) {
  const p = skateParts();
  const lean = ride.lean || 0, turn = (ride.flip || 0) * 2 * Math.PI, kind = TRICKS[ride.trick || 'left'];
  const flip = turn * kind.roll, pitch = -slope, roll = lean * .23 + flip, y = ground + DECK_UP;
  heading += turn * kind.spin; // (a shove-it turns the deck round under the feet)
  draw(p.deck, x, y, z, heading, pitch, 1, roll);
  const cy = Math.cos(heading), sy = Math.sin(heading), cp = Math.cos(pitch), sp = Math.sin(pitch), cr = Math.cos(roll), sr = Math.sin(roll);
  const spin = (ride.roll || 0) - slope;
  for (const along of TRUCKS) {
    // The trucks turn against each other as the deck leans: the nose one into the carve.
    const steer = heading - Math.sign(along) * lean * .2;
    const [tx, ty, tz] = place(x, y, z, cy, sy, cp, sp, cr, sr, 0, AXLE, along);
    draw(p.truck, tx, ty, tz, steer, pitch, 1, roll);
    for (const side of [-1, 1]) {
      const [wx, wy, wz] = place(x, y, z, cy, sy, cp, sp, cr, sr, side * TRACK, AXLE, along);
      draw(p.wheel, wx, wy, wz, steer, spin, 1, roll);
    }
  }
}

// The four wheels' places for their sounds, written into `out` (tail left, tail right, nose left, nose right).
export function skateWheelSpots(out, x, ground, z, heading, slope, ride) {
  const lean = ride.lean || 0, turn = (ride.flip || 0) * 2 * Math.PI, kind = TRICKS[ride.trick || 'left'];
  const flip = turn * kind.roll, pitch = -slope, roll = lean * .23 + flip, y = ground + DECK_UP;
  heading += turn * kind.spin; // (a shove-it turns the deck round under the feet)
  const cy = Math.cos(heading), sy = Math.sin(heading), cp = Math.cos(pitch), sp = Math.sin(pitch), cr = Math.cos(roll), sr = Math.sin(roll);
  let k = 0;
  for (const along of TRUCKS) for (const side of [-1, 1]) {
    const s = place(x, y, z, cy, sy, cp, sp, cr, sr, side * TRACK, AXLE, along);
    out[k].x = s[0]; out[k].y = s[1]; out[k].z = s[2]; k++;
  }
  return out;
}
