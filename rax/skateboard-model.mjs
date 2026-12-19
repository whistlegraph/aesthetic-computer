// 🛹 The skateboard as drawn (2026-12-05, @jeffrey: "can the board have better
// modeling and wheels with actual sounds per wheel"): a concave deck with its
// nose and tail kicked up, grip on top and a painted underside (seen in a
// kickflip), two trucks that steer as it carves, and four wheels that spin.
// Built once; posed every frame with no allocation (`poseSkateboard`).
import { model } from './paint.mjs';
import { SKATE, TRICKS } from './skateboard.mjs';
import { SKATE_AXLES, SKATE_PAINTING, skateboardTruck } from './board-models.mjs';
import { keyOf } from './texture-keys.mjs';
import { setSkin, skinOf } from './skin.mjs';

export const DECK_UP = .175; // the deck's middle above the ground: what it turns over about
export const TRUCKS = SKATE_AXLES; // tail, nose (along the board)
const TRACK = .125, AXLE = SKATE.wheel - DECK_UP, R = SKATE.wheel;
const GRIP = 0x2b2c33, RAIL_GRIP = 0x363741, PLY = 0xe2c48e;
const BELLY = 0x64281e;

const ROWS = [-.47, -.445, -.41, -.36, -.3, -.12, 0, .12, .3, .36, .41, .445, .47];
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
    const painting = keyOf(SKATE_PAINTING);
    const uv = (i, j) => [(1 - COLS[j]) / 2, (ROWS[i] + .12) / .24];
    for (let i = 0; i + 1 < ROWS.length; i++) {
      const graphic = ROWS[i] >= -.12 && ROWS[i + 1] <= .12;
      for (let j = 0; j + 1 < COLS.length; j++) {
        quad(at(i, j, 1), at(i, j + 1, 1), at(i + 1, j + 1, 1), at(i + 1, j, 1), j === 0 || j === 3 ? RAIL_GRIP : GRIP);
        quad(at(i + 1, j, -1), at(i + 1, j + 1, -1), at(i, j + 1, -1), at(i, j, -1), graphic ? 0xffffff : BELLY,
          graphic ? { texture: painting, uv: [uv(i + 1,j), uv(i + 1,j + 1), uv(i,j + 1), uv(i,j)] } : null);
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
  const truck = skateboardTruck();
  const wheel = model(({ quad, tri }) => {
    const sides = 14, steel = keyOf('fn:metal:64');
    const ring = (x, r, i) => [x, r * Math.cos(i * 2 * Math.PI / sides), r * Math.sin(i * 2 * Math.PI / sides)];
    // Tread, rounded shoulders, recessed bearing shield and hex axle nut.
    for (let i = 0; i < sides; i++) {
      const j = i + 1;
      quad(ring(-.018,R,i), ring(-.018,R,j), ring(.018,R,j), ring(.018,R,i), 0xe9dfc2);
      for (const face of [-1, 1]) {
        const a = face > 0 ? i : j, b = face > 0 ? j : i;
        const band = (x, radius, nx, nr, ink, wear = null) =>
          quad(ring(face*x,radius,b), ring(face*x,radius,a), ring(face*nx,nr,a), ring(face*nx,nr,b), ink, wear);
        band(.018,R,.028,.058,0xe5d6b4);
        band(.028,.058,.028,.033,i < 2 ? 0xa94c42 : 0xd0c09e);
        band(.028,.033,.022,.027,0x514b43);
        band(.022,.027,.023,.013,0xa7aeb3,{texture:steel});
      }
    }
    for (const face of [-1, 1]) for (let i = 0; i < 6; i++) {
      const at = (x,k) => [face*x,.014*Math.cos(k*Math.PI/3),.014*Math.sin(k*Math.PI/3)];
      const a = face > 0 ? i : i+1, b = face > 0 ? i+1 : i;
      quad(at(.022,a),at(.022,b),at(.031,b),at(.031,a),0x848d96,{texture:steel});
      tri([face*.031,0,0],at(.031,a),at(.031,b),0xb7bfc5,{texture:steel});
    }
  });
  const frontTruck = truck.slice();
  for (let i = 0; i < frontTruck.length; i += 6) { frontTruck[i] *= -1; frontTruck[i + 2] *= -1; }
  setSkin(frontTruck, skinOf(truck));
  return (parts = { deck, truck, frontTruck, wheel });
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

// 🏔️ The board lies on what it rolls over (2026-12-13, @jeffrey: "when i skate up the bowl the board dosnt lean on the terrain / topology or follwo the topilgy of the bowl / and my legs donw react"). It pitched by the slope along its heading and was level across, so on a line across the bank it stood out of the wall on one side and in it on the other, and its middle was held straight up from the ground, not out along the wall.
// `surfaceBank`: how far the board is turned over about its length for the ground's grade along it and across it (to the +x of its own frame, the heading turned 90°).
export const surfaceBank = (along, across) => Math.asin(across / Math.hypot(1, along, across));
// (`tip`: the leading end lifted, radians, with the other truck kept on the ground: the weight back on the tail.)
export const skateTip = ride => ride.skates ? 0 : ride.braking
  ? Math.sign(ride.speed) * .2 * (1 - Math.abs(ride.slide || 0))
  : .24 * (ride.tailLoad || 0);
const tipLift = (tip) => Math.abs(TRUCKS[0] * Math.sin(tip));
// A point of the board's own frame on the ground, (lx, ly, lz) from where it touches: for the feet that stand on it.
export function deckSpot(x, ground, z, heading, slope, bank, tip, lx, ly, lz) {
  const pitch = -(slope + tip);
  return [...place(x, ground, z, Math.cos(heading), Math.sin(heading), Math.cos(pitch), Math.sin(pitch), Math.cos(bank), Math.sin(bank), lx, ly + tipLift(tip), lz)];
}

// The ankle stands above the grip along its normal. Express that same normal
// in the shoe's sideways stance so the sole lies flush on a tilted deck.
export function skateFoot(x, ground, z, heading, slope, bank, tip, ride, side, shoeYaw) {
  const pitch = -(slope + tip), roll = bank + (ride.lean || 0) * .23;
  const cy = Math.cos(heading), sy = Math.sin(heading), cp = Math.cos(pitch), sp = Math.sin(pitch);
  const cr = Math.cos(roll), sr = Math.sin(roll);
  const [mx, my, mz] = deckSpot(x, ground, z, heading, slope, bank, tip, 0, DECK_UP, 0);
  const along = .19 * side - (side < 0 ? .15 : .045) * (ride.tailLoad || 0);
  const ankle = [...place(mx, my, mz, cy, sy, cp, sp, cr, sr, 0, .014 + .075, along)];
  const normal = [-sr * cy + cr * sp * sy, cr * cp, sr * sy + cr * sp * cy];
  const cs = Math.cos(shoeYaw), sn = Math.sin(shoeYaw);
  return { ankle, normal, pitch: Math.atan2(sn*normal[0] + cs*normal[2], normal[1]),
    roll: -Math.asin(Math.max(-1, Math.min(1, cs*normal[0] - sn*normal[2]))) };
}

// The same ankle target drives the leg and its boot, including on a bank.
const ANKLE = DECK_UP + .014 + .075;
export function rollerFoot(x, ground, z, heading, slope, bank, ride, side) {
  const stride = Math.sin((ride.stroke || 0) * Math.PI * 2);
  return deckSpot(x, ground, z, heading, slope, bank, 0, -side*(.15+.035*Math.abs(stride)), ANKLE, side*.14*stride);
}

let boot;
function poseRollers(draw, x, ground, z, heading, slope, ride, bank) {
  boot ??= model(({box}) => {
    const mint = 0x40efbe, berry = 0xff4787, milk = 0xfff4dc;
    box(0, .158, 0, .19, .038, .37, 0x24203b);
    box(0, .22, .008, .18, .094, .35, milk, 0xfad4be);
    box(0, .30, -.06, .18, .14, .2, mint, 0x21b79e);
    box(0, .38, -.06, .20, .048, .22, berry);
    for (let i=0; i<3; i++) box(0, .275+i*.03, .105-i*.03, .145, .021, .055, berry);
    box(0, .10, .178, .085, .08, .06, 0xffba29);
  });
  const {wheel} = skateParts();
  const cy = Math.cos(heading), sy = Math.sin(heading), cp = Math.cos(-slope), sp = Math.sin(-slope);
  const cr = Math.cos(bank), sr = Math.sin(bank);
  for (const side of [-1, 1]) {
    const [ax, ay, az] = rollerFoot(x, ground, z, heading, slope, bank, ride, side);
    const [bx, by, bz] = place(ax, ay, az, cy, sy, cp, sp, cr, sr, 0, -ANKLE, 0);
    draw(boot, bx, by, bz, heading, -slope, 1, bank);
    for (const dz of [-.105,.105]) for (const dx of [-.08,.08]) {
      const [wx, wy, wz] = place(bx, by, bz, cy, sy, cp, sp, cr, sr, dx, R, dz);
      draw(wheel, wx, wy, wz, heading, (ride.roll || 0)-slope, 1, bank);
    }
  }
}

// `ride`: the rider's monowheel state (a parked board has only its type). `bank`, `tip`: as above.
export function poseSkateboard(draw, x, ground, z, heading, slope, ride, bank = 0, tip = 0) {
  if (ride.skates) return poseRollers(draw, x, ground, z, heading, slope, ride, bank);
  const p = skateParts();
  const lean = ride.lean || 0, turn = (ride.flip || 0) * 2 * Math.PI, kind = TRICKS[ride.trick || 'left'];
  const flip = turn * kind.roll, pitch = -(slope + tip), roll = bank + lean * .23 + flip;
  // (Its middle is out along the ground's own normal, so the wheels are on a wall as they are on the flat. A flip turns it over about that middle.)
  const [mx, y, mz] = place(x, ground, z, Math.cos(heading), Math.sin(heading), Math.cos(pitch), Math.sin(pitch), Math.cos(bank), Math.sin(bank), 0, DECK_UP + tipLift(tip), 0);
  x = mx; z = mz;
  heading += turn * kind.spin; // (a shove-it turns the deck round under the feet)
  draw(p.deck, x, y, z, heading, pitch, 1, roll);
  const cy = Math.cos(heading), sy = Math.sin(heading), cp = Math.cos(pitch), sp = Math.sin(pitch), cr = Math.cos(roll), sr = Math.sin(roll);
  const spin = (ride.roll || 0) - slope;
  for (const along of TRUCKS) {
    // The trucks turn against each other as the deck leans: the nose one into the carve.
    const steer = heading - Math.sign(along) * lean * .2;
    const [tx, ty, tz] = place(x, y, z, cy, sy, cp, sp, cr, sr, 0, AXLE, along);
    draw(along > 0 ? p.frontTruck : p.truck, tx, ty, tz, steer, pitch, 1, roll);
    for (const side of [-1, 1]) {
      const [wx, wy, wz] = place(x, y, z, cy, sy, cp, sp, cr, sr, side * TRACK, AXLE, along);
      draw(p.wheel, wx, wy, wz, steer, spin, 1, roll);
    }
  }
}

// The four wheel hubs for sound and ground contact, written into `out` (tail left, tail right, nose left, nose right).
export function skateWheelSpots(out, x, ground, z, heading, slope, ride, bank = 0, tip = 0) {
  const lean = ride.lean || 0, turn = (ride.flip || 0) * 2 * Math.PI, kind = TRICKS[ride.trick || 'left'];
  const flip = turn * kind.roll, pitch = -(slope + tip), roll = bank + lean * .23 + flip;
  const [mx, y, mz] = place(x, ground, z, Math.cos(heading), Math.sin(heading), Math.cos(pitch), Math.sin(pitch), Math.cos(bank), Math.sin(bank), 0, DECK_UP + tipLift(tip), 0);
  heading += turn * kind.spin; // (a shove-it turns the deck round under the feet)
  const cy = Math.cos(heading), sy = Math.sin(heading), cp = Math.cos(pitch), sp = Math.sin(pitch), cr = Math.cos(roll), sr = Math.sin(roll);
  let k = 0;
  for (const along of TRUCKS) for (const side of [-1, 1]) {
    const s = place(mx, y, mz, cy, sy, cp, sp, cr, sr, side * TRACK, AXLE, along);
    out[k].x = s[0]; out[k].y = s[1]; out[k].z = s[2]; k++;
  }
  return out;
}

// 🛹 The body's own part of getting on a board and off it (view.mjs): for
// `seconds` the arms are out by `out` and up by `up` and come back; each
// foot is lifted on to the deck in its turn, the front one (side 1) first.
export const BOARD_STEP = { seconds: .5, out: .2, up: .17, high: .15, each: .24, gap: .13 };
export function footLift(age, side) {
  const u = (age - (side === 1 ? 0 : BOARD_STEP.gap)) / BOARD_STEP.each;
  return u > 0 && u < 1 ? Math.sin(Math.PI * u) * BOARD_STEP.high : 0;
}
