import { spring2 } from './spine.mjs';
import { limbRows } from './screen-lod.mjs';
import { SKIN_FLOATS, SMOOTH_SURFACE, skinOf } from './skin.mjs';
import { SHIRT } from './textures.mjs';

const ARM_BEND = [.06, .07], LEG_BEND = [.06, .08];

// The surface follows the rig from the seat of the shorts to the neck.
// Turn the fabric back inside each opening before it meets the next material.
// This keeps even a sharply bent elbow or a raised knee inside its own cuff.
const shade = (ink, gain) => [16,8,0].reduce((c,k) => c | Math.min(255, Math.round((ink>>k & 255)*gain)) << k, 0);
// `dye` is the colour of a tee from the Gib Shop. When it is `printed` the
// texture carries that colour over the whole shirt, so the cloth is white. Without `bottoms` the wearer
// keeps their own legs.
function looseTeeAndShorts({ key = 'factory', dye, printed, bottoms = true } = {}) {
  const cloth = (ink, gain) => dye == null ? { ink } : { surface: SMOOTH_SURFACE, plain: shade(dye,gain),
    ink: shade(printed ? 0xffffff : dye,gain), dyed: printed };
  const tee = cloth(0xfff4df,1), chest = { ...tee, print: true };
  const seam = cloth(0xe6d9c5,.86), lining = cloth(0x998c89,.5);
  const shorts = bottoms ? { ink: 0x424775, surface: SMOOTH_SURFACE } : undefined;
  const binding = bottoms ? { ...shorts, ink: 0x242441 } : undefined, stitch = { ...shorts, ink: 0x777ca5 };
  const collar = dye == null ? binding : lining, neckband = dye == null ? shorts : seam;
  // The rigid avatar painter receives the position alone.
  const dyes = new WeakMap();
  function point(p, n, fabric, folds = 0) {
    if (fabric) dyes.set(p, fabric);
    return { p, n, fabric, folds };
  }
  const pole = (y, up, fabric) => [point([0,y,0], [0,up,0], fabric)];
  // A flatter front and back keep both prints square. Small folds deepen as
  // the fabric falls away from the rib cage. The collar dips at the front.
  function row(y, width, depth, fabric, rise = 0, folds = 0, scoop = 0) {
    return Array.from({length:20}, (_, i) => {
      const a = i * Math.PI / 10, x = -Math.cos(a), z = Math.sin(a);
      const pleat = folds * (.009*Math.sin(6*a+.5) + .006*Math.sin(9*a));
      const h = y + folds*(.008*Math.cos(3*a) - .006*Math.sin(5*a)) - scoop*Math.max(0,z);
      const p = [x*(width+pleat), h, z*(depth+pleat)*(1+.44*x*x)];
      const nx = x*(.12+1.32*x*x)*depth/width, nz = z + 4*pleat;
      const length = Math.hypot(nx, rise, nz);
      return point(p, [nx/length, rise/length, nz/length], fabric, folds);
    });
  }
  const torso = [
    pole(.57,-1,binding),
    row(.594,.152,.096,shorts,-.7),
    row(.678,.215,.136,shorts,-.2),
    row(.79,.223,.14,binding),
    row(.765,.244,.155,lining,-1,.9),
    row(.742,.264,.174,seam,-.25,1),
    row(.756,.266,.175,tee,0,1),
    row(.764,.263,.173,seam,0,1),
    row(.77,.263,.173,tee,0,1),
    row(.848,.25,.166,tee,0,.64),
    row(.925,.241,.158,chest,0,.24),
    row(1.06,.238,.154,chest),
    row(1.20,.253,.149,chest,.12),
    row(1.294,.265,.136,chest,.45,0,.035),
    row(1.322,.185,.127,tee,.8,0,.059),
    row(1.324,.114,.120,tee,.9,0,.052),
    row(1.327,.111,.119,collar,.6,0,.054),
    row(1.339,.081,.086,neckband,1,0,.044),
    row(1.336,.067,.062,null,0,0,.035),
    row(1.38,.063,.059),
    pole(1.405,1),
  ];

  // A fourth entry dyes the ring. The fifth drops the shoulder seam.
  const sleeve = [
    [0,0,.065,tee], [0,1,.101,tee,.035], [-1,.5,.107,tee,.039],
    [1,0,.108,tee,.017], [1,.52,.111,tee], [1,.74,.115,tee],
    [1,.78,.114,seam], [1,.81,.116,tee], [1,.88,.117,tee],
    [1,.88,.108,seam], [1,.75,.070,lining], [1,.78,.064],
  ];
  const leg = bottoms && [
    [0,0,.079,binding], [0,1,.114,shorts], [-1,.5,.126,shorts],
    [1,0,.123,shorts], [1,.46,.112,shorts], [1,.78,.113,shorts],
    [1,.81,.113,stitch], [1,.84,.113,shorts], [1,.93,.115,shorts],
    [1,.93,.106,binding], [1,.83,.087,binding], [1,.86,.081],
  ];

  // Portraits and the small wrist and glass figures use rigid upper bones
  // pointing along +Z. Give them the same cuffs and collar as the live mesh.
  function cap(rings, length, [start, end]) {
    const cuff = rings.filter(([where,,,fabric]) => where === 1 && fabric);
    const [,,radius,cloth] = cuff[0];
    const profile = [[-radius,0,cloth], [-radius*.7,radius*.7,cloth], [0,radius,cloth]];
    for (const [,t,r,fabric] of cuff) profile.push([start+t*(length-start-end),r,fabric]);
    return profile.map(([z,r,fabric]) => Array.from({length:r ? 10 : 1}, (_,i) => {
      const x = Math.cos(i*Math.PI/5), y = Math.sin(i*Math.PI/5);
      return point([x*r,y*r,z], z < 0 ? [x*r/radius,y*r/radius,z/radius] : [x,y,0], fabric);
    }));
  }
  return {
    key, torso, sleeve, leg,
    upperArm: length => cap(sleeve, length, ARM_BEND),
    thigh: bottoms && (length => cap(leg, length, LEG_BEND)),
    // `plain` leaves out the print, for a drawing without textures.
    paint: (base, plain) => p => (plain && dyes.get(p)?.plain) ?? dyes.get(p)?.ink ?? (typeof base === 'function' ? base(p) : base),
  };
}

const cuts = new Map();
export function outfitFor(handle, tee, printed = false) {
  const own = typeof handle === 'string' && handle.toLowerCase() === 'jeffrey';
  if (!own && !tee) return null;
  const key = tee ? ['tee',tee.wear,own,printed].join(':') : 'factory';
  if (!cuts.has(key)) cuts.set(key, looseTeeAndShorts(tee ?
    { key, dye: parseInt(tee.hex.slice(1),16), printed, bottoms: own } : undefined));
  return cuts.get(key);
}

// Rings are [section, fraction, radius]. Sections 0, 1, 2 run out from
// the trunk along each bone. -1 and -2 round the joints between them.
// Clothing replaces only the proximal rings. The elbow or knee and the
// rest of the limb keep their exact profile, including wrist clearance.
const arm = [[0,0,.045], [0,1,.066], [-1,.5,.072], [1,0,.071], [1,.4,.07]];
const forearm = [[1,1,.061], [-2,.25,.059], [-2,.5,.058], [-2,.75,.057],
  [2,0,.056], [2,.3,.06], [2,.8,.05], [2,1,.046]];
const thigh = [[0,0,.06], [0,1,.09], [-1,.5,.097], [1,0,.097], [1,.45,.094]];
const shin = [[1,1,.079], [-2,.25,.079], [-2,.5,.08], [-2,.75,.078],
  [2,0,.075], [2,.3,.077], [2,.75,.066], [2,1,.06]];

// Use the same row order and winding as createSwathe for the rigid torso.
function join(rows, ids) {
  for (let r = 0; r + 1 < rows.length; r++) {
    const A = rows[r], B = rows[r+1], n = Math.max(A.length, B.length);
    for (let j = 0; j < n; j++) {
      const k = (j + 1) % n;
      if (A.length === 1) ids.push(A[0], B[k], B[j]);
      else if (B.length === 1) ids.push(A[j], A[k], B[0]);
      else ids.push(A[j], A[k], B[k], A[j], B[k], B[j]);
    }
  }
}

// Share the topology across all wearers of a cut. Keep one point for each
// seam so a bend, a shadow and a recorded frame all follow the same cloth.
export function bodyPattern(torso, outfit, sides) {
  const points = [], normals = [], fabric = [], folds = [];
  const rows = (outfit?.torso ?? torso).map(row => row.map(q => {
    const id = points.length / 3;
    points.push(...q.p);
    normals.push(...q.n);
    fabric.push(q.fabric);
    folds.push(q.folds || 0);
    return id;
  }));
  const arms = (outfit?.sleeve ?? arm).concat(forearm);
  const legs = (outfit?.leg || thigh).concat(shin);
  const limbs = [arms, arms, legs, legs].map((rings, i) => {
    const at = fabric.length * 3, count = rings.length * sides + 2;
    fabric.push(rings[0][3]);
    for (const ring of rings) for (let j = 0; j < sides; j++) fabric.push(ring[3]);
    fabric.push(undefined);
    const middle = joint => 3 * (1 + sides * rings.findIndex(([s,t]) => s === joint && t === .5));
    const a = middle(-1), b = middle(-2), stride = sides * 3;
    return { rings, at, count, root: i < 2 ? [.1,1.22,0] : [.075,.9,0], bend: i < 2 ? ARM_BEND : LEG_BEND,
      shadowRanges: [[0,a+stride], [a,b+stride], [b,count*3]] };
  });
  function corners(coarse) {
    const ids = [-1,-1,-1, -1,-1,-1]; // Two fixed triangles bound a fully extended pose.
    join(coarse && outfit ? rows.map(row => row.filter((_,i) => i % 2 === 0)) : rows, ids);
    for (const { at, rings } of limbs) join(limbRows(at/3, rings.length, sides, coarse), ids);
    return Int32Array.from(ids);
  }
  return { limbs, fabric, folds, trunk: Float32Array.from(points), facing: Float32Array.from(normals),
    map: corners(false), low: corners(true) };
}

// Bind the two prints in rest space. The rigid torso starts directly at
// the first torso face, while the posed body also has two bounds and limbs.
export function wearOutfit(mesh, { trunk, fabric, map }, prints, ids = map.subarray(6)) {
  const skin = skinOf(mesh);
  for (let i = 0, s = 0; s < skin.length; i += 3, s += SKIN_FLOATS) {
    if (prints?.cell && [0,1,2].some(k => fabric[ids[i+k]]?.dyed)) {
      // One picture holds the print and, in its corner, the bare shirt.
      const [x, y, size] = prints.cell;
      const front = [0,1,2].every(k => fabric[ids[i+k]]?.print && trunk[3*ids[i+k]+2] >= -1e-5);
      skin[s] = prints.front;
      for (let k = 0; k < 3; k++) {
        const j = 3*ids[i+k], at = t => Math.max(.05, Math.min(.95, t));
        skin[s+1+2*k] = x + size * (front ? at(.5 + trunk[j]/SHIRT.width) : .05);
        skin[s+2+2*k] = y + size * (front ? at(.5 + (SHIRT.center-trunk[j+1])/SHIRT.width) : .05);
      }
      continue;
    }
    const cloth = fabric[ids[i]];
    if (!cloth) continue;
    skin[s] = cloth.surface ?? -1;
    if (!prints || !cloth.print || !fabric[ids[i+1]]?.print || !fabric[ids[i+2]]?.print) continue;
    const a = trunk[3*ids[i]+2], b = trunk[3*ids[i+1]+2], c = trunk[3*ids[i+2]+2];
    const front = Math.min(a, b, c) >= -1e-5;
    if (!front && Math.max(a, b, c) > 1e-5) continue;
    skin[s] = front ? prints.front : prints.back;
    for (let k = 0; k < 3; k++) {
      const j = 3 * ids[i+k];
      // Stop in the blank margin, clear of the transparent GPU layer edge.
      const u = .5 + (front ? 1 : -1) * trunk[j] / SHIRT.width;
      skin[s+1+2*k] = Math.max(.02, Math.min(.98, u));
      skin[s+2+2*k] = .5 + (SHIRT.center - trunk[j+1]) / SHIRT.width;
    }
  }
}

// The shoulder line follows the spine immediately. The free edge trails a
// stride or turn and settles on the same spring clock as the spine.
const drag = (speed = 0) => .03 * Math.tanh(speed / 6);
export function swingHem(hem, rig, now) {
  const dt = (now - hem.at) / 1000;
  const yaw = rig.yaw ?? 0, turn = yaw - hem.yaw;
  hem.at = now;
  hem.yaw = yaw;
  if (!(dt >= 0 && dt < .25)) {
    hem.x = hem.z = hem.turn = hem.vx = hem.vz = hem.spin = 0;
    return;
  }
  if (!dt) return;
  const rate = Math.atan2(Math.sin(turn), Math.cos(turn)) / dt;
  [hem.x, hem.vx] = spring2(hem.x, hem.vx, drag(rig.vs), 2.8, .52, 0, dt);
  [hem.z, hem.vz] = spring2(hem.z, hem.vz, -drag(rig.vf), 2.8, .52, 0, dt);
  [hem.turn, hem.spin] = spring2(hem.turn, hem.spin, -.1 * Math.tanh(rate / 3), 3, .58, 0, dt);
}

// Measure the upper bones in the leaning trunk's frame. A lifted sleeve
// tugs the whole side seam. A raised knee picks up the front on its side.
export function fitHem({hem, joints, on, cp, sp, cr, sr}) {
  hem.left = hem.right = hem.pullLeft = hem.pullRight = 0;
  for (let k = 0; k < 4; k++) {
    if (!on[k]) continue;
    const j = k*12+3;
    const dx = joints[j+3]-joints[j], dy = joints[j+4]-joints[j+1], dz = joints[j+5]-joints[j+2];
    const down = (dx*sr - (dy*cp + dz*sp)*cr) / (Math.hypot(dx,dy,dz) || 1);
    const side = joints[j]*cr + (joints[j+1]*cp + joints[j+2]*sp)*sr;
    const lift = k < 2 ? Math.min(.045, (.36-down)*.05) : Math.min(.134, (.79-down)*.17);
    const edge = k < 2 ? (side < 0 ? 'pullRight' : 'pullLeft') : (side < 0 ? 'right' : 'left');
    hem[edge] = Math.max(hem[edge], lift);
  }
}

export function drapeHem({hem, gut, twist}, weight, p) {
  const x = p[0], z = p[2], side = Math.max(0, Math.min(1, .5 + 3.5*x));
  const front = Math.max(0, Math.min(1, .65 + 3*z));
  const knee = front * (hem.right + (hem.left-hem.right)*side);
  const pull = hem.pullRight + (hem.pullLeft-hem.pullRight)*side;
  p[0] += weight*(hem.x + x*knee + z*hem.turn);
  p[1] += weight*(gut + .5*twist*x + Math.max(knee, pull));
  p[2] += weight*(hem.z + .27*knee - x*hem.turn);
}
