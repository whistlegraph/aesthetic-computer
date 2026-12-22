// Cross-section of the round rooftop. The flat court and coping meet the same
// conical bands used by the renderer, wheel contact and ray intersection.
export const BOWL_SIDES = 96;
const court = 10.3, bankWidth = 3.3, lipHeight = 4.1, lipAngle = 1.4;
export const BOWL_COURT = court, BOWL_LIP = court + bankWidth;
export function bowlGrade(radius) {
  if (radius <= court || radius >= BOWL_LIP) return 0;
  const sine = (radius-court)*Math.sin(lipAngle)/bankWidth;
  return lipHeight*Math.sin(lipAngle)/(bankWidth*(1-Math.cos(lipAngle))) * sine/Math.sqrt(1-sine*sine);
}
const profile = [[0, 0]];
for (let i = 0; i <= 8; i++) {
  const a = i / 8 * lipAngle;
  profile.push([(court + bankWidth * Math.sin(a) / Math.sin(lipAngle)) / 14,
    lipHeight / 14 * (1 - Math.cos(a)) / (1 - Math.cos(lipAngle))]);
}
profile.push([1, lipHeight / 14]);

// 🔮 Raxball's glass (2026-12-19, @jeffrey: "when raxball starts can it make
// a glass dome over the bowl so the whole bowl is a sphere"): the sphere that
// leaves the lip at the bank's own angle, so marble and glass are one curve.
// Its middle is on the bowl's axis, `y` over the court; `lip` and `rim` say
// where it stands on the marble.
export function bowlDome(half) {
  const k = half / 14, lean = BOWL_LIP / (bowlGrade(BOWL_LIP - 1e-9));
  return { y: (lipHeight + lean) * k, radius: Math.hypot(BOWL_LIP, lean) * k, lip: lipHeight * k, rim: BOWL_LIP * k };
}

// The lighting normal follows the continuous quarter-pipe between contact rings.
// Only the sloping marble receives it. The court, coping and raised wave decks are flat.
export function marbleNormalShader(wgsl) {
  const v = wgsl ? 'vec3f' : 'vec3';
  const head = wgsl
    ? 'fn marbleNormal(uv: vec2f, face: vec3f, up: vec3f, east: vec3f) -> vec3f'
    : 'vec3 marbleNormal(vec2 uv, vec3 face, vec3 up, vec3 east)';
  const f = wgsl ? 'let' : 'float';
  return head + ` {
    if (abs(dot(up, face)) > .9999) { return up; }
    ${f} radius = length(uv) * 15.;
    ${f} sine = clamp((radius - ${court}) * ${Math.sin(lipAngle) / bankWidth}, 0., ${Math.sin(lipAngle)});
    ${f} grade = ${lipHeight * Math.sin(lipAngle) / (bankWidth * (1 - Math.cos(lipAngle)))} * sine / sqrt(1. - sine*sine);
    ${wgsl ? 'let' : v} radial = (uv.x * east + uv.y * cross(up, east)) * (15. / max(radius, .001));
    return normalize(up - grade * radial);
  }`;
}
export const bowlRings = half => profile.map(([r]) => r * half);
export function bowlHeight(x, z, half) {
  const r = Math.hypot(x, z) / half;
  if (r <= profile[1][0] || r > 1 + 1e-9) return 0;
  for (let i = 2; i < profile.length; i++) {
    const [b, high] = profile[i];
    if (r > b && i + 1 < profile.length) continue;
    const [a, low] = profile[i-1];
    return half * (low + (high-low) * (r-a) / (b-a));
  }
}

// Sample across a sole to smooth the joints between the rendered cone rings.
// Keep the marble gradient separate from gravity as the vessel rolls.
export function footing(x, z, half, up = [0,1,0]) {
  const r = Math.hypot(x,z), sample = d => bowlHeight(Math.min(half,r+d),0,half);
  const slope = r > .1 && r <= half ? (sample(.08)-sample(-.08))/.16 : 0;
  const dx = slope*x/(r || 1), dz = slope*z/(r || 1);
  return { x, z, half, dx, dz, gx:dx*up[1]+up[0], gz:dz*up[1]+up[2] };
}

// Effort controls speed along the surface. Resolve it back into the horizontal
// velocity PMove integrates. Running across a contour costs no climb.
export function strideScale(bank, x, z) {
  const length = Math.hypot(x,z);
  if (!length) return 1;
  const distance = Math.hypot(1, (bank.dx*x + bank.dz*z)/length);
  const uphill = (bank.gx*x + bank.gz*z)/(length*distance);
  const effort = uphill > 0 ? 1-.76*uphill : 1-.50*uphill;
  return effort/distance;
}

// Crossing the lip at speed can span several rings in one tick. Limit the
// vertical travel after collision resolution without moving past a collision.
export function limitBankStep(from, to, bank, speed, dt) {
  // Bank coordinates are relative to the centre of the occupied bowl.
  const {half,x,z} = bank;
  const dx = to.x-from.x, dz = to.z-from.z;
  if (Math.hypot(x+dx,z+dz)>half) return;
  const start = bowlHeight(x,z,half);
  const rise = t => bowlHeight(x+dx*t,z+dz*t,half)-start;
  const dy = rise(1);
  if (!dy) return;
  const limit = speed*dt*(dy<0 ? 1.5 : .38);
  if (Math.abs(dy) <= limit) return;
  let lo=0, hi=1;
  for (let i=0; i<8; i++) {
    const mid = (lo+hi)/2;
    if (Math.abs(rise(mid)) > limit) hi=mid; else lo=mid;
  }
  to.x = from.x+lo*dx; to.z = from.z+lo*dz;
  to.vx *= lo; to.vz *= lo;
}

// Intersect each finite cone using its radial cross-section. Reject the
// extraneous, opposite branch introduced by squaring the cone equation.
export function bowlRay(o, d, max, half) {
  if (o.y > half * profile.at(-1)[1] && d.y >= 0) return null;
  if (o.y < -.001 && d.y <= 0) return null;
  const radialSpeed = d.x*d.x + d.z*d.z, along = o.x*d.x + o.z*d.z;
  const radius2 = o.x*o.x + o.z*o.z;
  let best = null;
  for (let i = 1; i < profile.length; i++) {
    const [a, low] = profile[i-1], [b, high] = profile[i];
    const slope = (high-low) / (b-a), y = o.y - half * (low - slope*a);
    const test = t => {
      if (!(t >= 0 && t <= (best?.t ?? max))) return;
      const x = o.x + t*d.x, z = o.z + t*d.z, r = Math.hypot(x,z);
      if (r < half*a - 1e-7 || r > half*b + 1e-7 || Math.abs(y + d.y*t - slope*r) > 1e-6) return;
      const length = Math.hypot(1, slope), k = r ? -slope / (r*length) : 0;
      const normal = { x:k*x, y:1/length, z:k*z };
      if (normal.x*d.x + normal.y*d.y + normal.z*d.z < 0) best = { t, normal };
    };
    if (!slope) { if (d.y < 0) test(-y / d.y); continue; }
    const s = slope*slope, A = d.y*d.y - s*radialSpeed, B = 2*(y*d.y - s*along), C = y*y - s*radius2;
    if (Math.abs(A) < 1e-12) { if (Math.abs(B) > 1e-12) test(-C/B); continue; }
    const discr = B*B - 4*A*C;
    if (discr < 0) continue;
    const root = Math.sqrt(discr);
    test((-B-root)/(2*A)); test((-B+root)/(2*A));
  }
  if (radialSpeed > 0) {
    const disc = along*along - radialSpeed*(radius2-half*half);
    if (disc >= 0) {
      const t = (-along-Math.sqrt(disc))/radialSpeed, y = o.y+t*d.y;
      if (t >= 0 && t <= (best?.t ?? max) && y >= 0 && y <= half*profile.at(-1)[1])
        best = {t, normal:{x:(o.x+t*d.x)/half, y:0, z:(o.z+t*d.z)/half}};
    }
  }
  return best;
}


export const BOWL_CHALK_REACH = 4.5;
export const SPRAY_REACH = 10;
export const SPRAY_INK = 0xff167d;
// The wire carries just the two notches on the cap. Aim, footprint and
// flight are reconstructed from the validated contact on each side.
const sprayWidths=[.45,.7,1,1.35,1.7];
export const sprayWidth = size => sprayWidths[size+2] ?? 1;
export const fanTurn = fan => (fan-1)*Math.PI/4;
export function spraySettings({size,fan}) {
  return {
    ...(Number.isInteger(size) && size && Math.abs(size)<=2 ? {size} : {}),
    ...(Number.isInteger(fan) && fan>=1 && fan<=4 ? {fan} : {}),
  };
}
export function sprayShape(origin, point, settings) {
  const cap=spraySettings(settings);
  if (cap.fan) {
    const x=point.x-origin.x, z=point.z-origin.z;
    const yaw=Math.hypot(x,z)<.01 ? (origin.yaw||0)*Math.PI/180 : Math.atan2(x,z);
    cap.angle=-yaw-fanTurn(cap.fan);
  }
  return {...point,...cap};
}
// Each wave brings one of each nozzle. The can keeps its nozzle when dropped.
const washNozzles = [
  {name:'acid', ink:0xbaff38, radius:.18, push:0},
  {name:'pressure washer', ink:0x65deff, radius:.24, push:.28},
  {name:'wide rinse', ink:0xc6f7ff, radius:.36, push:0},
];
export function washNozzle(id) {
  const lane = /^spray-wave-\d+-([012])$/.exec(id)?.[1];
  return washNozzles[lane ?? 1];
}
// Pattern IDs stay outside the packed RGB range.
export const RAINBOW_CAN = -1, ZEBRA_CAN = -2;
// A separate, non-metallic pigment. Its channel spread stays below the
// wave's desaturation threshold, so the glow ages with the remaining alpha.
export const GLOW_INK = 0xb1ffcb;
// The can, the room and the paint renderer share the same swatches.
export const sprayColors = [
  0xff1493, 0x40e0d0, 0xffd700,
  0x8a2be2, 0x7cfc00, 0xff4500,
  0x000000, 0xffffff, 0xc0c0c0,
  0x1e90ff, 0xff69b4,
  0xff976b, 0x4133f5, 0x00ebaa, // copper, cobalt, malachite
  0x2e8b57, 0xff8c00, 0xff00ff,
  0x87cefa, 0x008080, 0xff0000,
  0xff4979, 0x00cdfb, 0xd9ff48, // rose chrome, blue topaz, peridot
  0xffff00, 0x000080, 0xffdab9,
  0x00ff7f, 0xc71585, 0x00bfff,
  0xba78ff, 0xffbf44, 0x41ffe2, // amethyst, amber, sea glass
  0xfffff0,
];
export const RAINBOW = [0xff2048, 0xff8700, 0xffdf00, 0x36e740, 0x00dfff, 0x315cff, 0xbf3dff];
export function sprayInk(color = SPRAY_INK, seq = 0) {
  // A hard edge every fifth of a second at 60 input samples per second.
  if (color === ZEBRA_CAN) return Math.floor(seq / 12) % 2 ? 0xffffff : 0;
  if (color !== RAINBOW_CAN) return color;
  const t = seq / 10, i = Math.floor(t), f = t - i;
  const a = RAINBOW[i % RAINBOW.length], b = RAINBOW[(i+1) % RAINBOW.length];
  const channel = shift => Math.round(((a >> shift) & 255)*(1-f) + ((b >> shift) & 255)*f);
  return channel(16) << 16 | channel(8) << 8 | channel(0);
}
export const canRideAndPaint = p => !p.bike || p.monowheel?.type === 'skateboard';
// Only paint rays include the flat walkway. Keep the nearest visible face
// so the lip still blocks a spray directed through the bank.
export function bowlPaintRay(origin, dir, reach, half, walk) {
  const hit = bowlRay(origin, dir, reach, half);
  if (!walk || dir.y >= 0) return hit;
  const t = (walk.y-origin.y)/dir.y;
  if (t < 0 || t > (hit?.t ?? reach)) return hit;
  const r = Math.hypot(origin.x+dir.x*t, origin.z+dir.z*t);
  return r >= walk.inner && r <= walk.outer ? {t, normal:{x:0,y:1,z:0}, walk:true} : hit;
}

export function bowlChalkPoint(origin, dir, half, reach = BOWL_CHALK_REACH, walk) {
  const hit = bowlPaintRay(origin, dir, reach, half, walk);
  if (!hit || hit.normal.y <= 0) return null;
  const x = origin.x + dir.x * hit.t, z = origin.z + dir.z * hit.t;
  return { x, y: hit.walk ? walk.y : bowlHeight(x,z,half), z };
}
