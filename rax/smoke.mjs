import { rocketPixel, rocketShader, ROCKET_PHASE } from './rocket-fire.mjs';

// 🌫️ Smoke
// A puff of smoke as a small body of hot air, stepped each frame, and how
// much of what is behind it shows through. Until 2026-11-29 a puff rode a
// curve written for it (up and slowing, a sway, a swell) and hid whatever it
// covered. Now it is moved by what moves smoke:
//
//   heat       it leaves hot and is lifted in proportion; the heat is lost
//              to the air in a couple of seconds, and the lift with it
//   the air    it has no engine: it is dragged toward whatever the air is
//              doing where it is (air.mjs: the wind over Los Angeles, its
//              gusts and eddies, the tower's lee), the more so as it thins
//   mixing     it takes in the air it moves through and so grows, faster
//              the harder it is blown about, and always a little
//   its roll   a puff that is moving fast is torn by its own motion and
//              wanders off its line, each its own way; a slow one hangs
//   the floor  it cannot go through the ground: it flattens there and its
//              fall goes outward
//
// As it grows the same smoke fills more room, so it is thinner: `density`
// is 1 as it leaves and falls with the cube of its growth. The picture is
// chosen by it (`level`), and each picture is see-through by how much smoke
// a line of sight passes (`cover`): none is half-clear, a pixel is there or
// it is not, and the fraction that are is what Beer's law says would be dark.
// x is east, z is north, y is up, metres and seconds, as everywhere in rax.

export const SMOKE = {
  lift: 7, // m/s² a puff at full heat is pushed up
  cool: 2.2, // s for its heat to fall to 1/e
  grip: 0.7, // 1/s the air takes hold of a fresh puff; more as it thins
  spread: 0.14, // m/s it grows in still air
  mix: 0.07, // m it grows for each metre it is blown through the air
  stir: 0.55, // 1/s of its own speed that turns sideways: a moving puff rolls, a still one does not
  thick: 4.2, // how dark a line of sight through the middle of a fresh puff is
  levels: [1, 0.55, 0.3, 0.16, 0.08, 0.04], // the densities a picture is made for
};

// A puff: where it is, how it moves, how wide (metres across), how hot (0 to 1).
// (`rate`: how readily this one mixes, 1 the usual. No two puffs are alike, or a whole cloud would thin and go in the same moment.)
export function puff({ x, y, z, vx = 0, vy = 0, vz = 0, size = 1, heat = 1, life = 6, born = 0, floor = 0, rate = 1, ...rest }) {
  return { x, y, z, vx, vy, vz, size, size0: size, heat, life, born, floor, rate, age: 0, ...rest };
}

// One step of `dt` seconds in air moving at `air` ({ x, y, z } m/s) where it is.
export function step(p, dt, air = { x: 0, y: 0, z: 0 }) {
  p.heat *= Math.exp(-dt / SMOKE.cool);
  p.vy += SMOKE.lift * p.heat * dt;
  // (Its roll is by how fast it goes through the air, not over the ground: one carried along with the wind is not torn.)
  const turn = SMOKE.stir * Math.hypot(p.vx - air.x, p.vy - air.y, p.vz - air.z) * dt, own = (p.spin || 0) * 9;
  p.vx += turn * Math.sin(p.y * 0.8 + own + p.age * 1.3); p.vz += turn * Math.cos(p.y * 0.7 + own * 1.7 - p.age * 1.1);
  const rx = p.vx - air.x, ry = p.vy - air.y, rz = p.vz - air.z;
  const grip = Math.min(4, SMOKE.grip * (p.size / p.size0)), keep = Math.exp(-grip * dt);
  p.vx = air.x + rx * keep; p.vy = air.y + ry * keep; p.vz = air.z + rz * keep;
  p.x += p.vx * dt; p.y += p.vy * dt; p.z += p.vz * dt;
  p.size += (SMOKE.spread + SMOKE.mix * Math.hypot(rx, ry, rz)) * p.rate * dt;
  // The floor: its foot rests there, and what it was falling with spreads it.
  const foot = p.floor + p.size * 0.3;
  if (p.y < foot) {
    p.y = foot;
    if (p.vy < 0) { p.size += -p.vy * dt * 0.5; p.vy = 0; }
  }
  p.age += dt;
  return p;
}

// How much smoke is in a metre of it, 1 as it leaves: the same smoke in a
// ball `size / size0` times as wide. It is let go over the last third of its life.
export function density(p) {
  const grown = p.size0 / p.size, k = p.age / p.life;
  return grown * grown * grown * (k < 0.67 ? 1 : Math.max(0, 1 - (k - 0.67) / 0.33));
}
export const gone = (p) => p.age >= p.life || density(p) < SMOKE.levels.at(-1) * 0.5;

// Which picture: the one made for the nearest density at or under this one.
export function level(d) {
  for (let i = 0; i < SMOKE.levels.length; i++) if (d >= SMOKE.levels[i] * 0.74) return i;
  return SMOKE.levels.length - 1;
}

// How much of a line of sight is covered (0 clear, 1 dark) through `through`
// of a puff (1: a line through its middle) at a density.
export const cover = (through, d) => 1 - Math.exp(-SMOKE.thick * d * through);

// An ordered 4 × 4 screen: a pixel at (i, j) is drawn where the cover is over this.
const BAYER = [0, 8, 2, 10, 12, 4, 14, 6, 3, 11, 1, 9, 15, 7, 13, 5];
export const screenAt = (i, j) => (BAYER[(j & 3) * 4 + (i & 3)] + 0.5) / 16;

// How much of a heap of balls ([x, y, radius]) a line of sight at (x, y)
// passes through, as a fraction of the widest ball's width.
export function through(lobes, x, y) {
  let sum = 0, widest = 0;
  for (const [lx, ly, r] of lobes) {
    widest = Math.max(widest, r);
    const d2 = (x - lx) ** 2 + (y - ly) ** 2;
    if (d2 < r * r) sum += Math.sqrt(r * r - d2);
  }
  return widest ? sum / widest : 0;
}

// The can emits parcels over the first third of its life. Wind is sampled by
// the room at release. A late viewer can reconstruct the plume at any tick.
export function smokeCloud(fx, age, life) {
  if (!(age > 0 && age < life)) return [];
  const parcels = [], wind = fx.wind || { x: 0, y: 0, z: 0 };
  for (let i = 0; i < 11; i++) {
    const t = age - i / 10 * life * .32;
    if (t <= 0) break;
    const turn = i * 2.39996 + (fx.start % 97) * .19;
    const spread = (1 - Math.exp(-t * 2.6)) * (.34 + .07 * (i % 4)) + .08 * t;
    // Integrate the velocity of smoke entrained by a steady local wind.
    const drift = t - .85 * (1 - Math.exp(-t / .85));
    const fade = Math.min(1, (life - age) / (life * .35));
    parcels.push({
      x: fx.at.x + Math.cos(turn) * spread + wind.x * drift,
      y: fx.at.y + .14 + .5 * t + .24 * Math.sin(turn + .6 * t) * spread + Math.max(-.15, wind.y) * drift,
      z: fx.at.z + Math.sin(turn) * spread + wind.z * drift,
      size: .45 + 1.2 * Math.sqrt(t) + .17 * Math.sin(turn),
      density: Math.min(1, t * 5) * fade * (.76 - .06 * t),
      flow: (i * 11 + fx.start % 37) + t * .85,
    });
  }
  return parcels;
}

// A shallow cap gives each parcel a real front and a receding rim in the depth buffer.
// Red below -8 is this material. Green and blue carry its local horizontal/vertical coordinates.
const capTemplate = (() => {
  const n = 12, mesh = new Float32Array(n * 18);
  for (let i = 0; i < n; i++) {
    const a = i * 2 * Math.PI / n, b = (i + 1) * 2 * Math.PI / n;
    const ax = .5 * Math.cos(a), ay = .5 * Math.sin(a), bx = .5 * Math.cos(b), by = .5 * Math.sin(b);
    mesh.set([0, 0, .24, 0, 0, 0, ax, ay, 0, 0, ax, ay, bx, by, 0, 0, bx, by], i * 18);
  }
  return mesh;
})();
const caps = new Map();
export function cloudCap(flow, density, back = false) {
  const tick = Math.floor(flow * 24), coverage = Math.round(64 * Math.min(1, Math.max(0, density)));
  return cap(tick, coverage, back);
}
function cap(tick, coverage, back) {
  const key = (tick * 65 + coverage) * 2 + Number(back);
  if (caps.has(key)) return caps.get(key);
  const marker = -8 - tick - .125 - .75 * coverage / 64;
  const mesh = capTemplate.slice();
  for (let i = 3; i < mesh.length; i += 6) {
    mesh[i] = marker;
    if (back) mesh[i - 1] = -mesh[i - 1];
  }
  // Immutable cap frames can be shared by the two eyes and retained by the replay.
  if (caps.size >= 128) caps.delete(caps.keys().next().value);
  caps.set(key, mesh);
  return mesh;
}

// The rooftop's water droplets share the soft edge and optical coverage of a
// parcel. Their separate phase band carries daylight into the material.
const MIST_PHASE = 512;
// The sea alone can cycle through the entire smoke cache in two frames.
// Its full-light plumes repeat every 192 phases. Keep the usual coverages
// by phase, built on demand (at most 3.2 MiB). A replay can share each one.
const seaCaps = new Array(192 * 20);
export function mistCap(seconds,seed,daylight,alpha) {
  const light = Math.round(Math.max(0,Math.min(1,daylight))*7);
  const phase = ((Math.floor((seconds*.17+seed)*8)/8)%24+24)%24;
  const tick = (MIST_PHASE+light*32+phase)*24;
  const coverage = Math.round(64*Math.min(1,Math.max(0,alpha*.16)));
  if (light === 7 && coverage < 20) return seaCaps[phase*8*20+coverage] ??= cap(tick, coverage, false);
  return cap(tick, coverage, false);
}

// Keep this band above mist (512..760). The clock wraps every 32 seconds.
// Integer harmonics meet at the wrap, even when replaying an old frame.
const FIRE_PHASE = 768;
// A narrow foot and a wider crown bound the plume. The red tag uses the
// same layout as the other clouds, with daylight in the fractional field.
const fireTemplate = (() => {
  const vertex = (x,y) => [x,y,0,0,x,y];
  const a=vertex(-.35,0), b=vertex(.35,0), c=vertex(.93,1), d=vertex(-.35,1);
  return new Float32Array([...a,...b,...c,...a,...c,...d]);
})();
// Up close the base of the fire spans most of the lens. Short
// triangles keep the plume coordinates intact at the near clip plane.
const nearFire=(()=>{
  const grid=[], point=(i,j)=>{
    const y=j/10, x=-.35+(.7+.58*y)*i/12;
    return [x,y,0,0,x,y];
  };
  for (let j=0;j<10;j++) for (let i=0;i<12;i++) {
    const a=point(i,j), b=point(i+1,j), c=point(i+1,j+1), d=point(i,j+1);
    grid.push(...a,...b,...c,...a,...c,...d);
  }
  return new Float32Array(grid);
})();
export function fireColumn(seconds, daylight, near=false) {
  const tick = ((Math.floor(seconds*24)%768)+768)%768;
  const marker = -8 - FIRE_PHASE*24 - tick - .125 - .75*daylight;
  const mesh = (near ? nearFire : fireTemplate).slice();
  for (let i=3; i<mesh.length; i+=6) mesh[i] = marker;
  return mesh;
}

// In the distant view, integrate each column as one optical thickness.
// Low-frequency eddies steer both fields. Fine flame detail rises faster
// and cools into a slower, spreading layer of soot.
function firePixel(time, daylight, u, y, out) {
  const t = time * Math.PI/16;
  const x = u-y*(.12+.34*y);
  const curl = Math.sin(13*x+18*y-7*t);
  const roll = Math.sin(31*x-28*y+11*t+2.1*curl);
  const puff = Math.sin(38*x+52*y-21*t+2.8*roll);
  const ash = Math.sin(91*x-94*y+35*t+3*puff);
  const flow = .46*curl+.3*roll+.17*puff+.07*ash;
  const w = x + (.009+.14*y*y)*flow;
  const width = .12+.21*y;
  const cloud = Math.max(0,1-(w/width)**2);
  const soot = cloud*cloud*(1-y)**2*(3.2+2*flow)*Math.min(1,y*10);
  const density = (.035+daylight*(.155+.10*flow+.12*y))*(1-.38*cloud);
  if (y>.48) {
    const a = 1-Math.exp(-2.8*soot);
    out[0]=out[1]=density; out[2]=density+.025; out[3]=a<.013 ? 0 : a;
    return out;
  }
  const tongue = Math.sin(91*w-23*y+22*t+.55*puff);
  const tip = Math.sin(173*w-59*y+47*t+1.4*tongue);
  const fuel = 1.01-3.35*y-4.95*Math.abs(w)+.24*flow+.20*tongue+.115*tip;
  const hot = Math.max(0,Math.min(1,fuel*1.55));
  const glow = Math.exp(-13*y-48*w*w);
  const a = 1-Math.exp(-5*hot-2.8*soot-.95*glow);
  out[0] = Math.min(1,density+4.8*hot+1.25*glow);
  out[1] = Math.min(1,density+1.14*hot**2+.22*glow);
  out[2] = Math.min(1,density+.025+.44*hot**5);
  out[3] = a<.013 ? 0 : a;
  return out;
}

// The next band follows the breaker from 24 seconds before impact. The
// signed height runs down the water below zero and up the flame above it.
const WAVE_PHASE = FIRE_PHASE + 32;
export const waveFireMark = age => -8 - (WAVE_PHASE+24)*24 - Math.floor(age*24) - .5;

function wavePixel(t, u, v, out) {
  const x=(u-.5)*128, h=Math.abs(v);
  const curl=Math.sin(1.7*x+6*h-3*t)+.5*Math.sin(3.1*x-9*h+6*t);
  const w=x+(.04+.24*h)*curl;
  const fold=Math.sin(5.2*w-6*h+3*t+1.3*curl);
  const lick=Math.sin(11.3*w-15*h+9*t+1.5*fold);
  const spark=Math.sin(26*w-37*h+22*t+2.4*lick);
  const flow=.27*curl+.41*fold+.23*lick+.09*spark;
  const fuel=.81+.36*flow-h*(v<0 ? 3.6+.48*spark : 1.68-.52*flow);
  const hot=Math.min(1,Math.max(0,fuel*1.32));
  const glow=(1-h)**4*(.86+.25*flow);
  const alpha=(1-Math.exp(-5*hot-1.8*glow))*Math.min(1,Math.max(0,(1-h)*8));
  out[0]=1;
  out[1]=Math.min(1,.105+.14*glow+1.04*hot*hot);
  out[2]=.019+.58*hot**5;
  out[3]=alpha<.013 ? 0 : alpha;
  return out;
}

// Software counterpart of the two lens fragments. The rasterizer supplies the
// same interpolated local coordinates and performs its regular scene depth test.
export function cloudPixel(t, strength, x, y, pixelX, pixelY, out) {
  if (t>=ROCKET_PHASE) return rocketPixel(t-ROCKET_PHASE,strength,x,y,out);
  if (t >= WAVE_PHASE) return wavePixel(t-WAVE_PHASE-24,x,y,out);
  if (t >= FIRE_PHASE) return firePixel(t-FIRE_PHASE,strength,x,y,out);
  x *= 2; y *= 2;
  const bend = Math.sin(x * 3.1 + y * 1.8 + t * .63);
  const roll = Math.sin(y * 4.9 - x * 1.7 - t * .9 + 2.2 * bend);
  const ripple = Math.sin(x * 8.2 + y * 6.3 + t * .8 + 2.7 * roll);
  const fine = Math.sin(y * 17 - x * 13 - t * 1.2 + 2 * ripple);
  const billow = .5 + .24 * bend + .16 * roll + .075 * ripple + .025 * fine;
  const edge = Math.max(0, Math.min(1, (Math.sqrt(x*x + y*y) + .35 * (.5 - billow) - .20) / .74));
  const rim = 1 - edge * edge * (3 - 2 * edge);
  const alpha = (1 - Math.exp(-strength * rim * (.25 + 2.7 * billow))) * .88;
  const hash = pixelX * .06711056 + pixelY * .00583715, grain = 52.9829189 * (hash - Math.floor(hash));
  const light = .13 + .4 * billow + .08 * y + .035 * ripple;
  out[0] = light * .90; out[1] = light * .98; out[2] = light * 1.07 + .02;
  if(t>=MIST_PHASE) {
    const daylight=Math.min(1,Math.floor((t-MIST_PHASE)/32)/7), milk=.32+.48*daylight+.12*billow;
    out[0]=milk*.96; out[1]=milk; out[2]=milk+.03;
  }
  out[3] = Math.floor(alpha * 16 + grain - Math.floor(grain)) / 16;
  return out;
}

// The same small fragment material on WebGPU and WebGL. Its bands warp one another
// and advect at different rates. The native pixel grid dithers optical coverage.
export function cloudShader(wgsl) {
  const vec2 = wgsl ? 'vec2f' : 'vec2', vec4 = wgsl ? 'vec4f' : 'vec4', f = wgsl ? 'let' : 'float';
  const decl = wgsl ? 'fn cloudPixel(mark: f32, p: vec2f, pixel: vec2f) -> vec4f'
    : 'vec4 cloudPixel(float mark, vec2 p, vec2 pixel)';
  return `${rocketShader(wgsl)}
  ${decl} {
    ${f} code = -mark - 8.;
    ${f} t = floor(code) / 24.;
    ${f} strength = clamp((fract(code) - .125) / .75, 0., 1.);
    if (t >= ${ROCKET_PHASE}.) { return rocketPixel(t-${ROCKET_PHASE}.,strength,p); }
    if (t >= ${WAVE_PHASE}.) {
      ${f} age = t - ${WAVE_PHASE+24}.;
      ${f} x = (p.x-.5)*128.;
      ${f} h = abs(p.y);
      ${f} curl = sin(1.7*x+6.*h-3.*age)+.5*sin(3.1*x-9.*h+6.*age);
      ${f} w = x+(.04+.24*h)*curl;
      ${f} fold = sin(5.2*w-6.*h+3.*age+1.3*curl);
      ${f} lick = sin(11.3*w-15.*h+9.*age+1.5*fold);
      ${f} spark = sin(26.*w-37.*h+22.*age+2.4*lick);
      ${f} flow = .27*curl+.41*fold+.23*lick+.09*spark;
      ${f} fuel = .81+.36*flow-h*mix(3.6+.48*spark,1.68-.52*flow,step(0.,p.y));
      ${f} hot = clamp(fuel*1.32,0.,1.);
      ${f} glow = (1.-h)*(1.-h)*(1.-h)*(1.-h)*(.86+.25*flow);
      ${f} opacity = (1.-exp(-5.*hot-1.8*glow))*clamp(8.*(1.-h),0.,1.);
      // Sparse coverage on the fringe leaves the sky and mist depth intact.
      ${f} noise = fract(52.9829189 * fract(dot(floor(pixel), ${vec2}(.06711056, .00583715))));
      if (opacity < .04 + .14*noise) { return ${vec4}(0.); }
      return ${vec4}(1., min(1.,.105+.14*glow+1.04*hot*hot),.019+.58*hot*hot*hot*hot*hot,max(.16,opacity));
    }
    if (t >= ${FIRE_PHASE}.) {
      ${f} phase = (t - ${FIRE_PHASE}.) * .19634954;
      ${f} h = p.y;
      ${f} u = p.x-h*(.12+.34*h);
      ${f} curl = sin(13.*u+18.*h-7.*phase);
      ${f} turn = sin(31.*u-28.*h+11.*phase+2.1*curl);
      ${f} puff = sin(38.*u+52.*h-21.*phase+2.8*turn);
      ${f} ash = sin(91.*u-94.*h+35.*phase+3.*puff);
      ${f} flow = .46*curl+.3*turn+.17*puff+.07*ash;
      ${f} w = u+(.009+.14*h*h)*flow;
      ${f} radius = w/(.12+.21*h);
      ${f} cloud = max(0.,1.-radius*radius);
      ${f} soot = cloud*cloud*(1.-h)*(1.-h)*(3.2+2.*flow)*min(1.,h*10.);
      ${f} gray = (.035+strength*(.155+.10*flow+.12*h))*(1.-.38*cloud);
      if (h > .48) {
        ${f} haze = 1.-exp(-2.8*soot);
        if (haze < .013) { return ${vec4}(0.); }
        return ${vec4}(gray,gray,gray+.025,haze);
      }
      ${f} tongue = sin(91.*w-23.*h+22.*phase+.55*puff);
      ${f} tip = sin(173.*w-59.*h+47.*phase+1.4*tongue);
      ${f} fuel = 1.01-3.35*h-4.95*abs(w)+.24*flow+.20*tongue+.115*tip;
      ${f} hot = clamp(fuel*1.55,0.,1.);
      ${f} glow = exp(-13.*h-48.*w*w);
      ${f} opacity = 1.-exp(-5.*hot-2.8*soot-.95*glow);
      if (opacity < .013) { return ${vec4}(0.); }
      return ${vec4}(min(1.,gray+4.8*hot+1.25*glow),
        min(1.,gray+1.14*hot*hot+.22*glow),
        min(1.,gray+.025+.44*hot*hot*hot*hot*hot),opacity);
    }
    ${f} x = p.x * 2.;
    ${f} y = p.y * 2.;
    ${f} bend = sin(x * 3.1 + y * 1.8 + t * .63);
    ${f} roll = sin(y * 4.9 - x * 1.7 - t * .9 + 2.2 * bend);
    ${f} ripple = sin(x * 8.2 + y * 6.3 + t * .8 + 2.7 * roll);
    ${f} fine = sin(y * 17. - x * 13. - t * 1.2 + 2. * ripple);
    ${f} billow = .5 + .24 * bend + .16 * roll + .075 * ripple + .025 * fine;
    ${f} rim = 1. - smoothstep(.20, .94, length(${vec2}(x,y)) + .35 * (.5 - billow));
    ${f} alpha = (1. - exp(-strength * rim * (.25 + 2.7 * billow))) * .88;
    ${f} grain = fract(52.9829189 * fract(dot(floor(pixel), ${vec2}(.06711056, .00583715))));
    ${f} light = .13 + .4 * billow + .08 * y + .035 * ripple;
    if (t >= ${MIST_PHASE}.) {
      ${f} daylight = min(1., floor((t - ${MIST_PHASE}.) / 32.) / 7.);
      ${f} milk = .32 + .48 * daylight + .12 * billow;
      return ${vec4}(milk * .96, milk, milk + .03, floor(alpha * 16. + grain) / 16.);
    }
    return ${vec4}(light * .90, light * .98, light * 1.07 + .02, floor(alpha * 16. + grain) / 16.);
  }`;
}
