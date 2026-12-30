import { OCEAN_SURFACE } from './skin.mjs';
import { BANK_LAYER } from './bank-reflection.mjs';
import { BOWL_TRAMPOLINE } from './trampoline.mjs';
import { WALK } from './bowl-walk.mjs';
import { TRAMP_BOWL, inTrampBowl, trampFloor, trampHeave, trampRadius, trampWater } from './tramp-bowl.mjs';
import { bowlHeight, BOWL_COURT } from './skate-bowl.mjs';

// One texel per metre, centred on the grate with a clear border.
export const DYE_LAYER = BANK_LAYER - 1, DYE_SIZE = 32;

// The deck is the multiplayer coordinate frame. The bowl sails a great
// circle, so a reconnect or another observer gets the same position.
export const SHIP_SEA = Object.freeze({water:true, level:-1.4, bottom:-72});
const epoch = Date.UTC(2026,11,13)/1000, speed = 1.8, radius = 6371000;
export function voyage(seconds,focused = false,sideBowl = false) {
  const distance=(seconds-epoch)*speed, angle=(distance/radius)%(2*Math.PI);
  const latitude=Math.asin(.5*Math.sin(angle));
  return {latitude:latitude*180/Math.PI, longitude:Math.atan2(Math.sqrt(.75)*Math.sin(angle),Math.cos(angle))*180/Math.PI,
    heading:Math.atan2(Math.sqrt(.75),.5*Math.cos(angle))*180/Math.PI, speed,
    offset:distance%(20*Math.PI), crestOffset:distance%32, ...adrift(seconds-epoch,focused,sideBowl)};
}
const RAD=Math.PI/180;
const FLOOD_AT = 9;
// Successive breakers sweep the whole compass, independently of the
// route. Keep each front fixed in sea space while the tub turns under it.
const bearingStep = -Math.PI*(3-Math.sqrt(5));
const incoming = cycle => (cycle*bearingStep)%(2*Math.PI);
export const WASH_AT = 10;
export const FULL_AT = 12, DRAIN_AT = FULL_AT + 30, WASH_END = 58;
export const SEA_PERIOD = WASH_END + 150 - FLOOD_AT;
// The mat changes at the drain bell. The same picture stays on it as
// the sea clock wraps and the next wave closes the shutters.
export function matCountdown({cycle, age}) {
  const before = age < DRAIN_AT;
  return { round: before ? cycle - 1 : cycle, left: DRAIN_AT - age + (before ? 0 : SEA_PERIOD) };
}
// The pool clock counts whole seconds of full depth. `beat` is how far the
// present second has run: the speaker beeps at 0, and its digits dim to 1.
export function poolBeat(age) {
  if (!(age >= FULL_AT) || age >= DRAIN_AT) return null;
  const left = DRAIN_AT - age, second = Math.ceil(left);
  return {left:second, beat:second-left};
}
// The next crest is already offshore while the deck clock is still dry.
export const APPROACH = 24;
export const oilWave = cycle => (cycle % 4 + 4) % 4 === 2;
export function incomingWave(wash) {
  if (wash.age < SEA_PERIOD - APPROACH) return wash;
  return {age:wash.age-SEA_PERIOD, cycle:wash.cycle+1, angle:wash.angle+bearingStep};
}
// The last, largest meteor launches a pair of rings. Keep its landing
// on the voyage clock so physics, playback and the sky use one origin.
const showersPerCycle = 2;
const showerInterval = (SEA_PERIOD - APPROACH - WASH_END) / showersPerCycle;
function meteorPass({cycle,age}) {
  if (age < WASH_END || age >= SEA_PERIOD - APPROACH) return;
  const slot = Math.floor((age - WASH_END) / showerInterval);
  const id = cycle * showersPerCycle + slot;
  const t = age - WASH_END - slot * showerInterval - 12 - 5 * Math.sin(id * 3.83);
  const dt = t - 3.35;
  if (t < -3 || dt >= 8.5) return;
  const bearing = -id * bearingStep, dx = Math.sin(bearing), dz = Math.cos(bearing);
  return {id,t,dx,dz,dt,x:29*dx+4*dz,z:29*dz-4*dx};
}

// Two compact crests, 1.4 seconds apart. The derivative drives the
// ocean normals and the downhill acceleration of a board on the water.
const impactHeight=7, ringSpacing=10.5, ringWidth=4.5;
function impactWave(surge,x,z,out) {
  const u=x-surge.x, v=z-surge.z, r=Math.sqrt(u*u+v*v);
  let d=r-surge.dt*7.5, gain=1;
  if (d < -ringSpacing/2) { d+=ringSpacing; gain=.52; }
  if (Math.abs(d)>=ringWidth) return 0;
  const band=1-d*d/(ringWidth*ringWidth);
  const scale=gain*smooth(surge.dt/.75)*smooth((8.5-surge.dt)/1.4);
  if (out && r>0) {
    const slope=-4*impactHeight*d*scale*band/(ringWidth*ringWidth*r);
    out.dx+=u*slope;
    out.dz+=v*slope;
    out.crest+=.88*band*band*scale;
  }
  return scale*band*band;
}

// The rail breaks the swell into a short, shallow wash across the marble.
export function impactDepth(surge,x,z) {
  const wave=impactWave(surge,x,z);
  if (!wave) return 0;
  const near=(x*surge.x+z*surge.z)/(WALK.outer*Math.hypot(surge.x,surge.z));
  return wave*(.88+2.1*Math.max(0,near)**4);
}

export const DYE_AT = FULL_AT + .15, DYE_X = 10.3;
const retained = age => smooth((WASH_END-age)/(WASH_END-DRAIN_AT));
// Once the front has crossed the court, hold a pool until the drain catches up.
export const bowlLevel = age => 2.55*smooth((age-FLOOD_AT)/(FULL_AT-FLOOD_AT))*retained(age);
export const washRadius = age => WALK.outer * Math.min(1,Math.max(0,(WASH_END-age)/8))**.78;
export const drainStrength = age => smooth((age-DRAIN_AT)/5)*smooth((WASH_END-age)/2);
// The iris closes as the incoming sheet reaches the mat. Draining
// uncovers it again, and it stays open across the voyage clock's wrap.
const core = BOWL_TRAMPOLINE.half;
export const DRAIN_RADIUS = core + BOWL_TRAMPOLINE.ring / 2;
export const matOpening = age => age < DRAIN_AT
  ? smooth((arrival(0)-age)/.65) : smooth((age-DRAIN_AT)/1.25);
// The counter uncovers the trampoline first. At peak flow the cloth itself
// draws back for the last eleven seconds of the drain. Only entry is timed.
export const SKYLIGHT = Object.freeze({
  start:DRAIN_AT+5, rim:core-BOWL_TRAMPOLINE.springs,
  radius:7.8, level:-.34, ceiling:-.46, bottom:-4.6,
});
export const skylightRadius = wash => wash.pool ? 0 :
  SKYLIGHT.rim*smooth(Math.min(wash.age-SKYLIGHT.start, WASH_END-wash.age));
export const belowSkylight = (wash,x,y,z) => !wash.pool && y<0 && y>=SKYLIGHT.bottom &&
  x*x+z*z < SKYLIGHT.radius**2 && matOpening(wash.age)===1;
// Draw down the centre all the way to the slotted rim. Beyond the
// funnel, keep the shallower vortex that drives the rotating current.
const head = (level, flow) => Math.min(.32, level*.16)*flow*flow;
// The share of the pool left standing at a radius once the mat opens.
export const drainShare = (age, r) => age <= DRAIN_AT ? 1
  : 1 - matOpening(age)*(1-smooth((r-DRAIN_RADIUS)/2.15));
// `lean` is the height the tilted pool adds at this point (poolLean).
export function drainSurface(age, r, lean = 0) {
  const level = bowlLevel(age);
  if (age <= DRAIN_AT) return level + lean;
  const pool = level + lean - head(level, drainStrength(age))/(1 + r*r/(core*core));
  return pool * drainShare(age, r);
}

// The pool settles to the world's gravity, not to the deck: its surface
// is the sea's level plane seen from the tilted bowl. The water arrives
// a moment after the deck moves, so it is the plane of POOL_LAG ago.
// A plane through the centre adds as much as it takes away over any
// disc about the centre, so the bowl holds the same water at any tilt.
// It may not stand above the lip, nor leave the court dry at its edge.
export const POOL_LAG = .35;
export function poolSlope(up, rates, age) {
  const level = bowlLevel(age);
  if (!level) return [0,0];
  const x = -(up[0]-POOL_LAG*rates[0])/up[1], z = -(up[2]-POOL_LAG*rates[2])/up[1];
  const limit = Math.min(drainSurface(age,BOWL_COURT)/BOWL_COURT, (WALK.y-level)/WALK.inner);
  const steep = Math.hypot(x,z), k = steep > limit ? Math.max(0,limit)/steep : 1;
  return [x*k, z*k];
}
// The focused bowl drains on the pool clock, like the open one. A last
// roll late in the tide tips the empty hull before the next breaker.
// Make the hull pivot about the low waterline. Leaving the centre fixed
// would drive the low bank several metres through the surrounding sea.
export const TIP_AT = SEA_PERIOD - 33, TIP_PEAK = SEA_PERIOD - 19;
function heelAt(age) {
  const returning = age >= TIP_PEAK;
  const span = returning ? 11 : TIP_PEAK - TIP_AT;
  const t = returning ? (SEA_PERIOD-4-age)/span : (age-TIP_AT)/span;
  if (t <= 0) return [0,0,0];
  if (t >= 1) return [1,0,0];
  // Quintic easing joins the physical pose with continuous speed and force.
  return [t*t*t*(10+t*(6*t-15)), (returning?-1:1)*30*t*t*(1-t)**2/span,
    60*t*(1-t)*(1-2*t)/(span*span)];
}

function swimPool(wash,up,rates,heel) {
  const {age} = wash;
  const fill = smooth((age-FLOOD_AT)/(FULL_AT-FLOOD_AT));
  const x = -(up[0]-POOL_LAG*rates[0])/up[1], z = -(up[2]-POOL_LAG*rates[2])/up[1];
  const steep = Math.hypot(x,z), speed = 1.3*Math.tanh(10*steep) + 5.6*heel;
  const ux = x/(steep||1), uz = z/(steep||1);
  // Leave running head for a crest to clear the lip. Once the low side
  // overtops, the high bank emerges and progressively less fits inside.
  const level = Math.min(3.78*fill, WALK.y+.38+.85*heel-WALK.inner*steep)*retained(age);
  // The last shallow water still covers the court, and leaves it level.
  const lean = Math.min(1, Math.max(0,level)/BOWL_COURT/(steep||1));
  wash.slope = [x*lean,z*lean];
  wash.pool = {heel,level,ux,uz,flow:{x:speed*ux,z:speed*uz},
    dry:age<4.55 || age>=WASH_END};
}

// One surface shared by swimmers, tyres, wakes, the lens and both renderers.
// On the walk the head becomes a thin moving sheet.
export function swimSurface(wash,x,z,r,h) {
  const {pool,age,angle,slope} = wash;
  if (pool.dry) return h-.06;
  const plane = pool.level + (slope[0]*x+slope[1]*z)*Math.min(1,WALK.inner/(r||1));
  let y = plane - head(pool.level, drainStrength(age))/(1+r*r/(core*core));
  if (r>WALK.inner && plane>WALK.y) {
    const run = smooth((r-WALK.inner)/(WALK.outer-WALK.inner));
    y = WALK.y+(plane-WALK.y)*(1-.76*run);
  }
  if (age<13) return frontHeight(age,x*Math.sin(angle)+z*Math.cos(angle),h,y);
  return y;
}

export function poolCurrent(wash,x,z) {
  const drain = drainCurrent(wash,x,z);
  if (!wash.pool || !Number.isFinite(bowlSurface(wash,x,z))) return drain;
  const {flow} = wash.pool;
  return drain ? {x:flow.x+drain.x, z:flow.z+drain.z} : flow;
}

// Every reader takes the wash of a course. A bare age is a level pool,
// for a caller with a clock and no deck under it.
const ageOf = wash => wash.age ?? wash;
// The height the lean adds at a point of the pool. None past the lip.
export const poolLean = (wash, x, z) => wash.slope && x*x+z*z < WALK.inner*WALK.inner
  ? wash.slope[0]*x + wash.slope[1]*z : 0;

// Water retained above the marble. The outer sea never leaks up through
// dry deck, even when a swell passes the rim.
export function bowlSurface(wash, x, z) {
  if (wash.pool) {
    const r = Math.hypot(x,z);
    if (r >= WALK.outer || wash.pool.dry) return -Infinity;
    const h = r >= WALK.inner ? WALK.y : bowlHeight(x,z,WALK.inner);
    const y = swimSurface(wash,x,z,r,h);
    return y > h ? y : -Infinity;
  }
  const age = ageOf(wash);
  if (!bowlLevel(age)) return -Infinity;
  const r = Math.hypot(x,z);
  if (r >= WALK.inner || r >= washRadius(age)) return -Infinity;
  const y = drainSurface(age, r, poolLean(wash,x,z));
  return y > bowlHeight(x,z,WALK.inner) ? y : -Infinity;
}

// Before the basin fills, a shallow sheet travels down the bank. Use
// the same leading edge for feet and the visible wash.
export const arrival = along => 4.55 + (WALK.outer-along)/6.1;
// Burning oil rides only the lip. The water behind it is safe.
export const oilFront = t => WALK.outer - (t - 4.97)*6.1;
export function oilContact({age,angle,cycle},x,z) {
  if (age<4.7 || age>10.7 || !oilWave(cycle) || Math.hypot(x,z)>WALK.outer) return false;
  return Math.abs(x*Math.sin(angle)+z*Math.cos(angle)-oilFront(age)) < .85;
}
export function frontHeight(t, along, h, fill) {
  const age = t-arrival(along);
  const wet = smooth(age/.48);
  const crest = .83*Math.exp(-((age-.42)**2)/.13);
  const spill = 3.1*Math.exp(-((t-5.55)**2)/1.7)*Math.max(0,along/WALK.outer)**3;
  const film = (h+.34/(1+h))*(1-smooth((t-10)/3));
  return wet*(Math.max(fill,film)+crest+spill)+(1-wet)*(h-.075);
}

// Float a screen just into the surface. A solid build anchors at this
// height when it is placed so its collision boxes stay still as the ship rolls.
export function bowlBuildHeight(course,x,z) {
  const bed = Math.hypot(x,z) >= WALK.inner ? WALK.y : bowlHeight(x,z,WALK.inner);
  return Math.max(bed,deckWaterLevel(course,x,z)-.15);
}

export function deckWaterLevel(course,x,z) {
  if (course.flat) return -Infinity;
  if (course.wash.pool) return bowlSurface(course.wash,x,z);
  const {age,angle} = course.wash;
  if (course.surge) {
    const r=Math.hypot(x,z);
    if (r>=WALK.outer) return -Infinity;
    const depth=impactDepth(course.surge,x,z);
    if (!depth) return -Infinity;
    return (r>WALK.inner ? WALK.y : bowlHeight(x,z,WALK.inner))+depth;
  }
  const fill = bowlSurface(course.wash,x,z);
  if (age < 4 || age >= 13) return fill;
  const r = Math.hypot(x,z);
  if (r >= WALK.outer) return -Infinity;
  const bed = r > WALK.inner ? WALK.y : bowlHeight(x,z,WALK.inner);
  // The pool leans as it fills. The sheet on the walk does not.
  const y = frontHeight(age,x*Math.sin(angle)+z*Math.cos(angle),bed,bowlLevel(age)+poolLean(course.wash,x,z));
  return y > bed ? y : -Infinity;
}

// A loose deck floats with its wheels just below the surface.
export const boardWaterline = (wash,x,z) => bowlSurface(wash,x,z) - .08;

export function drainCurrent(wash,x,z) {
  const age = ageOf(wash), flow = drainStrength(age);
  if (!flow || !Number.isFinite(bowlSurface(wash,x,z))) return null;
  const r = Math.hypot(x,z);
  // Converging flow accelerates toward the outlet, then turns downward
  // inside the grate. Neither component is singular at the centre.
  // Preserve the radial travel of the original 20-second drawdown.
  const pull = flow*(20/(WASH_END-DRAIN_AT))*(.28 + 1.25/(1+.48*r*r))/Math.max(.44,r);
  const turn = Math.sqrt(2*9.81*head(wash.pool?.level ?? bowlLevel(age),flow))*core/(core*core+r*r);
  return {x:-pull*x-turn*z, z:-pull*z+turn*x, turn};
}
export function tide(seconds) {
  const t = seconds - epoch, cycle = Math.floor(t / SEA_PERIOD);
  return { cycle, age: t - cycle * SEA_PERIOD };
}

// Height in metres, period in seconds, direction and crest sharpening.
// Deep water dispersion sets the wavelength.
const swells = [
  [.77,11,.28,.08], [.46,7.3,1.96,.12], [.82,5.2,-.39,.28],
  [.48,3.95,.81,.29], [.29,3.16,-1.28,.31], [.18,2.56,.18,.32],
].map(([height,period,bearing,sharp]) => {
  const w=2*Math.PI/period;
  return {w,k:w*w/9.81,height,sharp,x:Math.sin(bearing),z:Math.cos(bearing)};
});

// The tub's cross-section from the walkway's outer edge down and in to the keel: [radius, height, colour of the band below].
const tub=[[16.4,3.88,0x6d6a68],[16.25,2.3,0x625f5e],[15.5,.4,0x595757],[14.65,-.75,0x983e32],[14.1,-1.5,0x373e46],[13.3,-2.75,0x303943],[12.6,-3.45,0x30343c],[10.4,-4.7,0x34363c],[0,-5.1,0]];
// Intersect the same flared profile the renderer draws.
export function hullRadius(y) {
  if(y>=tub[0][1]) return tub[0][0];
  for(let i=1;i<tub.length;i++) {
    const [r,h]=tub[i];
    if(y<h) continue;
    const [outer,top]=tub[i-1];
    return r+(outer-r)*(y-h)/(top-h);
  }
  return 0;
}

// A large floating body responds to displaced volume across its whole
// footprint. Two equal-area rings of columns sample the sea under the tub.
// Their upward forces act through their own lever arms, so a short wave
// under one side can roll the deck without lifting the far side as much.
const waterlineRadius=hullRadius(SHIP_SEA.level), columns=[];
for(let i=0;i<24;i++) {
  const a=i*Math.PI/12, r=waterlineRadius*(i%2 ? Math.sqrt(.75) : .5);
  const x=r*Math.sin(a), z=r*Math.cos(a);
  columns.push({x,z,draft:i%2 ? 2.25 : 3.45,
    phase:swells.map(w=>w.k*(x*w.x+z*w.z))});
}
// 🌀 What the swells do to the tub besides lifting it (2026-12-20, @jeffrey: "is the actual tilt and spin of rax bowl based on its surfing on the lower waves too? or is that faked?" … "Real Spin"). Its place and its turn were sines of the clock. Now both are bodies the sea pushes:
// - Drift. Two swells of nearly one period beat, and where their crests fall together the sea pushes harder along them: the slow drift force of a wave group. It shoves the tub about its route, against the drag of the water and a soft pull back to the route.
// - Turn. A wave under one side lifts that side, so the tub's buoyancy stands off its middle (floatAt). The same wave pushes the hull along, and a push that does not pass through the middle turns it. A breaker that strikes a tilted tub turns it the same way.
// Each is a damped body with a short memory, rebuilt at any tick from a fixed stretch of the past with nothing carried over, so the server, a late joiner and a replay hold one pose (as floatAt does). A pull back to the route is what makes that memory short. The steady slow turn under it is still the clock's. The wind is not in it: each screen fetches its own weather, and the pose must be one.
const SLOW_MEAN=[0,0];
for(const w of swells) { SLOW_MEAN[0]+=w.height*w.height*w.x; SLOW_MEAN[1]+=w.height*w.height*w.z; }
const beamOf=w=>1/(1+(w.k*waterlineRadius)**2);
// The sea at the tub's middle: `slow`, the group's drift force less its mean, and `push`, the swells' own to-and-fro force on the hull.
function seaPush(t,px,pz,out) {
  let ec=0,es=0,bxc=0,bxs=0,bzc=0,bzs=0,fx=0,fz=0;
  for(const w of swells) {
    const phase=w.w*t+w.k*(px*w.x+(pz+t*speed)*w.z), c=w.height*Math.cos(phase), sn=w.height*Math.sin(phase);
    ec+=c; es+=sn; bxc+=c*w.x; bxs+=sn*w.x; bzc+=c*w.z; bzs+=sn*w.z;
    const f=sn*w.w*w.w*beamOf(w);
    fx+=f*w.x; fz+=f*w.z;
  }
  out.slowX=ec*bxc+es*bxs-SLOW_MEAN[0]; out.slowZ=ec*bzc+es*bzs-SLOW_MEAN[1];
  out.pushX=fx; out.pushZ=fz;
  return out;
}
const DRIFT_RATE=5, DRIFT_SPAN=40*DRIFT_RATE, DRIFT={push:.3,drag:.2,pull:.02};
const driftCache=new Map(), sea={};
function driftAt(tick) {
  if(driftCache.has(tick)) return driftCache.get(tick);
  let x=0,z=0,vx=0,vz=0;
  for(let ago=DRIFT_SPAN;ago>=0;ago--) {
    seaPush((tick-ago)/DRIFT_RATE,x,z,sea);
    vx+=(DRIFT.push*sea.slowX-DRIFT.drag*vx-DRIFT.pull*x)/DRIFT_RATE;
    vz+=(DRIFT.push*sea.slowZ-DRIFT.drag*vz-DRIFT.pull*z)/DRIFT_RATE;
    x+=vx/DRIFT_RATE; z+=vz/DRIFT_RATE;
  }
  const at=[x,z];
  if(driftCache.size>=1024) driftCache.delete(driftCache.keys().next().value);
  driftCache.set(tick,at);
  return at;
}
function passage(t) {
  const tick=Math.floor(t*DRIFT_RATE), f=t*DRIFT_RATE-tick, a=driftAt(tick), b=driftAt(tick+1);
  let x=a[0]+f*(b[0]-a[0]), z=a[1]+f*(b[1]-a[1]);
  // The horizontal component of wave orbital motion leads the lift by
  // a quarter cycle. Only long swells carry the full beam sideways.
  for(const w of swells) {
    const surge=w.height*Math.sin((w.w+w.k*w.z*speed)*t)*beamOf(w);
    x+=w.x*surge; z+=w.z*surge;
  }
  const {age,cycle}=tide(t+epoch), bearing=incoming(cycle);
  const shove=1.55*Math.exp(-((age-6.5)**2)/6)*smooth(age/2);
  x-=shove*Math.sin(bearing);
  z-=shove*Math.cos(bearing);
  return [x,z];
}
const rate=15, pressureCache=new Map(), motionCache=new Map();
function pressure(tick) {
  if(pressureCache.has(tick)) return pressureCache.get(tick);
  const t=tick/rate, [x,z]=passage(t);
  const phases=swells.map(w=>w.w*t+w.k*(x*w.x+(z+t*speed)*w.z));
  const heights=[];
  for(const col of columns) {
    let height=0;
    for(let i=0;i<swells.length;i++) {
      const w=swells[i], c=Math.cos(phases[i]+col.phase[i]);
      height+=w.height*(c+w.sharp*(c*c-.5));
    }
    heights.push(height);
  }
  const {age,cycle}=tide(t+epoch), bearing=incoming(cycle);
  // The steep breaker lifts the side it strikes. The water retained
  // on deck then weighs down the tub until it drains.
  const impact=Math.exp(-((age-4.83)**2)/.85);
  const load=smooth((age-5)/2)*retained(age);
  const tilt=.119*impact-.012*load;
  // (For the turn: the swells' push on the hull here, and the breaker's, which runs with its front.)
  seaPush(t,x,z,sea);
  const sample={heights,impact,load,tiltX:tilt*Math.sin(bearing),tiltZ:tilt*Math.cos(bearing),
    pushX:sea.pushX-YAW.breaker*impact*Math.sin(bearing),pushZ:sea.pushZ-YAW.breaker*impact*Math.cos(bearing)};
  if(pressureCache.size>=2048) pressureCache.delete(pressureCache.keys().next().value);
  pressureCache.set(tick,sample);
  return sample;
}
// Reconstruct a short damped history at a shared tick. A new viewer, the
// server and a replay all obtain the same pose, including during a breaker.
function floatAt(tick) {
  if(motionCache.has(tick)) return motionCache.get(tick);
  let lift=0,sx=0,sz=0,vy=0,vx=0,vz=0,cx=0,cz=0;
  for(let ago=120;ago>=0;ago--) {
    const {heights,impact,load,tiltX,tiltZ}=pressure(tick-ago);
    let force=0, mx=0,mz=0;
    for(let i=0;i<columns.length;i++) {
      const {x,z,draft}=columns[i];
      // A column clear of the water can lose only its own buoyancy.
      const depth=Math.max(-draft,heights[i]-lift-sx*x-sz*z);
      force+=depth; mx+=x*depth; mz+=z*depth;
    }
    const torque=4/(columns.length*waterlineRadius*waterlineRadius);
    vy+=(3.25*(force/columns.length+1.08*impact-.38*load)-2.12*vy)/rate;
    vx+=(4.7*(mx*torque+tiltX)-2.18*vx)/rate;
    vz+=(4.7*(mz*torque+tiltZ)-2.18*vz)/rate;
    lift+=vy/rate; sx+=vx/rate; sz+=vz/rate;
    // Where the buoyancy stands off the middle, as a share of the beam.
    cx=mx*torque; cz=mz*torque;
  }
  const pose={lift,sx,sz,vy,vx,vz,cx,cz};
  if(motionCache.size>=2048) motionCache.delete(motionCache.keys().next().value);
  motionCache.set(tick,pose);
  return pose;
}
// The turn the sea has put on the tub, in degrees from its steady course, and how fast it is turning.
const YAW={span:40*rate,gain:80,breaker:2,drag:.22,pull:.022,steady:.595};
const turnCache=new Map();
function turnAt(tick) {
  if(turnCache.has(tick)) return turnCache.get(tick);
  let angle=0,spin=0;
  for(let ago=YAW.span;ago>=0;ago--) {
    const k=tick-ago, {cx,cz}=floatAt(k), {pushX,pushZ}=pressure(k);
    spin+=(YAW.gain*(cx*pushZ-cz*pushX)-YAW.drag*spin-YAW.pull*angle)/rate;
    angle+=spin/rate;
  }
  if(turnCache.size>=64) turnCache.delete(turnCache.keys().next().value);
  turnCache.set(tick,angle);
  return angle;
}
// 🧊 The sea round the holiday bowl is ice (2026-12-24, @jeffrey: "can the
// waves outside the bowl be frozen"): its swells stand as they were at one
// moment, and the raft is held level and still in them.
const FROZEN=431.5, HELD=Object.freeze({lift:0,sx:0,sz:0,vy:0,vx:0,vz:0});
// 🧊 With the bowl put away (world.mjs ICE_BOWL) the ice is raised to the origin's own ground and is flat there. The frozen swells rise far off, from CALM metres out to ROUGH.
const LEVEL=Object.freeze({...HELD,lift:SHIP_SEA.level}), CALM=128, ROUGH=230;
export const swellShare=(course,x,z)=>course.flat ? smooth((Math.hypot(x,z)-CALM)/(ROUGH-CALM)) : 1;
function adrift(clock,focused,sideBowl) {
  const flat=focused==='ice', holiday=flat || focused==='holiday', held=flat ? LEVEL : HELD, t=holiday ? FROZEN : clock;
  const drift=passage(t), wash=tide(clock+epoch), bearing=incoming(wash.cycle);
  // 🎄 No wave comes over a bowl with snow lying in it: its clock stands at the first dry second.
  // (And the holiday's mast has ribbons: maypole.mjs. The empty ice has no mast: 2026-12-29, @jeffrey: "remove times tower and the maypole from rax origin".)
  if (holiday) { wash.age=WASH_END+1; if (!flat) wash.maypole=true; }
  const tick=Math.floor(t*rate), f=t*rate-tick;
  const turned=turnAt(tick), spin=(((t*YAW.steady+turned+f*(turnAt(tick+1)-turned))%360)+360)%360;
  wash.angle=bearing-spin*RAD;
  const angle=spin*RAD, ca=Math.cos(angle), sa=Math.sin(angle);
  const waves=swells.map(({w,k,x,z,height,sharp})=>{
    const phase=w*t+k*(x*drift[0]+z*(t*speed+drift[1]));
    return {phase:phase%(2*Math.PI), kx:k*(x*ca-z*sa), kz:k*(z*ca+x*sa),height,sharp,k};
  });
  const a=holiday ? held : floatAt(tick), b=holiday ? held : floatAt(tick+1);
  const [heel,rollRate,rollAccel] = focused === true ? heelAt(wash.age) : [0,0,0];
  const low = incoming(wash.cycle+1), hx = -.92*Math.sin(low), hz = -.92*Math.cos(low);
  const lift=a.lift+f*(b.lift-a.lift)+12.6*heel;
  const sx=a.sx+f*(b.sx-a.sx)+hx*heel, sz=a.sz+f*(b.sz-a.sz)+hz*heel;
  const pitch=Math.atan(sz), roll=-Math.atan(sx), yaw=-spin*RAD;
  const c=Math.cos(yaw), s=Math.sin(yaw), cp=Math.cos(pitch), sp=Math.sin(pitch), cr=Math.cos(roll), sr=Math.sin(roll);
  // Columns of the sea-to-deck rotation, in the renderer's Y-X-Z order.
  const right=[c*cr+s*sp*sr,cp*sr,-s*cr+c*sp*sr];
  const up=[-c*sr+s*sp*cr,cp*cr,s*sr+c*sp*cr];
  const forward=[s*cp,-sp,c*cp];
  // A wide shot tracks the route while the vessel drifts within the frame.
  const sway=[drift[0]*ca-drift[1]*sa,drift[1]*ca+drift[0]*sa];
  const rx=a.vx+f*(b.vx-a.vx)+hx*rollRate, rz=a.vz+f*(b.vz-a.vz)+hz*rollRate;
  const rates=[rx*ca-rz*sa,a.vy+f*(b.vy-a.vy)+12.6*rollRate,rz*ca+rx*sa];
  // How fast those rates are changing: the tub's own acceleration over this step of its float (deckFeel, below).
  const ax=(b.vx-a.vx)*rate+hx*rollAccel, az=(b.vz-a.vz)*rate+hz*rollAccel;
  const accel=[ax*ca-az*sa,(b.vy-a.vy)*rate+12.6*rollAccel,az*ca+ax*sa];
  if (focused === true || (holiday && !flat)) swimPool(wash,up,rates,heel);
  else wash.slope=poolSlope(up,rates,wash.age);
  const meteor=meteorPass(wash);
  const surge=meteor && meteor.dt>=0 ? meteor : undefined;
  return {...(holiday && {iced:true}),...(flat && {flat:true}),meteor,surge,spin,drift,sway,heave:-lift,trampHeave:sideBowl && !focused ? trampHeave(waves) : null,pitch,roll,right,up,forward,wash,waves,rates,accel,
    ripples:[drift[0]+(t*.55)%(20*Math.PI),drift[1]+(t*(speed+1.25))%(20*Math.PI)]};
}

// 🛹 What a body on the deck feels of the deck's own motion (2026-12-20, @jeffrey: "i want the hull and water etc to really be really simmed / that would make stuff like using the skateboard and jumping etc very interesting"). The court is drawn level and everything on it is reckoned in its own metres, so a body in the air fell straight down the deck's own y whatever the sea was doing. Now it falls the way the world's down points from a tilted deck, and weighs what a deck that is rising or dropping away makes it weigh.
// `DECK_FEEL` is the one strength of all of it: 0 is the level, steady deck it was, 1 the sea's own. It scales the pull on a body in the air (world.mjs move) and on a skateboard's wheels and line (skateboard.mjs skateDrive).
export const DECK_FEEL = 1;
// The game's gravity is 28 m/s², its swells are in real metres: the deck's rise is weighed against the Earth's 9.81, so a deck dropping away at 1 m/s² takes a tenth of a body's weight, as it would at sea.
const EARTH = 9.81;
// In shares of the room's own gravity at a place on the deck: `x` and `z`, the pull along the court toward its low side; `y`, the weight straight into it (1 on a level, steady deck).
// The rise is the tub's heave and, out from the middle, what its rolling adds there (seaLegs, below). The pose is the clock's alone, so the server and every screen get one answer.
export function deckFeel(course, x, z) {
  const [ux,uy,uz]=course.up, [ax,ay,az]=course.accel;
  const weight=Math.max(0,1+(ay+x*ax+z*az)/EARTH);
  return {x:-DECK_FEEL*weight*ux, y:1+DECK_FEEL*(weight*uy-1), z:-DECK_FEEL*weight*uz};
}

// World up in the rider's frame, leading the tilt slightly so the body
// can brace before the deck reaches the top of its travel. The two ends
// of a pitching boat move vertically in opposite directions.
export function seaLegs(course,p) {
  const [rx,vy,rz]=course.rates, [ux,,uz]=course.up;
  const yaw=p.yaw*RAD, c=Math.cos(yaw), s=Math.sin(yaw);
  const rise=vy+p.x*rx+p.z*rz, height=-course.heave+p.x*ux+p.z*uz;
  const x=ux+.23*rx, z=uz+.23*rz;
  const fore=.14*Math.tanh((s*x+c*z)/.14), across=.14*Math.tanh((s*z-c*x)/.14);
  const brace=Math.tanh(6*Math.hypot(x,z)+.35*Math.abs(rise));
  const sink=.036+.068*Math.tanh(.42*height+.72*rise)+.035*brace;
  return {fore,across,brace,sink};
}
export const bowBearing = course => ((course.heading+course.spin)%360+360)%360;
export function fromDeck(course, v) {
  const {right,up,forward}=course, a=-course.heading*RAD, c=Math.cos(a), s=Math.sin(a);
  const x=v.x*c+v.z*s, z=v.z*c-v.x*s;
  const component=i=>right[i]*x+up[i]*v.y+forward[i]*z;
  return {...v,x:component(0),y:component(1),z:component(2)};
}
export function skyFrame(course) {
  const n=fromDeck(course,{x:0,y:0,z:1}), e=fromDeck(course,{x:1,y:0,z:0});
  return {yaw:Math.atan2(n.x,n.z),pitch:-Math.asin(n.y),roll:Math.atan2(e.y,course.up[1])};
}
// The middle column of the fire on the water, in sea coordinates.
export const FIRE_NORTH=486;
export function seaPoint({right,forward,up,drift,heave},east,north,height=0) {
  const x=east-drift[0], z=north-drift[1];
  return {x:right[0]*x+forward[0]*z+up[0]*height,
    y:SHIP_SEA.level+heave+right[1]*x+forward[1]*z+up[1]*height,
    z:right[2]*x+forward[2]*z+up[2]*height};
}

export function seaLevel({up,heave},x,z) {
  return SHIP_SEA.level+heave-(x*up[0]+z*up[2])/up[1];
}
const smooth = x => {
  const t=Math.min(1,Math.max(0,x));
  return t*t*(3-2*t);
};
// Polar cross section shared by the wave mesh and swimmer buoyancy.
export function breaker(t,a) {
  const crest=WALK.outer+(5-t)*6+3*(1-Math.cos(a))+.45*Math.sin(7*a+t);
  const height=(14.8+.85*Math.cos(19*a+3*t))*(.42+.58*Math.cos(a)**2)*smooth((1.48-Math.abs(a))/.45)*smooth((t+APPROACH)/4)*smooth((8-t)/2);
  return {crest,height};
}
export function breakerRise({crest,height},r) {
  const band=(r-crest)/(r<crest?3.7:8.5);
  return height*Math.exp(-band*band)-.4;
}
// Height and analytic gradient in the rotating, heaving deck frame.
// The second harmonic concentrates the top of each swell. Filter short
// wavelengths only on the coarse rings of the distant render mesh.
export function openWater(course,x,z,out=null,spacing=0) {
  return waveHeight(course,x,z,out,spacing,null);
}
function waveHeight(course,x,z,out,spacing,filtered) {
  let y=seaLevel(course,x,z), dx=-course.up[0]/course.up[1], dz=-course.up[2]/course.up[1], crest=0;
  const share=swellShare(course,x,z);
  if (!share) { if (out) { out.dx=dx; out.dz=dz; out.crest=0; } return y; }
  for (let i=0;i<course.waves.length;i++) {
    const w=course.waves[i];
    const h=share*(filtered ? filtered[i] : w.height*(spacing ? 1-smooth((w.k*spacing-.9)/1.6) : 1));
    if (!h) continue;
    const phase=w.phase+x*w.kx+z*w.kz, c=Math.cos(phase);
    y+=h*(c+w.sharp*(c*c-.5));
    if (out) {
      const slope=-h*Math.sin(phase)*(1+2*w.sharp*c);
      dx+=w.kx*slope; dz+=w.kz*slope;
      crest+=h*w.k*c;
    }
  }
  if (out) { out.dx=dx; out.dz=dz; out.crest=crest; }
  if (course.surge) y+=impactHeight*impactWave(course.surge,x,z,out);
  return y;
}
// Hear the swell against the closest part of the hull, then the
// water at the listener when swimming. The bowl shields the centre.
export function surfAt(course,{x,y,z}) {
  const r=Math.hypot(x,z);
  const u=r<16 ? x*16/Math.max(3,r) : x, v=r<16 ? z*16/Math.max(3,r) : z;
  // Above the deck, hear each crest as it reaches the listener's feet.
  const onDeck=course.surge && y>=0 && r<WALK.outer;
  const height=openWater(onDeck ? {...course,surge:undefined} : course,u,v)-seaLevel(course,u,v);
  const exposure=(.28+.72*smooth(r/16))*(1-smooth((y-5)/38));
  const surf=exposure*(.18+.82*smooth(.5+height*.26));
  return onDeck ? Math.max(surf,impactWave(course.surge,x,z)*(1-smooth((y-5)/12))) : surf;
}
// The solver uses deck coordinates. Water slips aft past the moving
// vessel, with less relative flow in the shelter of the hull.
export function seaCurrent(course,x,z) {
  let gap=Math.hypot(x,z)-waterlineRadius;
  if (course.trampHeave != null)
    gap=Math.min(gap,Math.hypot(x-TRAMP_BOWL.x,z-TRAMP_BOWL.z)-TRAMP_BOWL.outer);
  const heading=course.spin*RAD, slip=course.speed*smooth(gap/23);
  return {x:Math.sin(heading)*slip,z:-Math.cos(heading)*slip};
}
export function waterSurface(course,x,z,y=0) {
  if (course.flat) return openWater(course,x,z);
  // Displace water only when a second hull is actually present.
  if (y>0 && course.trampHeave != null && inTrampBowl(x,z)) return -Infinity;
  const r=Math.hypot(x,z);
  if (belowSkylight(course.wash,x,y,z) || r<skylightRadius(course.wash)) return SKYLIGHT.level;
  if(y>=0 && course.wash.pool && r<WALK.outer) return bowlSurface(course.wash,x,z);
  if(y>=0 && r<(course.surge ? WALK.outer : WALK.inner)) {
    const level=deckWaterLevel(course,x,z);
    if(Number.isFinite(level)) return level;
  }
  if(r<13) return seaLevel(course,x,z);
  let level=openWater(course,x,z);
  const {age:t,angle}=incomingWave(course.wash);
  if(t<8 && r>=WALK.outer) {
    const a=Math.atan2(x,z)-angle;
    const wave=breaker(t,Math.atan2(Math.sin(a),Math.cos(a)));
    level+=Math.max(0,breakerRise(wave,r));
  }
  // The same displaced surface that is visible between the two hulls
  // determines when a rider enters the water.
  return y>0 && r>=WALK.outer ? trampWater(x,z,trampFloor(course),level) : level;
}
// Outside the rail a drone can keep the horizon level. Rotate its basis
// from deck up toward sea up without changing its compass heading.
function weightedUp(course,weight) {
  const [x,y,z]=course.up, l=Math.hypot(x*weight,1+(y-1)*weight,z*weight);
  return [x*weight/l,(1+(y-1)*weight)/l,z*weight/l];
}
export function stabilize(camera,course,weight) {
  const [a,b,c]=weightedUp(course,weight);
  for(const key of ['right','up','forward']) {
    const [u,v,w]=camera[key], dot=a*u+c*w, k=v-dot/(1+b);
    camera[key]=[u+a*k,b*v-dot,w+c*k];
  }
}
// Rotate the camera position about the waterline just like its basis.
// Otherwise a pitching deck swings the horizon around the lens, while
// a point on the hull stays locked to the middle of the screen.
export function seaEye(course,eye,weight) {
  const [a,b,c]=weightedUp(course,weight);
  const u=eye.x-course.sway[0]*weight, w=eye.z-course.sway[1]*weight, v=eye.y-SHIP_SEA.level;
  const dot=a*u+c*w, k=v-dot/(1+b);
  return {...eye,x:u+a*k,y:SHIP_SEA.level+course.heave*weight+b*v-dot,z:w+c*k};
}
export function seaFrame(course,eye) {
  const {right,up,forward,drift,crestOffset}=course;
  const vector=([x,y,z])=>[right,up,forward].map(axis=>axis[0]*x+axis[1]*y+axis[2]*z);
  const level=SHIP_SEA.level+course.heave;
  const [ex,ey,ez]=vector([eye.x,(eye.y ?? 0)-level,eye.z]);
  const wx=ex+drift[0], wz=ez+drift[1]+crestOffset;
  const tx=Math.round(wx/160)*160, tz=Math.floor(wz/32)*32;
  const point=(x,z)=>[0,1,2].map(i=>right[i]*x+forward[i]*z+(i===1?level:0));
  const tiles=[tx-160,tx,tx+160].map(x=>point(x-drift[0],tz-drift[1]-crestOffset));
  return {yaw:-course.spin*RAD,vector,water:[wx,wz+course.offset-crestOffset],height:ey,tiles};
}

// 🛟 The bowl is its own raft (2026-12-12, @jeffrey: "can we remove the boat elements … i just wanted the raxbowl in water … like it itself was a raft"). There is no hull, bridge or mast: the bowl's outside runs on down from the walkway as a round tub that sits in the sea. (A stair came up out of the water on the port side until 2026-12-13, @jeffrey: "lets remove the stairs for now": a swimmer leaps out of the sea and flaps up on the wings, basement.mjs LEAP.)
const TURN=Math.PI*2, at=(angle,r)=>[Math.sin(angle)*r,Math.cos(angle)*r]; // (the rim's own angle: 0 north (+z), a quarter turn east)
const parts=[];
function plate(x,z,w,d,lo,hi,color,top=color,drawn=true) {
  parts.push({type:'box',ship:true,xMin:x-w/2,xMax:x+w/2,zMin:z-d/2,zMax:z+d/2,yMin:lo,yMax:hi,color,top,drawn});
}
// What a swimmer meets under the bowl: square posts shoulder to shoulder on the tub's circle at the waterline (a ring cannot be one box), not drawn.
const posts=96, wall=waterlineRadius, side=wall*Math.sin(Math.PI/posts)*2+.06;
for(let k=0;k<posts;k++) { const [x,z]=at(k*TURN/posts,wall); plate(x,z,side,side,-5.2,-.4,0,0,false); }
export const shipBoxes=Object.freeze(parts.flatMap(b=>[b,{...b,yMin:b.yMax-.03,platform:true}]));
export function paintShip({box,quad}) {
  for(const b of parts) if(b.drawn) box((b.xMin+b.xMax)/2,(b.yMin+b.yMax)/2,(b.zMin+b.zMax)/2,
    b.xMax-b.xMin,b.yMax-b.yMin,b.zMax-b.zMin,b.color,b.color,b.top);
  if(!quad) return;
  const sides=64;
  for(let band=0;band+1<tub.length;band++) {
    const [r0,y0,color]=tub[band], [r1,y1]=tub[band+1];
    for(let k=0;k<sides;k++) {
      const a=k*TURN/sides, b=(k+1)*TURN/sides, [ax,az]=at(a,r0), [bx,bz]=at(b,r0), [cx,cz]=at(a,r1), [dx,dz]=at(b,r1);
      quad([ax,y0,az],[cx,y1,cz],[dx,y1,dz],[bx,y0,bz],k%2?color:color+0x050505); // (seen from outside)
    }
  }
}

// Concentric rings put the resolution at the waterline. The same buffers
// are refilled for each time sample and shared by both eyes.
const oceanRadii=[0,5,9,11,12,12.7,13.3,14,14.8,15.6,16.5,17.5,18.6,20,21.5,23,24.6,26.4,
  28.4,30.6,33,35.6,38.6,42,46,50.5,55.5,61,67,74,82,92,104,119,138,161,190,230,300,460,900,2400];
// Only the drawing grid changes. Buoyancy and the physical wave field stay
// on the same clock and retain every swell on every client.
export function oceanGrid(blueprint = false, level = 0) {
  // The outline needs the displacement alone. Keep the outermost ring.
  const spokes = blueprint || level >= 3 ? 56 : level === 2 ? 84 : 112;
  const rings = blueprint ? oceanRadii.filter((_, i) => i % 2 === 0 || i === oceanRadii.length - 1) : oceanRadii;
  const count=spokes*(rings.length-1)*2;
  const vertices=new Float32Array(count*18), skin=new Float32Array(count*7);
  const rows=new Float32Array(spokes*rings.length*8);
  // Cache the polar grid and per-ring wave filters. The rotating deck
  // changes phases and directions, but never wavelengths or amplitudes.
  const directions=Array.from({length:spokes},(_,i)=>at(i*TURN/spokes,1));
  const grid=rings.map((r,j)=>{
    const spacing=Math.max(r*TURN/spokes,r-(rings[j-1] || 0));
    const heights=swells.map(w=>w.height*(1-smooth((w.k*spacing-.9)/1.6)));
    const x=new Float64Array(spokes), z=new Float64Array(spokes);
    for(let i=0;i<spokes;i++) {
      x[i]=r*directions[i][0];
      z[i]=r*directions[i][1];
    }
    return {r,x,z,heights};
  });
  // Triangles never change their connectivity. Keep the source offsets
  // and material tags across updates, including the closing seam.
  const offsets=new Uint16Array(count*3);
  let atCorner=0;
  for(let i=0;i<spokes;i++) for(let j=0;j<rings.length-1;j++) {
    const a=j*spokes+i,b=j*spokes+(i+1)%spokes;
    offsets[atCorner++]=a*8;
    offsets[atCorner++]=(a+spokes)*8;
    offsets[atCorner++]=(b+spokes)*8;
    offsets[atCorner++]=a*8;
    offsets[atCorner++]=(b+spokes)*8;
    offsets[atCorner++]=b*8;
  }
  for(let i=0;i<skin.length;i+=7) skin[i]=OCEAN_SURFACE;
  // Opposite spokes see the same wave at centre phase ± delta. Evaluate the
  // sine and cosine of delta once for the pair, including the analytic slopes.
  // Keep a ring of [height, dx, dz, crest] in the original spoke order.
  const half=spokes/2, surface=new Float64Array(4*spokes);
  const centreCos=new Float64Array(swells.length), centreSin=new Float64Array(swells.length);
  function sampleRing(course,ring,cx,cz) {
    const {up,waves}=course;
    for(let i=0;i<half;i++) {
      const x=ring.x[i], z=ring.z[i];
      let y=seaLevel(course,cx+x,cz+z), oppositeY=seaLevel(course,cx-x,cz-z);
      let dx=-up[0]/up[1], dz=-up[2]/up[1], crest=0;
      let oppositeDx=dx, oppositeDz=dz, oppositeCrest=0;
      for(let j=0;j<waves.length;j++) {
        const h=ring.heights[j];
        if(!h) continue;
        const w=waves[j], delta=x*w.kx+z*w.kz;
        const c=Math.cos(delta), s=Math.sin(delta), a=centreCos[j], b=centreSin[j];
        const cosPlus=a*c-b*s, cosMinus=a*c+b*s;
        y+=h*(cosPlus+w.sharp*(cosPlus*cosPlus-.5));
        oppositeY+=h*(cosMinus+w.sharp*(cosMinus*cosMinus-.5));
        const slope=-h*(b*c+a*s)*(1+2*w.sharp*cosPlus);
        const oppositeSlope=-h*(b*c-a*s)*(1+2*w.sharp*cosMinus);
        dx+=w.kx*slope; dz+=w.kz*slope; crest+=h*w.k*cosPlus;
        oppositeDx+=w.kx*oppositeSlope; oppositeDz+=w.kz*oppositeSlope; oppositeCrest+=h*w.k*cosMinus;
      }
      const p=i*4, q=(i+half)*4;
      surface[p]=y; surface[p+1]=dx; surface[p+2]=dz; surface[p+3]=crest;
      surface[q]=oppositeY; surface[q+1]=oppositeDx; surface[q+2]=oppositeDz; surface[q+3]=oppositeCrest;
    }
  }
  function update(course,eye,shaded=true,secondFloor) {
    const offshore=Math.hypot(eye.x,eye.z)>40;
    // The first three rings normally lie hidden in the hull. Lower
    // them past the pool floor wherever the skylight exposes it.
    const poolVisible=!offshore && !course.flat && (skylightRadius(course.wash)>0 || belowSkylight(course.wash,eye.x,eye.y,eye.z));
    const cx=offshore?Math.round(eye.x/4)*4:0, cz=offshore?Math.round(eye.z/4)*4:0;
    const c=Math.cos(course.spin*RAD),s=Math.sin(course.spin*RAD);
    const sideA=c*TRAMP_BOWL.x+s*TRAMP_BOWL.z, sideB=c*TRAMP_BOWL.z-s*TRAMP_BOWL.x;
    const sideWaterline=secondFloor==null ? 0 : trampRadius(SHIP_SEA.level-secondFloor);
    function hullFoam(a,b,rim,waterline,runup) {
      const bow=smooth(1-rim/(2.3+runup))*(.82+.24*runup+.28*b/waterline);
      if (b>=0 || b<=-75) return bow;
      const trail=Math.abs(Math.abs(a)-waterline+b*.24-.65*Math.sin(b*.62+course.ripples[1]));
      const wake=smooth(-b/6)*smooth(1+b/75)*smooth(1-trail/(2.2-b*.06));
      return Math.max(bow,.86*wake);
    }
    if(!blueprint) for(let j=0;j<course.waves.length;j++) {
      const w=course.waves[j], phase=w.phase+cx*w.kx+cz*w.kz;
      centreCos[j]=Math.cos(phase);
      centreSin[j]=Math.sin(phase);
    }
    const slope={dx:0,dz:0,crest:0};
    let index=0;
    for(const ring of grid) {
      if(!blueprint) sampleRing(course,ring,cx,cz);
      for(let i=0;i<spokes;i++) {
        const x=cx+ring.x[i],z=cz+ring.z[i], a=c*x+s*z,b=c*z-s*x;
        const radius=offshore ? Math.hypot(x,z) : ring.r;
        // Displaced water cannot poke through the dry court. Keep the
        // hidden part of the sheet inside the tub, below the stone.
        const offset=i*4;
        if (course.surge && !blueprint && radius<110) {
          slope.dx=slope.dz=slope.crest=0;
          surface[offset]+=impactHeight*impactWave(course.surge,x,z,slope);
          surface[offset+1]+=slope.dx;
          surface[offset+2]+=slope.dz;
          surface[offset+3]+=slope.crest;
        }
        if (course.flat && !blueprint) {
          const share=swellShare(course,x,z), still=seaLevel(course,x,z);
          surface[offset]=still+(surface[offset]-still)*share;
          for (let k=1;k<4;k++) surface[offset+k]*=share;
        }
        const height=blueprint ? waveHeight(course,x,z,null,0,ring.heights) : surface[offset];
        const cap = poolVisible && radius<=9 ? SKYLIGHT.bottom-.1 : course.wash.pool && radius<WALK.outer
          ? Math.min(WALK.y-.18, -.35+Math.max(0,radius-11.8)*1.7)
          : -.35+Math.max(0,radius-11.8)*1.7;
        const level=course.flat ? height : Math.min(height,cap);
        const y=secondFloor==null ? level : trampWater(x,z,secondFloor,level);
        if (blueprint) {
          rows[index]=x; rows[index+1]=y; rows[index+2]=z;
          index+=8;
          continue;
        }
        const dx=surface[offset+1], dz=surface[offset+2], crest=surface[offset+3];
        // The bow parts the water. Two trails spread astern and disperse.
        const rim=radius<21 ? Math.abs(radius-hullRadius(y)) : Infinity;
        const runup=smooth(.5+.36*(y-SHIP_SEA.level));
        const main=course.flat ? 0 : hullFoam(a,b,rim,waterlineRadius,runup);
        let side=0;
        if (sideWaterline && Math.abs(a-sideA)<37 && b-sideB<20 && b-sideB>-75) {
          const r=Math.hypot(x-TRAMP_BOWL.x,z-TRAMP_BOWL.z);
          const hull=r<20 ? trampRadius(y-secondFloor) : 0;
          side=hullFoam(a-sideA,b-sideB,hull ? Math.abs(r-hull) : Infinity,sideWaterline,runup);
        }
        const foam=Math.min(1,Math.max(main,side,smooth((crest-.16)/.24)));
        rows[index++]=x; rows[index++]=y; rows[index++]=z;
        if(shaded) {
          rows[index++]=.5+.5*dx; rows[index++]=.5+.5*dz; rows[index++]=course.iced ? -5-foam : foam;
        } else {
          const light=.42+.4*dz+.3*dx;
          rows[index++]=.04+.72*foam; rows[index++]=.17+.46*light+.53*foam; rows[index++]=.29+.45*light+.4*foam;
        }
        rows[index++]=a+course.ripples[0]; rows[index++]=b+course.ripples[1];
      }
    }
    for(let i=0,k=0,m=0;i<offsets.length;i++) {
      const o=offsets[i];
      vertices[k++]=rows[o]; vertices[k++]=rows[o+1]; vertices[k++]=rows[o+2];
      vertices[k++]=rows[o+3]; vertices[k++]=rows[o+4]; vertices[k++]=rows[o+5];
      if(i%3===0) m++;
      skin[m++]=rows[o+6]; skin[m++]=rows[o+7];
    }
    return vertices;
  }
  return {vertices,skin,update};
}

// Both renderers light the same gradient. Small ripples are filtered by
// their pixel footprint. The longer swells remain visible at the horizon.
export function oceanShader(wgsl) {
  const f=wgsl?'let':'float', v=wgsl?'let':'vec3', v3=wgsl?'vec3f':'vec3';
  const head=wgsl
    ? 'fn oceanPixel(p:vec2f, field:vec3f, eye:vec3f, up:vec3f, east:vec3f, lamp:vec3f, sky:vec4f, zenith:vec3f, origin:vec3f, footprint:f32) -> vec3f'
    : 'vec3 oceanPixel(vec2 p, vec3 field, vec3 eye, vec3 up, vec3 east, vec3 lamp, vec4 sky, vec3 zenith, vec3 origin, float footprint)';
  const v2=wgsl?'vec2f':'vec2', v4=wgsl?'vec4f':'vec4';
  // Interpolate four independent corner values. Wrap at exactly the same
  // 20π metres as the drifting UVs, including on the sheet over the court.
  const noise=wgsl?'fn seaNoise(p:vec2f, count:f32) -> f32':'float seaNoise(vec2 p, float count)';
  // The shared picture sampler is nearest. Blend premultiplied texels
  // explicitly so the dye flows over the rotating triangles in deck space.
  const dye=wgsl?'fn poolDye(p:vec2f) -> vec4f':'vec4 poolDye(vec2 p)';
  const sample=(x,y)=>wgsl
    ? `textureLoad(pictures,base+vec2i(${x},${y}),${DYE_LAYER},0)`
    : `texelFetch(pictures,ivec3(base+ivec2(${x},${y}),${DYE_LAYER}),0)`;
  return `${dye} {
    ${wgsl?'let':'vec2'} uv=p+${v2}(${DYE_SIZE/2}.);
    ${wgsl?'let':'ivec2'} base=${wgsl?'vec2i':'ivec2'}(floor(uv));
    ${wgsl?'let':'vec2'} f=fract(uv);
    return mix(mix(${sample(0,0)},${sample(1,0)},f.x),
               mix(${sample(0,1)},${sample(1,1)},f.x),f.y);
  }
  ${noise} {
    ${wgsl?'let':'vec2'} q=p*(count*.01591549431);
    ${wgsl?'let':'vec2'} u=smoothstep(${v2}(0.),${v2}(1.),fract(q));
    ${wgsl?'let':'vec4'} cell=floor(q).xyxy+${v4}(0.,0.,1.,1.);
    ${wgsl?'let':'vec4'} k=cell-count*floor(cell/count);
    ${wgsl?'let':'vec4'} h=fract(sin(k.xzxz*13.37+k.yyww*83.19)*4375.91);
    return mix(mix(h.x,h.y,u.x),mix(h.z,h.w,u.x),u.y)-.5;
  }
  // The draining water leaves a broad stain and finer broken edges.
  ${wgsl?'fn tideMark(r:f32, ink:vec4f, grain:f32) -> vec4f':'vec4 tideMark(float r, vec4 ink, float grain)'} {
    ${f} phase=ink.a*6.283185;
    ${f} d=abs(fract(r*(.29+.21*ink.a)+.12*sin(r*1.3+phase)+ink.a+.5)-.5);
    ${f} edge=1.-smoothstep(.008,.046,d);
    ${f} band=1.-smoothstep(.03,.22,d);
    ${f} rim=1.-smoothstep(.025,.19,abs(r-13.18+.16*ink.a));
    ${f} amount=.24+(.38*edge+.19*band+.45*rim)*(.78+.44*grain);
    return ${v4}(ink.rgb*amount,amount);
  }
  ${wgsl?'fn poolPatina(p:vec2f, stone:vec3f) -> vec3f':'vec3 poolPatina(vec2 p, vec3 stone)'} {
    ${wgsl?'let':'ivec2'} base=${wgsl?'vec2i':'ivec2'}(0,0);
    ${wgsl?'let':'vec4'} state=${sample(1,0)};
    ${f} radius=length(p);
    if (state.a<.5 || radius>13.48) { return stone; }
    ${f} grain=seaNoise(p,94.);
    ${f} r=radius+.32*seaNoise(p,12.)+.06*grain;
    ${f} t=state.b;
    ${wgsl?'let':'vec4'} stain=t*tideMark(r,${sample(2,0)},grain)
      + (1.-.52*t)*tideMark(r,${sample(3,0)},grain)
      + (.48-.28*t)*tideMark(r,${sample(4,0)},grain)
      + .2*(1.-t)*tideMark(r,${sample(5,0)},grain);
    ${f} strength=min(.89,stain.a)*(1.-smoothstep(13.29,13.48,radius));
    return mix(stone,stain.rgb/max(stain.a,.001)*(${v3}(.26)+.74*stone),strength);
  }
  // Two texels in the unused border carry the cycle's CSS ink and the
  // shared clock. Domain warping folds the leading edge into thin wisps.
  ${wgsl?'fn pipePlume(p:vec2f) -> vec4f':'vec4 pipePlume(vec2 p)'} {
    ${wgsl?'let':'ivec2'} base=${wgsl?'vec2i':'ivec2'}(0,0);
    ${wgsl?'let':'vec4'} ink=${sample(0,0)};
    if (ink.a<.5) { return ${v4}(0.); }
    ${wgsl?'let':'vec4'} clock=${sample(1,0)};
    ${f} age=dot(clock.rg,${v2}(255.,.99609375));
    ${f} t=age-${DYE_AT};
    if (t<=0. || age>=${WASH_END}.) { return ${v4}(0.); }
    ${f} r=length(p);
    ${f} spin=max(age-${DRAIN_AT}.,0.)*9./(3.+r*r);
    ${wgsl?'let':'vec2'} q=${v2}(cos(spin)*p.x+sin(spin)*p.y,cos(spin)*p.y-sin(spin)*p.x);
    ${wgsl?'let':'vec2'} port=(${sample(6,0)}.rg*255.-${v2}(128.))/127.;
    ${wgsl?'let':'vec2'} v=q-port*${DYE_X};
    ${f} spread=max(t,0.)*1.55;
    ${f} u=seaNoise(v+${v2}(t*.34,t*.14),13.);
    ${f} w=seaNoise(v.yx+${v2}(-t*.23,t*.18),16.);
    ${wgsl?'let':'vec2'} fold=v+min(4.5,spread*.94)*${v2}(u,w);
    ${f} detail=seaNoise(fold-${v2}(.2*t,.09*t),39.);
    ${f} band=length(fold)+1.65*detail-spread;
    // A dense centre and isolated grains at the perimeter, like the can
    // footprint. Keep the flecks in the moving dye instead of screen space.
    ${f} grain=seaNoise(fold-${v2}(.16*t,.06*t),596.);
    ${f} dust=seaNoise(fold+${v2}(.07*t,.12*t),193.);
    ${f} soft=1.-smoothstep(-2.2,1.2,band);
    ${f} mist=soft*sqrt(soft);
    ${f} edge=mix(smoothstep(.28,.44,mist+.83*grain+.4*dust),1.,mist)*(1.-smoothstep(.7,2.3,band));
    ${f} concentration=clamp(.86+.18*u+.16*w+.24*detail+.15*grain,.34,1.);
    ${f} strength=edge*concentration*smoothstep(0.,.45,t)*(1.-smoothstep(${WASH_END-5}.,${WASH_END}.,age));
    return ${v4}(ink.rgb,1.)*strength;
  }
  ${head} {
    ${f} fine=1.-smoothstep(.035,.32,footprint);
    ${f} mid=1.-smoothstep(.18,1.2,footprint);
    // Use deck-space height as a phase coordinate. Lines of equal phase
    // follow a rising face and curve over the crest. The perpendicular
    // component breaks the lines into short streaks rather than terraces.
    ${v} north=cross(up,east);
    ${v} atSea=origin+${v3}(dot(eye,east),dot(eye,up),dot(eye,north));
    ${wgsl?'let':'vec2'} slope=2.*field.rg-${v2}(1.);
    // 🧊 Ice: deep and blue in the hollows, clear and green where a crest is
    // thin, cracked across, with snow blown over what lies flat.
    if (field.b < -3.5) {
      ${v} ray=normalize(eye);
      ${f} far=length(eye);
      ${f} foot=far*.0013/max(.06,abs(dot(ray,up)));
      ${f} close=1.-smoothstep(.02,.16,foot);
      ${f} half1=1.-smoothstep(.12,.9,foot);
      ${f} broad=seaNoise(p,11.);
      ${f} drift=seaNoise(p+${v2}(3.*broad,1.4*broad),37.);
      ${f} grit=half1*seaNoise(p+.4*drift,287.);
      ${f} speck=close*seaNoise(p,1409.);
      ${wgsl?'let':'vec2'} q=p+${v2}(2.2*broad+.5*drift+.10*grit,2.2*seaNoise(p.yx,17.)+.12*grit);
      ${f} big=(1.-smoothstep(.004+.10*foot,.012+.22*foot,abs(seaNoise(q,21.))))*(1.-smoothstep(.5,3.,foot));
      ${f} small=half1*(1.-smoothstep(.010+.3*foot,.034+.9*foot,abs(seaNoise(q.yx+${v2}(7.,2.),83.))))*smoothstep(-.12,.2,broad);
      ${f} crack=clamp(big+.55*small,0.,1.);
      ${f} steep=length(slope);
      ${f} high=clamp((atSea.y+1.4)*.40+.5,0.,1.);
      ${f} lies=smoothstep(-.05,.09,.85*broad+.55*drift+.16*grit+.05*speck+.8*(-5.-field.b)-.5*steep+.10);
      ${wgsl?'let':'vec2'} rough=(.20*drift+.16*grit+.10*speck)*${v2}(1.,-.8)*(.35+.65*lies)+(1.-lies)*.22*crack*${v2}(.6,.8);
      ${v} n=normalize(up-(slope.x+rough.x)*east-(slope.y+rough.y)*north);
      ${v} refl=reflect(ray,n);
      ${f} grazing=1.-clamp(abs(dot(n,ray)),0.,1.);
      ${f} facing=clamp(dot(n,lamp),0.,1.);
      ${f} day=.26+.74*sky.a;
      ${v} deep=mix(${v3}(.035,.115,.20),${v3}(.25,.47,.58),clamp(high*high+.35*drift+.1*grit,0.,1.))*day*(.66+.5*facing);
      ${v} mirror=mix(sky.rgb,zenith,smoothstep(0.,.77,dot(refl,up)));
      ${f} glint=pow(clamp(dot(refl,lamp),0.,1.),150.)*.6*sky.a;
      ${v} ice=mix(deep,mirror,.07+.55*pow(grazing,4.))+glint*${v3}(1.,.96,.86);
      ${v} split=mix(ice*.45,${v3}(.80,.90,.97)*day,.72+.5*drift);
      ${v} snow=mix(${v3}(.50,.59,.75),${v3}(.95,.965,1.),clamp(.18+.95*facing+.10*speck,0.,1.))*day;
      ${f} haze=smoothstep(110.,880.,far);
      return mix(mix(mix(ice,split,crack*.85),snow,lies),sky.rgb,haze*.88);
    }
    // Inside the hull the two sheets carry the phase and aperture in
    // place of sea slopes. Project the same moving highlights on the tiles.
    if (field.b < -.5) {
      ${f} t=field.r*62.831853;
      ${f} w=seaNoise(p+${v2}(.4*sin(.7*t),.3*cos(t)),37.);
      ${f} h=seaNoise(p.yx+${v2}(.5*cos(.4*t),.4*sin(.6*t)),23.);
      ${wgsl?'let':'vec2'} q=p+${v2}(.83*w+.24*sin(2.*p.y+t),.91*h+.18*cos(2.5*p.x-.8*t));
      ${f} a=sin(4.8*q.x+2.*q.y+.6*t)+cos(5.*q.y-.7*t);
      ${f} b=sin(3.6*q.y-3.7*q.x+.3*t)+cos(5.*q.x+.9*t);
      ${f} line=1.-smoothstep(.005,.21+1.6*footprint,abs(a*b));
      ${f} shine=line*mid*(.32+.68*fine)*smoothstep(-.75,.35,h+.3*w);
      ${f} reach=length(p);
      if (field.b < -1.5) {
        ${f} flash=shine*(1.-smoothstep(3.,7.,reach));
        if (flash<.15) { discard; }
        return ${v3}(4.54+2.*floor(3.7*flash),1.,.95);
      }
      ${f} below=step(0.,dot(eye,up));
      ${f} grazing=1.-abs(dot(normalize(eye),up));
      ${f} glow=1.-smoothstep(.18,3.75,reach+.29*a+.16*b);
      ${f} edge=reach-${SKYLIGHT.rim}*field.g;
      ${f} lip=1.-smoothstep(.01,.14,abs(edge));
      // Viewed from below, the returning fabric filters the light
      // through its weave. The exit stays bright on a dark crossing.
      ${f} shade=below*smoothstep(0.,.09,edge);
      ${f} weave=fine*abs(sin(q.x*29.)*sin(q.y*29.));
      ${f} sun=clamp(.25+.76*glow+.34*w+.19*h,0.,1.);
      ${f} light=clamp(.72*shine+.45*lip+.73*below*pow(sun,3.),0.,1.);
      ${v} blue=mix(${v3}(.012,.36,.64),${v3}(.045,.98,1.),sun);
      ${v} pane=mix(blue,${v3}(.92,1.,.97),light)*
        mix(${v3}(1.),${v3}(.94,.65+.23*weave,1.),shade);
      ${f} opacity=clamp(2.+floor(4.2*light+grazing*2.8+below*(3.1+sun)),2.,8.);
      return ${v3}(2.*opacity+pane.r,pane.gb);
    }
    ${f} grade=length(slope);
    ${wgsl?'let':'vec2'} along=slope/max(.12,grade);
    ${wgsl?'let':'vec2'} across=${v2}(-along.y,along.x);
    ${f} wind=seaNoise(p+1.4*along,7.);
    ${f} shear=seaNoise(p+2.3*wind*across+.8*along,23.);
    ${f} lift=atSea.y+1.4;
    ${f} ridge=lift*(5.4+2.3*wind)+3.8*shear+4.6*wind;
    ${f} chop=mid*seaNoise(p+across*wind+along*(.32*lift+.55*shear),61.);
    ${f} rough=.68+.61*wind+.37*shear+.32*field.b;
    ${f} a=sin(ridge+.8*sin(.3*p.x-.4*p.y+shear));
    ${f} b=cos(1.74*ridge+2.1*chop+3.*shear+.4*sin(.6*p.y+.2*p.x));
    ${f} d=sin(2.65*ridge+3.2*chop+1.6*a+shear);
    ${f} e=cos(4.4*ridge+2.4*b+4.3*shear+3.7*chop);
    ${f} grain=seaNoise(p+.32*along*d+.16*across*b,183.);
    ${f} fold=mid*(.095*a+.063*b)+fine*(.051*d+.036*e+.085*grain);
    ${wgsl?'let':'vec2'} small=along*fold+across*(.057*chop+.031*fine*grain)
      +${v2}(.038*shear+.04*chop,.043*wind-.06*chop)*mid;
    ${f} sx=slope.x+rough*small.x;
    ${f} sz=slope.y+rough*small.y;
    ${v} n=normalize(up-sx*east-sz*cross(up,east));
    ${v} ray=normalize(eye);
    ${v} refl=reflect(ray,n);
    ${f} grazing=1.-clamp(abs(dot(n,ray)),0.,1.);
    ${f} facing=clamp(dot(n,lamp),0.,1.);
    ${f} sparkle=clamp(dot(refl,lamp),0.,1.);
    ${f} sun=pow(sparkle,55.)*.38+pow(sparkle,480.)*1.6;
    ${f} day=.35+.65*sky.a;
    ${v} reflected=mix(sky.rgb,zenith,smoothstep(.0,.77,dot(refl,up)));
    ${f} scatter=clamp(.15+.52*facing+.48*field.b+.16*(sx-sz)+.07*mid*(a+b)+.16*wind+.09*shear,0.,1.);
    ${v} body=mix(${v3}(.012,.14,.24),${v3}(.012,.68,.69),scatter*scatter)*day;
    ${f} haze=smoothstep(90.,880.,length(eye));
    ${v} sea=mix(body,reflected,.045+.64*pow(grazing,4.))+sun*sky.a*${v3}(1.,.94,.78);
    // Reflect the flared wall in the moving normals. In deck space the
    // rim is a circle at y=3.88 and the red waterline is just below zero.
    ${f} radius=length(atSea.xz);
    ${v} bounce=${v3}(dot(refl,east),dot(refl,up),dot(refl,north))
      +(.025*mid+.046*fine)*${v3}(e+grain,d-grain,d*e);
    ${f} speed2=max(.001,dot(bounce.xz,bounce.xz));
    ${f} towards=-dot(atSea.xz,bounce.xz);
    ${f} disc=towards*towards-speed2*(radius*radius-15.6*15.6);
    ${f} travel=max(0.,(towards-sqrt(max(0.,disc)))/speed2);
    ${f} hitY=atSea.y+travel*bounce.y;
    ${f} hull=smoothstep(0.,42.,disc)*smoothstep(0.,3.,towards)*(1.-smoothstep(2.9,5.,hitY))
      *smoothstep(-2.5,-.8,hitY)*smoothstep(12.,14.,radius)*smoothstep(-.09,.1,bounce.y);
    ${f} shade=1.-.40*(1.-smoothstep(14.,20.,radius))*smoothstep(10.,14.,radius);
    ${v} stripe=mix(${v3}(.17,.041,.025),${v3}(.08,.115,.14),smoothstep(-1.,.15,hitY))*day;
    ${v} water=mix(sea*shade,stripe,hull*(.34+.36*grazing));
    ${f} lace=.36*shear+.24*wind+.42*chop+.16*mid*(a+b)+fine*(.14*d*e+.29*grain);
    ${f} foam=smoothstep(.39,.96,field.b+lace+.32*mid*grain)*smoothstep(.08,.42,field.b);
    ${v} cap=${v3}(.78,.975,.98)*day*(.77+.25*facing+.10*lace);
    ${wgsl?'var':'vec4'} dye=${v4}(0.);
    if(radius<14. && atSea.y>0.) {
      dye=poolDye(atSea.xz);
      dye=dye+pipePlume(atSea.xz)*(1.-dye.a);
    }
    ${v} stained=water*(1.-.94*dye.a)+.94*day*dye.rgb;
    ${v} tint=mix(mix(stained,cap,foam),sky.rgb,haze*.88);
    if(radius<14. && atSea.y>0.) {
      ${wgsl?'let':'ivec2'} base=${wgsl?'vec2i':'ivec2'}(0,0);
      if (${sample(7,0)}.r>.5) {
        ${f} sheen=smoothstep(.10,.54,lace+.24*wind-.08*shear);
        ${v} aqua=${v3}(.025,.36,.51)*(.73+.27*day)+${v3}(.065,.27,.20)*sheen;
        ${v} pool=mix(tint,aqua,.53)+${v3}(.21,.49,.50)*foam;
        ${f} opacity=min(9.,5.+floor(2.85*grazing*grazing+2.6*foam));
        return ${v3}(2.*opacity+min(pool.r,1.),pool.gb);
      }
      // Lens alpha steps in eighths. Let the court show through, with
      // stronger reflections at grazing angles and denser whitecaps.
      ${f} k=min(9.,3.+floor(3.*grazing*grazing+3.*foam+3.6*dye.a));
      return ${v3}(2.*k+min(tint.r,1.),tint.gb);
    }
    return tint;
  }`;
}

// The lens texture stores water thickness, in top-left screen coordinates.
// Its slope refracts the scene and catches a soft reflection of the sky.
export function dropletShader(wgsl) {
  const f=wgsl?'let':'float', v=wgsl?'let':'vec2', v2=wgsl?'vec2f':'vec2', v4=wgsl?'vec4f':'vec4';
  const head=wgsl?'fn wetGlass(p:vec2f, stepUV:vec2f, h:f32) -> vec4f':'vec4 wetGlass(vec2 p, vec2 stepUV, float h)';
  const sample=offset=>wgsl ? `textureSampleLevel(filmMap,atmosphere,uv${offset},0.).r` : `textureLod(filmMap,uv${offset},0.).r`;
  return `${wgsl?'fn waterPigment(rgb:vec3f, film:vec4f) -> vec3f':'vec3 waterPigment(vec3 rgb, vec4 film)'} {
    ${wgsl?'let':'vec3'} ink=film.gba;
    ${f} strength=max(max(ink.x,ink.y),ink.z);
    return mix(rgb,ink/max(.001,strength),strength*smoothstep(.02,.8,film.r)*.74);
  }
  ${head} {
    ${v} uv=p*${v2}(.5,-.5)+${v2}(.5);
    if(h<.003) { return ${v4}(0.); }
    ${v} dx=${v2}(stepUV.x,0.);
    ${v} dy=${v2}(0.,stepUV.y);
    // Keep the slope and refraction in short-edge units on both backends.
    ${f} unit=1./max(stepUV.x,stepUV.y);
    ${v} slope=(unit/324.)*${v2}(${sample('+dx')}-${sample('-dx')},${sample('-dy')}-${sample('+dy')});
    ${f} wet=smoothstep(.0,.21,h);
    ${f} edge=length(slope);
    ${v} n=slope/(.34+edge);
    ${f} glint=1.-smoothstep(.03,.23,length(n-${v2}(.26,-.41)));
    ${f} light=.65*glint+.48*max(0.,n.y)*edge+.034*h;
    return ${v4}(n*.094*wet*(unit*stepUV.y),(.135*h+.36*edge)*wet,light*wet);
  }`;
}
