// 🦶 How a body walks (2026-11-29, @jeffrey: "steps on ground actually produce the momentum … so we dont ever get weird 'slidey' issues"). The sums of a body's rig and of its legs, with no drawing in them, so the page (view.mjs) and a test (test/gait.test.mjs) run the same ones.
//
// A foot that is down is a place on the ground, kept until it is lifted: the body goes over it, the leg is run from the hip to it (two bones and a knee), and so it cannot slide. Which foot is down is counted by the ground covered, not the clock: a step is so many metres long at a speed (stepOf), a foot stands for so many of them (stanceOf), and the two feet are half a stride apart. Under about 2 m/s each foot stands for more than half the stride and there are always one or two down (a walk); over it less than half, and between two footfalls there is neither (a run). A foot in the air is carried from where it left the ground to where it next comes down, ahead of its hip along the way the body is truly going: so a strafe steps sideways and a walk backwards steps back, with no cycle of their own. A body that stops keeps its feet where they are, then brings them under it one at a time; one that turns where it stands steps round.
import { BOWL_LIP, bowlHeight, footing } from './skate-bowl.mjs';
import { padOffset } from './obby-shapes.mjs';
import { WALK } from './bowl-walk.mjs';
import { CFG, direction, eyeHeightOf, KICK, SWIM_TICKS, sinkPhase } from './world.mjs';

export const LEG = [0.37, 0.37], HIP_HIGH = 0.74, HIP_WIDE = 0.125, ANKLE = 0.075; // (thigh and shin; how high on the trunk a hip is and how far to a side; an ankle over the sole)
// Lift the knee first, extend the lower leg at contact, then fold it back into the gait.
export function kickingLeg(rest, forward, age, firstPerson) {
  const ease = t => { t = Math.max(0, Math.min(1, t)); return t*t*(3-2*t); };
  const recover = 1 - ease((age-KICK.contact)/(KICK.duration-KICK.contact));
  const lift = ease(age/(KICK.contact*.65)) * recover;
  const extend = ease((age-KICK.contact*.45)/(KICK.contact*.55)) * recover;
  const hip = [rest.hip[0] + forward.x*lift*(firstPerson ? .31 : .14),
    rest.hip[1] + lift*(firstPerson ? .19 : .08), rest.hip[2] + forward.z*lift*(firstPerson ? .31 : .14)];
  function swing(start, end, origin, length, angle) {
    const ahead = Math.sin(angle)*length;
    const offset = [forward.x*ahead, -Math.cos(angle)*length, forward.z*ahead];
    return offset.map((kicked,i) => origin[i] + (end[i]-start[i])*(1-lift) + kicked*lift);
  }
  const knee = swing(rest.hip,rest.knee,hip,LEG[0],2.35*lift);
  const ankle = swing(rest.knee,rest.ankle,knee,LEG[1],-.75*lift+2.86*extend);
  return {hip,knee,ankle,shoePitch:-.26*extend};
}
const REACH = LEG[0] + LEG[1] - 0.012, FAR = 0.5, TAU = Math.PI * 2; // (a leg is never quite straight; a foot this far from its hip across the ground is lifted whatever the count says)
// 👣 Metres from one footfall to the next at a speed (m/s), and metres the body goes over one planted foot. (At 1.4 m/s: 0.67 m steps, two a second. At 10: 2.2 m steps, four and a half a second, each foot down for a sixth of the stride: a sprint's numbers for a leg this long.)
export const stepOf = (speed) => 0.42 + 0.18 * speed;
export const stanceOf = (speed) => Math.min(0.74, 1.15 * stepOf(speed));
export const dutyOf = (speed) => stanceOf(speed) / (2 * stepOf(speed));

// Two bones from s to g, of lengths l1 and l2: where their joint is, bent toward `pole`, and where the far end comes (g itself, or as near it as the limb reaches).
export const jointOf = (s, g, l1, l2, pole) => {
  const v = [g[0] - s[0], g[1] - s[1], g[2] - s[2]], d = Math.hypot(v[0], v[1], v[2]) || 1e-6, far = Math.min(l1 + l2 - 0.004, Math.max(0.05, d)), n = [v[0] / d, v[1] / d, v[2] / d];
  const mid = (l1 * l1 - l2 * l2 + far * far) / (2 * far), out = Math.sqrt(Math.max(0, l1 * l1 - mid * mid)), on = pole[0] * n[0] + pole[1] * n[1] + pole[2] * n[2];
  const q = [pole[0] - n[0] * on, pole[1] - n[1] * on, pole[2] - n[2] * on], ql = Math.hypot(q[0], q[1], q[2]) || 1;
  return [[s[0] + n[0] * mid + (q[0] / ql) * out, s[1] + n[1] * mid + (q[1] / ql) * out, s[2] + n[2] * mid + (q[2] / ql) * out], [s[0] + n[0] * far, s[1] + n[1] * far, s[2] + n[2] * far]];
};

// 🧍 A point of a part drawn from where its body stands, turned as project.mjs draw turns a model: its roll, then its pitch, then its yaw.
export const turnedPoint = ([x, y, z], yaw, pitch = 0, roll = 0) => {
  const cr = Math.cos(roll), sr = Math.sin(roll), cp = Math.cos(pitch), sp = Math.sin(pitch), cy = Math.cos(yaw), sy = Math.sin(yaw);
  const rx = x * cr - y * sr, ry = x * sr + y * cr, py = ry * cp - z * sp, pz = ry * sp + z * cp;
  return [rx * cy + pz * sy, py, -rx * sy + pz * cy];
};
// 🦒 The neck (2026-12-08, @jeffrey: a gap at the neck close up): the head leans and rolls less than the trunk, and both are drawn turned about the feet, so the head was turned about the feet too and its foot left the top of the neck by a hand's breadth at a run's lean (0.62 m × the lean). The head turns about the neck instead: this is where to draw it (the place its own feet would be) so that its NECK point is on the trunk's. `trunk` and `head` are { yaw, lean, tilt }, as each is drawn.
export const NECK = 1.36;
export const headOnNeck = (x, y, z, trunk, head) => {
  const n = turnedPoint([0, NECK, 0], trunk.yaw, trunk.lean, trunk.tilt), h = turnedPoint([0, NECK, 0], head.yaw, head.lean, head.tilt);
  return [x + n[0] - h[0], y + n[1] - h[1], z + n[2] - h[2]];
};

// 🕺 A body's rig: what it is doing, read from where it is drawn each frame and kept from frame to frame (view.mjs keeps one a body).
//   hips    the legs turn to the way it is going, not the way it looks: sideways under a strafe, and backwards they step back
//   lean    the trunk leans into speeding up and into a run, back when it stops, and rolls into a turn or a strafe; each on a spring that overshoots a little and settles, so it sways
//   bob     it rises over each planted foot at a walk and off the ground between them at a run, dips on landing and comes back up, and breathes when it stands
//   twist   shoulders against hips, and the arms against the legs
//   gait    its feet (stepGait, below)
export const newRig = (p, now) => ({ at: now - 16, dt: 0, x: p.x, z: p.z, yaw: (p.yaw * Math.PI) / 180, phase: 0, hip: 0, vf: 0, vs: 0, lean: 0, leanV: 0, tilt: 0, tiltV: 0, dip: 0, dipV: 0, air: false, vy: 0, amp: 0, slide: 0, slideLead: 1, cutLoad: 0, gait: newGait() });

// Move the previous body and its planted shoes with the pad before
// measuring a stride. Stepping to the next pad still moves the legs.
function rideDeck(r,ride) {
  const [,,,roll,pitch,x,z,yaw]=ride;
  const pad={roll,pitch,yaw}, old=r.deck;
  if (old?.[0]===ride[0]) {
    const follow=point=>{
      const [u,v]=padOffset(old,pad,point.x-old[5],point.z-old[6]);
      point.x=x+u;
      point.z=z+v;
    };
    follow(r);
    if (r.gait.set) {
      follow(r.gait);
      for (const foot of r.gait.feet) {
        follow(foot);
        foot.yaw+=yaw-old[7];
      }
    }
  }
  const c=Math.cos(yaw), s=Math.sin(yaw);
  const u=Math.tan(roll)/Math.cos(pitch), v=-Math.tan(pitch);
  const dx=u*c+v*s, dz=v*c-u*s;
  return {deck:true,dx,dz,gx:dx,gz:dz};
}

export function stepRig(r, p, now, bank = null) {
  if (now === r.at) return r; // (asked twice in one frame)
  const yaw = (p.yaw * Math.PI) / 180, dt = Math.min(0.05, Math.max(0.001, (now - r.at) / 1000));
  r.at = now; r.dt = dt;
  const deck=p.onGround && p.obbyRide?.[5]!=null ? p.obbyRide : null;
  if (deck) bank=rideDeck(r,deck);
  r.deck=deck;
  const fwd = direction(p.yaw), right = direction(p.yaw - 90);
  let vx = (p.x - r.x) / dt, vz = (p.z - r.z) / dt;
  const relocated = Math.hypot(vx, vz) > 30;
  if (relocated) vx = vz = 0; // (set down somewhere else: not a stride)
  r.x = p.x; r.z = p.z;
  const vf = vx * fwd.x + vz * fwd.z, vs = vx * right.x + vz * right.z, k = Math.min(1, dt * 12);
  // The slide carries both feet along the actual velocity, including a sideways or backward entry.
  const sliding = p.footTrick === 'slide' && p.onGround !== false && !p.bike;
  if (sliding) {
    const travel = Math.hypot(p.vx || 0, p.vz || 0);
    if (travel > .1) {
      r.slideX = p.vx / travel; r.slideZ = p.vz / travel;
      if (!r.wasSliding) r.slideLead = (r.slideX * right.x + r.slideZ * right.z) < -.25 ? -1 : 1;
    }
  }
  r.wasSliding = sliding;
  r.slide += ((sliding ? 1 : 0) - r.slide) * (1 - Math.exp(-dt * (sliding ? 22 : 16)));
  if (!sliding && r.slide < .002) r.slide = 0;
  const wasF = r.vf, wasS = r.vs;
  r.vf += (vf - r.vf) * k; r.vs += (vs - r.vs) * k;
  const speed = Math.hypot(r.vf, r.vs), ground = p.onGround !== false && !p.bike;
  let turned = yaw - r.yaw; turned -= Math.round(turned / TAU) * TAU; r.yaw = yaw;
  r.amp += ((ground ? Math.min(1, speed / 5.5) : 0.35) - r.amp) * Math.min(1, dt * 10);
  // The hips: toward the way it goes (backwards, the way it comes from), at most 50 degrees off the way it faces.
  const want = speed > 0.4 ? Math.max(-0.87, Math.min(0.87, r.vf >= 0 ? Math.atan2(r.vs, r.vf) : Math.atan2(-r.vs, -r.vf))) * Math.min(1, speed / 2) : 0;
  r.hip += (want - r.hip) * Math.min(1, dt * 9);
  r.back = r.vf < -0.4;
  // Springs: how far a thing is from where it is wanted pulls it there, and its own speed holds it back, a little less than would stop it dead.
  const spring = (at, v, to, pull, hold) => { const nv = v + ((to - at) * pull - v * hold) * dt; return [at + nv * dt, nv]; };
  const accF = (r.vf - wasF) / dt, accS = (r.vs - wasS) / dt;
  // Balance against the incline and the vessel's roll, even at a standstill.
  r.bank = bank;
  const load = bank ? Math.hypot(1,bank.gx,bank.gz) : 1;
  const incline = bank ? (bank.gx*fwd.x + bank.gz*fwd.z)/load : 0;
  const across = bank ? (bank.gx*right.x + bank.gz*right.z)/load : 0;
  const runLean = r.vf * .024 + accF * .011 + .21*incline + .66*(bank?.balance?.fore || 0);
  let runTilt = r.vs * .016 + accS * .005 + (turned / dt) * .03 * Math.min(1, speed / 4);
  if (p.freeWalk && ground && !p.footTrick && !p.sitting && !Number.isFinite(p.climbYaw) && !relocated) {
    // The facing can change before the body sheds its previous momentum. A quarter turn
    // loads the outside shoe; a reversal settles over whichever shoe was supporting it.
    const travelX = p.vx ?? vx, travelZ = p.vz ?? vz;
    const carry = 1 - Math.exp(-dt * 6);
    r.carryX = (r.carryX ?? travelX) * (1-carry) + travelX*carry;
    r.carryZ = (r.carryZ ?? travelZ) * (1-carry) + travelZ*carry;
    const carried = Math.hypot(r.carryX, r.carryZ);
    const along = r.carryX*fwd.x + r.carryZ*fwd.z;
    const across = r.carryX*right.x + r.carryZ*right.z;
    const load = Math.min(1, Math.max(0, (carried - along) / 4));
    if (r.cutLoad < .04 && load > .04) {
      const [left, rightFoot] = r.gait.feet;
      r.pivotSide = left.down !== rightFoot.down ? (left.down ? -1 : 1) : left.lift <= rightFoot.lift ? -1 : 1;
    }
    r.cutLoad += (load-r.cutLoad) * (1-Math.exp(-dt*(load > r.cutLoad ? 18 : 10)));
    const bank = Math.max(-1, Math.min(1, -across / 3.5));
    const reversal = Math.min(1, Math.max(0, -along / 4));
    runTilt = r.vs*.012*(1-r.cutLoad) + Math.max(load,r.cutLoad)*(.3*bank + .12*reversal*(r.pivotSide || 0));
  } else {
    r.carryX = r.carryZ = undefined;
    r.cutLoad = 0;
  }
  const forwardTravel = (r.slideX || 0) * fwd.x + (r.slideZ || 0) * fwd.z;
  const lean = runLean * (1 - r.slide) - .39 * forwardTravel * r.slide;
  const tilt = (runTilt + .15*across + .72*(bank?.balance?.across || 0)) * (1 - r.slide) - .18 * r.slideLead * r.slide;
  [r.lean, r.leanV] = spring(r.lean, r.leanV, Math.max(-.30, Math.min(.42, lean)), 70, 9);
  [r.tilt, r.tiltV] = spring(r.tilt, r.tiltV, Math.max(-.20, Math.min(.20, tilt)), 70, 9);
  if (r.air && ground) r.dipV -= Math.min(2.4, Math.abs(r.vy) * 0.13); // (landed: it gives at the knees)
  [r.dip, r.dipV] = spring(r.dip, r.dipV, 0, 110, 12);
  r.air = !ground; r.vy = p.vy || 0; r.ground = ground;
  return r;
}

export const SINK_BPM = 204, DROWNING_BPM = 252;

// Time the second stroke from the actual kick, even while the tempo is changing.
export const seaDub = bpm => .42 * 60 / bpm;
export function seaPulse(r, now, returning) {
  if (!r.panic || !r.bpm || r.kickAt == null) {
    const crack = 1 - (now - r.crackAt) / 245;
    return crack > 0 ? [0, crack] : null;
  }
  const age = (now - r.kickAt) / 1000;
  const stroke = t => t < 0 ? 0 : Math.exp(-16 * t);
  const beat = Math.min(1, stroke(age) + .64 * stroke(age - r.dub));
  return [(returning ? -1 : 1) * beat * r.panic, 0];
}

// Pause at either edge of the walkway. Only the transition is viewer-local. The
// weight shifts and glances follow room time, with a different beat per seat.
export function edgeIdle(g, p, now, seconds, seat, free, reduced = false) {
  if (!free || !p.onGround || p.bike || p.boat || p.sitting || p.balloon || p.monowheel ||
      p.footTrick || p.swimming || p.emote || p.paxPull || p.tabFit || p.limp || p.spinTurn ||
      Number.isFinite(p.climbYaw) || p.punchL != null || p.punchR != null || p.kickTick != null) {
    g.edge = null;
    return null;
  }
  const radius = Math.hypot(p.x,p.z), height = p.y-eyeHeightOf(p)-WALK.y;
  const rail = radius >= WALK.railAt-.82 && radius <= WALK.outer;
  const above = rail && Math.abs(height-WALK.rail) < .1;
  const near = rail || (radius >= BOWL_LIP-.045 && radius <= BOWL_LIP+.76);
  if (!near || (!above && Math.abs(height) > .12)) {
    g.edge = null;
    return null;
  }
  const still = Math.hypot(p.vx ?? g.vx ?? 0,p.vz ?? g.vz ?? 0) < .18;
  const e = g.edge ??= {since:now, at:now, weight:0};
  if (!still) e.since = now;
  const dt = Math.min(.1, Math.max(0,now-e.at)/1000);
  e.at = now;
  e.weight = Math.max(0,Math.min(1,e.weight + dt*(still && now-e.since>440 ? 2 : -7)));
  if (!e.weight) return null;
  const w = e.weight*e.weight*(3-2*e.weight);
  const prone = p.proneT || 0, low = (p.crouchT || 0)*(1-prone), up = 1-low-prone;
  const t = reduced ? 0 : seconds*1.35 + seat*2.4;
  const sway = Math.sin(t), scan = Math.sin(.63*t);
  return {w, rail:rail && !above, up, low, prone, sway, scan,
    lean:w*(up*(.094+.026*sway) + low*(.16-.035*sway) - prone*(.09+.016*sway)),
    tilt:w*(.03*scan + .028*low),
    nod:w*(up*.12 + low*.22 - prone*.96 + .055*sway),
    glance:w*.19*scan};
}

// Shield the eyes, brace a knee, then prop the chin on a palm. A reachable
// handrail takes the wrists instead. In a layout the renderer turns the whole
// rig about the hips, so forward here becomes down onto the deck.
export function edgeArm(e, side, to, pole, shoulder, ahead, right, whole) {
  const {w,rail,up,low,prone,sway,scan} = e;
  const lead = side === 1;
  // Shading the eyes puts the glove in the first-person camera.
  const shieldEyes = whole && lead;
  const forward = (shieldEyes ? .32 : .09)*up + (lead ? .36 : .20)*low + (lead ? .23 : .07)*prone;
  const rise = (shieldEyes ? .30 : -.46)*up + (lead ? -.17 : -.41)*low +
    (lead ? .32 + .052*sway : .18)*prone;
  const outside = (shieldEyes ? -.19+.05*scan : .09)*up + (lead ? .04 : -.10)*low + (lead ? .07 : -.16)*prone;
  const r = Math.hypot(shoulder[0],shoulder[2]);
  const distance = Math.abs(WALK.railAt-r);
  const contact = rail ? Math.max(0,Math.min(1,(.49-distance)/.12))*(1-prone) : 0;
  for (let k=0;k<3;k++) {
    const front = k===0 ? ahead.x : k===2 ? ahead.z : 0;
    const out = side*(k===0 ? right.x : k===2 ? right.z : 0);
    let target = shoulder[k] + front*forward + out*outside + (k===1 ? rise : 0);
    if (contact) {
      // One hand slides to the lower bar when the knees fold.
      const bar = lead ? WALK.rail : WALK.rail + (.525-WALK.rail)*low;
      const grip = k===1 ? WALK.y+bar+.047 : shoulder[k]*WALK.railAt/r;
      target += (grip-target)*contact;
    }
    // For a prone first-person camera the body isn't rotated with the layout.
    if (!whole && prone) target += prone*(front*(.47-forward) + (k===1 ? -.29-rise : 0));
    const elbow = .54*out + (whole ? prone*.92*front : 0) - (k===1 ? 1-prone*.75 : 0);
    to[k] += (target-to[k])*w;
    pole[k] += (elbow-pole[k])*w;
  }
}

// Rest a few seconds before shifting an empty hand. Alternate wrists
// and sometimes stretch both, with the second hand following the first.
// Keep this clock on the local rig so it never changes a player's input.
export function idleHands(g, p, now, free) {
  if (!free || !p.onGround || p.swimming || p.sitting || p.bike || p.boat ||
      p.balloon || p.prone || p.crouchT || p.layout || p.footTrick || p.emote || p.paxPull || p.monowheel ||
      p.punchL != null || p.punchR != null || p.kickTick != null) {
    g.fidget = null;
    return null;
  }
  // The gait includes the apparent motion of the hips on a rolling ship.
  const moving = Math.hypot(p.vx ?? g.vx,p.vz ?? g.vz) > .18;
  const f = g.fidget;
  if (moving && (!f || now < f.at)) {
    g.fidget = null;
    return null;
  }
  if (!f) {
    const n = g.gestures || 0;
    g.fidget = {at:now + (n ? [6400,4800,7200,5300][n%4] : 3200),
      side:n%2 ? -1 : 1, both:n%3 === 2};
    return null;
  }
  if (now < f.at) return null;
  if (moving) f.lower ??= now;
  f.t = (now-f.at)/1000;
  f.release = f.lower == null ? 1 : 1-Math.min(1,(now-f.lower)/200);
  if (f.t > (f.both ? 2.1 : 1.85) || !f.release) {
    g.fidget = null;
    g.gestures = (g.gestures || 0)+1;
    return null;
  }
  return f;
}

// The hand rolls inward as the elbow bends, then makes a small circle
// or stretches forward. Aim the wrist in metres from its own shoulder.
// The same two-bone solve as walking keeps the sleeve joined to the cuff.
export function fidgetArm(f, side, to, pole, shoulder, ahead, right) {
  if (side !== f.side && !f.both) return;
  const t = f.t - (side === f.side ? 0 : .25);
  if (t <= 0 || t >= 1.85) return;
  const ease = x => x*x*(3-2*x);
  const w = ease(Math.min(1,t/.62,(1.85-t)/.68))*ease(f.release);
  const phase = TAU * (t-.45)/1.06;
  const forward = f.both ? .49-.04*Math.cos(phase) : .49+.018*Math.sin(phase);
  const inward = f.both ? .045+.018*Math.cos(phase) : .042+.025*Math.sin(phase);
  const rise = f.both ? .12-.036*Math.cos(phase) : .13+.036*Math.cos(phase);
  for (let k=0;k<3;k++) {
    const front = k===0 ? ahead.x : k===2 ? ahead.z : 0;
    const out = side*(k===0 ? right.x : k===2 ? right.z : 0);
    const goal = shoulder[k] + front*forward - out*inward + (k===1 ? rise : 0);
    to[k] += (goal-to[k])*w + front*.095*Math.sin(Math.PI*w);
    pole[k] += ((k===1 ? -1 : .28*out-.34*front)-pole[k])*w;
  }
}

// Run both oscillators continuously so a changing pulse never jumps a breath.
export function stepVitals(r, seat, armed, firing, health = 100, now = r.at, player = null, overboard = null) {
  // Pose smoothing caps its delta at 50 ms. Pulse follows elapsed time even on a slow display.
  const dt = Number.isFinite(now) && Number.isFinite(r.vitalsAt) ? Math.max(0, Math.min(.4, (now - r.vitalsAt) / 1000)) : r.dt;
  r.vitalsAt = now;
  const rest = 66 + (seat % 4) * 2;
  r.monitor = null;
  if (player?.alive === false && (player.drowned || health <= 0)) {
    if (r.bpm > 0) {
      r.monitor = 'flatline';
      r.pulseChanged = now;
      if (player.drowned) r.crackAt = now;
    }
    r.panic = player.drowned ? 1 : 0;
    r.kickAt = null;
    r.bpm = r.heartPhase = r.breathPhase = r.excitement = 0;
    r.beat = r.inhale = false;
    return;
  }
  const missed = player?.reborn && player.life !== r.vitalsLife && r.bpm > 0;
  const restart = r.bpm === 0;
  if (restart || missed) {
    if (missed) {
      r.monitor = 'flatline';
      r.crackAt = now;
      r.kickAt = null;
    }
    r.pulseChanged = now;
    // The dead snapshot can fall between two rendered frames.
    r.bpm = rest;
    r.heartPhase = r.breathPhase = r.excitement = 0;
  }
  r.vitalsLife = player?.life;
  r.bpm ??= rest;
  r.heartPhase ??= (seat * 0.31) % 1;
  r.breathPhase ??= (seat * 0.47) % 1;
  r.excitement = firing ? 1 : (r.excitement || 0) * Math.exp(-dt / 2.6);
  const speed = Math.hypot(r.vf, r.vs);
  const climb = r.bank ? Math.max(0, (r.bank.gx*(r.gait?.vx || 0)+r.bank.gz*(r.gait?.vz || 0))) : 0;
  const effort = Math.min(1, (speed+2*climb) / 7);
  const target = rest + (armed ? 12 : 0) + 38 * effort + 30 * r.excitement + 14 * (1 - health / 100);
  r.bpm += (target - r.bpm) * (1 - Math.exp(-dt / (target > r.bpm ? 1.15 : 5.5)));
  // Zero is already over the rail, even on the way up. Carry the same
  // rhythm across splashdown and the last stroke at the surface.
  const sink = sinkPhase(player);
  const returning = player?.reborn && player.skyEntry;
  const wasRacing = r.panic;
  r.panic = 0;
  if (returning) {
    const height = Math.min(1, Math.max(0, ((player.y ?? CFG.eyeHeight+30) - CFG.eyeHeight) / 30));
    r.bpm = Math.max(target, 102 + 90 * height);
    r.panic = .8 * height;
  } else if (player?.seaTicks) {
    const stroke = Math.min(1, player.seaTicks / SWIM_TICKS);
    r.bpm = 184 + (SINK_BPM - 184) * stroke + (DROWNING_BPM - SINK_BPM) * (1 - (1 - sink) ** 2);
    r.panic = .76 + .24 * sink;
  } else if (overboard !== null) {
    r.bpm = 150 + 34 * overboard;
    r.panic = .55 + .21 * overboard;
  }
  // If the whole dead interval fell between frames, leave room to hear
  // the crack before restarting. Otherwise kick on the first live frame.
  if (missed) r.heartPhase = .45;
  else if (r.panic && (!wasRacing || restart)) r.heartPhase = 1;
  else r.heartPhase += dt * r.bpm / 60;
  r.breathPhase += dt * (13 + (r.bpm - rest) * 0.29) / 60;
  r.beat = r.heartPhase >= 1;
  if (r.beat && r.panic) {
    r.kickAt = now;
    r.dub = seaDub(r.bpm);
  }
  if (r.beat && (sink > 0 || health <= 25)) r.monitor = 'beep';
  r.pulses = (r.pulses || 0) + Math.floor(r.heartPhase);
  r.inhale = r.breathPhase >= 1;
  r.heartPhase %= 1;
  r.breathPhase %= 1;
}

// Small camera displacement in metres, on the same clock as the chest and sound.
export function vitalLift(r) {
  if (!r.bpm) return 0;
  const effort = Math.max(0, Math.min(1, (r.bpm - 66) / 65));
  const pulse = (1 - Math.cos(TAU * r.heartPhase)) ** 4 / 16;
  return Math.sin(TAU * r.breathPhase) * (.002 + .003 * effort) + pulse * (.0008 + .002 * effort);
}

const ease = (rate, dt) => 1 - Math.exp(-rate * dt);
const turn = (a, b, k) => { let d = b - a; d -= Math.round(d / TAU) * TAU; return a + d * k; };
// (How far the hips must come down from `high` over the ankles for a leg to reach a foot `d` away across the ground.)
const sinkFor = (d, high) => Math.max(0, high - Math.sqrt(Math.max(0.02, REACH * REACH - d * d)));

// 👣 The feet. `phase` counts strides (a whole number is the left foot's footfall, the right's is half a stride on); a foot that is `down` is at a fixed x, z and yaw; one that is not is `u` of the way (0 to 1) from where it left the ground (`ox`, `oz` from its hip) to where it comes down, and comes down when the count reaches `to`. `stand` is the stride a planted foot stands for: it is lifted `duty` of a stride after that one began.
const newFoot = () => ({ x: 0, z: 0, yaw: 0, down: true, air: false, lift: 0, u: 0, ox: 0, oz: 0, tx: 0, tz: 0, yaw0: 0, lift0: 0, from: 0, to: 0, stand: 0, timed: false });
export const newGait = () => ({ set: false, x: 0, z: 0, vx: 0, vz: 0, speed: 0, phase: 0, moving: false, still: 0, sink: 0, duty: dutyOf(0), feet: [newFoot(), newFoot()] });
const swing = (f, ox, oz, from, to, timed = false) => Object.assign(f, { down: false, u: 0, ox, oz, from, to, timed, yaw0: f.yaw, lift0: f.lift, tx: null, tz: null });

// One frame of them. `b`: where the body is (x, z: the count goes by the ground it covers, not by its hips, which sway over it), where the two hips are over the ground ([[x, z], [x, z]], left then right), the legs' own yaw (radians) and the way they face ({ x, z }), whether the body is on the ground, and how high its hips are over its ankles before it gives at the knees (`high`).
export function stepGait(g, b, dt) {
  const { x, z } = b, feet = g.feet;
  let far = Math.hypot(x - g.x, z - g.z);
  if (!g.set || far > 30 * dt) { // (a body new to the picture, or set down somewhere else: it stands there, feet under it)
    feet.forEach((f, i) => Object.assign(f, { x: b.hips[i][0], z: b.hips[i][1], yaw: b.yaw, down: b.ground, air: !b.ground, lift: 0, stand: Math.floor(g.phase + i * 0.5) }));
    Object.assign(g, { set: true, x, z, vx: 0, vz: 0, moving: false, still: 0 }); far = 0;
  }
  const k = ease(14, dt), dx = x - g.x, dz = z - g.z;
  g.vx += (dx / dt - g.vx) * k; g.vz += (dz / dt - g.vz) * k; g.x = x; g.z = z;
  const speed = (g.speed = Math.hypot(g.vx, g.vz)), was = g.moving, moving = (g.moving = speed > (was ? 0.2 : 0.4));
  const ux = moving ? g.vx / speed : 0, uz = moving ? g.vz / speed : 0;
  const grade = b.bank ? b.bank.dx*ux + b.bank.dz*uz : 0;
  const stretch = Math.hypot(1,grade);
  // One stride per heartbeat. The left and right contacts divide it in two.
  // A slow shuffle takes just one step per pulse. Change gear at a downbeat
  // so acceleration never moves a planted foot or jumps the phase.
  const pulse = moving && b.ground && Number.isFinite(b.pulse);
  if (pulse && (g.lastPulse == null || Math.floor(b.pulse) > Math.floor(g.lastPulse))) {
    g.stepsPerBeat = speed*stretch < (g.stepsPerBeat===1 ? 1.55 : 1.1) ? 1 : 2;
  }
  const stride = pulse ? Math.max(.5,120*speed/(b.bpm*g.stepsPerBeat)) : 2 * stepOf(speed*stretch)/stretch;
  const stance = Math.min(stride*.575,stanceOf(speed*stretch)/stretch);
  // Extend contact into the cut until the leg reaches its normal release limit.
  const duty = (g.duty = stance / stride + (b.cutLoad || 0) * .14);
  g.still = moving ? 0 : g.still + dt;
  g.strike = null;
  const before = Math.floor(2*g.phase);
  if (pulse && g.lastPulse != null) {
    const beats = Math.floor(b.pulse) - Math.floor(g.lastPulse);
    const completed = Math.floor(g.lastPulse % 1 * g.lastSteps);
    g.phase = (before - completed + beats*g.lastSteps + b.pulse%1*g.stepsPerBeat)/2;
  } else if (moving || !b.ground) g.phase += far / stride;
  const off = (i) => [feet[i].x - b.hips[i][0], feet[i].z - b.hips[i][1]];
  // Setting off from a stand: the foot that is ahead, the way it now goes, is the one stood on, as far through its stand as it is already behind where a footfall would have put it; the other is half a stride on from that, which lifts it at once for a first step shorter than the rest.
  if (moving && (!was || (pulse && g.lastPulse == null)) && b.ground) {
    const along = [off(0), off(1)].map((o) => o[0] * ux + o[1] * uz), front = along[0] >= along[1] ? 0 : 1;
    g.phase = Math.floor(g.phase) + 1 + duty * Math.max(0, Math.min(0.98, 0.5 - along[front] / stance)) - front * 0.5;
    if (pulse) g.phase = Math.floor(2*g.phase)/2 + ((b.pulse*g.stepsPerBeat)%1)/2;
    feet.forEach((f, i) => { if (f.down) f.stand = Math.floor(g.phase + i * 0.5 + 1e-9); });
  }
  if (pulse && g.lastPulse != null && Math.floor(2*g.phase)>before && far>.0001) {
    g.strike = {side:Math.floor(2*g.phase)%2, accent:!b.beat, travel:Math.min(1,speed*stretch/10)};
  }
  g.lastPulse = pulse ? b.pulse : null;
  g.lastSteps = g.stepsPerBeat;
  feet.forEach((f, i) => {
    const hip = b.hips[i], at = g.phase + i * 0.5, cycle = Math.floor(at + 1e-9), c = at - cycle, [ox, oz] = off(i);
    if (!b.ground) {
      // 🪂 In the air neither is down: both are drawn up under the body, and go on a little by the count.
      f.air = true; f.down = false;
      const a = Math.sin(TAU * at) * 0.18 * Math.min(1, speed / 5), e = ease(14, dt);
      const reach = b.tuck ? .16 : -.08, lift = b.tuck ? .53 : .2;
      // Carry each airborne foot with the body, then ease its pose relative to
      // the hip. Easing world positions leaves the feet a metre behind a runner.
      f.x = hip[0] + (ox + dx) * (1 - e) + (b.fore.x * reach + ux * a) * e;
      f.z = hip[1] + (oz + dz) * (1 - e) + (b.fore.z * reach + uz * a) * e;
      f.lift += (lift + 0.05 * Math.cos(TAU * at) - f.lift) * e; f.yaw = turn(f.yaw, b.yaw, e);
      return;
    }
    if (f.air) { // (landed: the foot whose turn it is comes down where it is, the other goes on to its own footfall)
      f.air = false;
      if (!moving || c < duty) { f.down = true; f.stand = cycle; } else swing(f, ox, oz, at, cycle + 1);
    }
    if (f.down) {
      f.lift *= Math.exp(-40 * dt); // (the sole comes flat on to the ground in a frame or two; across the ground it is already still)
      if (moving && at >= f.stand + duty - 1e-9) { if (cycle > f.stand && c < duty) f.stand = cycle; else swing(f, ox, oz, at, cycle + 1); }
      // (The leg has run out before the count says so: a start, a stop, a turn. A body that is going would have to drop its hips more than 4 cm in a frame to keep the foot, and no leg reaches one half a metre off. It is lifted now: to come down at once if it should be standing, or at its next footfall, or under the hip of a body that stands.)
      const d = Math.hypot(ox, oz);
      if (f.down && (d > FAR || (moving && sinkFor(d, b.high) > g.sink + 0.04))) { if (!moving) swing(f, ox, oz, 0, 0, true); else if (c < duty) { swing(f, ox, oz, at, at); f.stand = cycle; } else swing(f, ox, oz, at, cycle + 1); }
      // If a late release coincides with this foot's beat, finish the
      // contact in this frame, even on the first stride after a stop.
      if (f.down || g.strike?.side !== i) return;
    }
    // 🦵 A foot in the air: by the count when the body is going (never quicker than 90 ms, never slower than 0.7 s), by the clock when it stands (0.17 s a step).
    const span = f.to - f.from, counted = moving && !f.timed;
    const landing = g.strike?.side === i;
    const u = (f.u = landing ? 1 : Math.min(1, counted ? Math.min(f.u + dt / 0.09, Math.max(span > 1e-6 ? (at - f.from) / span : 1, f.u + dt / 0.7)) : f.u + dt / 0.17));
    // Where it comes down: half a stand ahead of its hip the way the body goes (less if it is late), or under the hip of a body that is standing.
    const lead = counted ? Math.max(-stance / 2, stance / 2 - Math.max(0, at - f.to) * stride) : 0;
    const apart = (i ? 1 : -1) * .065 * (b.cutLoad || 0);
    const tx = (counted ? ux * lead : g.vx * .12) - b.fore.z * apart;
    const tz = (counted ? uz * lead : g.vz * .12) + b.fore.x * apart;
    const e = f.tx === null ? 1 : ease(25, dt);
    f.tx = (f.tx ?? 0) + (tx - (f.tx ?? 0)) * e; f.tz = (f.tz ?? 0) + (tz - (f.tz ?? 0)) * e;
    // (It leaves the ground going back under the body, as it stood, and comes down going back again, so it meets the ground nearly still: a curve between the two, not a line.)
    const m = counted ? -Math.min(span * stride, 0.75 * stance) * (2 * u * u * u - 3 * u * u + u) : 0, s = u * u * (3 - 2 * u);
    f.x = hip[0] + f.ox + (f.tx - f.ox) * s + ux * m; f.z = hip[1] + f.oz + (f.tz - f.oz) * s + uz * m;
    f.lift = f.lift0 * (1 - u) + Math.sin(Math.PI * u) * (moving ? Math.min(0.3, 0.06 + 0.024 * speed) : 0.05);
    f.yaw = turn(f.yaw0, b.yaw, s);
    if (u >= 1) { f.down = true; f.yaw = turn(f.yaw0, b.yaw, 1); f.stand = counted && !landing ? Math.floor(f.to + 1e-9) : cycle; }
  });
  // 🧍 Standing: a foot left out from under its hip, or turned from the way the legs now face, is stepped back under it, the worse one first, one at a time. (Turned round quickly, it does not wait for the other: a foot more than 70 degrees off is lifted at once, and the body hops round.)
  if (b.ground && !moving && g.still > 0.12) {
    const bad = feet.map((f, i) => { const [ox, oz] = off(i), d = Math.hypot(ox, oz), t = Math.abs(turn(f.yaw, b.yaw, 1) - f.yaw); return { ox, oz, d, t, sum: d + t * 0.2 }; }), i = bad[0].sum >= bad[1].sum ? 0 : 1;
    if (feet[0].down && feet[1].down) { if (bad[i].d > 0.09 || bad[i].t > 0.4) swing(feet[i], bad[i].ox, bad[i].oz, 0, 0, true); }
    else feet.forEach((f, k) => { if (f.down && bad[k].t > 1.2) swing(f, bad[k].ox, bad[k].oz, 0, 0, true); });
  }
  // 🦿 The hips come down as far as a full stand needs at this speed, and further if a planted foot is further off than that, so a leg always reaches the foot it stands on.
  g.sink += ((moving && b.ground ? sinkFor(stance / 2 + 0.02, b.high) : 0) - g.sink) * ease(10, dt);
  feet.forEach((f, i) => { if (f.down) { const [ox, oz] = off(i); g.sink = Math.max(g.sink, Math.min(0.24, sinkFor(Math.hypot(ox, oz), b.high))); } });
  return g;
}

// Tread at the surface. The eye and skeleton sample the same slow rise,
// while the water physics, collision shape and dive depth stay unchanged.
export function treadOf(r, p, surface, seat) {
  if (!p.swimming || p.boat || p.bike || p.onGround || p.alive === false) return null;
  const height = p.y - surface;
  const mix = Math.min(1, (height - .06) / .28, (.93 - height) / .27,
    (1.65 - Math.hypot(r.vf, r.vs)) / 1.25);
  if (!(mix > 0)) return null;
  const weight = mix * mix * (3 - 2 * mix);
  const phase = TAU * r.at / 3200 + seat * 2.4;
  const sweep = Math.sin(2 * phase), press = Math.cos(2 * phase);
  return {
    weight, sweep, press,
    lift: weight * (.085 * Math.sin(phase) + .012 * sweep),
    out: .14 + .14 * sweep, forward: .39 - .09 * sweep, down: .16 + .075 * press,
  };
}

// 🧍 Where a body stands this frame: its `base` (the trunk's foot, once it has bobbed, dipped and sunk) and its two legs, left then right, each a hip, a knee and an ankle ([x, y, z]), the shoe's yaw, whether the foot is down, and how far over the ground the ankle is. `base` in is the ground under it; `seed` puts one body's breathing out of step with the next. A body on a bike, or flailing, has no gait: `legs` is null and the page draws them its own way.
export function standOf(r, p, base, now, seed = 0, loose = false, floor = base, tread = null) {
  const bank = r.bank;
  const g = r.gait, run = Math.max(0, Math.min(1, (0.5 - g.duty) / 0.15));
  // (A walk is highest over the planted foot; a run is highest between two footfalls.)
  base += r.dip - .085*r.cutLoad + (r.ground ? (Math.abs(Math.cos(r.phase)) * 0.055 * (1 - run) - Math.cos(2 * r.phase) * 0.03 * run) * r.amp : 0) + Math.sin(r.breathPhase === undefined ? now / 900 + seed : TAU * r.breathPhase) * (0.012 + (r.excitement || 0) * 0.01) * (1 - 0.7 * r.amp);
  if (tread) base += tread.lift;
  if (loose) { g.set = false; g.strike = g.lastPulse = null; g.sink = 0; return { base, legs: null }; }
  // Let the hips give before solving the legs, leaving planted soles fixed.
  if (bank?.balance) base -= bank.balance.sink*(1-r.slide);
  const ahead = direction(p.yaw), right = direction(p.yaw - 90), go = direction(p.yaw - (r.hip * 180) / Math.PI);
  const lx = ahead.x * Math.sin(r.lean) + right.x * Math.sin(r.tilt), lz = ahead.z * Math.sin(r.lean) + right.z * Math.sin(r.tilt), top = HIP_HIGH * Math.cos(r.lean) * Math.cos(r.tilt);
  const hips = [-1, 1].map((side) => [p.x + right.x * HIP_WIDE * side + lx * HIP_HIGH, p.z + right.z * HIP_WIDE * side + lz * HIP_HIGH]);
  if (r.dt > 0) { stepGait(g, { x: p.x, z: p.z, bank, hips,
    pulse: p.prone || p.swimming || p.boat || p.sitting || p.footTrick==='slide' || p.layout ? null : r.pulses+r.heartPhase,
    bpm:r.bpm, beat:r.beat, yaw: (p.yaw * Math.PI) / 180 - r.hip, fore: go, ground: r.ground, tuck: !p.layout && !!(p.footButtons & 2), cutLoad: r.cutLoad, high: base + top - floor - ANKLE }, r.dt); r.dt = 0; }
  r.phase = TAU * g.phase + Math.PI * (1 - g.duty); // (the arms, the twist and the bob go by the same count: π is the left foot under the body)
  base -= g.sink * (1 - r.slide);
  base += (Math.max(floor + .19 - top, base - .13) - base) * r.slide;
  // Solve contacts on the actual rings before bending either knee. A steep
  // step shortens the reach and the lower planted foot brings the hips down.
  const contacts = bank && !r.slide && (bank.deck || Math.hypot(bank.x,bank.z) > bank.half*.65) && g.feet.map((f,i) => {
    const {x,z,half} = bank;
    let u = f.x, v = f.z;
    const height = () => bank.deck ? floor+(u-p.x)*bank.dx+(v-p.z)*bank.dz : Math.hypot(u,v) > half ? bowlHeight(half,0,half) : bowlHeight(u,v,half);
    if (!bank.deck && Math.abs(height()-floor) > .22) {
      // Shorten only the radial reach so the feet keep their lateral spacing.
      const radius = Math.hypot(u,v);
      let lo = Math.hypot(x,z), hi = radius;
      for (let j=0; j<7; j++) {
        const mid = (lo+hi)/2;
        if (Math.abs(bowlHeight(Math.min(mid,half),0,half)-floor) > .22) hi=mid; else lo=mid;
      }
      u *= lo/radius; v *= lo/radius;
    }
    const y = height();
    if (f.down) base -= sinkFor(Math.hypot(u-hips[i][0],v-hips[i][1]),base+top-y-ANKLE);
    const {dx,dz} = bank.deck ? bank : footing(u,v,half);
    const along = dx*Math.sin(f.yaw) + dz*Math.cos(f.yaw);
    const across = dx*Math.cos(f.yaw) - dz*Math.sin(f.yaw);
    return {u,v,y,pitch:-Math.atan(along),roll:Math.atan2(across,Math.hypot(1,along))};
  });
  const y = base + top;
  const legs = hips.map((h, i) => {
    const f = g.feet[i], hip = [h[0], y, h[1]], contact = contacts?.[i], ground = contact?.y ?? floor;
    // Lift the swinging knee against the water. Keep the stance foot planted.
    const wade = !f.down && r.ground && !r.slide && bank?.wade ? .19*bank.wade*Math.sin(Math.PI*f.u) : 0;
    const want = [contact?.u ?? f.x, Math.min(y - 0.12, ground + ANKLE + f.lift + wade), contact?.v ?? f.z];
    if (!f.down) { // (a foot in the air is never further off than the leg is long: it is drawn up toward the hip, as a heel is behind a runner)
      let d = Math.hypot(want[0] - h[0], want[2] - h[1]);
      if (d > REACH * 0.97) { const s = (REACH * 0.97) / d; want[0] = h[0] + (want[0] - h[0]) * s; want[2] = h[1] + (want[2] - h[1]) * s; d = REACH * 0.97; }
      want[1] = Math.min(y - 0.12, Math.max(want[1], y - Math.sqrt(REACH * REACH - d * d)));
    }
    if (tread) {
      // Each heel folds back as the opposite foot presses down.
      const side = i ? 1 : -1;
      const back = -.095 + side * .14 * tread.sweep;
      const apart = side * .085;
      want[0] += (hip[0] + ahead.x * back + right.x * apart - want[0]) * tread.weight;
      want[1] += (y - .51 + side * .095 * tread.press - want[1]) * tread.weight;
      want[2] += (hip[2] + ahead.z * back + right.z * apart - want[2]) * tread.weight;
    }
    let shoeYaw = f.yaw;
    if (r.slide > 0) {
      const lead = (i ? 1 : -1) === r.slideLead;
      const length = lead ? .61 : -.15, apart = (i ? 1 : -1) * .08;
      const dx = r.slideX ?? go.x, dz = r.slideZ ?? go.z;
      const toe = [hip[0] + dx * length + right.x * apart, floor + ANKLE + (lead ? 0 : .035), hip[2] + dz * length + right.z * apart];
      for (let k = 0; k < 3; k++) want[k] += (toe[k] - want[k]) * r.slide;
      shoeYaw = turn(shoeYaw, Math.atan2(dx,dz), r.slide);
    }
    const [knee, ankle] = jointOf(hip, want, LEG[0], LEG[1], [go.x, 0.25, go.z]);
    return { hip, knee, ankle, yaw: shoeYaw, down: f.down, lift: ankle[1] - ground - ANKLE, pitch:contact?.pitch ?? 0, roll:contact?.roll ?? 0 };
  });
  return { base, legs };
}

// Lens distance divides each axis by its projection scale. This keeps the
// chest pulse below y=-.48 at every aspect ratio and zoom.
export function chestPulse(sy, strength) {
  return [0, -1.02, .54 / Math.abs(sy), strength * .62];
}
