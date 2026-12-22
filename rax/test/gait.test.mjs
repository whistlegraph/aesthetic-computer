// 🦶 A body's feet: a foot that is on the ground stays where it was put down, whatever the body does over it. The real step function (world.mjs move) is driven through walks, runs, strafes, stops and turns, the body is drawn at 30, 60 and 144 frames a second by the sums the page draws it with (gait.mjs), and each planted ankle is followed across the ground.
import test from 'node:test';
import { browserModules } from '../browser-modules.mjs';
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { move, spawn, CFG, HZ, STEP_GRIP, GRIP, gripped, strode } from '../world.mjs';
import { padPoint } from '../obby-shapes.mjs';
import { WALK } from '../bowl-walk.mjs';
import { BOWL_LIP } from '../skate-bowl.mjs';
import { edgeIdle, edgeArm } from '../gait.mjs';
import { pmove, newState } from '../../system/public/aesthetic.computer/lib/pmove.mjs';
import { newRig, stepRig, idleHands, fidgetArm, stepVitals, treadOf, standOf, stepOf, stanceOf, dutyOf, LEG } from '../gait.mjs';

test('both feet ride a turning Campfire pad without a running cycle or footsteps',()=>{
  const p={alive:true,onGround:true,x:0,z:0,y:CFG.eyeHeight,yaw:0};
  const rig=newRig(p,0);
  for (let i=0;i<=150;i++) {
    const now=i*1000/60, yaw=i*.012, floor=Math.sin(yaw)*5;
    const roll=.08*Math.sin(yaw), pitch=.06*Math.sin(2*yaw);
    Object.assign(p,{x:i*.18,z:Math.sin(yaw)*7,yaw:yaw*180/Math.PI,y:floor+CFG.eyeHeight});
    p.obbyRide=[8,0,floor,roll,pitch,p.x,p.z,yaw];
    stepRig(rig,p,now);
    const {legs}=standOf(rig,p,floor,now);
    assert.ok(!rig.gait.moving && !rig.gait.strike && rig.amp<1e-8);
    for (const [j,leg] of legs.entries()) {
      const side=j ? -.125 : .125, [dx,dz]=padPoint({yaw,roll,pitch},side,0);
      assert.ok(leg.down);
      assert.ok(Math.hypot(leg.ankle[0]-p.x-dx,leg.ankle[2]-p.z-dz)<1e-6);
      assert.ok(Math.abs(leg.ankle[1]-floor-.075-side*Math.sin(roll)*Math.cos(pitch))<1e-6);
    }
  }
  p.x+=.15;
  stepRig(rig,p,2550);
  standOf(rig,p,p.y-CFG.eyeHeight,2550);
  assert.ok(rig.gait.moving,'a real step across the pad still moves the legs');
});

const N = (n, c) => Array.from({ length: n }, (_, i) => (typeof c === 'function' ? c(i) : c));
const SCENES = {
  run: N(180, { fwd: 1 }),
  walk: N(420, { fwd: 0.26 }), // (a stick barely pushed: 0.6 m/s)
  trot: N(240, { fwd: 0.3 }),
  jog: N(240, { fwd: 0.5 }),
  crouched: N(240, { fwd: 1, buttons: 2 }),
  strafe: N(180, { right: 1 }),
  back: N(180, { fwd: -1 }),
  diagonal: N(180, { fwd: 1, right: 1 }),
  'run then stop': [...N(90, { fwd: 1 }), ...N(120, {})],
  'turn on the spot': [...N(30, {}), ...N(240, (i) => ({ yaw: i * 1.5 })), ...N(60, { yaw: 360 })],
  'spin quickly': [...N(20, {}), ...N(90, (i) => ({ yaw: i * 12 })), ...N(60, { yaw: 1080 })], // (two turns a second)
  'run in a circle': N(360, (i) => ({ fwd: 1, yaw: i * 1.5 })),
  'start, stop, start': [...N(40, { fwd: 1 }), ...N(40, {}), ...N(40, { fwd: -1 }), ...N(40, {}), ...N(40, { right: 1 }), ...N(60, {})],
  'run and hop': [...N(60, { fwd: 1 }), ...N(200, { fwd: 1, buttons: 1 })],
  'look about while running': N(240, (i) => ({ fwd: 1, yaw: Math.sin(i / 9) * 70 })),
};
// The server's own steps, in a room wide enough to run in.
const ticks = (cmds) => { let p = { ...spawn(0, 1, 300), x: 0, z: 0, yaw: 0 }; const out = [p]; for (const c of cmds) { p = move(p, { fwd: 0, right: 0, yaw: 0, pitch: 0, buttons: 0, ...c }, [], 0, [], false, null, 300); out.push(p); } return out; };
// What is drawn at `fps`: the tick's own state at 60, between two ticks otherwise.
const frames = (states, fps) => {
  const out = [], end = (states.length - 1) / HZ;
  for (let n = 0; n / fps <= end; n++) {
    const t = (n / fps) * HZ, i = Math.min(states.length - 2, Math.floor(t)), k = t - i, a = states[i], b = states[i + 1]; let turn = b.yaw - a.yaw; turn -= Math.round(turn / 360) * 360;
    out.push({ ...(k < 0.5 ? a : b), x: a.x + (b.x - a.x) * k, y: a.y + (b.y - a.y) * k, z: a.z + (b.z - a.z) * k, yaw: a.yaw + turn * k, now: 1000 + (n / fps) * 1000 });
  }
  return out;
};
// The body drawn frame by frame, as view.mjs draws it: its rig, then where it stands.
const drawn = (fr) => { let r = null; return fr.map((p) => { r ||= newRig(p, p.now); stepRig(r, p, p.now); const floor = p.y - CFG.eyeHeight, s = standOf(r, p, floor, p.now); return { p, floor, base: s.base, legs: s.legs, gait: r.gait, phase: r.gait.phase, cutLoad: r.cutLoad, tilt: r.tilt }; }); };
// Over each run of frames in which a foot is down: how far its ankle is from where that run began (the worst of them), how far its shoe has turned, how many such stands there were, and how far the body went over each (`lengths`).
const slip = (rows) => {
  const out = { worst: 0, turned: 0, stands: 0, lengths: [] };
  for (const i of [0, 1]) { let from = null, at = null, gone = 0;
    for (const row of rows) { const l = row.legs[i]; if (!l.down) { if (from) out.lengths.push(gone); from = null; continue; }
      if (!from) { from = l; at = row.p; out.stands++; } else { out.worst = Math.max(out.worst, Math.hypot(l.ankle[0] - from.ankle[0], l.ankle[2] - from.ankle[2])); out.turned = Math.max(out.turned, Math.abs(l.yaw - from.yaw)); }
      gone = Math.hypot(row.p.x - at.x, row.p.z - at.z); } }
  return out;
};

test('a planted foot does not move: walking, running, strafing, backing, stopping, turning, at 30, 60 and 144 frames a second', (t) => {
  let worst = 0;
  for (const fps of [30, 60, 144]) for (const [name, cmds] of Object.entries(SCENES)) {
    const rows = drawn(frames(ticks(cmds), fps)), s = slip(rows);
    worst = Math.max(worst, s.worst);
    assert.ok(s.stands >= 2, `${name} at ${fps}: it stood on its feet (${s.stands} stands)`);
    assert.ok(s.worst < 1e-9, `${name} at ${fps}: a planted ankle moved ${s.worst} m across the ground`);
    assert.ok(s.turned < 1e-9, `${name} at ${fps}: a planted shoe turned ${s.turned} rad`);
    rows.forEach((row, n) => row.legs.forEach((l) => {
      // (The leg reaches: the ankle that is drawn is the foot that was put down, on the ground, not the nearest the leg could come to it.)
      const reach = Math.hypot(l.ankle[0] - l.hip[0], l.ankle[1] - l.hip[1], l.ankle[2] - l.hip[2]);
      assert.ok(reach < LEG[0] + LEG[1] - 0.004 - 1e-9, `${name} at ${fps}, frame ${n}: the leg is at its full length (${reach})`);
      if (l.down && row.p.onGround !== false) assert.ok(l.lift < 0.21 && l.lift > -1e-9, `${name} at ${fps}, frame ${n}: a planted ankle is ${l.lift} m over the ground`);
      for (const v of [...l.hip, ...l.knee, ...l.ankle]) assert.ok(Number.isFinite(v));
    }));
  }
  t.diagnostic(`worst slip of a planted ankle over every scene and frame rate: ${worst} m`);
});

test('a run is two feet in turn, a step as long as the speed makes it, with a flight between; a walk always has a foot down', () => {
  const run = drawn(frames(ticks(SCENES.run), 60)).slice(60), s = slip(run);
  // (10 m/s for two seconds: 2.22 m a step is nine footfalls, each foot stood on for 0.74 m of them.)
  assert.equal(stepOf(10).toFixed(2), '2.22');
  assert.ok(Math.abs(s.stands - 20 / stepOf(10)) <= 2, `${s.stands} footfalls in 20 m`);
  // (Seen at 144 frames a second, where a frame is 7 cm of the run.)
  for (const d of slip(drawn(frames(ticks(SCENES.run), 144)).slice(144)).lengths.slice(2, -2)) assert.ok(d > stanceOf(10) - 0.15 && d < stanceOf(10) + 0.02, `a foot stood for ${d} m of the run`);
  const flight = run.filter((r) => !r.legs[0].down && !r.legs[1].down).length / run.length;
  assert.ok(Math.abs(flight - (1 - 2 * dutyOf(10))) < 0.08, `in the air ${flight} of the time`);
  assert.ok(!run.some((r) => r.legs[0].down && r.legs[1].down), 'never both feet down at a sprint');
  // The two feet take turns: the one put down is never the one put down before.
  const falls = []; run.forEach((r, n) => r.legs.forEach((l, i) => { if (n && l.down && !run[n - 1].legs[i].down) falls.push(i); }));
  for (let k = 1; k < falls.length; k++) assert.notEqual(falls[k], falls[k - 1], 'left, right, left');
  const walk = drawn(frames(ticks(SCENES.walk), 60));
  assert.ok(walk.every((r) => r.legs[0].down || r.legs[1].down), 'a walk has a foot on the ground at every frame');
  assert.ok(dutyOf(0.6) > 0.5 && dutyOf(10) < 0.25);
});

test('a foot is put down ahead the way the body truly goes: sideways under a strafe, behind it going backwards', () => {
  for (const [name, way] of [['run', [0, 1]], ['back', [0, -1]], ['strafe', null], ['diagonal', null]]) {
    const st = ticks(SCENES[name]), rows = drawn(frames(st, 60)).slice(60), last = st[st.length - 1], go = way || [last.vx / Math.hypot(last.vx, last.vz), last.vz / Math.hypot(last.vx, last.vz)];
    let falls = 0;
    rows.forEach((r, n) => r.legs.forEach((l, i) => {
      if (!n || !l.down || rows[n - 1].legs[i].down) return;
      const ox = l.ankle[0] - l.hip[0], oz = l.ankle[2] - l.hip[2], ahead = ox * go[0] + oz * go[1], aside = Math.abs(ox * go[1] - oz * go[0]);
      falls++;
      assert.ok(ahead > 0.2 && aside < 0.15, `${name}: a foot came down ${ahead} m ahead of its hip and ${aside} m to a side of the way`);
    }));
    assert.ok(falls >= 6, `${name}: ${falls} footfalls`);
  }
});

test('a body that stops brings its feet under it and then stands; one that only stands never steps', () => {
  const rows = drawn(frames(ticks(SCENES['run then stop']), 60)), end = rows.slice(-45);
  for (const r of end) for (const l of r.legs) { assert.ok(l.down, 'both feet are down within 1.25 s of letting go'); assert.ok(Math.hypot(l.ankle[0] - l.hip[0], l.ankle[2] - l.hip[2]) < 0.12, 'each under its hip'); }
  const first = end[0].legs.map((l) => [l.ankle[0], l.ankle[2]]);
  for (const r of end) r.legs.forEach((l, i) => assert.ok(Math.hypot(l.ankle[0] - first[i][0], l.ankle[2] - first[i][1]) < 1e-9, 'and it does not shuffle'));
  const still = drawn(frames(ticks(N(300, {})), 60));
  assert.ok(still.every((r) => r.legs[0].down && r.legs[1].down), 'standing, breathing: no step');
});

test('turning where it stands, it steps round: the shoes are never far off the way the legs face', () => {
  const rows = drawn(frames(ticks(SCENES['turn on the spot']), 60));
  let lifts = 0;
  rows.forEach((r, n) => r.legs.forEach((l, i) => {
    if (n && !l.down && rows[n - 1].legs[i].down) lifts++;
    let off = (r.p.yaw * Math.PI) / 180 - l.yaw; off -= Math.round(off / (2 * Math.PI)) * 2 * Math.PI;
    assert.ok(Math.abs(off) < 0.75, `a shoe is ${off} rad off the body`); // (it is lifted at 0.4, once the other is down)
    assert.ok(Math.hypot(l.ankle[0] - l.hip[0], l.ankle[2] - l.hip[2]) < 0.3, 'and under it');
  }));
  assert.ok(lifts >= 8, `a whole turn took ${lifts} steps`);
  assert.ok(!rows.some((r) => !r.legs[0].down && !r.legs[1].down), 'one foot at a time');
});

test('nothing pops: a foot in the air and the trunk go smoothly from frame to frame', () => {
  for (const [name, cmds] of Object.entries(SCENES)) {
    const rows = drawn(frames(ticks(cmds), 60));
    rows.forEach((r, n) => { if (!n) return; const was = rows[n - 1];
      // (The trunk against the body's own height: its bob and how far it has sunk to its stride. A landing gives at the knees, which is quicker.)
      const landed = r.p.onGround !== was.p.onGround || rows.slice(Math.max(0, n - 12), n).some((q) => q.p.onGround === false);
      if (!landed) assert.ok(Math.abs((r.base - r.floor) - (was.base - was.floor)) < 0.035, `${name}, frame ${n}: the trunk went ${(r.base - r.floor) - (was.base - was.floor)} m in a frame`);
      r.legs.forEach((l, i) => { const b = was.legs[i], d = Math.hypot((l.ankle[0] - l.hip[0]) - (b.ankle[0] - b.hip[0]), (l.ankle[2] - l.hip[2]) - (b.ankle[2] - b.hip[2])) * 60; assert.ok(d < 20, `${name}, frame ${n}: a foot went ${d} m/s against its hip`); });
    });
  }
});

test('third-person walking plants a shoe and transfers weight into either cut and through a reversal', () => {
  for (const fps of [30, 60, 144]) {
    for (const [input, side] of [[{right: 1}, 1], [{right: -1}, -1], [{fwd: -1}, 0]]) {
      const states = ticks([...N(78, {fwd: 1, freeWalk: true}), ...N(100, {...input, freeWalk: true})]);
      const poses = drawn(frames(states, fps));
      const changing = poses.filter(row => row.p.now >= 2300 && row.p.now < 2800);
      const load = Math.max(...changing.map(row => row.cutLoad));
      assert.ok(load > .3 && load <= 1, 'the change compresses the planted stance');
      if (side) assert.ok(Math.max(...changing.map(row => side*row.tilt)) > .09, 'banks into the cut');
      assert.ok(poses.at(-1).cutLoad < .002, 'weight returns to the ordinary running gait');
      const plant = slip(changing);
      assert.ok(plant.stands >= 2 && Math.max(...plant.lengths) > .1, 'body moves over a supporting foot');
      assert.ok(plant.worst < .005 && plant.turned < 1e-6, 'the supporting shoe stays fixed through the turn');
    }
  }
});

test('cut poses disengage for ordinary movement, slides, jumps, bikes and climbing', () => {
  const frames = ticks([...N(60, {fwd: 1, freeWalk: true}), ...N(70, {right: 1, freeWalk: true})]);
  for (const condition of [{freeWalk:false}, {onGround:false}, {bike:true}, {footTrick:'slide'}, {climbYaw:0}]) {
    const rig = newRig(frames[0], 0), normal = newRig(frames[0], 0);
    for (const [i,state] of frames.entries()) {
      const p = {...state,...condition}, now = 1000 + i*1000/HZ;
      stepRig(rig,p,now);
      stepRig(normal,{...p,freeWalk:false},now);
      assert.equal(rig.cutLoad,0);
      assert.deepEqual(standOf(rig,p,0,now),standOf(normal,p,0,now));
    }
  }
});

test('the page is given the module, and the legs it draws are these', () => {
  const view = readFileSync(new URL('../view.mjs', import.meta.url), 'utf8');
  assert.match(view, /from '\.\/gait\.mjs'/);
  assert.match(view, /standOf\(rig, p, base, now, i,/);
  assert.ok(browserModules.includes('gait'));
});

test('step grip is off, and off the step is as it was; on, a sprint is as fast and stops about as short', (t) => {
  assert.equal(STEP_GRIP, false);
  assert.ok(!('stride' in ticks(N(30, { fwd: 1 })).at(-1)), 'off, a body has no count of strides');
  assert.deepEqual([GRIP.step, GRIP.perSpeed, GRIP.stance, GRIP.ratio].map((n) => +n.toFixed(6)), [stepOf(0), stepOf(1) - stepOf(0), stanceOf(100), stanceOf(0) / stepOf(0)].map((n) => +n.toFixed(6)), "world.mjs's numbers for it are gait.mjs's");
  // On, as move would run it: the config for where the body is in its stride, the step, the count.
  const dt = 1 / HZ, sp = (s) => Math.hypot(s.vx, s.vz), flat = { ...CFG, obstacles: null }, cmd = (c) => ({ fwd: 0, right: 0, yaw: 0, pitch: 0, buttons: 0, dt, ...c });
  const run = (on, cmds, s = newState({ cfg: flat })) => cmds.map((c) => { const next = pmove(s, cmd(c), on && s.onGround ? gripped(s, flat) : flat); if (on) next.stride = strode(s, next); return (s = next); });
  const cmds = [...N(90, { fwd: 1 }), ...N(30, { right: 1, buttons: 1 }), ...N(60, {})];
  assert.deepEqual(run(true, cmds), run(true, cmds), 'the same from the same, tick for tick: prediction replays it');
  const sprint = run(true, N(240, { fwd: 1 })), steady = sprint.slice(120), mean = steady.reduce((a, s) => a + sp(s), 0) / steady.length;
  assert.ok(sprint.at(-1).stride > 0);
  assert.ok(Math.abs(mean - 10) < 0.1, `mean ${mean} m/s`);
  assert.ok(Math.max(...steady.map(sp)) < 10.2 && Math.min(...steady.map(sp)) > 9.3, 'it pulses a little with the step');
  assert.ok(Math.abs(sprint.at(-1).z - run(false, N(240, { fwd: 1 })).at(-1).z) < 0.4, 'as far in four seconds');
  const stops = []; for (let k = 100; k < 160; k++) { const a = run(true, N(k, { fwd: 1 })); stops.push(run(true, N(120, {}), a.at(-1)).at(-1).z - a.at(-1).z); }
  const plain = run(false, N(100, { fwd: 1 })), stop = run(false, N(120, {}), plain.at(-1)).at(-1).z - plain.at(-1).z;
  const hop = run(true, [...N(90, { fwd: 1 }), ...N(60, { fwd: 1, buttons: 1 })]).slice(89), land = hop.findIndex((s, i) => i > 2 && s.onGround);
  t.diagnostic(`with step grip: a sprint ${Math.min(...steady.map(sp)).toFixed(2)} to ${Math.max(...steady.map(sp)).toFixed(2)} m/s (mean ${mean.toFixed(3)}); a stop from it ${Math.min(...stops).toFixed(2)} to ${Math.max(...stops).toFixed(2)} m (mean ${(stops.reduce((a, b) => a + b) / stops.length).toFixed(2)}; ${stop.toFixed(2)} m as it is); a running jump ${(hop[land].z - hop[0].z).toFixed(2)} m`);
  assert.ok(Math.abs(stop - 0.813) < 0.01 && Math.max(...stops) < 2 && Math.min(...stops) > 0.2);
  assert.ok(Math.abs(hop[land].z - hop[0].z - 7) < 0.4);
});

test('the ground as it is: a sprint is 10 m/s in seven ticks, stops in 0.81 m, and a running jump carries 7 m', () => {
  const st = ticks([...N(60, { fwd: 1 }), ...N(60, {})]), sp = (p) => Math.hypot(p.vx, p.vz);
  assert.ok(Math.abs(sp(st[60]) - 10) < 1e-9);
  assert.equal(st.findIndex((p) => sp(p) > 9.99), 7);
  assert.ok(Math.abs(st[120].z - st[60].z - 0.813) < 0.01);
  assert.equal(st.slice(60).findIndex((p) => sp(p) === 0), 13);
  const hop = ticks([...N(60, { fwd: 1 }), { fwd: 1, buttons: 1 }, ...N(80, { fwd: 1 })]).slice(60), land = hop.findIndex((p, i) => i > 2 && p.onGround);
  assert.ok(Math.abs(hop[land].z - hop[0].z - 7) < 0.2, `a running jump carried ${hop[land].z - hop[0].z} m`);
});

test('empty hands rest, alternate and sometimes stretch together at any frame rate', () => {
  const p = spawn(0), ahead = {x:0,z:1}, right = {x:1,z:0};
  for (const fps of [30,60,144]) {
    const g = newRig(p,0).gait, poses = [];
    for (let i=0;i<fps*23;i++) {
      const f = idleHands(g,p,1000*i/fps,true);
      if (i % fps) continue;
      const visible = [];
      for (const side of [-1,1]) {
        const wrist = [0,-.53,.04];
        if (f) fidgetArm(f,side,wrist,[side,0,-1],[0,0,0],ahead,right);
        assert.ok(Math.hypot(...wrist) < .58);
        if (wrist[1]>0) visible.push(side);
      }
      poses.push(visible);
    }
    assert.deepEqual([0,3,4,6,11,14,20,22].map(t=>poses[t]), [[],[],[1],[],[-1],[],[-1,1],[]]);
  }
});

const lip = {...spawn(0), x:0, y:WALK.y+CFG.eyeHeight, z:BOWL_LIP+.35, yaw:0, onGround:true};
function atEdge(p, seconds=2, hz=60, reduced=false) {
  const g = {};
  for(let i=0;i<hz*2;i++) edgeIdle(g,p,i/hz*1000,i/hz,1,true,reduced);
  return edgeIdle(g,p,2000,seconds,1,true,reduced);
}
function wrist(e, shoulder, side=1, whole=true) {
  const to = [0,0,0];
  edgeArm(e,side,to,[0,0,-1],shoulder,{x:0,z:1},{x:-1,z:0},whole);
  assert.ok(Math.hypot(...to.map((v,i)=>v-shoulder[i])) < .58);
  return to;
}

test('the lip has a lookout, a low brace and a prone chin prop on the room clock', () => {
  const crouch = {...lip,crouchT:1,y:WALK.y+CFG.crouchEyeHeight};
  const prone = {...lip,layout:true,prone:true,proneT:1,y:WALK.y+.43};
  const high = atEdge(lip), low = atEdge(crouch), flat = atEdge(prone);
  for(const p of [lip,crouch,prone]) {
    assert.deepEqual(atEdge(p,2,30),atEdge(p,2,144));
    assert.notEqual(atEdge(p,2).nod,atEdge(p,4).nod);
    assert.deepEqual(atEdge(p,2,60,true),atEdge(p,4,60,true));
  }
  assert.ok(low.lean>high.lean && flat.nod<0);
  assert.ok(wrist(high,[0,0,0])[1]>.2);
  assert.ok(wrist(low,[0,0,0],-1)[1]<-.35);
  assert.ok(wrist(flat,[0,0,0],-1)[2]<.1);
});

test('the bowl lookout keeps the right hand down in first person', () => {
  for (const reduced of [false,true]) {
    const edge = atEdge(lip,2,60,reduced);
    const shoulder = [-.27,lip.y-.43,lip.z];
    assert.ok(wrist(edge,shoulder,1,false)[1] < shoulder[1]-.4);
  }
});

test('both hands find the rail, then one drops to the middle bar when ducking', () => {
  for(const whole of [false,true]) for(const crouchT of [0,1]) for(const side of [-1,1]) {
    const p = {...lip,z:WALK.railAt-.4,crouchT,y:lip.y-crouchT*.5};
    const [x,y,z] = wrist(atEdge(p),[-side*.27,p.y-.43,p.z+.12],side,whole);
    assert.ok(Math.abs(Math.hypot(x,z)-WALK.railAt)<1e-6);
    const height = crouchT && side<0 ? .525 : WALK.rail;
    assert.ok(Math.abs(y-WALK.y-height-.047)<1e-6);
  }
});

test('no edge idle in motion, on the bank, or during another action', () => {
  for(const action of [{z:0},{z:BOWL_LIP-.5},{z:WALK.inner+1},{vx:.6},{onGround:false},
      {swimming:true},{emote:{}},{monowheel:{}},{footTrick:'slide'},{limp:true},{tabFit:1}])
    assert.equal(atEdge({...lip,...action}),null);
  const g={};
  for(let i=0;i<15;i++) edgeIdle(g,lip,i*100,0,1,true);
  assert.ok(edgeIdle(g,lip,1500,0,1,true));
  assert.ok(edgeIdle(g,{...lip,vz:.5},1550,0,1,true).w<1);
  assert.equal(edgeIdle(g,{...lip,vz:.5},1650,0,1,true),null);
  assert.equal(edgeIdle(g,lip,1700,0,1,false),null);
});

test('starting a walk lowers idle hands and other actions take priority immediately', () => {
  const p = spawn(0), g = newRig(p,0).gait;
  idleHands(g,p,0,true);
  const walk = {...p,vx:1};
  assert.equal(idleHands(g,walk,3900,true).release,1);
  assert.equal(idleHands(g,walk,4000,true).release,.5);
  assert.equal(idleHands(g,walk,4100,true),null);
  assert.equal(idleHands(g,p,4200,true),null);
  for (const action of [null,{onGround:false},{swimming:true},{sitting:true},{bike:true},
    {emote:{}},{paxPull:1},{monowheel:{}},{punchL:0},{punchR:0},{kickTick:0},{crouchT:.4}]) {
    const gait = newRig(p,0).gait;
    idleHands(gait,p,0,true);
    assert.ok(idleHands(gait,p,4000,true));
    assert.equal(idleHands(gait,{...p,...action},4010,!!action),null);
    assert.equal(idleHands(gait,p,4020,true),null);
  }
});

test('arming and firing raise pulse and breathing, then recover with continuous phases', () => {
  const rig = { dt: 1 / 60, vf: 0, vs: 0 };
  function sample(armed, firing, seconds) {
    let beats = 0, breaths = 0;
    for (let i = 0; i < seconds * 60; i++) {
      stepVitals(rig, 0, armed, firing);
      beats += Number(rig.beat); breaths += Number(rig.inhale);
    }
    return { beats, breaths, bpm: rig.bpm };
  }
  const rest = sample(false, false, 12), armed = sample(true, false, 12);
  rig.vf = 6;
  const action = sample(true, true, 12);
  assert.ok(armed.bpm > rest.bpm + 9 && action.bpm > armed.bpm + 30);
  assert.ok(action.beats > armed.beats && action.breaths > rest.breaths);
  rig.vf = 0;
  assert.ok(sample(false, false, 40).bpm < rest.bpm + 1);
});

test('an irregular 10–20 fps display still produces the heartbeat shown in BPM', () => {
  const rig = {dt:.05, vf:0, vs:0}, times=[];
  let now = 0;
  for (let frame=0; now < 30000; frame++) {
    stepVitals(rig, 0, false, false, 100, now);
    if (rig.beat) times.push(now);
    now += [100,50,60,90][frame % 4];
  }
  assert.equal(rig.bpm, 66);
  assert.equal(times.length, Math.floor((rig.vitalsAt / 1000 + rig.dt) * rig.bpm / 60));
  const average = (times.at(-1) - times[0]) / (times.length - 1);
  assert(Math.abs(60000 / average - rig.bpm) < .3);
});

test('a neutral airborne tuck visibly draws both ankles up and forward and releases', () => {
  const base={...spawn(0),onGround:false,x:0,y:12,z:0,yaw:0,vy:0};
  const pose = buttons => drawn(Array.from({length:45},(_,i)=>({...base,footButtons:buttons(i),now:1000+i*16}))).at(-1);
  const open=pose(()=>0), tuck=pose(()=>2), released=pose(i=>i<12?2:0);
  for(let i=0;i<2;i++) {
    assert.ok(tuck.legs[i].ankle[1]-open.legs[i].ankle[1]>.22);
    assert.ok(tuck.legs[i].ankle[2]-open.legs[i].ankle[2]>.13);
    assert.ok(Math.abs(released.legs[i].ankle[1]-open.legs[i].ankle[1])<.01);
  }
});

// 🦒 The head stays on the neck however the trunk leans, rolls and turns and however much less the head does (gait.mjs headOnNeck): its NECK point is drawn on the trunk's.
test('the head turns about the top of the neck, not the feet', async () => {
  const { headOnNeck, turnedPoint, NECK } = await import('../gait.mjs');
  for (const [lean, tilt, yaw, headYaw] of [[0.35, 0, 0.4, 0.4], [-0.2, 0.25, 2.1, 2.1], [0.5, -0.3, -1, -0.6], [3.0, 0.1, 0, 0]]) {
    const at = [1.5, 0.2, -3], trunk = { yaw, lean, tilt }, head = { yaw: headYaw, lean: lean * 0.55, tilt: tilt * 0.6 };
    const o = headOnNeck(...at, trunk, head);
    const n = turnedPoint([0, NECK, 0], yaw, lean, tilt), h = turnedPoint([0, NECK, 0], headYaw, head.lean, head.tilt);
    for (let k = 0; k < 3; k++) assert.ok(Math.abs(at[k] + n[k] - (o[k] + h[k])) < 1e-9, `neck apart at lean ${lean}`);
    // (Turned about the feet as it was, the two would be a run's hand's breadth apart.)
    if (lean === 0.35) assert.ok(Math.hypot(n[0] - h[0], n[1] - h[1], n[2] - h[2]) > 0.1);
  }
});

test('contacts and snare stay on the pulse as effort changes, across frame rates', () => {
  for (const fps of [15,30,60,144]) for (const speed of [1,3,10]) {
    const p = {x:0,z:0,yaw:0,onGround:true}, rig = newRig(p,0);
    let previous, beats = 0, snares = 0;
    for (let i=0; i<fps*10; i++) {
      const t = 1000*i/fps;
      if (i<fps*9) p.z += speed/fps;
      p.onGround = i<fps*8 || i>=fps*9;
      stepRig(rig,p,t);
      stepVitals(rig,0,false,false);
      standOf(rig,p,0,t);
      const hit = rig.gait.strike;
      if (i>=fps*8) assert.equal(hit,null,'no strikes midair or at rest');
      if (!hit) continue;
      assert.ok(rig.gait.feet[hit.side].down);
      assert.notEqual(previous,hit.side);
      previous = hit.side;
      const phase = rig.heartPhase - (hit.accent ? .5 : 0);
      assert.ok(phase>=0 && phase<=rig.bpm/(60*fps)+1e-8);
      if (hit.accent) snares++;
      else beats++;
    }
    assert.ok(beats>=8);
    if (speed===1) assert.equal(snares,0);
    else assert.ok(Math.abs(beats-snares)<=1);
  }
});

test('an idle swimmer bobs, sculls and alternates kicks at the surface without moving the simulation', () => {
  const surface = 2.55;
  const p = Object.freeze({ ...spawn(0), y: surface + .48, swimming: true, onGround: false });
  const span = values => Math.max(...values) - Math.min(...values);
  for (const fps of [30, 60, 144]) {
    const r = newRig(p, 0);
    const trunk = [], hands = [], feet = [];
    for (let frame = 0; frame <= 4 * fps; frame++) {
      const now = frame * 1000 / fps;
      stepRig(r, p, now);
      const t = treadOf(r, p, surface, 0);
      assert.equal(t.weight, 1);
      const base = p.y - CFG.eyeHeight;
      const body = standOf(r, p, base, now, 0, false, base, t);
      trunk.push(body.base);
      hands.push(t.out);
      assert.ok(Math.hypot(t.out, t.down, t.forward) < .58, 'hand stays in reach');
      feet.push(body.legs[0].ankle[1] - body.legs[1].ankle[1]);
      for (const {hip, knee, ankle} of body.legs) {
        const length = (a, b) => Math.hypot(...a.map((x, i) => x - b[i]));
        assert.ok(Math.abs(length(hip, knee) - LEG[0]) < 1e-6);
        assert.ok(Math.abs(length(knee, ankle) - LEG[1]) < 1e-6);
      }
      if (frame) assert.ok(Math.abs(body.base - trunk[frame-1]) * fps < .3);
    }
    assert.ok(span(trunk) > .14 && span(trunk) < .22);
    assert.ok(span(hands) > .26);
    assert.ok(Math.min(...feet) < -.17 && Math.max(...feet) > .17);
  }
});

test('idle swimmer motion fades into a stroke and stops underwater, on boats and on land', () => {
  const p = {x:0, y:.48, z:0, yaw:0, swimming:true, onGround:false};
  const r = stepRig(newRig(p, 0), p, 0);
  for (const change of [{swimming:false}, {boat:true}, {onGround:true}, {y:-.02}, {y:1.2}])
    assert.equal(treadOf(r, {...p, ...change}, 0, 0), null);
  assert.notEqual(treadOf(r, p, 0, 0).lift, treadOf(r, p, 0, 1).lift);
  r.vf = 1;
  assert.ok(treadOf(r, p, 0, 0).weight < .6);
  r.vf = 2;
  assert.equal(treadOf(r, p, 0, 0), null);
});

test('the monitor follows danger beats, flatlines once and resets on respawn', () => {
  const rig = {vf:0,vs:0,dt:0};
  const player = {life:1,alive:true};
  const step = (now,hp) => stepVitals(rig,0,false,false,hp,now,player);
  step(0,100);
  rig.heartPhase=.99;
  step(20,25);
  assert.equal(rig.monitor,'beep');
  step(40,25);
  assert.equal(rig.monitor,null);
  rig.heartPhase=.99;
  step(60,100);
  assert.ok(rig.beat && !rig.monitor);
  player.alive=false;
  step(80,0);
  assert.equal(rig.monitor,'flatline');
  assert.equal(rig.bpm,0);
  step(110,0);
  assert.equal(rig.monitor,null);
  assert.equal(rig.pulseChanged,80);
  player.alive=true;
  player.life++;
  step(320,100);
  assert.equal(rig.pulseChanged,320);
  assert.equal(rig.bpm,66);
});
