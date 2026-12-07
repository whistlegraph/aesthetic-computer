// Run directly for the report. --ticks adds the per-tick coast trace (CSV).
import { registerHooks } from 'node:module';
import { pathToFileURL } from 'node:url';
import { CFG, DT, move, spawn, STAGE_HALF as half, slabOf, eyeHeightOf } from '../world.mjs';
import { bowlHeight } from '../skate-bowl.mjs';
import { SKATE } from '../skateboard.mjs';

const roof = [{ ...slabOf(half), round: half }];
const types = ['monowheel', 'skateboard'];
const h = p => p.y - eyeHeightOf(p);
const bodySpeed = p => Math.hypot(p.vx, p.vy, p.vz);
const energy = p => CFG.gravity * h(p) + .5 * (p.onGround ? p.monowheel.speed ** 2 : bodySpeed(p) ** 2);
function step(p, cmd = {}, fixed = roof) {
  return move(p, { yaw: p.yaw, pitch: 0, fwd: 0, right: 0, buttons: 0, ...cmd }, [], 0, fixed, false, null, half);
}
function rider(type, x, yaw, speed = 0) {
  const y = bowlHeight(x, 0, half) + CFG.eyeHeight;
  const p = move({ ...spawn(0), x, y, z: 0, yaw }, { yaw, bike: true, buttons: 0 }, [], 0, roof, false, null, half,
    [type + '-1', x, y, 0, yaw, -1, -1]);
  return { ...p, x, y, z: 0, yaw, onGround: true, vx: Math.sin(yaw * Math.PI / 180) * speed, vy: 0, vz: 0,
    monowheel: { type, speed, roll: 0, slope: 0 } };
}
export function coast(type, schedule = [DT], trace, variableWorld) {
  let p = rider(type, 13.5, 270), t = 0, i = 0, last = p, apex = null, cross = null, minX = p.x;
  const crossings = [];
  const initial = energy(p);
  trace?.(0, 0, p, initial);
  while (t < 10 - 1e-8) {
    const dt = schedule[i % schedule.length];
    last = p;
    if (variableWorld) {
      variableWorld.setProbeDT(dt);
      p = variableWorld.move(p, { yaw: p.yaw, pitch: 0, fwd: 0, right: 0, buttons: 0, dt }, [], 0, roof, false, null, half);
    } else {
      p = step(p, { dt });
    }
    t += dt;
    i++;
    trace?.(i, t, p, energy(p));
    minX = Math.min(minX, p.x);
    if (last.x * p.x < 0) {
      const fraction = last.x / (last.x - p.x);
      crossings.push(energy(last) + fraction * (energy(p) - energy(last)));
    }
    if (last.x > 0 && p.x <= 0) cross ??= t;
    if (p.x < -10.3 && p.x >= last.x && !apex) apex = { height: h(last), drift: energy(last) - initial };
  }
  return { initial, cross, apex, minX, crossings, x: p.x };
}
const fmt = n => typeof n === 'number' ? n.toFixed(3) : n ?? '—';
function table(title, rows) {
  console.log('\n## ' + title + '\n\n| Measure | Monowheel | Skateboard |\n|---|---:|---:|');
  for (const [name, ...values] of rows) console.log('| ' + [name, ...values.map(fmt)].join(' | ') + ' |');
}
const row = (label, fn) => [label, ...types.map(fn)];
const wall = { type: 'box', xMin: 1, xMax: 1.04, yMin: -1, yMax: 6, zMin: -2, zMax: 2 };
export function impact(type, speed, throttle = 0) {
  let p = rider(type, 0, 90, speed), contact, tunnel = false;
  for (let i = 0; i < 120; i++) {
    const before = p;
    p = step(p, { fwd: throttle }, [...roof, wall]);
    tunnel ||= p.x > wall.xMax;
    if (!contact && before.vx > 1 && Math.abs(p.vx) < .01) contact = {
      before: before.vx, body: bodySpeed(p), stored: p.monowheel.speed, mph: p.landingHit?.mph ?? 0,
      bail: !!p.monowheel.bail };
  }
  return { ...contact, tunnel };
}
export function powered(type, speed = 0) {
  let p = rider(type, -6, 90, speed), top = speed, air = 0, through = false, finite = true, flight;
  for (let i = 0; i < 900; i++) {
    const before = p;
    p = step(p, { fwd: 1 });
    top = Math.max(top, Math.abs(p.monowheel.speed));
    finite &&= [p.x,p.y,p.z,p.vx,p.vy,p.vz,p.monowheel.speed].every(Number.isFinite);
    through ||= Math.hypot(p.x,p.z) > half && h(p) < bowlHeight(half,0,half);
    if (before.onGround && !p.onGround) {
      air++;
      flight ??= { before: Math.abs(before.monowheel.speed), launch: bodySpeed(p), apex: h(p) };
    }
    if (flight && flight.after === undefined) {
      flight.apex = Math.max(flight.apex, h(p));
      if (!before.onGround && p.onGround) Object.assign(flight, { incoming: bodySpeed(before), after: Math.abs(p.monowheel.speed) });
    }
  }
  return { top, air, through, finite, flight };
}
// Replay each pumped step from exactly the same state with the pump released.
// Both skateboard commands crouch to suppress strokes. Only forward loads the curve.
export function pump(type) {
  let p = rider(type, 10, 90, 16), work = 0, ticks = 0;
  while (p.onGround && p.x < half * .965 && ticks < 180) {
    const skate = type === 'skateboard';
    const control = step(p, { duck: skate });
    p = step(p, { duck: true, fwd: skate ? 1 : 0 });
    work += .5 * (p.monowheel.speed ** 2 - control.monowheel.speed ** 2);
    ticks++;
  }
  return { work, ticks, end: p.x };
}
export function turbo(type) {
  let p = rider(type, -9, 90, 9), on, reset, peak = 0;
  for (let i = 1; i <= 1800; i++) {
    p = step(p, { fwd: i <= 120 ? 1 : 0 });
    peak = Math.max(peak, p.monowheel.charge);
    if (p.monowheel.turbo) on ??= i;
    else if (on) reset ??= i;
  }
  return { on, reset, peak };
}
// A diagnostic copy changes only the clock binding, in memory. Helpers with
// their own 60 Hz assumptions deliberately retain those assumptions.
async function clockExperiment() {
  const url = new URL('../world.mjs?probe-clock', import.meta.url).href;
  const hook = registerHooks({ load(id, context, next) {
    const loaded = next(id, context);
    if (id !== url) return loaded;
    const source = loaded.source.toString();
    const clock = 'export const DT = 1 / HZ;';
    if (!source.includes(clock)) throw Error('world clock declaration changed');
    return { ...loaded, source: source.replace(clock,
      'export let DT = 1 / HZ; export function setProbeDT(dt) { DT = dt; }') };
  } });
  try { return await import(url); } finally { hook.deregister(); }
}
async function report() {
  const c = types.map(t => coast(t));
  table('Coast from x = 13.5 m', [
    ['Release energy (J/kg)', ...c.map(v => v.initial)],
    ['First opposite apex (m)', ...c.map(v => v.apex?.height)],
    ['Energy change to first opposite apex (J/kg)', ...c.map(v => v.apex?.drift)],
    ['Furthest opposite x (m)', ...c.map(v => v.minX)],
    ...Array.from({length: Math.max(...c.map(v => v.crossings.length))}, (_, i) =>
      ['ΔE to centre ' + (i+1) + ' from previous centre or release (J/kg)', ...c.map(v => v.crossings[i] === undefined ? null : v.crossings[i] - (i ? v.crossings[i-1] : v.initial))]),
    ['First centre crossing (s)', ...c.map(v => v.cross)],
  ]);
  table('One move per callback, 10 wall-clock seconds', [
    ...Object.entries({ '60 Hz': [DT], '30 Hz': [1/30], '20 Hz': [1/20], 'jitter 1/60, 3/60 s': [DT, 3*DT] }).map(([name, schedule]) =>
      row(name + ' · first centre crossing (s)', t => coast(t, schedule).cross)),
  ]);
  const variable = await clockExperiment();
  const schedules = { '60 Hz': [DT], '30 Hz': [1/30], '20 Hz': [1/20], 'jitter': [DT,3*DT] };
  table('Experimental variable world DT · centre time (s) / first centre ΔE (J/kg) / opposite apex (m)',
    Object.entries(schedules).map(([name,schedule]) => row(name, type => {
      const run = coast(type, schedule, undefined, variable);
      return [run.cross, run.crossings[0] - run.initial, run.apex?.height].map(fmt).join(' / ');
    })));
  const power = types.map(t => powered(t));
  table('Full forward from rest, 15 s', [
    ['Peak ride speed (m/s)', ...power.map(p => p.top)],
    ['Ground-to-air transitions', ...power.map(p => p.air)],
    ['Outside roof below coping height', ...power.map(p => p.through)],
    ['Passed wall in separate powered run', ...types.map(t => impact(t, 0, 1).tunnel)],
    ['Finite throughout', ...power.map(p => p.finite)],
  ]);
  const pumps = types.map(pump);
  table('One outward pump pass from 16 m/s', [
    ['Pump work (J/kg)', ...pumps.map(p => p.work)],
    ['Whole-bank reference (J/kg)', ...types.map(() => SKATE.legs * 1.4)],
    ['Last x (m)', ...pumps.map(p => p.end)],
  ]);
  const air = types.map(t => powered(t, 19).flight);
  table('First lip air, 19 m/s run-in, full forward', [
    ...Object.entries({before:'Ride speed before launch',launch:'Body speed at launch',incoming:'Body speed before touchdown',after:'Ride speed at touchdown'}).map(([k,label]) => [label + ' (m/s)', ...air.map(a => a?.[k])]),
    ['Peak feet height (m)', ...air.map(a => a?.apex)],
  ]);
  table('Head-on wall, 4 cm thick', [5,10,19].map(v => row(v + ' m/s seed · in / body out / ride out / hit mph / bail / tunnel', t => {
    const r = impact(t,v);
    return [r.before,r.body,r.stored,r.mph,r.bail,r.tunnel].map(fmt).join(' / ');
  })));
  const boosts = types.map(turbo);
  table('Turbo from 9 m/s, 2 s forward then 28 s coast', [
    ['Peak charge', ...boosts.map(b => b.peak)],
    ['First active tick', ...boosts.map(b => b.on)],
    ['First inactive tick after activation', ...boosts.map(b => b.reset)],
  ]);
  if (process.argv.includes('--ticks')) {
    console.log('board,tick,seconds,x_m,feet_m,ride_mps,body_mps,energy_J_per_kg');
    for (const type of types) coast(type, [DT], (i,t,p,e) =>
      console.log([type,i,t,p.x,h(p),p.monowheel.speed,bodySpeed(p),e].join(',')));
  }
}
if (process.argv[1] && import.meta.url === pathToFileURL(process.argv[1]).href) await report();
