// Metres in the space below the bowl. Positive x is the swimmer's right.
export const gate = { x: .95, z: 11, radius: 1.65 };
export const chamber = { width: 7, height: 5, end: 27 };
export const pullSeconds = 1.6;
export const drop = 4, warning = drop - 1.15;
const clamp = (n, a, b) => Math.max(a, Math.min(b, n));
export const descent = () => ({ phase:'sink', x:0, y:0, z:0, elapsed:0, ready:false });

// Match the Rax camera. Yaw decreases to the right and the scene mirrors x.
export function swimAxes(yaw = 0, pitch = 0) {
  const a = -yaw * Math.PI/180, b = pitch * Math.PI/180;
  const sin = Math.sin(a), cos = Math.cos(a);
  return {
    forward: {x:sin*Math.cos(b), y:Math.sin(b), z:cos*Math.cos(b)},
    right: {x:cos, z:-sin},
  };
}

// Sample the same arc at room ticks and between packets on the camera.
// The stroke clears the lip, then the fall reaches sky entry speed (22 m/s).
export function pullPose(state, time) {
  const t = clamp(time,0,pullSeconds);
  return {...state, pull:t,
    z:state.z + 1.8*(Math.exp(-3*t)-Math.exp(-3*state.pull)),
    y:state.y - 11*(t*t-state.pull*state.pull)/pullSeconds,
  };
}

// A held direction from the fall can't opt in. A missing packet can't
// release it or sustain a stroke indefinitely. Run once per room tick.
export function swim(state, command, dt) {
  if (state.phase === 'pull') {
    const s = pullPose(state,state.pull+dt);
    if (s.pull >= pullSeconds-1e-6) s.phase = 'return';
    return s;
  }
  const s = {...state};
  if (s.phase === 'return') return s;
  if (command) {
    s.forward = command.fwd || 0;
    s.side = command.right || 0;
    s.vertical = (command.buttons & 1) - ((command.buttons >> 1) & 1);
    s.yaw = command.yaw ?? 0;
    s.pitch = command.pitch ?? 0;
    s.age = 0;
    if (Math.hypot(s.forward,s.side)<.18 && !(command.buttons & 3)) s.ready = true;
  } else s.age = (s.age || 0) + dt;
  // Allow a slow client to sustain the approach between input packets.
  const fresh = s.ready && s.age < (s.phase === 'sink' ? .25 : .12);
  const moving = Math.hypot(s.forward,s.side)>.18;
  const drive = fresh && moving;
  const f = drive ? s.forward : 0;
  const r = drive ? s.side : 0;

  const up = fresh ? s.vertical : 0;
  // The descent has one deadline. Only crossing the opening stops it.
  const pushing = f > .18;
  if (s.phase === 'sink') {
    s.elapsed += dt;
    if (s.elapsed >= drop-1e-6) return {...s,phase:'return'};
    if (!drive && !up) {
      // A short packet gap stops propulsion before buoyancy gives out.
      if (s.ready && s.age < .35 && (moving || s.vertical)) return s;
      s.y = Math.max(-6,s.y-dt);
      return s;
    }
  }
  const {forward,right} = swimAxes(s.yaw,s.pitch);
  const dx = f*forward.x + r*right.x, dz = f*forward.z + r*right.z;
  const dy = f*forward.y + up;
  const stride = 5*dt / Math.max(1,Math.hypot(dx,dy,dz));
  const inside = s.phase === 'hall';
  const w = inside ? chamber.width-.5 : 14, h = inside ? chamber.height-.5 : 6;
  s.x = clamp(s.x + dx*stride,-w,w);
  s.y = clamp(s.y + dy*stride,-h,h);

  // One opening, tested from either side. Only a fresh outward stroke
  // from inside can leave. Sliding along the wall never counts.
  const aligned = Math.hypot(s.x-gate.x,s.y) < gate.radius;
  const z = s.z + dz*stride;
  if (inside) {
    if (aligned && dz<0 && z<=gate.z) return {...s,phase:'pull',pull:0,z};
    s.z = clamp(z,aligned ? gate.z : gate.z+.4,chamber.end-.5);
  } else {
    const entering = aligned && pushing && dz>0;
    if (entering && z>=gate.z) s.phase='hall';
    s.z = clamp(z,-12,entering ? chamber.end-.5 : Math.max(s.z,gate.z-.4));
  }
  return s;
}
