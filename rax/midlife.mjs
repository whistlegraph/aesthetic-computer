// Metres in the space below the bowl. Positive x is the swimmer's right.
export const gate = { x: .95, z: 11, radius: 1.65 };
export const chamber = { width: 7, height: 5, end: 27 };
// A dry death has a ceiling entrance and a separate opening in the floor.
// Straight ahead always leads to the shirt, even with the stick held.
export const shaft = {
  entry:{x:0,z:3.2,y:0,radius:2.05},
  exit:{x:-2.65,z:7.1,y:-7.2,radius:1.55},
  width:6.5, back:-3.5, end:12.5, eye:1.45,
};
export const falling = tick => ({kind:'air',phase:'fall',tick,x:0,y:5.2,z:0,vy:-2,elapsed:0});
export const pullSeconds = 1.6;
export const drop = 4, warning = drop - 1.15;
const clamp = (n, a, b) => Math.max(a, Math.min(b, n));
// The ocean is still visible during the first strokes. Keep the four
// seconds below the surface in addition to that time.
export const descent = (lead = 0) => ({ phase:'sink', x:0, y:0, z:0, elapsed:-lead });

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

// Keep a held stroke through the fall. A lost packet cannot sustain it
// indefinitely. The room and the local predictor both take one step.
export function swim(state, command, dt) {
  const s = state.phase === 'pull' ? pullPose(state,state.pull+dt) : {...state};
  if (s.phase === 'return') return s;
  if (command && !command.noInput) {
    s.forward = command.fwd || 0;
    s.side = command.right || 0;
    s.vertical = (command.buttons & 1) - ((command.buttons >> 1) & 1);
    s.yaw = command.yaw ?? 0;
    s.pitch = command.pitch ?? 0;
    s.age = 0;
  } else s.age = (s.age || 0) + dt;
  // Allow a slow client to sustain the approach between input packets.
  const fresh = s.age < (s.phase === 'sink' ? .25 : .12);
  const moving = Math.hypot(s.forward,s.side)>.18;
  const drive = fresh && moving;
  const f = drive ? s.forward : 0;
  const r = drive ? s.side : 0;

  const up = fresh ? s.vertical : 0;
  if (s.kind === 'air') return fallStep(s, f, r, up, dt);
  // The descent has one deadline. Only crossing the opening stops it.
  const pushing = f > .18;
  if (s.phase === 'sink') {
    s.elapsed += dt;
    if (s.elapsed >= drop-1e-6) return {...s,phase:'return'};
    if (!drive && !up) {
      // A short packet gap stops propulsion before buoyancy gives out.
      if (s.elapsed < 1e-6 || (s.age < .35 && (moving || s.vertical))) return s;
      s.y = Math.max(-6,s.y-dt);
      return s;
    }
  }
  const {forward,right} = swimAxes(s.yaw,s.pitch);
  const dx = f*forward.x + r*right.x, dz = f*forward.z + r*right.z;
  const dy = f*forward.y + up;
  const stride = 5*dt / Math.max(1,Math.hypot(dx,dy,dz));
  if (s.phase === 'pull') {
    // The outward current adds to the stroke. Keep steering until sky entry.
    s.x += dx*stride;
    s.y += dy*stride;
    s.z = Math.min(gate.z-.01,s.z + dz*stride);
    if (s.pull >= pullSeconds-1e-6) s.phase = 'return';
    return s;
  }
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

// A late stroke can outrun a short respawn timer. Keep the entrance open
// only for a player who is already moving toward it.
export function approachingEntry(s) {
  if (s?.phase !== 'fall' || s.age >= .12 || !(s.z > 0)) return false;
  const {forward,right} = swimAxes(s.yaw);
  const dx = s.forward*forward.x + s.side*right.x;
  const dz = s.forward*forward.z + s.side*right.z;
  const {entry} = shaft;
  return Math.hypot(dx,dz) > .18 && dx*(entry.x-s.x) + dz*(entry.z-s.z) > 0;
}

function fallStep(s, f, r, up, dt) {
  const {entry,exit,eye} = shaft;
  const {forward,right} = swimAxes(s.yaw);
  const stride = 5*dt/Math.max(1,Math.hypot(f,r));
  const inRoom = s.phase === 'hall';
  const above = s.phase === 'fall';
  const inside = hole => Math.hypot(s.x-hole.x,s.z-hole.z) < hole.radius-.12;
  s.elapsed += dt;
  s.x = clamp(s.x+(f*forward.x+r*right.x)*stride,-shaft.width+.4,shaft.width-.4);
  s.z = clamp(s.z+(f*forward.z+r*right.z)*stride,shaft.back+.4,shaft.end-1.7);
  const floor = above ? entry : exit;
  // A short jump is available on either ledge. Air control continues
  // through both openings, including the last ticks before respawn.
  const jumping = up > 0;
  if (s.grounded && jumping && !s.jumpHeld) s.vy = 5;
  s.jumpHeld = jumping;
  s.vy = Math.max(-16,s.vy-(up<0 ? 34 : 18)*dt);
  s.y += s.vy*dt;
  s.grounded = false;
  if ((above || inRoom) && s.y <= floor.y+eye) {
    if (inside(floor)) {
      s.phase = above ? 'enter' : 'exit';
    } else {
      s.y = floor.y+eye;
      s.vy = 0;
      s.grounded = true;
    }
  }
  if (s.phase === 'enter' && s.y<entry.y) s.phase='hall';
  if (s.y<exit.y-4) s.phase='return';
  return s;
}
