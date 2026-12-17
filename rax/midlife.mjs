// Metres in the space below the bowl. Positive x is the swimmer's right.
export const gate = { x: .95, z: 11, radius: 1.65 };
export const lift = { x: -2, z: 25, radius: 1.65 };
export const drop = 4, warning = drop - 1.15;
const clamp = (n, a, b) => Math.max(a, Math.min(b, n));
export const descent = () => ({ phase:'sink', x:0, y:0, z:0, ready:false });

// Match the Rax camera. Yaw decreases to the right and the scene mirrors x.
export function swimAxes(yaw = 0, pitch = 0) {
  const a = -yaw * Math.PI/180, b = pitch * Math.PI/180;
  const sin = Math.sin(a), cos = Math.cos(a);
  return {
    forward: {x:sin*Math.cos(b), y:Math.sin(b), z:cos*Math.cos(b)},
    right: {x:cos, z:-sin},
  };
}

// A held direction from the fall can't opt in. A missing packet can't
// release it or sustain a stroke indefinitely. Run once per room tick.
export function swim(state, command, dt) {
  const s = {...state};
  if (s.phase === 'return') return s;
  if (s.phase === 'lock') {
    s.time += dt;
    if (s.time >= 1.2) return {phase:'hall', x:gate.x, y:0, z:gate.z+4, ready:false};
    return s;
  }
  if (command) {
    s.forward = command.fwd || 0;
    s.side = command.right || 0;
    s.vertical = s.phase === 'sink' ? (command.buttons & 1) - ((command.buttons >> 1) & 1) : 0;
    s.yaw = command.yaw ?? 0;
    s.pitch = command.pitch ?? 0;
    s.age = 0;
    if (Math.hypot(s.forward,s.side)<.18 && !(command.buttons & 3)) s.ready = true;
  } else s.age = (s.age || 0) + dt;
  const fresh = s.ready && s.age < .12;
  const moving = Math.hypot(s.forward,s.side)>.18;
  const drive = fresh && moving;
  const f = drive ? s.forward : 0;
  const r = drive ? s.side : 0;

  if (s.phase === 'hall') {
    const stride = dt / Math.max(1,Math.hypot(f,r));
    s.x = clamp(s.x+4*r*stride,-5,5);
    s.z = clamp(s.z+4*f*stride,gate.z+3,lift.z-1);
    if (Math.hypot(s.x-lift.x,s.z-lift.z)<lift.radius) s.phase='return';
    return s;
  }
  const up = fresh ? s.vertical : 0;
  const {forward,right} = swimAxes(s.yaw,s.pitch);
  const dx = f*forward.x + r*right.x, dz = f*forward.z + r*right.z;
  const dy = f*forward.y + up;
  const stride = 5*dt / Math.max(1,Math.hypot(dx,dy,dz));
  // Stop propulsion promptly on packet loss. Keep buoyancy through a slow
  // frame, but sink immediately on an explicit release.
  const afloat = s.ready && s.age < .35 && (moving || s.vertical);
  s.x = clamp(s.x + dx*stride,-14,14);
  s.y = Math.min(6,s.y + (afloat ? dy*stride : -dt));
  const aligned = Math.hypot(s.x-gate.x,s.y) < gate.radius;
  s.z = clamp(s.z + dz*stride,-12,aligned ? gate.z : gate.z-1.5);
  if (aligned && dz>0 && s.z>=gate.z) return {phase:'lock',time:0,x:s.x,y:s.y,z:s.z};
  if (s.y <= -drop) s.phase='return';
  return s;
}
