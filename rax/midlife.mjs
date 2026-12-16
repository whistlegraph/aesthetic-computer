// Metres in the space below the bowl. Positive x is the swimmer's right.
export const gate = { x: .95, z: 11, radius: 1.65 };
export const lift = { x: -2, z: 25, radius: 1.65 };
export const drop = 4, warning = drop - 1.15;
const clamp = (n, a, b) => Math.max(a, Math.min(b, n));
export const descent = () => ({ phase:'sink', x:0, y:0, z:0, ready:false });

// A held direction from the fall can't opt in. A missing packet can't
// release it or sustain a stroke indefinitely. Run once per room tick.
export function swim(state, command, dt) {
  const s = {...state};
  if (s.phase === 'lock') {
    s.time += dt;
    if (s.time >= 1.2) return {phase:'hall', x:gate.x, y:0, z:gate.z+4, ready:false};
    return s;
  }
  if (command) {
    s.forward = command.fwd || 0;
    s.side = command.right || 0;
    s.age = 0;
    if (Math.hypot(s.forward,s.side)<.18) s.ready = true;
  } else s.age = (s.age || 0) + dt;
  const drive = s.ready && s.age < .12;
  const f = drive && Math.abs(s.forward)>.18 ? s.forward : 0;
  const r = drive && Math.abs(s.side)>.18 ? s.side : 0;
  const stride = dt / Math.max(1,Math.hypot(f,r));
  if (s.phase === 'hall') {
    s.x = clamp(s.x+4*r*stride,-5,5);
    s.z = clamp(s.z+4*f*stride,gate.z+3,lift.z-1);
    if (Math.hypot(s.x-lift.x,s.z-lift.z)<lift.radius) s.phase='return';
    return s;
  }
  s.x = clamp(s.x + 4*r*stride,-6,6);
  // Below the sill, swim upward along the facade before crossing it.
  s.y = Math.min(0,s.y + dt*(4*Math.max(0,f)-1));
  const aligned = Math.hypot(s.x-gate.x,s.y) < gate.radius;
  s.z = clamp(s.z + 5*f*stride,0,aligned ? gate.z : gate.z-1.5);
  if (aligned && f>0 && s.z>=gate.z) return {phase:'lock',time:0,x:s.x,y:s.y,z:s.z};
  if (s.y <= -drop) s.phase='return';
  return s;
}
