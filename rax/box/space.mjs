// Metres. The front wall disappears when the studio camera is outside.
export const W = 3.2, H = 5.5, D = 3.6;
export const clamp = (v, lo, hi) => Math.min(hi, Math.max(lo, v));
export const duration = 6;

export function fit(boxes) {
  const span = (k, size) => [
    Math.min(...boxes.map(b => b[k] - b[size]/2)),
    Math.max(...boxes.map(b => b[k] + b[size]/2)),
  ];
  const [left, right] = span('x', 'w'), [front, back] = span('z', 'd');
  const [bottom, top] = span('y', 'h');
  const scale = Math.min(1, 4.4 / top, 4.9 / Math.hypot(right-left, back-front));
  return { x: -(left+right)/2, z: -(front+back)/2, y: -Math.max(0, bottom-.25), scale };
}

// Orient about the centre of the animation envelope, even for off-axis models.
export function pose(fit, turn) {
  const c = Math.cos(turn), s = Math.sin(turn), k = fit.scale;
  return { x: (fit.x*c+fit.z*s)*k, y: fit.y*k, z: (fit.z*c-fit.x*s)*k, turn, k, c, s };
}
export function placed(boxes, pose) {
  const { x, y, z, c, s, k } = pose;
  return boxes.map(b => ({
    x: x + k*(b.x*c+b.z*s), z: z + k*(b.z*c-b.x*s), y: y + k*b.y,
    w: k*(Math.abs(c)*b.w + Math.abs(s)*b.d), d: k*(Math.abs(c)*b.d + Math.abs(s)*b.w), h: k*b.h,
  }));
}
export const walker = () => ({ x:0, y:0, z:-3.19, vx:0, vy:0, vz:0, radius:.2, height:1.79, heading:0, tilt:.02, grounded:true });
export const probe = () => ({ x:1.7, y:H-.62, z:-1.73, vx:-1.23, vy:0, vz:1.8, radius:.19, height:.38, bounce:.76 });

// The local test rig sweeps each axis in 1/120 s steps against the same
// per-part boxes used by the object language. y always means the sole.
function advance(body, axis, velocity, extent, dt, boxes) {
  const vertical = axis === 'y', radius = vertical ? body.height/2 : body.radius;
  const half = {x:body.radius, y:body.height/2, z:body.radius};
  const sign = Math.sign(body[velocity]);
  const start = body[axis] + (vertical ? radius : 0);
  let lo = vertical ? radius : -extent + radius, hi = extent - radius;
  for (const b of boxes) {
    if (axis !== 'x' && Math.abs(body.x - b.x) >= half.x + b.w/2 - 1e-6) continue;
    if (axis !== 'z' && Math.abs(body.z - b.z) >= half.z + b.d/2 - 1e-6) continue;
    if (!vertical && Math.abs(body.y + half.y - b.y) >= half.y + b.h/2 - 1e-6) continue;
    const gap = radius + (vertical ? b.h : axis === 'x' ? b.w : b.d)/2;
    if (start <= b[axis]-gap+1e-5) hi = Math.min(hi,b[axis]-gap);
    if (start >= b[axis]+gap-1e-5) lo = Math.max(lo,b[axis]+gap);
  }
  const next = start + dt*body[velocity], end = clamp(next, lo, hi);
  if (next !== end) {
    if (vertical && sign < 0) body.grounded = true;
    body[velocity] *= Math.abs(body[velocity]) > .25 ? -(body.bounce || 0) : 0;
  }
  body[axis] = end - (vertical ? radius : 0);
}
export function step(body, boxes, dt, held) {
  if (held) {
    body.heading += (held.has('ArrowLeft') - held.has('ArrowRight'))*dt*1.9;
    body.tilt = clamp(body.tilt + (held.has('ArrowUp') - held.has('ArrowDown'))*dt*1.4,-1.45,1.45);
    const f = held.has('KeyW') - held.has('KeyS'), l = held.has('KeyA') - held.has('KeyD');
    const v = 2.35/Math.max(1, Math.hypot(f,l)), c = Math.cos(body.heading), s = Math.sin(body.heading);
    body.vx = (s*f + c*l)*v; body.vz = (c*f - s*l)*v;
    if (held.has('Space') && body.grounded) { body.vy = 5.9; held.delete('Space'); }
  } else if (body.grounded) {
    body.vx *= .986; body.vz *= .986;
  }
  body.grounded = false;
  body.vy -= 9.81*dt;
  advance(body, 'x', 'vx', W, dt, boxes);
  advance(body, 'z', 'vz', D, dt, boxes);
  advance(body, 'y', 'vy', H, dt, boxes);
}
export function camera(walk, person, distance, tilt) {
  if (walk) {
    const {x,y,z,heading,tilt} = person, eye = {x,y:y+1.62,z};
    return [eye, {x:x+Math.sin(heading),y:eye.y+Math.tan(tilt),z:z+Math.cos(heading)}, 79];
  }
  const target = {x:0, y:2.36, z:0};
  return [{x:0,y:clamp(target.y+distance*Math.sin(tilt),.12,H-.12),z:-distance*Math.cos(tilt)},target,40];
}
export function benchmarkPose(seconds) {
  const turn = seconds * Math.PI * 2 / duration;
  return { turn, distance: 7.55 + 1.45*Math.cos(turn), tilt: .07 + .13*(1-Math.cos(turn)) };
}
export function stats(ms) {
  const sorted = [...ms].sort((a,b)=>a-b), count = ms.length;
  const mean = ms.reduce((sum,v)=>sum+v,0)/count;
  return { frames: count, fps: 1000/mean, mean, p95: sorted[Math.ceil(.95*count)-1], worst: sorted.at(-1) };
}
