// Both approaches look down the same aisle. Metres, positive x to the right.
export const gate = { x:0, z:11, radius:1.65 };
const table=(side,depth)=>({side, x:side*2.36, z:gate.z+depth, width:2.2, depth:1.54, height:.86});
// The eyewear table sits past the shirt, clear of the exit apron and aisle.
export const tables=[table(-1,5),table(1,5),table(-1,7.85)];
const exit={x:0,y:-1.65,z:gate.z+11.2,radius:1.8};
export const showroom={width:5.55, ceiling:3.15, end:exit.z+4.1, exit};
const approachSpeed=12.5;
const strokeHold=.25;
export const entryGrace=gate.z/approachSpeed+.08;
export const falling = tick => ({kind:'air',phase:'fall',tick,x:0,y:2.75,z:0,vy:-2,elapsed:0});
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

// The water current reaches sky entry speed (22 m/s) at the end of the drop.
export function pullPose(state, time) {
  const t = clamp(time,0,pullSeconds);
  return {...state, pull:t, y:state.y - 11*(t*t-state.pull*state.pull)/pullSeconds};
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
  const wet = s.phase === 'sink';
  const fresh = s.age < (wet || s.phase==='fall' ? strokeHold : .12);
  const moving = Math.hypot(s.forward,s.side)>.18;
  const drive = fresh && moving;
  const f = drive ? s.forward : 0;
  const r = drive ? s.side : 0;
  const up = fresh ? s.vertical : 0;
  const {forward,right} = swimAxes(s.yaw,wet ? s.pitch : 0);
  const dx = f*forward.x + r*right.x, dz = f*forward.z + r*right.z;
  const dy = wet ? f*forward.y + up : 0;
  const speed = s.phase==='fall' ? approachSpeed : 5;
  const stride = speed*dt / Math.max(1,Math.hypot(dx,dy,dz));
  if (!wet && s.phase!=='fall') return walk(s,dx*stride,dz*stride,up,dt);

  s.elapsed += dt;
  if (wet) {
    if (s.elapsed >= drop-1e-6) return {...s,phase:'return'};
    if (!drive && !up) {
      if (s.elapsed < 1e-6 || (s.age < .35 && (moving || s.vertical))) return s;
      s.y = Math.max(-6,s.y-dt);
      return s;
    }
    s.y = clamp(s.y+dy*stride,-6,6);
  } else gravity(s,up,dt);
  s.x = clamp(s.x+dx*stride,-14,14);
  const z=s.z+dz*stride;
  // Crossing from the outside takes a deliberate forward stroke. The ring
  // closes behind the player, leaving only the hole beyond the last table.
  const enter=f>.18 && dz>0 && Math.hypot(s.x-gate.x,s.y)<gate.radius;
  s.z=clamp(z,-12,enter ? showroom.end : Math.max(s.z,gate.z-.4));
  if (enter && z>=gate.z) {
    s.phase='hall';
    s.vy=0;
    s.grounded=s.y===0;
    s.jumpHeld=up>0;
  }
  return s;
}

// A late first stroke can outrun a short respawn timer. Only extend it
// while the player is moving towards the opening.
export function approachingEntry(s) {
  if (s?.phase!=='fall' || s.age>=strokeHold || !(s.forward>.18 && s.z>0)) return false;
  if(s.z>=gate.z-.4 && Math.hypot(s.x-gate.x,s.y)>=gate.radius) return false;
  const {forward,right} = swimAxes(s.yaw);
  const dx = s.forward*forward.x + s.side*right.x;
  const dz = s.forward*forward.z + s.side*right.z;
  return dz>0 && dx*(gate.x-s.x) + dz*(gate.z-s.z) > 0;
}

function gravity(s,up,dt) {
  const jumping=up>0;
  if (s.grounded && jumping && !s.jumpHeld) s.vy=5;
  s.jumpHeld=jumping;
  s.vy=Math.max(-16,(s.vy || 0)-(up<0 ? 34 : 18)*dt);
  s.y+=s.vy*dt;
  s.grounded=s.y<=0;
  if(s.grounded) s.y=s.vy=0;
}

function walk(s,dx,dz,up,dt) {
  s.x+=dx;
  s.z+=dz;
  if (s.phase!=='hall') {
    // Keep steering during the fall without letting the eye clip back
    // through the solid floor at the far side of the hole.
    const radius=Math.hypot(s.x-exit.x,s.z-exit.z);
    const k=(exit.radius-.12)/radius;
    if(k<1) {
      s.x=exit.x+(s.x-exit.x)*k;
      s.z=exit.z+(s.z-exit.z)*k;
    }
    if(s.phase==='pull') {
      if (s.pull>=pullSeconds-1e-6) s.phase='return';
    } else {
      s.vy=Math.max(-16,s.vy-(up<0 ? 34 : 18)*dt);
      s.y+=s.vy*dt;
      if(s.y<exit.y-4) s.phase='return';
    }
    return s;
  }
  const r=.29;
  s.x=clamp(s.x,-showroom.width+r,showroom.width-r);
  s.z=clamp(s.z,gate.z+r,showroom.end-r);
  // Resolve each axis separately so diagonal movement slides along a table.
  for(const table of tables) {
    const x=s.x-table.x, z=s.z-table.z;
    const w=table.width/2+r, d=table.depth/2+r;
    if(Math.abs(x)>=w || Math.abs(z)>=d) continue;
    if(Math.abs(x-dx)>=w) s.x=table.x+Math.sign(x)*w;
    else s.z=table.z+Math.sign(z)*d;
  }
  if(s.y<0) s.y=Math.min(0,s.y+7*dt); // Step up from the bottom of the ring.
  else gravity(s,up,dt);
  if(s.grounded && Math.hypot(s.x-exit.x,s.z-exit.z)<exit.radius-.12) {
    s.grounded=false;
    s.phase=s.kind==='air' ? 'exit' : 'pull';
    if(s.phase==='pull') s.pull=0;
  }
  return s;
}
