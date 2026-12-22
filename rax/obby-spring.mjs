import { edgePoint } from './obby-shapes.mjs';

// One spring for the centre and two for the tipping moments. Each rider
// weighs one unit. Opposite feet cancel the tip but both push down.
const zero = [0,0,0];
const drag = 6.5, frequency = 17;
const round = v => Math.round(v*1e6)/1e6;

function weight(stone,x,z) {
  // Quantize the point of contact, not the motion of the stone. A rider
  // keeping still on a swaying pad needn't send a new anchor every tick.
  const arm = d => Math.round(128*d/stone.radius)/128;
  return [1,arm(x),arm(z)];
}

export function padLoad(stone,centre,p) {
  return weight(stone,p.x-centre.x,p.z-centre.z);
}

// A climber hanging by both hands pulls at the rim, without playing a note.
export function gripLoad(stone,grip,yaw=0) {
  const [u,v]=edgePoint(stone.outline,grip.u);
  const c=Math.cos(yaw), s=Math.sin(yaw);
  return weight(stone,u*c+v*s,v*c-u*s);
}

export function addLoad(load,foot,amount=1) {
  return foot.map((v,i)=>(load?.[i] || 0)+v*amount);
}

// The wire carries one anchor per moving or occupied stone, in this order:
// room tick, three loads, three displacements, three velocities. Evaluate
// the damped oscillator directly at any tick, including between packets.
function sample(anchor,tick,hz) {
  if (!anchor) return [zero,zero];
  const t=Math.max(0,(tick-anchor[0])/hz);
  const decay=Math.exp(-drag*t), c=decay*Math.cos(frequency*t);
  const s=decay*Math.sin(frequency*t)/frequency;
  const pos=[], speed=[];
  for (let j=1;j<=3;j++) {
    const target=anchor[j], d=anchor[j+3]-target, v=anchor[j+6];
    pos.push(target+d*c+(v+drag*d)*s);
    speed.push(v*c-(drag*v+(frequency*frequency+drag*drag)*d)*s);
  }
  return [pos,speed];
}

// Only a change in load or a new impact restarts the solution. Preserve
// momentum when someone steps off, including a jump in the landing tick.
export function loadSpring(anchor,tick,hz,load=zero,kick) {
  if (!kick && !load[0] && (!anchor || !anchor[1] && tick-anchor[0]>=1.6*hz)) return;
  if (!kick && anchor && load.every((v,i)=>v===anchor[i+1])) return anchor;
  const [pos,speed]=sample(anchor,tick,hz);
  const velocity=kick ? addLoad(speed,kick) : speed;
  return [tick,...load,...pos.map(round),...velocity.map(round)];
}

export function landingKick(foot,impact) {
  return addLoad(null,foot,4+32*impact);
}

export function springPose(anchor,tick,hz,radius) {
  const [[down,x,z]]=sample(anchor,tick,hz);
  // Soft stops keep a crowd from sinking through the next step. Limit the
  // magnitude of the tilt, independent of the compass direction.
  const lever=Math.hypot(x,z);
  const slope=lever ? -.24*Math.tanh(.72*lever)/(lever*radius) : 0;
  const sx=x*slope, sz=z*slope;
  // The projector rotates roll first, then pitch. Solve its plane exactly.
  const pitch=Math.atan(-sz), roll=Math.atan(sx*Math.cos(pitch));
  return {dip:.24*Math.tanh(.44*down),sx,sz,pitch,roll};
}
