// Sad Campfire. Measure travel in the moving span between two moorings.
// The helm moves with the ship, even when the sea rolls faster than a pad
// can drive. Along is a fraction of the span, side is in metres.
const clamp = t => Math.max(0,Math.min(1,t));
const ease = t => t*t*(3-2*t);

export function fireSpan(home,goal,radius,nextRadius) {
  const dx=goal.x-home.x, dz=goal.z-home.z, length=Math.hypot(dx,dz) || 1;
  // Leave a walkable overlap, including the short notches of the flames.
  const distance=Math.max(.01,length-1.04*Math.min(radius,nextRadius));
  return {home,goal,dx:dx/length,dz:dz/length,distance};
}

// An empty lift sinks under the next rim and returns for the next rider.
// Keep each anchor immutable. A snapshot may still be playing on a spectator.
export function liftPosition(span,lift,tick,hz) {
  const {home,goal,dx,dz,distance}=span;
  const back=lift.back==null ? 0 : ease(clamp((tick-lift.back)/hz));
  const along=lift.along*(1-back), side=lift.side*(1-back);
  const rise=ease(clamp((tick-lift.at)/(.48*hz)))*(1-back);
  const height=home.y+(lift.n===1 ? 1.35 : .72)*rise;
  const y=height+(goal.y-height)*ease(along)-.6*Math.sin(Math.PI*back);
  return {x:home.x+dx*distance*along-dz*side,z:home.z+dz*distance*along+dx*side,y};
}

export function boardLift(pad,seat) {
  return {n:pad.obby,pilot:seat,at:pad.tick,along:0,side:0,speed:0,drift:0};
}

export const returnLift = (lift,tick) => ({...lift,pilot:null,speed:0,drift:0,back:tick});
export const docked = lift => lift.along===1 && Math.abs(lift.side)<=.7;

// Resolve camera-relative movement into throttle and lateral thrust.
// Coast briefly on release. Reversing and correcting a miss are both
// possible without ever taking a foot off the speaker.
export function steerLift(span,lift,x,z,dt) {
  const {dx,dz,distance}=span;
  const magnitude=Math.hypot(x,z);
  const rate=Math.min(12,distance*1.45)/Math.max(1,magnitude);
  const response=1-Math.exp(-(magnitude ? 8 : 14)*dt);
  const motor=(v,want)=>{
    const next=v+(want-v)*response;
    return !magnitude && Math.abs(next)<.01 ? 0 : next;
  };
  let speed=motor(lift.speed,(x*dx+z*dz)*rate), drift=motor(lift.drift,(z*dx-x*dz)*rate);
  const along=clamp(lift.along+speed*dt/distance);
  const limit=Math.min(6,.38*distance+1);
  const side=Math.max(-limit,Math.min(limit,lift.side+drift*dt));
  if (along===0 || along===1) speed=0;
  if (Math.abs(side)===limit) drift=0;
  return {...lift,along,side,speed,drift};
}
