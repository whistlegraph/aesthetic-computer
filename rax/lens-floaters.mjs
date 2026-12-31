// Simulate in the eye's 320 × 200 reference frame. Only the anchors use
// fractions of the viewport. The curve and its motion share one pixel scale.
const FLOW_DT = 1/120, DRAG = .5;
const FLOATERS = [
  // opacity, depth, depth change end to end, flexibility, [x,y,radius]...
  [.86,.24,.16,.84,[[39,53,.55],[42,55,1],[43,59,1.4],[42,62,1.2],[39,63,1.1],
    [38,61,.95],[40,59,1.15],[45,60,1.4],[49,64,1],[50,68,.8],[53,70,.5]]],
  [.65,.56,-.26,.72,[[242,154,.7],[246,151,1.3],[248,147,1.5],[247,144,1.1],[247,140,.6]]],
  [.62,.40,0,.66,[[202,27,1.75]]],
  [.37,.66,0,.72,[[205,23,.85]]],
  [.65,.78,-.33,.88,[[263,49,.65],[267,49,1.4],[271,52,2.1],[272,56,2.35],[275,60,1.4],[280,61,.6]]],
  [.48,.63,.1,.72,[[81,160,2.35],[83,158,1.75]]],
  [.35,.55,0,.70,[[78,165,1.2]]],
  [.38,.30,0,.70,[[28,111,1.55]]],
];

// A bounding box, a vec4 of parameters, then the sampled centreline.
const SUBDIVISIONS = 3;
export const FLOATER_COUNT = FLOATERS.length;
export const MAX_POINTS = 1 + SUBDIVISIONS * (Math.max(...FLOATERS.map(f => f[4].length))-1);
export const STRAND_FLOATS = (2+MAX_POINTS)*4;

function makeStrand([opacity,depth,tilt,flex,points],index) {
  const nodes = points.map(([x,y,r],i) => {
    const z = depth + tilt*(i/Math.max(1,points.length-1)-.5);
    const prev = points[i-1], length = prev ? Math.hypot(x-prev[0],y-prev[1]) : 0;
    const fast = 1-Math.exp(-FLOW_DT/(.055+.245*z*(1-.66*DRAG)));
    const slow = 1-Math.exp(-FLOW_DT/(.47+.39*z-.24*DRAG));
    const gain = (.73+.63*z)*(1.20-.51*DRAG);
    const sink = (4.2+4.8*z)*(1.18-.55*DRAG);
    return {x,y,r,z,ox:x,oy:y,length,fast,slow,gain,sink,ux:0,uy:0,vx:0,vy:0};
  });
  const mx = nodes.reduce((a,p)=>a+p.x,0)/nodes.length;
  const my = nodes.reduce((a,p)=>a+p.y,0)/nodes.length;
  const relax = 1-Math.exp(-FLOW_DT*(.26+.42*DRAG-.11*depth));
  const stiffness = 1-Math.exp(-FLOW_DT*(6+9*DRAG)/flex);
  return {nodes,mx,my,relax,stiffness,depth,opacity,phase:index*2.4};
}

function flowStep(strand,dx,dy,energy,time) {
  const {nodes,mx,my,relax,stiffness,depth,phase} = strand;
  const dt = FLOW_DT;
  // A slow background current continues through a glance and its return.
  // Vary the rates through depth so nearby specks can separate and meet.
  const t = time*(.34+.23*depth);
  const driftX = 1.65*Math.cos(t+phase) + .68*Math.sin(1.91*t-phase);
  const driftY = 1.32*Math.sin(.81*t+phase) + .74*Math.cos(1.38*t+phase);
  // The immediate current follows the turn. The slower return flow persists
  // through reversals. Variation through depth shears the ends of a strand.
  let cx = 0, cy = 0;
  for (const p of nodes) {
    p.ux += p.fast*(dx/dt-p.ux);
    p.uy += p.fast*(dy/dt-p.uy);
    p.vx += p.slow*(p.ux-p.vx);
    p.vy += p.slow*(p.uy-p.vy);
    const u = .25*dx/dt + 1.02*p.ux - .85*p.vx;
    const v = .25*dy/dt + 1.02*p.uy - .85*p.vy;
    const omega = (u*(p.y-100)-v*(p.x-160))*.022;
    p.x += dt*(82*p.gain*u - omega*(p.y-my) + .08*p.gain*(p.x-160)*v);
    p.y += dt*(69*p.gain*v + omega*(p.x-mx) + energy*p.sink + .10*p.gain*(p.y-100)*u);
    cx += p.x;
    cy += p.y;
  }
  cx /= nodes.length;
  cy /= nodes.length;
  // Translate the whole strand at the travel limit on sustained turns.
  const backX = Math.min(30,Math.max(-30,(cx-mx)*(1-relax)+dt*driftX)) - (cx-mx);
  const backY = Math.min(24,Math.max(-24,(cy-my)*(1-relax)+dt*driftY)) - (cy-my);
  if (nodes.length === 1) {
    nodes[0].x += backX;
    nodes[0].y += backY;
    return;
  }
  // Fit a soft rotation to the original loop, then constrain lengths
  // independently so the thread can bend without stretching.
  let dot = 0, cross = 0;
  for (const p of nodes) {
    const rx = p.ox-mx, ry = p.oy-my;
    dot += rx*(p.x-cx) + ry*(p.y-cy);
    cross += rx*(p.y-cy) - ry*(p.x-cx);
  }
  const spin = Math.atan2(cross,dot)*Math.exp(-dt*(.92+.8*DRAG)) + dt*.05*driftY;
  const c = Math.cos(spin), s = Math.sin(spin);
  for (const p of nodes) {
    const x = p.ox-mx, y = p.oy-my;
    p.x += (cx+c*x-s*y-p.x)*stiffness + backX;
    p.y += (cy+s*x+c*y-p.y)*stiffness + backY;
  }
  for (let pass=0;pass<5;pass++) for (let j=1;j<nodes.length;j++) {
    const i = pass%2 ? nodes.length-j : j;
    const a = nodes[i-1], b = nodes[i], x = b.x-a.x, y = b.y-a.y;
    const scale = .49*(1-b.length/Math.max(.001,Math.hypot(x,y)));
    a.x += x*scale; a.y += y*scale;
    b.x -= x*scale; b.y -= y*scale;
  }
}

// Round the joints of the fine thread without changing the physical links.
function catmull(a,b,c,d,t) {
  return b + .5*t*((c-a) + t*((2*a-5*b+4*c-d) + t*(3*(b-c)+d-a)));
}

function projectStrand(data,base,strand,width,height,scale,beat) {
  const {nodes,mx,my,depth,opacity} = strand;
  const anchorX = mx*width/320, anchorY = my*height/200;
  const pulse = (1.2-2*depth)*beat;
  // Leave room for the colour split even on the coarsest pixel grid.
  const fringe = .85+.54*scale;
  const last = nodes.length-1, count = 1+SUBDIVISIONS*last;
  let left=Infinity, top=Infinity, right=-Infinity, bottom=-Infinity;
  for (let i=0;i<count;i++) {
    const k = Math.floor(i/SUBDIVISIONS), t = i%SUBDIVISIONS/SUBDIVISIONS;
    const a=nodes[Math.max(0,k-1)], b=nodes[k], c=nodes[Math.min(k+1,last)], d=nodes[Math.min(k+2,last)];
    const x = anchorX + scale*(catmull(a.x,b.x,c.x,d.x,t)-mx);
    const y = anchorY + scale*(catmull(a.y,b.y,c.y,d.y,t)-my+pulse);
    const radius = fringe*(.55+.39*(b.r+t*(c.r-b.r)));
    const j = base+8+4*i;
    data[j]=x; data[j+1]=y; data[j+2]=radius; data[j+3]=b.z+t*(c.z-b.z);
    const pad = 1.5+2.7*radius;
    left=Math.min(left,x-pad); top=Math.min(top,y-pad);
    right=Math.max(right,x+pad); bottom=Math.max(bottom,y+pad);
  }
  data[base]=left; data[base+1]=top; data[base+2]=right; data[base+3]=bottom;
  data[base+4]=count; data[base+5]=opacity; data[base+6]=fringe;
}

// Keep the fluid on a fixed clock. At high refresh rates save turn deltas
// until the next step. Discard momentum on cuts and under reduced motion.
export class FloaterDrift {
  strands = FLOATERS.map(makeStrand);
  data = new Float32Array(FLOATER_COUNT*STRAND_FLOATS);
  energy = 0;
  elapsed = 0;
  carry = 0;
  dx = 0;
  dy = 0;

  step(lens,width=320,height=200) {
    const now = lens.time ?? performance.now()/1000;
    const dt = now-this.time;
    this.time = now;
    if (lens.still || !(dt >= 0 && dt < .25)) {
      if (this.elapsed) {
        for (const {nodes} of this.strands) for (const p of nodes) {
          p.x = p.ox; p.y = p.oy;
          p.ux = p.uy = p.vx = p.vy = 0;
        }
      }
      this.elapsed = this.energy = this.carry = this.dx = this.dy = 0;
    } else {
      this.carry += dt;
      this.dx += lens.turnX || 0;
      this.dy += lens.turnY || 0;
      const count = Math.floor((this.carry+1e-6)/FLOW_DT);
      if (count) {
        this.carry -= count*FLOW_DT;
        const turn = Math.hypot(this.dx,this.dy);
        const scale = 1/Math.max(count,turn/.035);
        const dx = this.dx*scale, dy = this.dy*scale;
        for (let i=0;i<count;i++) {
          this.elapsed += FLOW_DT;
          this.energy = Math.min(1.45,this.energy*Math.exp(-FLOW_DT*.94)+Math.hypot(dx,dy)*6.8);
          for (const strand of this.strands) flowStep(strand,dx,dy,this.energy,this.elapsed);
        }
        this.dx = this.dy = 0;
      }
    }

    const beat = lens.still ? 0 : lens.floaterPulse || 0;
    const scale = Math.min(width,height)/200;
    for (let k=0;k<this.strands.length;k++) {
      projectStrand(this.data,k*STRAND_FLOATS,this.strands[k],width,height,scale,beat);
    }
    return this.data;
  }
}

