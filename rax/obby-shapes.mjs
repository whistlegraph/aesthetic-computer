// Each outline runs round the origin in order, starting at the front of
// the jump. The same fan of triangles supports feet, turf and the lantern.
const turn = Math.PI*2;
const petals = (count,cut) => Array.from({length:count*8},(_,j)=>
  1-cut*(1-Math.abs(Math.cos(Math.PI*j/8))));
const star = (count,inner) => Array.from({length:2*count},(_,j)=>j%2 ? inner : 1);
const curve = fn => Array.from({length:40},(_,j)=>fn(turn*j/40));

// Broad garden shapes give way to faceted shards. Each sample gives
// the distance to the rim as a fraction of the stone's radius.
const outlines = [
  petals(7,.27),                                               // daisy
  petals(4,.31),                                               // clover
  curve(a=>.82+.13*Math.cos(2*a)+.05*Math.sin(3*a)),          // leaf
  curve(a=>.82-.16*Math.cos(2*a)+.12*Math.sin(5*a)),          // wings
  curve(a=>.85+.13*Math.cos(3*a)),                            // rounded triangle
  petals(5,.24),                                               // blossom
  [1,.84,.76,.96,.68,1,.77,.87,1,.8,.74,.99,.72,.96,.8,.86], // oak
  [1,.96,.81,.95,1,.96,.81,.95],                             // cut square
  petals(3,.28),                                               // last bloom
  [1,.74,.87,1,.83,.78,.91],                                  // basalt
  [1,.77,1,.76,1,.77,1,.76],                                 // diamond
  [1,.92,.62,.97,.83,.68,.98,.95,.61,.94,.81,.64],
  [1,.64,.86,.76,1,.83,.69,1,.85,.64,.8],
  star(5,.7),
  [1,.87,.7,.96,.7,1,.89,.7,.81,.72,.94,.88,.7,.96],
  [1,.99,.7,.9,.86,.7,1,.99,.7,.92,.86,.7],                 // blades
  star(6,.7),
  [1,.7,.93,.7,.74,.98,.7,.85,.73,1,.7,.83,.7,.92,.7],
  star(4,.7),
  star(12,.79),                                                // sun
];

// The longer climb adds twelve sparks before the summit sun.
const sparks=Array.from({length:12},(_,i)=>star(5+i,.69+.04*Math.sin(i)));
export function padOutline(i,radius,heading,summit=i===outlines.length-1) {
  const profile = summit ? outlines.at(-1) : i<outlines.length-1 ? outlines[i] : sparks[i-outlines.length+1];
  return profile.map((reach,j)=>{
    const a = heading-turn*j/profile.length;
    return [radius*reach*Math.sin(a),radius*reach*Math.cos(a)];
  });
}

// Sad Campfire follows the three tips of Alex's drawing, the split
// log beneath it and the coals. Each outline fans from the foothold.
const flame = [
  [0,1],[.29,.58],[.62,.76],[.72,.36],[.81,.04],[.77,-.3],[.61,-.57],
  [.32,-.76],[0,-.81],[-.37,-.75],[-.64,-.56],[-.8,-.25],[-.83,.15],
  [-.73,.49],[-.58,.78],[-.29,.56],
];
const log = [
  [.16,.71],[.69,.67],[.87,.48],[.96,.19],[.8,.08],[.99,-.09],[.9,-.43],
  [.69,-.66],[.27,-.72],[-.23,-.68],[-.67,-.73],[-.87,-.45],[-.98,-.1],
  [-.91,.38],[-.68,.72],[-.33,.67],[-.18,.58],
];
const coal = [
  [.2,.95],[.64,.69],[.62,.43],[.91,.34],[.97,-.14],[.62,-.66],[.12,-.84],
  [-.37,-.89],[-.79,-.55],[-.91,-.14],[-.71,.07],[-.88,.27],[-.53,.79],
];
const spark = [
  [.27,.96],[.22,.68],[.43,.55],[.79,.44],[.88,.08],[.78,-.35],
  [.53,-.69],[.12,-.85],[-.31,-.81],[-.68,-.59],[-.85,-.2],[-.79,.25],
  [-.61,.54],[-.33,.71],
];
export const fireHeading = (i,heading)=>i<4 ? heading : 0;
export function fireOutline(i,radius,heading,summit) {
  const profile=summit ? flame : [flame,coal,spark,log][i%4];
  const a=fireHeading(i,heading), dx=Math.sin(a), dz=Math.cos(a);
  return profile.map(([u,v])=>[radius*(-dz*u+dx*v),radius*(dx*u+dz*v)]);
}

// Horizontal projection of the tilted face. Keep the rim, the foot and
// the stone's mesh in the same roll-then-pitch coordinate system.
export function padPoint(pad,x,z) {
  const u=x*Math.cos(pad.roll || 0);
  const v=z*Math.cos(pad.pitch || 0)+x*Math.sin(pad.roll || 0)*Math.sin(pad.pitch || 0);
  if (!pad.yaw) return [u,v];
  const s=Math.sin(pad.yaw), c=Math.cos(pad.yaw);
  return [u*c+v*s,v*c-u*s];
}

// Undo the previous tilt and heading, then project the same local
// contact onto the new face. Body physics and planted shoes share this.
export function padOffset(ride,pad,x,z) {
  const [,,,roll=0,pitch=0,,,yaw=pad.yaw || 0]=ride;
  const c=Math.cos(yaw), s=Math.sin(yaw);
  const u=(x*c-z*s)/Math.cos(roll);
  const v=(z*c+x*s-u*Math.sin(roll)*Math.sin(pitch))/Math.cos(pitch);
  return padPoint(pad,u,v);
}

export function padTop(pad,p) {
  return pad.spring ? pad.yMax+pad.sx*(p.x-pad.x)+pad.sz*(p.z-pad.z) : pad.yMax;
}

export function padRide(pad,p) {
  if (pad.moving) return [pad.obby,pad.shift,padTop(pad,p),pad.roll,pad.pitch,pad.x,pad.z,pad.yaw];
  return pad.spring ? [pad.obby,pad.shift,padTop(pad,p),pad.roll,pad.pitch] : [pad.obby,pad.shift];
}

// Follow the real perimeter so flowers and overhangs stop at the notches.
export function edgePoint(outline,t) {
  const u=t*outline.length, i=Math.floor(u);
  const [x,z]=outline[i%outline.length], [x1,z1]=outline[(i+1)%outline.length];
  return [x+(x1-x)*(u-i),z+(z1-z)*(u-i)];
}

export function insideOutline(outline,x,z) {
  let [ax,az]=outline.at(-1);
  for (const [bx,bz] of outline) {
    if (ax*z-az*x>=-1e-8 && x*bz-z*bx>=-1e-8 &&
        (bx-ax)*(z-az)-(bz-az)*(x-ax)>=-1e-8) return true;
    ax=bx;
    az=bz;
  }
  return false;
}

// The handhold and side contact use the very same point, even inside
// a concave cut. dx,dz point from the rim to the body's centre.
export function nearestRim(outline,x,z) {
  let best=Infinity, u=0, dx, dz, edge;
  for(let i=0;i<outline.length;i++) {
    const [ax,az]=outline[i], [bx,bz]=outline[(i+1)%outline.length];
    const ex=bx-ax, ez=bz-az;
    const t=Math.max(0,Math.min(1,((x-ax)*ex+(z-az)*ez)/(ex*ex+ez*ez)));
    const rx=x-ax-t*ex, rz=z-az-t*ez, d=rx*rx+rz*rz;
    if(d<best) {best=d; u=(i+t)/outline.length; dx=rx; dz=rz; edge=i;}
  }
  return {u,dx,dz,edge,distance:Math.sqrt(best)};
}

// The broad box is only a rejection test. The body is round, the
// platform has the same outline all the way down to its underside.
export function padContact(b,p,radius) {
  if (p.x<b.xMin-radius || p.x>b.xMax+radius || p.z<b.zMin-radius || p.z>b.zMax+radius) return null;
  const x=p.x-b.x, z=p.z-b.z, {outline}=b;
  const {dx,dz,edge,distance}=nearestRim(outline,x,z);
  const inside=insideOutline(outline,x,z);
  if(!inside && distance>=radius-1e-8) return null;
  if(distance<1e-8) {
    const [ax,az]=outline[edge], [bx,bz]=outline[(edge+1)%outline.length];
    const length=Math.hypot(bx-ax,bz-az);
    return {nx:(bz-az)/length,nz:(ax-bx)/length,depth:radius,inside};
  }
  // A moving stone can settle around a bystander. Push out to the
  // nearest boundary instead of sending them up through the moss.
  const d=inside ? -distance : distance;
  return {nx:dx/d,nz:dz/d,depth:radius-d,inside};
}

// The gap between the first flowers can close to less than a shoulder
// width. If neither face alone can clear the body, find the closer exit
// across the gap. A full padded diameter always clears both flowers.
export function clearPinch(a,b,p,radius,x,z) {
  const dx=b.x-a.x, dz=b.z-a.z, length=Math.hypot(dx,dz);
  const tx=dz/length, tz=-dx/length;
  let best=Infinity;
  const clear=d=>{
    const q={x:x+tx*d,z:z+tz*d};
    for(const pad of [a,b]) {
      const hit=padContact(pad,q,radius);
      if(!hit) continue;
      q.x+=hit.nx*hit.depth;
      q.z+=hit.nz*hit.depth;
    }
    if(padContact(a,q,radius) || padContact(b,q,radius)) return false;
    const distance=(q.x-x)**2+(q.z-z)**2;
    if(distance<best) { best=distance; p.x=q.x; p.z=q.z; }
    return true;
  };
  for(const side of [-1,1]) {
    let lo=0, hi=Math.max(a.xMax-a.xMin,b.xMax-b.xMin)+2*radius;
    while(hi-lo>.001) {
      const mid=(lo+hi)/2;
      if(clear(side*mid)) hi=mid;
      else lo=mid;
    }
  }
}
