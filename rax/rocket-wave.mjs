// The sound bends down through the same slowing pulses that push out
// the shell of air. Time is measured from the confirmed impact, in seconds.
export const rocketPulse = t => Math.sin(2*Math.PI*(3.3*t+1.08*(1-Math.exp(-10*t))));
const lifetime=.6, speed=18, reach=lifetime*speed;
export const pressureRadius = t => speed*t+.12*rocketPulse(t)*Math.max(0,1-t/lifetime)**2;

// Each player can make one wave in the time it takes a Rox to recharge.
// Keep both when shots land together. Eye coordinates also work off axis
// and when a replay is scrubbed backwards or viewed from a different seat.
export function rocketWaves(camera, bursts, still) {
  if (still) return;
  let waves, n=0;
  for (let i=bursts.length-1;i>=0 && n<8;i--) {
    const {at,age}=bursts[i];
    if (!(age>0 && age<lifetime)) continue;
    const x=at.x-camera.eye.x, y=at.y-camera.eye.y, z=at.z-camera.eye.z;
    const along=axis=>x*axis[0]+y*axis[1]+z*axis[2];
    const depth=along(camera.forward);
    if (depth<=.05) continue;
    waves ??= new Array(8).fill(0);
    waves[n++]=along(camera.right);
    waves[n++]=along(camera.up);
    waves[n++]=depth;
    waves[n++]=pressureRadius(age);
  }
  return waves;
}

// Find the closest point to the source on the ray from the eye to the
// visible surface. Air in front of a distant wall can refract the wall,
// but a wave behind a nearer player cannot pull their face out of shape.
// The negative lobe is the rarefaction following the initial compression.
export function rocketBend(waves, x, y, depth, out) {
  out[0]=out[1]=out[2]=0;
  for (let i=0;i<8 && waves[i+3]>0;i+=4) {
    const a=waves[i], b=waves[i+1], c=waves[i+2], r=waves[i+3];
    const z=Math.min(depth,(a*x+b*y+c)/(1+x*x+y*y));
    if (z<=0) continue;
    const dx=x*z-a, dy=y*z-b, dz=z-c, width=.35+.085*r;
    const d2=dx*dx+dy*dy+dz*dz;
    if (d2>(r+width)**2) continue;
    const q=(r-Math.sqrt(d2))/width;
    if (q>3) continue;
    const lx=x*c-a, ly=y*c-b, fade=(1-r/reach)*Math.min(1,14/c);
    const front=Math.max(0,1-q*q);
    const echo=Math.max(0,1-((q-1.5)/1.5)**2);
    const push=fade*(8*front*front-5*echo*echo)/Math.max(.22,Math.sqrt(lx*lx+ly*ly));
    out[0]+=lx*push;
    out[1]-=ly*push;
    out[2]+=fade*Math.max(0,1-12*q*q);
  }
  return out;
}

// One pressure profile for the WebGPU and WebGL lenses. xy is the bend
// in display units, z is the narrow blue glint at the front.
export function rocketWaveShader(wgsl) {
  const f=wgsl?'let':'float', v=wgsl?'vec3f':'vec3', xy=wgsl?'let':'vec2';
  const signature=wgsl?'fn rocketBend(w:vec4f, ray:vec3f, depth:f32) -> vec3f'
    :'vec3 rocketBend(vec4 w, vec3 ray, float depth)';
  return `${signature} {
    ${f} z=min(depth,dot(ray,w.xyz)/dot(ray,ray));
    ${f} r=w.w;
    if (z<=0. || r<=0.) { return ${v}(0.); }
    ${wgsl?'let':'vec3'} delta=ray*z-w.xyz;
    ${f} width=.35+.085*r;
    ${f} d2=dot(delta,delta);
    if (d2>(r+width)*(r+width)) { return ${v}(0.); }
    ${f} q=(r-sqrt(d2))/width;
    if (q>3.) { return ${v}(0.); }
    ${xy} lateral=ray.xy*w.z-w.xy;
    ${f} fade=(1.-r/${reach})*min(1.,14./w.z);
    ${f} front=max(0.,1.-q*q);
    ${f} tail=(q-1.5)/1.5;
    ${f} echo=max(0.,1.-tail*tail);
    ${f} push=fade*(8.*front*front-5.*echo*echo)/max(.22,length(lateral));
    return ${v}(lateral.x*push,-lateral.y*push,fade*max(0.,1.-12.*q*q));
  }`;
}
