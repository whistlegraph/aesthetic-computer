// The torch lives in front of the left hand. Its hotspot meets the centre
// of the sight at six metres. Test the segment to the lamp, not the eye,
// against the very same piers and pumps that stop bullets in the room.
import { BLACKOUT, battlefield } from './battlefields.mjs';

// Four near silhouettes share one uniform block with the lamp. The hand
// offset and depth test are identical on WebGPU and WebGL.
export const BEAM_SLOTS=5;
export const darkOff=new Float32Array(4*BEAM_SLOTS);
export function pumpBeam(eye,foes,flash) {
  const data=new Float32Array(darkOff.length);
  data[0]=1;
  data[1]=eye.light;
  data[2]=flash;
  if (!eye.light || !foes?.length) return data;
  const f=eye.forward, depth=p=>(p.x-eye.x)*f.x+(p.y-eye.y-.61)*f.y+(p.z-eye.z)*f.z;
  const visible=foes.filter(p=>{
    const d=Math.hypot(p.x-eye.x,p.z-eye.z);
    return d<21 && depth(p)>.78*d-.48;
  }).sort((a,b)=>depth(a)-depth(b));
  for (let i=0;i<Math.min(visible.length,BEAM_SLOTS-1);i++) {
    const p=visible[i];
    data.set([p.x,p.y-.74,p.z,p.kind==='brute' ? .345 : p.kind==='runner' ? .20 : .247],(i+1)*4);
  }
  return data;
}
export function blackoutShader(wgsl) {
  const V=wgsl?'vec3f':'vec3', F=wgsl?'let':'float', C=wgsl?'let':'vec3', M=wgsl?'var':'float';
  const V4=wgsl?'vec4f':'vec4', U=wgsl?'layer.blackout':'blackout';
  const hash=wgsl?'fn pumpNoise(p:vec3f) -> f32':'float pumpNoise(vec3 p)';
  const figure=wgsl?'fn pumpBody(start:vec3f,delta:vec3f,person:vec4f) -> f32':
    'float pumpBody(vec3 start,vec3 delta,vec4 person)';
  const cast=wgsl?'fn pumpShadow(a:vec3f, inv:vec3f, lo:vec3f, hi:vec3f) -> f32':
    'float pumpShadow(vec3 a, vec3 inv, vec3 lo, vec3 hi)';
  const shade=wgsl?'fn pumpLight(ink:vec3f, ep:vec3f, normal:vec3f, eastAxis:vec3f, upAxis:vec3f, eyePos:vec3f, beam:vec4f) -> vec3f':
    'vec3 pumpLight(vec3 ink, vec3 ep, vec3 normal, vec3 eastAxis, vec3 upAxis, vec3 eyePos, vec4 beam)';
  const casts=battlefield(BLACKOUT.key).boxes.filter(b=>['pier','pump','tank'].includes(b.field)).map(b=>{
    const at=bound=>V+'('+['x','y','z'].map(axis=>b[axis+bound].toFixed(3)).join(',')+')';
    return '    shadow *= pumpShadow(origin,inv,'+at('Min')+','+at('Max')+');';
  }).join('\n');
  const bodies=Array.from({length:BEAM_SLOTS-1},(_,i)=>
    '    shadow *= pumpBody(origin,p-origin,'+U+'['+(i+1)+']);').join('\n');
  return `
${hash} {
  ${C} cell = floor(p);
  ${C} g = fract(p);
  ${C} k = g*g*(${V}(3.)-2.*g);
  ${F} a = dot(cell,${V}(1.,57.,113.));
  ${wgsl?'let':V4} seed = ${V4}(a)+${V4}(0.,1.,57.,58.);
  ${wgsl?'let':V4} r = mix(fract(sin(seed)*4375.53),fract(sin(seed+${V4}(113.))*4375.53),${V4}(k.z));
  return mix(mix(r.x,r.y,k.x),mix(r.z,r.w,k.x),k.y);
}
${figure} {
  if (person.w<.01) { return 1.; }
  ${C} d = person.xyz-start;
  ${F} t = dot(delta.xz,d.xz)/max(.001,dot(delta.xz,delta.xz));
  ${C} q = delta*t-d;
  ${F} penumbra = clamp((1.-t)*.13,.028,.15);
  ${F} radius = person.w*(.66+.41*smoothstep(-.42,.15,q.y)-.46*smoothstep(.43,.62,q.y));
  ${F} mask = max(length(q.xz)-radius,abs(q.y+.052)-.88);
  return 1.-.88*smoothstep(.01,.064,t)*(1.-smoothstep(.92,.998,t))*(1.-smoothstep(-.045,penumbra,mask));
}
${cast} {
  ${C} ab = (lo-a)*inv;
  ${C} ba = (hi-a)*inv;
  ${C} nearT = min(ab,ba);
  ${C} farT = max(ab,ba);
  ${F} low = max(.002,max(nearT.x,max(nearT.y,nearT.z)));
  ${F} high = min(.997,min(farT.x,min(farT.y,farT.z)));
  return 1.-.91*smoothstep(0.,.012,high-low);
}
${shade} {
  ${C} northAxis = cross(upAxis,eastAxis);
  ${C} offset = ${V}(-.265,-.154,.32);
  ${C} ray = ep-offset;
  ${F} metres = max(.001,length(ray));
  ${C} v = normalize(ep);
  ${C} unitRay = ray/metres;
  ${F} nearRay = 1.-smoothstep(.87,2.5,metres);
  ${F} axial = mix(dot(unitRay,normalize(${V}(.046,.027,1.))),v.z,.79*nearRay);
  ${F} angle = 1.-axial;
  ${F} spill = 1.-smoothstep(.056,.102,angle);
  ${F} spot = 1.-smoothstep(.008,.043,angle);
  ${F} rim = 1.-smoothstep(.001,.009,abs(angle-.052));
  ${C} n = normalize(normal+${V}(0.,0.,1e-10));
  ${F} facing = abs(dot(n,unitRay));
  ${F} nearHand = 1.-smoothstep(.72,1.08,length(ep));
  ${F} flash = beam.z*max(.0,1.-metres*.085);
  ${C} p = eyePos+${V}(dot(ep,eastAxis),dot(ep,upAxis),dot(ep,northAxis));
  ${F} floorWet = (1.-smoothstep(.0,.034,abs(p.y))) * abs(dot(n,upAxis));
  ${F} noise = fract(52.982*fract(dot(floor(p*94.),${V}(.06711,.00583,.1319))));
  ${F} rough = mix(noise,.5,smoothstep(3.,14.,metres));
  ${F} plaster = smoothstep(.44,.78,length(ep));
  ${F} moss = pumpNoise(p*${V}(1.31,.82,1.31));
  ${F} pores = pumpNoise(p*9.8);
  ${C} tile = abs(fract(p*.8+${V}(.5,0.,.5))-${V}(.5));
  ${F} seam = floorWet*smoothstep(.48,.5,max(tile.x,tile.z))*(1.-smoothstep(5.,13.,metres));
  ${F} puddle = .76*moss+.24*pores+.15*rough;
  ${F} wet = floorWet*smoothstep(.536,.62,puddle)*(1.-seam);
  ${F} crimson = smoothstep(.19,.46,ink.r-max(ink.g,ink.b));
  ${M} shadow = 1.;
  if (spill>.001 && metres>1.1) {
    ${C} origin = eyePos+${V}(dot(offset,eastAxis),dot(offset,upAxis),dot(offset,northAxis));
    ${C} inv = ${V}(1.)/(p-origin+${V}(.000017,.000013,.000021));
${casts}
${bodies}
  }
  ${F} falloff = (1.-smoothstep(14.,24.,metres))/(1.+.008*metres*metres);
  ${F} strength = beam.y*shadow*falloff*(.86*spill+1.21*spot+.17*rim);
  ${F} pearl = pow(abs(dot(n,normalize(unitRay+v))),26.)*(.035+.19*crimson+.19*nearHand);
  ${F} sheen = wet*(.053+.195*pow(1.-facing,3.))*(.78+.22*rough)*(1.-crimson);
  ${F} gloss = floorWet*crimson*(.04+.14*smoothstep(.71,.93,pores+.2*rough));
  ${F} contact = 1.-.42*(1.-smoothstep(0.,.38,p.y))*(1.-floorWet);
  ${F} grit = mix(.99,.71+.28*moss+.19*pores+.12*rough-.52*seam,plaster);
  ${C} material = ink*grit*contact*(1.+.24*crimson);
  ${F} signal = max(0.,1.-length(${V}(p.x,p.y-4.02,abs(p.z)-12.15))*.33);
  ${F} reflected = floorWet*exp(-abs(p.x)*3.2)*smoothstep(-2.,10.,abs(p.z))*(.41+.57*wet);
  ${C} redGlow = ${V}(.44,.041,.018)*(signal*signal*(.3+.7*facing)+.23*reflected);
  ${C} cold = ${V}(.038,.065,.102)*material + ${V}(.002,.004,.009)+redGlow;
  ${C} glare = ${V}(1.,.932,.774)*strength*(material*(.36+.77*facing)+${V}(pearl+sheen+gloss));
  ${C} scattered = ${V}(.033,.044,.052)*spill*(1.-exp(-.086*metres))*beam.y;
  ${C} steel = nearHand*(material*${V}(.45,.54,.68)+${V}(.15*pow(1.-abs(dot(n,v)),4.)));
  ${C} fire = flash*${V}(2.32,1.04,.35)*(.82*material+${V}(.22));
  ${C} exposed = max(${V}(0.),cold+glare+scattered+steel+fire);
  return ${V}(1.)-exp(-1.2*exposed);
}`;
}
