// The walkway itself is the piano. Its existing UVs keep every footprint
// and spray grain in the same place from the lip to the outside of the rail.
import { PAD, padMounts } from './bell-grip.mjs';
import { WALK } from './bowl-walk.mjs';
import { PAINT_SCALE, PAINT_SIZE, PAINT_TILE, keyOf } from './bowl-paint.mjs';
import { RIM_SCALE } from './bowl-surface.mjs';
import { canvasInk, paintUniforms, PAINT_VECTORS } from './bowl-texture.mjs';

// A tile of cloudy glass. Small changes in thickness, a polished edge on
// each fracture and fine bubbles stay fixed in the slab as the eye moves.
export function glassTexture(pixels, w, h) {
  const fract = x => x - Math.floor(x);
  const noise = i => fract(Math.sin(17.19*i+4.11)*39187.396);
  const n = 9, seeds = Array.from({length:n*n}, (_,i) =>
    [.1+.8*noise(4*i), .1+.8*noise(4*i+1), noise(4*i+2), noise(4*i+3)]);
  const turn = Math.PI*2;
  for (let y=0;y<h;y++) for (let x=0;x<w;x++) {
    const a=turn*x/w, b=turn*y/h;
    const wave = Math.sin(3*a+b+Math.sin(b*4))+.55*Math.sin(5*b-2*a);
    const u=n*x/w+.075*wave, v=n*y/h+.08*Math.sin(4*b-a+.6*wave);
    const cx=Math.floor(u), cy=Math.floor(v);
    let near=10, next=10, hue=0, light=0;
    for (let j=cy-1;j<=cy+1;j++) for (let i=cx-1;i<=cx+1;i++) {
      const s=seeds[(i+n)%n+(j+n)%n*n];
      const d=(u-i-s[0])**2+(v-j-s[1])**2;
      if (d<near) { next=near; near=d; hue=s[2]; light=s[3]; }
      else if (d<next) next=d;
    }
    const edge = Math.sqrt(next)-Math.sqrt(near);
    const facet = 26*Math.max(0,1-Math.abs(edge-.059)*22)-58*Math.max(0,1-edge*24);
    const grain=noise(x+w*y);
    const t = 181+43*light+10*wave+facet+18*grain+(grain>.995 ? 64 : 0);
    const k=4*(x+w*y);
    pixels[k]=t+24*hue-14;
    pixels[k+1]=t+16-17*hue;
    pixels[k+2]=t+17;
    // Store transmission above the alpha cutoff. The same mineral
    // boundaries show through even an opaque coat of pigment.
    pixels[k+3]=Math.max(131,198+36*light+13*wave+facet*1.55+9*grain);
  }
}
glassTexture.still = true;

const notes = [
  [1,.61,.18], [1,.29,.42], [.77,.38,1], [.39,.58,1],
  [.12,.92,1], [.14,1,.62], [.66,1,.27]
];
const keys=padMounts().map(p=>{
  const x=Math.sin(p.yaw), z=Math.cos(p.yaw);
  const at=r=>[x*r,WALK.y+.075,z*r];
  return { ...p, clear:notes[Math.min(p.k,PAD.count-p.k)%7],
    a:at(WALK.inner+.4), b:at(WALK.railAt-.36) };
});
const start = PAD.at-PAD.count/2*PAD.turn;
const smooth = t => t<=0 ? 0 : t>=1 ? 1 : t*t*(3-2*t);
export function padLevel(p, seconds) {
  if (p?.held) return 1;
  const age=seconds-p?.lit;
  return age>=0 && age<.57 ? 1-smooth(age/.57) : 0;
}

// Only the bounced light mixes colours. The stone still transmits the
// actual drawing pixel for pixel. Sample inside this spoke, including the
// outer tiles with negative paint coordinates. Cache until the paint moves.
function samples(yaw) {
  const points=[];
  for (let i=-6;i<=6;i++) for (let j=-8;j<=8;j++) {
    const a=yaw+PAD.turn*i/13;
    const r=(WALK.inner+(j+8.5)*(WALK.outer-WALK.inner)/17)*PAINT_SCALE*RIM_SCALE;
    const x=Math.floor(PAINT_SIZE/2+Math.sin(a)*r), y=Math.floor(PAINT_SIZE/2+Math.cos(a)*r);
    points.push({x,y,id:keyOf(x,y),offset:4*((y&(PAINT_TILE-1))*PAINT_TILE+(x&(PAINT_TILE-1)))});
  }
  return points;
}
function throughGlass(key, source, fx, ink, out) {
  out.set(key.clear);
  if (!source?.tiles?.size) return;
  const points=key.points ??= samples(key.yaw);
  let red=0, green=0, blue=0, weight=0;
  for (const {x,y,id,offset} of points) {
    const t=source.tiles.get(id);
    if (!t) continue;
    canvasInk(ink,fx,source,id,x,y,t.bytes,offset);
    const a=ink[3]/255;
    red+=ink[0]*a; green+=ink[1]*a; blue+=ink[2]*a;
    weight+=a;
  }
  if (!weight) return;
  // Even a narrow stroke leaves a trace of its hue in the reflected light.
  const mix=Math.sqrt(weight/points.length), k=mix/(weight*255);
  out[0]=out[0]*(1-mix)+red*k;
  out[1]=out[1]*(1-mix)+green*k;
  out[2]=out[2]*(1-mix)+blue*k;
}

// The first vector identifies the walk's material and lets the lens skip
// all bounce calculations while the piano rests. Each note is RGB + level.
export const STONE_VECTORS=1+PAD.count;
export const noStones=new Float32Array(4*STONE_VECTORS);
noStones[0]=-1;
export function glowStones() {
  const data=noStones.slice(), fx=new Float32Array(4*PAINT_VECTORS), ink=new Float32Array(4);
  const colors=keys.map(({k})=>data.subarray(4*k+4,4*k+7));
  const generations=new Array(PAD.count).fill(null);
  let paint;
  return (layer, pads, seconds, source, drop, volumes)=>{
    if (layer<0) return noStones;
    data[0]=layer;
    data[1]=0;
    if (source!==paint) { paint=source; generations.fill(null); }
    let sampled=false;
    for (const key of keys) {
      const k=key.k, level=padLevel(pads?.[k],seconds);
      data[k*4+7]=level;
      if (!level) continue;
      data[1]=1;
      const color=colors[k];
      if (generations[k]!==source?.generation || source?.fade || source?.detail || drop) {
        if (!sampled) { paintUniforms(fx,source,drop); sampled=true; }
        throughGlass(key,source,fx,ink,color);
        generations[k]=source?.fade || source?.detail || drop ? null : source?.generation;
      }
      volumes?.line(key.a,key.b,1.38,color,level*.20);
    }
    return data;
  };
}

// The same radial boundaries as padUnder, with a narrow bevel, a gold
// inlay at every C, and a soft centre. Opacity here is self-illumination.
export function stoneShader(wgsl) {
  const f=wgsl?'let':'float', v=wgsl?'let':'vec3', u=wgsl?'let':'vec4', i=wgsl?'let':'int';
  const stones=wgsl?'layer.stones':'stones';
  const code=`
  ${wgsl?'fn keyPlace(p: vec2f) -> f32':'float keyPlace(vec2 p)'} {
    return (${wgsl?'atan2':'atan'}(p.x,p.y)-(${start}))/${PAD.turn}+${PAD.count}.;
  }
  ${wgsl?'fn glowStone(p: vec2f, grain: vec3f, width: f32) -> vec4f':'vec4 glowStone(vec2 p, vec3 grain, float width)'} {
    ${f} place=keyPlace(p);
    ${i} k=int(floor(place+.5))%${PAD.count};
    ${u} key=${stones}[1+k];
    ${f} r=length(p);
    ${f} along=r-${WALK.inner}.;
    ${f} side=abs(fract(place+.5)-.5);
    ${f} edge=min((.5-side)*r*${PAD.turn},min(along,${WALK.outer}-r));
    ${f} aa=clamp(width,.009,.075);
    ${f} pane=smoothstep(.022-aa,.023+aa,edge);
    ${f} bevel=1.-smoothstep(.014,.055+aa,abs(edge-.059));
    ${f} band=1.-smoothstep(.029-aa,.038+aa,abs(along-.235));
    ${f} c=1.-step(.5,float(k%7));
    ${f} core=1.-smoothstep(.0,1.25,3.5*side*side+.71*(r-${PAD.r})*(r-${PAD.r}));
    ${f} power=key.w*(.71+.29*core);
    ${v} pearl=vec3f(.58,.70,.73)*(.94+.06*float(k%2));
    ${v} hue=mix(pearl,vec3f(.25)+key.rgb*.85,power);
    ${v} inlay=mix(hue*.68,vec3f(1.,.68,.21),c);
    ${v} slab=grain*mix(hue,inlay,band)+vec3f(bevel*.15);
    return vec4f(mix(vec3f(.11,.13,.17),slab,pane),pane*(.105+.875*power));
  }
  // The two neighbouring lights meet smoothly. Distance above the walk
  // attenuates the bounce and downward-facing facets catch more of it.
  ${wgsl?'fn underLight(p: vec3f, normal: vec3f, eye: vec3f, upAxis: vec3f) -> vec3f':
    'vec3 underLight(vec3 p, vec3 normal, vec3 eye, vec3 upAxis)'} {
    ${f} h=p.y-${WALK.y};
    ${f} r=length(p.xz);
    if (h<.002 || h>2.35 || abs(r-${PAD.r})>=1.66) { return vec3f(0.); }
    ${f} place=keyPlace(p.xz);
    ${i} k=int(floor(place))%${PAD.count};
    ${u} a=${stones}[1+k];
    ${u} b=${stones}[1+(k+1)%${PAD.count}];
    ${v} tint=mix(a.rgb*a.w,b.rgb*b.w,smoothstep(.12,.88,fract(place)));
    ${f} pool=1.-smoothstep(.71,1.66,abs(r-${PAD.r}));
    ${f} facing=dot(normal,upAxis)*sign(dot(normal,eye))/max(1e-9,length(normal));
    ${f} falloff=(1.-smoothstep(1.45,2.35,h))/(1.+1.12*h*h);
    return tint*pool*falloff*(.57+.38*facing);
  }`;
  return wgsl ? code.replaceAll('int(','i32(').replaceAll('float(','f32(')
    : code.replaceAll('vec2f','vec2').replaceAll('vec3f','vec3').replaceAll('vec4f','vec4');
}

// Software lens. The material is evaluated before the common paint pass,
// so local prediction, network updates and washes keep the same alpha.
export function stonePixel(out, stones, x, z, pixels, at) {
  const place=(Math.atan2(x,z)-start)/PAD.turn+PAD.count;
  const k=Math.round(place)%PAD.count, i=4*(k+1), side=Math.abs(place-Math.round(place));
  const r=Math.sqrt(x*x+z*z), along=r-WALK.inner;
  const edge=Math.min((.5-side)*r*PAD.turn,along,WALK.outer-r);
  const pane=smooth((edge-.012)/.021), bevel=1-smooth((Math.abs(edge-.059)-.014)/.051);
  const band=1-smooth((Math.abs(along-.235)-.019)/.029);
  const core=1-smooth((3.5*side*side+.71*(r-PAD.r)**2)/1.25);
  const power=stones[i+3]*(.71+.29*core);
  for (let c=0;c<3;c++) {
    const pearl=[.58,.70,.73][c]*(.94+.06*(k%2));
    const hue=pearl+(.25+stones[i+c]*.85-pearl)*power;
    const inlay=k%7 ? hue*.68 : [1,.68,.21][c];
    const slab=pixels[at+c]*(hue+(inlay-hue)*band)+bevel*38;
    out[c]=[28,33,43][c]*(1-pane)+slab*pane;
  }
  out[3]=pane*(.105+.875*power);
}

export function underLight(out, stones, x, y, z, offset=0) {
  const h=y-WALK.y;
  if (h<.002 || h>2.35) return false;
  const r=Math.sqrt(x*x+z*z);
  if (Math.abs(r-PAD.r)>=1.66) return false;
  const place=(Math.atan2(x,z)-start)/PAD.turn+PAD.count;
  const k=Math.floor(place)%PAD.count, a=4*(1+k), b=4*(1+(k+1)%PAD.count);
  const mix=smooth((place-Math.floor(place)-.12)/.76);
  const pool=1-smooth((Math.abs(r-PAD.r)-.71)/.95);
  const power=145*pool*(1-smooth((h-1.45)/.9))/(1+1.12*h*h);
  for (let c=0;c<3;c++) out[offset+c]=power*(stones[a+c]*stones[a+3]*(1-mix)+stones[b+c]*stones[b+3]*mix);
  return true;
}
