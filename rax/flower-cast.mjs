// The stone is FF 0 (the title sign). The first living sculpture is FF 1.
import { flowerMeshes } from './flower-meshes.mjs';

export const FLOWER_COUNT = flowerMeshes.length-1;
export const flowerTitle = number => flowerMeshes[number]?.title;

// One little-endian record per connected brush stroke. Keeping the palette
// and indices lets the rig pose a shared vertex once, even on tubes.
function unpack(encoded) {
  const bytes=Uint8Array.from(atob(encoded),c=>c.charCodeAt(0));
  const data=new DataView(bytes.buffer), runs=[];
  let i=0;
  while (i<bytes.length) {
    const color=[bytes[i++]/255,bytes[i++]/255,bytes[i++]/255];
    const n=data.getUint16(i,true), count=data.getUint16(i+2,true)*3;
    i+=4;
    const coord=() => data.getInt16((i+=2)-2,true)/32768;
    const points=Array.from({length:n},()=>[coord(),coord(),coord()]);
    const indices=new Uint16Array(count);
    for (let j=0;j<count;j++) indices[j]=n>255 ? data.getUint16((i+=2)-2,true) : bytes[i++];
    runs.push({color,points,indices});
  }
  return runs;
}

const cast=[];
export function sculpture(number) {
  if (!cast[number]) {
    const {title,...parts}=flowerMeshes[number];
    cast[number]=Object.fromEntries(Object.entries(parts).map(([key,data])=>[key,unpack(data)]));
  }
  return cast[number];
}

// Mouth landmarks in millimetres, facing the stone, and the scale of each
// figure. A mouth can be the start of a very long tongue or a single line.
const mouths = [null,
  [5,10,340,11.9], [74,39,367,13.8], [16,-47,318,10], [-5,36,312,10],
  [-12,74,357,11], [14,29,362,10.9], [-18,16,421,9.5], [-12,85,267,11],
  [87,99,280,11], [180,227,348,10], [17,27,301,10.7], [169,53,239,11.6],
  [156,164,340,10.6], [8,134,329,11], [180,-85,465,9.3], [2,118,250,11.8],
];
const clamp=t=>Math.max(0,Math.min(1,t));
const center=points=>[0,1,2].map(k=>{
  const v=points.map(p=>p[k]);
  return (Math.min(...v)+Math.max(...v))/2;
});

// Choose a point *on* a triangle. The middle of a bounding box is usually
// empty air in a Wand drawing. Prefer broad strokes toward the front.
// Some loops pass behind a cheek. Aim for the side of the loop facing
// the player, even during a full inhale. These are bind-pose positions.
const tips = {
  1: [[2.228,5.764,2.917],[.296,7.026,2.79],[-1.834,5.035,2.976]],
  3: [[2.461,5.522,3.447]],
  4: [[1.598,4.726,3],[-.046,5.386,2.635],[-.817,5.387,2.645]],
  5: [null,[-.304,6.489,3.008]],
  10: [null,[-.485,6.479,2.518]],
  11: [[1.776,7.293,1.99],[-.348,5.125,2.898]],
  14: [null,[1.036,3.034,5.768]],
  15: [[2.66,3.208,2.671]],
  16: [[.964,4.659,2.422],[.292,4.567,2.322]],
};
function pick(part,goal,tip) {
  if (tip) goal=tip;
  let best=Infinity;
  for (let i=0;i<part.indices.length;i+=3) {
    const [a,b,c]=[0,1,2].map(j=>part.points[part.indices[i+j]]);
    const x=(a[0]+b[0]+c[0])/3, y=(a[1]+b[1]+c[1])/3, z=(a[2]+b[2]+c[2])/3;
    const area=Math.abs((a[0]-b[0])*(c[1]-b[1])-(a[1]-b[1])*(c[0]-b[0]));
    const cost=(x-goal[0])**2+(y-goal[1])**2+.6*(z-goal[2])**2-(tip ? 0 : 2*Math.sqrt(area));
    if (cost<best) { best=cost; part.aim=i; }
  }
}

const models=[];
export function flowerModel(number) {
  if (models[number]) return models[number];
  const src=sculpture(number);
  const [mx,my,mz,scale]=mouths[number];
  const points=name=>src[name].flatMap(r=>r.points);
  const stem=points('stem'), floor=Math.min(...stem.map(p=>p[1]));
  const [fx,,fz]=center(stem.filter(p=>p[1]<floor+.035));
  const [hx,ey]=center([...points('eyeL'),...points('eyeR')]);
  const hy=(ey+my/1000)/2, hz=mz/1000-.054;
  const height=Math.max(4.8,Math.min(5.95,(hy-floor)*scale));
  const neck=[.13,height,2.58], depth=Math.min(scale,8);
  // Fit the root to the one physical foothold. Leave each head and its
  // outer strokes in their original proportions, even on the widest loops.
  const bind=([x,y,z],rooted=false)=>{
    const k=rooted ? clamp((hy-y)/(hy-floor)) : 0;
    const w=k*k*(3-2*k);
    return [
      neck[0]-(x-hx)*scale+(fx-hx)*scale*w,
      height+(y-hy)*scale+((hy-floor)*scale-height)*w,
      neck[2]-(z-hz)*depth+(5.73-neck[2]+(fz-hz)*depth)*w,
    ];
  };
  const mouth=bind([mx/1000,my/1000,mz/1000]);
  // Splayed Face has a tiny face at the center of the colored rings.
  // Open it up enough for its original blue eyes to read across the court.
  const feature=p=>{
    const [x,y,z]=bind(p);
    return number===5 ? [mouth[0]+1.8*(x-mouth[0]),mouth[1]+1.8*(y-mouth[1]),z] : [x,y,z];
  };
  const eyes=['eyeL','eyeR'].map(key=>{
    const p=points(key).map(feature), mid=center(p);
    const width=Math.max(...p.map(v=>Math.abs(v[0]-mid[0])));
    return {mid,width,whole:!src['pupil'+key.at(-1)]};
  });

  const parts=Array.from({length:5},()=>({points:[],indices:[],runs:[]}));
  for (const [name,runs] of Object.entries(src)) {
    const index=({left:0,top:1,right:2,stem:4})[name] ?? 3;
    const part=parts[index];
    for (const run of runs) {
      const start=part.points.length;
      for (const p of run.points) part.points.push(index===3 && name!=='face' ? feature(p) : bind(p,index===4));
      for (const i of run.indices) part.indices.push(start+i);
      part.runs.push({name,color:run.color,end:part.indices.length,until:part.points.length});
    }
  }
  const goals=[[2.1,height,2.2],[.13,height+1.6,2.2],[-1.9,height,2.2],neck,[.13,2.6,4.5]];
  for (const [i,part] of parts.entries()) {
    pick(part,goals[i],tips[number]?.[i]);
    part.indices=Uint16Array.from(part.indices);
    part.ends=part.runs.map(r=>r.end*6);
    if (i===4) for (const p of part.points) {
      const distance=Math.hypot(p[0]-neck[0],p[1]-height,p[2]-neck[2]);
      p.push(clamp((p[1]-.18)/1.8),clamp(1.42-distance*.48));
    }
  }
  return models[number]={parts,neck,eyes,mouth};
}
