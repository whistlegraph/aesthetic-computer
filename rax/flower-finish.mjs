// Light only the freshly skinned ink. The Wand palette, shared vertices
// and ray tests stay untouched. A flat ribbon has two painted sides.
import { flowerScore } from './flower-score.mjs';
import { setSkin, SKIN_FLOATS, PETAL_SURFACE, STEM_SURFACE, EYE_SURFACE, FACE_SURFACE,
  FLOWER_GLOW_SURFACE, FLOWER_INK_SURFACE } from './skin.mjs';

// The small plants, broken strokes and flashes have no pattern. Share a
// strip of tags so a volley of fire seeds needs no new UV buffers.
function plainSkin(tag) {
  let skin=new Float32Array(0);
  return mesh=>{
    const size=mesh.length/18*SKIN_FLOATS;
    if (skin.length<size) {
      skin=new Float32Array(size);
      for (let i=0;i<size;i+=SKIN_FLOATS) skin[i]=tag;
    }
    setSkin(mesh,skin.length===size ? skin : skin.subarray(0,size));
    return mesh;
  };
}
export const glowFlower=plainSkin(FLOWER_GLOW_SURFACE), plainFlower=plainSkin(FLOWER_INK_SURFACE);

// A moving catchlight on the painted eye itself. Work in the bounds of
// each stroke so a blink squeezes the reflection along with the lid.
function glint(mesh,start,end,eye,pupil) {
  let left=Infinity,right=-Infinity,top=-Infinity,bottom=Infinity;
  for (let j=start;j<end;j+=6) {
    const x=mesh[j],y=mesh[j+1];
    left=Math.min(left,x); right=Math.max(right,x);
    bottom=Math.min(bottom,y); top=Math.max(top,y);
  }
  const w=right-left, h=top-bottom;
  if (w<.03 || h<.035) return;
  const angle=Math.atan2(eye.x-left,Math.abs(eye.z-mesh[start+2]));
  const u=.66+.22*Math.sin(angle);
  for (let j=start;j<end;j+=6) {
    const x=(mesh[j]-left)/w, y=(mesh[j+1]-bottom)/h;
    const reflection=(pupil ? .92 : .53)/(1+38*((x-u)**2+(y-.82)**2));
    for (let c=j+3;c<j+6;c++) mesh[c]+=reflection*(1.2-mesh[c]);
  }
}

export function finishFlower(mesh,runs,pose,mouth,eye) {
  const {lamp,rim}=flowerScore(pose.number);
  const {heat=0,kick=0,beat=0,talk=0}=pose;
  const hot=heat*heat+.36*kick;
  let i=0;
  for (const {name,end} of runs) {
    const start=i;
    const pupil=name==='pupilL'||name==='pupilR', white=name==='eyeL'||name==='eyeR';
    const stem=name==='stem', face=name==='jaw'||name==='face', petal=!face&&!stem&&!pupil&&!white;
    const edge=petal ? .14 : stem ? .08 : 0;
    for (;i<end*6;i+=18) {
      const x=mesh[i], y=mesh[i+1], z=mesh[i+2];
      const ax=mesh[i+6]-x, ay=mesh[i+7]-y, az=mesh[i+8]-z;
      const bx=mesh[i+12]-x, by=mesh[i+13]-y, bz=mesh[i+14]-z;
      let nx=ay*bz-az*by, ny=az*bx-ax*bz, nz=ax*by-ay*bx;
      const d=1/Math.sqrt(nx*nx+ny*ny+nz*nz+1e-16);
      const vx=eye.x-x, vy=eye.y-y, vz=eye.z-z, v=1/Math.sqrt(vx*vx+vy*vy+vz*vz+.00001);
      const faceOn=(nx*vx+ny*vy+nz*vz)*v*d;
      const sign=faceOn<0 ? -d : d;
      nx*=sign; ny*=sign; nz*=sign;
      // Soft overhead light and a coloured rim. Keep the
      // near-black ink around teeth and pupils dark, even at full charge.
      const light=.49*nx+.75*ny-.44*nz;
      const refl=Math.max(0,2*light*Math.abs(faceOn)-(.49*vx+.75*vy-.44*vz)*v);
      const low=mesh[i+3]+mesh[i+4]+mesh[i+5]<.45;
      const sheen=white || pupil ? Math.min(1,refl)**12*(low ? .19 : .65) : 0;
      const rimLight=(1-Math.abs(faceOn))**2*edge;
      const fill=(white||pupil ? 1.18 : .98+.24*light+.13*Math.abs(faceOn))+.055*beat;
      const scale=low ? .16 : 1;
      const burn=hot*scale/(1+2*((x-mouth.x)**2+(y-mouth.y)**2+(z-mouth.z)**2));
      const tint=rimLight*scale, lightUp=scale*(.055*beat+.1*talk);
      for (let c=0;c<3;c++) {
        const value=mesh[i+3+c]*fill+sheen+tint*rim[c]+lightUp*lamp[c]+burn*(c===0 ? 1 : c===1 ? .4 : .04);
        mesh[i+c+3]=mesh[i+c+9]=mesh[i+c+15]=Math.min(1.2,value);
      }
    }
    if (pupil || white) glint(mesh,start,i,eye,pupil);
  }
}

// A single set of UVs per sculpture, in the unbent drawing's metres.
// Pupil and eyelid UVs span their own stroke so a blink closes the glint.
const patterns=new WeakMap();
function weave(part) {
  const {points,indices,runs}=part;
  const skin=new Float32Array(indices.length/3*SKIN_FLOATS);
  let j=0,k=0,start=0;
  for (const {name,end,until} of runs) {
    const eye=name.startsWith('eye') || name.startsWith('pupil');
    const face=name==='jaw' || name==='face';
    const tag=eye ? EYE_SURFACE : face ? FACE_SURFACE : name==='stem' ? STEM_SURFACE : PETAL_SURFACE;
    let x0=Infinity,y0=Infinity,x1=-Infinity,y1=-Infinity;
    if (eye) for (let i=start;i<until;i++) {
      const [x,y]=points[i];
      x0=Math.min(x0,x); y0=Math.min(y0,y);
      x1=Math.max(x1,x); y1=Math.max(y1,y);
    }
    while (j<end) {
      skin[k++]=tag;
      for (let i=0;i<3;i++) {
        const [x,y,z]=points[indices[j++]];
        skin[k++]=eye ? (x-x0)/Math.max(.01,x1-x0) : x+.32*z;
        skin[k++]=eye ? (y-y0)/Math.max(.01,y1-y0) : y-.19*z;
      }
    }
    start=until;
  }
  patterns.set(part,skin);
  return skin;
}

// Pulse by the brush stroke. The fragment shader does all of the normal,
// view and texture work, including when a mirror draws a second view.
export function skinFlower(mesh,part,pose,pulse=pose.beat) {
  setSkin(mesh,patterns.get(part) || weave(part));
  const {lamp,rim,gloss}=flowerScore(pose.number);
  const power=.12*pulse+.13*(pose.howl||pose.talk), heat=pose.heat**2+.3*pose.kick;
  let i=0;
  for (const {name,end} of part.runs) {
    // Use the posed colour, including the part's current burn level.
    const jaw=name==='jaw', low=mesh[i+3]+mesh[i+4]+mesh[i+5]<.45;
    const hot=heat*(jaw ? .76 : name==='face' ? .19 : .065);
    const tint=low ? .08 : 1;
    const lift=1+.085*pulse;
    const channel=c=>Math.min(1.2,mesh[i+3+c]*lift+tint*(power*lamp[c]+
      .068*gloss*rim[c]+hot*(c===0 ? 1 : c===1 ? .49 : .09)));
    const r=channel(0),g=channel(1),b=channel(2);
    for (;i<end*6;i+=6) {
      mesh[i+3]=r; mesh[i+4]=g; mesh[i+5]=b;
    }
  }
}
