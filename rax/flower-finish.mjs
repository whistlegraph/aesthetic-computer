// Light only the freshly skinned ink. The Wand palette, shared vertices
// and ray tests stay untouched. A flat ribbon has two painted sides.
import { flowerScore } from './flower-score.mjs';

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
  const {lamp,rim,gloss}=flowerScore(pose.number);
  const {heat=0,kick=0,beat=0,talk=0}=pose;
  const hot=heat*heat+.36*kick;
  let i=0;
  for (const {name,end} of runs) {
    const start=i;
    const pupil=name==='pupilL'||name==='pupilR', white=name==='eyeL'||name==='eyeR';
    const stem=name==='stem', face=name==='jaw'||name==='face', petal=!face&&!stem&&!pupil&&!white;
    const polish=white || pupil ? 1 : stem ? .34 : face ? gloss*.64 : gloss;
    const edge=petal ? .52 : stem ? .25 : .12;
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
      // Soft overhead light, a clear glaze and a coloured rim. Keep the
      // near-black ink around teeth and pupils dark, even at full charge.
      const light=.49*nx+.75*ny-.44*nz;
      const refl=Math.max(0,2*light*Math.abs(faceOn)-(.49*vx+.75*vy-.44*vz)*v);
      const low=mesh[i+3]+mesh[i+4]+mesh[i+5]<.45;
      const sheen=Math.min(1,refl)**12*polish*(low ? .19 : .65);
      const rimLight=(1-Math.abs(faceOn))**2*edge;
      const fill=(white||pupil ? 1.18 : .98+.24*light+.13*Math.abs(faceOn))+.055*beat;
      const glossBand=petal ? .16*polish*(1+Math.sin(6*y+3*x+2*z+3*ny+beat))**2*.25 : 0;
      const scale=low ? .16 : 1;
      const burn=hot*scale/(1+2*((x-mouth.x)**2+(y-mouth.y)**2+(z-mouth.z)**2));
      const tint=(rimLight+glossBand)*scale, lightUp=scale*(.055*beat+.1*talk);
      for (let c=0;c<3;c++) {
        const value=mesh[i+3+c]*fill+sheen+tint*rim[c]+lightUp*lamp[c]+burn*(c===0 ? 1 : c===1 ? .4 : .04);
        mesh[i+c+3]=mesh[i+c+9]=mesh[i+c+15]=Math.min(1.2,value);
      }
    }
    if (pupil || white) glint(mesh,start,i,eye,pupil);
  }
}
