import {drawInstrumentArt} from "../public/aesthetic.computer/lib/instrument-disc.mjs";
import {vocalMotion,puppetPoint,drawVocalPuppet} from "./vocal-puppet.mjs";

// The room, the far ribbons, the moving performer and her costume are baked in order.
export function paintQuartetPortrait(ctx,score,t,width,height,g,behind) {
  const motion=vocalMotion(score,t);
  drawInstrumentArt(ctx,score,t,width,height,g,1,()=>{
    const x=Math.round(160*(g[4]-g[0])/g[2]),y=Math.round(160*(g[5]-g[1])/g[3]);
    [g[4],g[5]]=puppetPoint(x,y,g,motion);
    behind();
  },pose=>drawVocalPuppet(ctx,score,pose,t,g,motion));
}

// Stage coordinates are fractions of the pane, with positive Z behind the singer.
const inlet = [[0,0,0],[-.035,.12,-.19],[-.15,.19,-.18],[-.22,.015,.17],
  [-.14,-.095,.33],[-.29,-.17,.13],[-.455,.025,-.05]];
const outlet = [[0,0,0],[.066,-.135,-.13],[.185,-.18,.11],[.31,-.12,.27],
  [.29,.045,.18],[.185,.115,-.02],[.285,.20,-.19],[.46,-.015,-.025]];

function cubic(a,b,c,d,t) {
  return b+.5*t*(c-a+t*(2*a-5*b+4*c-d+t*(3*(b-c)+d-a)));
}

// Parameterize the signal by distance on the projected path. The same cycle
// keeps its width around a hairpin and across the perspective foreshortening.
export function projectRibbon(width,height,x0,y0,time,seat,incoming) {
  const knots=incoming ? inlet : outlet;
  const phase=time*Math.PI/4+seat*1.55+(incoming ? .7 : 0);
  const yaw=.10*Math.sin(phase), roll=.09*Math.sin(phase+.8)+.034*(seat-1.5);
  const path=[];
  let length=0;
  for(let i=0;i<=(knots.length-1)*36;i++) {
    const k=Math.min(knots.length-2,Math.floor(i/36)), u=i/36-k;
    const v=[0,1,2].map(axis=>cubic(knots[Math.max(0,k-1)][axis],knots[k][axis],
      knots[k+1][axis],knots[Math.min(knots.length-1,k+2)][axis],u));
    const x=v[0]*Math.cos(yaw)+v[2]*Math.sin(yaw);
    const z=v[2]*Math.cos(yaw)-v[0]*Math.sin(yaw);
    const zoom=1/(1+.67*z);
    const y=v[1]*(.87+.15*Math.cos(phase))+.032*v[0]*Math.sin(phase);
    const px=x0+zoom*(width*x*Math.cos(roll)-height*y*Math.sin(roll));
    const py=y0+zoom*(height*y*Math.cos(roll)+width*x*Math.sin(roll));
    if(i)length+=Math.hypot(px-path[i-1].x,py-path[i-1].y);
    path.push({x:px,y:py,z,zoom,length});
  }
  for(const [i,p] of path.entries()){
    const prev=path[Math.max(0,i-1)],next=path[Math.min(path.length-1,i+1)];
    const dx=next.x-prev.x,dy=next.y-prev.y, distance=Math.hypot(dx,dy)||1;
    p.nx=-dy/distance; p.ny=dx/distance; p.u=p.length/length;
  }
  return path;
}

// Resolve the current sung fundamental, including ties and rests. Window size
// follows pitch, so a high soprano and a low contralto show comparable cycles.
function fundamental(score,t) {
  let i=Math.min(score.notes.length-1,Math.max(0,Math.floor(t*score.stepRate)));
  while(i>0 && score.notes[i]<=0)i--;
  return 440*2**(((score.notes[i]>0 ? score.notes[i] : 64)-69)/12);
}
function zeroCrossing(pcm,index,period,direction) {
  const limit=Math.ceil(period);
  for(let k=0;k<=limit;k++){
    const i=index+direction*k;
    if(i<1 || i>=pcm.length)break;
    if(pcm[i-1]<=0 && pcm[i]>0)return i;
  }
  return index;
}

function voiceStrand(path,score,t,incoming,strand,height) {
  const pcm=score.waveSamples,hz=pcm.length/score.duration;
  const direction=incoming ? 1 : -1;
  // Each thread carries a different moment. Nearly a second of history also
  // lives in the stitches of the costume, at a coarser temporal scale.
  const when=t+direction*[0,.052,.145][strand];
  const points=[];
  if(when<0 || when>=score.duration)return points;
  const hzNote=fundamental(score,when);
  const start=zeroCrossing(pcm,Math.floor(when*hz),hz/hzNote,direction);
  const samples=hz*(3.6+.7*strand)/hzNote;
  for(const p of path){
    const index=start+direction*samples*p.u;
    if(index<0 || index>=pcm.length-1)break;
    const i=Math.floor(index),v=pcm[i]+(pcm[i+1]-pcm[i])*(index-i);
    // Strands share the throat, fan across the collar, then cross again as
    // they travel. Rotating the cross section also changes the occlusion.
    const twist=2*Math.PI*(1.35*p.u+direction*.36*t+strand/3)+score.voice*.68;
    const spread=Math.sin(Math.PI*p.u*.86)*height*.049;
    const offset=spread*Math.sin(twist);
    const gain=height*[.15,.09,.065][strand]*p.zoom*Math.min(1,p.length/13);
    const d=offset+v*gain;
    points.push({x:p.x+d*p.nx,y:p.y+d*p.ny,z:p.z+.055*Math.cos(twist)*Math.sin(Math.PI*p.u)});
  }
  return points;
}

export function quartetRibbons(score,t,width,height,geometry) {
  const ribbons=[];
  for(const incoming of [true,false]){
    const path=projectRibbon(width,height,geometry[4],geometry[5],t,score.voice-1,incoming);
    // Paint the leading contour over its two thinner neighbors.
    for(const strand of [2,1,0]){
      ribbons.push({incoming,strand,points:voiceStrand(path,score,t,incoming,strand,height)});
    }
  }
  return ribbons;
}

const inks=[
  ["#ffb24a","#e69b6c","#d67f70"],
  ["#47edfa","#85d0dc","#80a6cd"],
];
export function paintRibbons(ctx,ribbons,behind) {
  ctx.save();
  ctx.lineJoin="round";
  for(const {incoming,strand,points} of ribbons) {
    ctx.strokeStyle=inks[Number(incoming)][strand];
    ctx.globalAlpha=behind ? .82 : 1;
    ctx.lineWidth=strand===0 ? 1.6 : 1;
    let start=0;
    while(start<points.length-1) {
      const far=points[start].z+points[start+1].z>0;
      let end=start+1;
      while(end+1<points.length && ((points[end].z+points[end+1].z)>0)===far)end++;
      if(far===behind){
        ctx.beginPath();ctx.moveTo(points[start].x,points[start].y);
        for(let i=start+1;i<=end;i++)ctx.lineTo(points[i].x,points[i].y);
        ctx.stroke();
      }
      start=end;
    }
  }
  ctx.restore();
}
