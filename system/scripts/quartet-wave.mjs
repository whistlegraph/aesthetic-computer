// Stage coordinates are fractions of the pane, with positive Z behind the singer.
const inlet = [[0,0,0],[-.035,.12,-.19],[-.15,.19,-.18],[-.22,.015,.17],
  [-.14,-.095,.33],[-.29,-.17,.13],[-.455,.025,-.05]];
const outlet = [[0,0,0],[.058,-.07,-.13],[.19,-.235,.11],[.32,-.14,.27],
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

function sampleRibbon(path,pcm,seconds,duration,incoming,height) {
  const hz=pcm.length/duration,span=incoming ? .60 : 1.12;
  let previous=Math.min(pcm.length-1,Math.floor(seconds*hz));
  const points=[];
  for(const p of path) {
    const offset=span*Math.expm1(5.8*p.u)/Math.expm1(5.8);
    const sample=Math.floor((seconds+(incoming ? offset : -offset))*hz);
    if(sample<0 || sample>=pcm.length)break;
    let lo=pcm[sample],hi=lo;
    for(let i=Math.min(previous,sample);i<=Math.max(previous,sample);i++){
      if(pcm[i]<lo)lo=pcm[i];
      if(pcm[i]>hi)hi=pcm[i];
    }
    const scale=height*.34*p.zoom*(.14+.86*Math.min(1,p.length/15));
    points.push({...p,ax:p.x+lo*scale*p.nx,ay:p.y+lo*scale*p.ny,
      bx:p.x+hi*scale*p.nx,by:p.y+hi*scale*p.ny});
    previous=sample;
  }
  return points;
}

export function quartetRibbons(score,t,width,height,geometry) {
  return [true,false].map(incoming=>{
    const path=projectRibbon(width,height,geometry[4],geometry[5],t,score.voice-1,incoming);
    return sampleRibbon(path,score.waveSamples,t,score.duration,incoming,height);
  });
}

function strip(ctx,points,start,end) {
  ctx.beginPath();
  ctx.moveTo(points[start].ax,points[start].ay);
  for(let i=start+1;i<=end;i++)ctx.lineTo(points[i].ax,points[i].ay);
  for(let i=end;i>=start;i--)ctx.lineTo(points[i].bx,points[i].by);
  ctx.closePath();
  ctx.fill();
  ctx.stroke();
}

export function paintRibbons(ctx,ribbons,behind) {
  ctx.save();
  ctx.lineJoin="round";
  for(const [side,points] of ribbons.entries()) {
    const color=side ? "255,178,74" : "71,237,250";
    ctx.fillStyle='rgba('+color+','+(behind ? .22 : .34)+')';
    ctx.strokeStyle='rgba('+color+','+(behind ? .78 : 1)+')';
    ctx.lineWidth=behind ? 1 : 1.15;
    let start=0;
    while(start<points.length-1) {
      const far=(points[start].z+points[start+1].z)>0;
      let end=start+1;
      while(end+1<points.length && ((points[end].z+points[end+1].z)>0)===far)end++;
      if(far===behind)strip(ctx,points,start,end);
      start=end;
    }
  }
  ctx.restore();
}
