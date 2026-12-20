// node rax/bin/bake-raxball.mjs — original, silent six-second stadium loop.
// Draw the 12 pentagons and 20 hexagons of a truncated icosahedron.
import {createCanvas} from 'canvas';
import {spawn} from 'node:child_process';
import {once} from 'node:events';
import {fileURLToPath} from 'node:url';

const w=480, h=192, tau=Math.PI*2, fps=24;
const canvas=createCanvas(w,h), ctx=canvas.getContext('2d');
const dot=(a,b)=>a.reduce((s,v,i)=>s+v*b[i],0);
const norm=a=>a.map(v=>v/Math.hypot(...a));
const cross=([x,y,z],[u,v,t])=>[y*t-z*v,z*u-x*t,x*v-y*u];
const phi=(1+Math.sqrt(5))/2, corners=[];
for(const i of [-1,1]) for(const j of [-phi,phi])
  corners.push([0,i,j],[j,0,i],[i,j,0]);
const cut=(a,b)=>norm(a.map((v,i)=>2*v+b[i]));
const faces=[];
for(const a of corners) {
  const near=corners.filter(b=>Math.abs(dot(a,b)-phi)<.01);
  const u=cross(a,near[0]), v=cross(a,u);
  const angle=b=>Math.atan2(dot(b,u),dot(b,v));
  near.sort((b,c)=>angle(b)-angle(c));
  faces.push({n:norm(a),points:near.map(b=>cut(a,b)),dark:true});
  near.forEach((b,i)=>{
    const c=near[(i+1)%5];
    if(corners.indexOf(a)>Math.min(corners.indexOf(b),corners.indexOf(c))) return;
    const n=norm(a.map((x,i)=>x+b[i]+c[i]));
    faces.push({n,points:[cut(a,b),cut(b,a),cut(b,c),cut(c,b),cut(c,a),cut(a,c)]});
  });
}
function path(points, color) {
  ctx.beginPath();
  for(const [x,y] of points) ctx.lineTo(x,y);
  ctx.closePath();
  ctx.fillStyle=color;
  ctx.fill();
}
function ball(x,y,r,t) {
  const spin=([x,y,z])=>{
    const a=t*2, b=.36+.45*Math.cos(t);
    const dx=x*Math.cos(a)-z*Math.sin(a), dz=z*Math.cos(a)+x*Math.sin(a);
    return [dx*Math.cos(b)+y*Math.sin(b),y*Math.cos(b)-dx*Math.sin(b),dz];
  };
  ctx.save();
  ctx.translate(x,y);
  const g=ctx.createRadialGradient(0,0,r*.82,0,0,r*1.52);
  g.addColorStop(0,'#ffefbd');
  g.addColorStop(.25,'#ff4783');
  g.addColorStop(1,'#8200fe00');
  ctx.fillStyle=g;
  ctx.fillRect(-r*2,-r*2,r*4,r*4);
  for(const {n,points,dark} of faces) {
    const normal=spin(n);
    if(normal[2]<0) continue;
    const f=.5+.5*dot(normal,[-.46,-.66,.59]);
    const rgb=dark ? [18+19*f,10+28*f,57+55*f] : [80+175*f,111+150*f,220+37*f];
    path(points.map(p=>spin(p).map(k=>k*r)), 'rgb('+rgb.map(Math.round)+')');
    ctx.strokeStyle='#1f174e';
    ctx.lineWidth=1.6;
    ctx.stroke();
  }
  ctx.restore();
}
function frame(t) {
  const sky=ctx.createLinearGradient(0,0,0,h);
  sky.addColorStop(0,'#12094b'); sky.addColorStop(.55,'#31259b'); sky.addColorStop(1,'#0f1c4b');
  ctx.fillStyle=sky; ctx.fillRect(0,0,w,h);
  const x=356+29*Math.cos(t), y=96-15*Math.sin(t*2);
  for(let i=0;i<12;i++) {
    const z=i/11, d=z**2;
    const base=(1-z)*h+(z-.5)*-64;
    ctx.beginPath();
    ctx.moveTo(0,base);
    ctx.bezierCurveTo(w*.5,base+38*Math.cos(t+z),x-74,y+(z-.5)*185,w,base);
    ctx.strokeStyle=['#615de2','#423ed6','#5950cb'][i%3]; ctx.lineWidth=1+d*2; ctx.stroke();
  }
  for(let i=0;i<43;i++) {
    const u=(i*437.93-t/tau*(w+90)*2)%(w+90), a=u<0?u+w+90:u;
    const s=1+(i%4), b=(i*107.81)%h;
    path([[a-80,b],[a,b-s],[a+4,b],[a,b+s]], ['#7665fc','#3661c3','#1885bb'][i%3]);
  }
  for(let i=0;i<6;i++) {
    const d=i*14-38;
    path([[36,y+d*2+7],[x,y+d-5],[x,y+d+11]],['#ff3b90','#ffd767','#fffadb','#ff8872','#ff387e','#9d36d8'][i]);
  }
  ball(x,y,71+5*Math.sin(t),t);
  for(let i=0;i<8;i++) {
    const a=i*3.73, dx=x+Math.sin(a)*106, dy=y+Math.cos(a)*85;
    const r=2+9*Math.max(0,Math.sin(t*3+i))**6;
    path([[dx-r,dy],[dx-1,dy-1],[dx,dy-r*1.4],[dx+1,dy-1],[dx+r,dy],
      [dx+1,dy+1],[dx,dy+r*1.4],[dx-1,dy+1]],'#fff9b7');
  }
  ctx.save();
  ctx.transform(1,0,-.19,1,52,0);
  ctx.font='900 80px DejaVu Sans';
  ctx.lineJoin='round'; ctx.strokeStyle='#14114c'; ctx.lineWidth=13;
  for(const [text,y,ink] of [['RAX',89,'#fffddd'],['BALL',157,'#57ffdb']]) {
    ctx.strokeText(text,4,y+4); ctx.strokeText(text,0,y);
    ctx.fillStyle=ink; ctx.fillText(text,0,y);
  }
  ctx.restore();
}
const output=fileURLToPath(new URL('../raxball.webm',import.meta.url));
const ffmpeg=spawn('ffmpeg',['-loglevel','error','-y','-f','rawvideo','-pixel_format','bgra',
  '-video_size',w+'x'+h,'-framerate',String(fps),'-i','-','-an','-pix_fmt','yuv420p',
  '-c:v','libvpx-vp9','-threads','2','-b:v','0','-crf','34','-row-mt','1','-g','48',output],
  {stdio:['pipe','ignore','inherit']});
const done=once(ffmpeg,'exit');
for(let i=0;i<6*fps;i++) {
  frame(i*tau/(6*fps));
  if(!ffmpeg.stdin.write(canvas.toBuffer('raw'))) await once(ffmpeg.stdin,'drain');
}
ffmpeg.stdin.end();
if ((await done)[0]!==0) throw Error('ffmpeg failed');
