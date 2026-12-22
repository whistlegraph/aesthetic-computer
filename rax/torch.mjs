// KidLisp draws a cross-section. Read each row as a hot sphere, with
// its centre, radius and heat coming from the pixels of the drawing.
import { model, tint } from './paint.mjs';
import { band } from './stone-plug.mjs';

export const fireScore=`
(wipe black)
(ink 255 49 4)
(circle (+ 12 (* 4 (sin (* frame .24)))) (+ 9 (* 3 (sin (* frame .38)))) 3 "fill")
(circle (+ 12 (* 3 (sin (- (* frame .24) 1)))) 14 5 "fill")
(ink 255 130 9)
(circle (+ 12 (* 2 (sin (* frame .31)))) 20 (+ 6 (sin (* frame .45))) "fill")
(circle 12 25 7 "fill")
(ink 255 242 112)
(circle (+ 12 (sin (* frame .38))) 26 5 "fill")
(circle 12 30 4 "fill")`;
const size={width:24,height:32,logical:32};
const ring=(y,r,x=0,z=0)=>Array.from({length:10},(_,i)=>{
  const a=i*Math.PI/5;
  return [x+r*Math.sin(a),y,z+r*Math.cos(a)];
});

const handle=model(({quad})=>{
  let last=ring(-.26,0);
  // Charred wood, hammered collars and the open lip of the brazier.
  for (const [y,r,ink] of [[-.255,.028,0x815337],[-.22,.031,0xf5a442],[-.21,.026,0x542d36],
      [.17,.031,0x9d4934],[.18,.041,0xffc153],[.21,.042,0x763937],[.24,.071,0x4c2631],
      [.31,.088,0xb86b38],[.315,.093,0xffcf61],[.335,.092,0xf89527],[.331,.074,0x842330],
      [.318,0,0xff4119]]) {
    const next=ring(y,r);
    band(quad,last,next,i=>tint(ink,.73+.24*Math.cos(5*i)));
    last=next;
  }
});

export function flameBlobs(pixels) {
  const blobs=[];
  for (let y=31;y>0;y-=2) {
    let lo=24,hi=-1,heat=0;
    for (let x=0;x<24;x++) {
      const i=4*(24*y+x);
      if (pixels[i]<100) continue;
      lo=Math.min(lo,x);
      hi=x;
      heat=Math.max(heat,pixels[i+1]);
    }
    if (hi<lo) continue;
    const x=(lo+hi-24)*.005, r=(hi-lo+1)*.005;
    blobs.push({x,y:.333+(31-y)*.009,z:x*.56,r,heat:heat/255});
  }
  return blobs;
}

// One small interpreter and one mesh per frame, shared by every flame
// and both eyes. A coal stays lit while the KidLisp runtime loads.
let screen,loading,lastFrame,flame;
const coal=[{x:0,y:.35,z:0,r:.075,heat:1},{x:0,y:.41,z:0,r:.05,heat:.65},{x:.01,y:.47,z:0,r:.026,heat:.2}];
function fireFrame(time) {
  if (!loading && typeof window!=='undefined') {
    loading=import('./kidlisp-wall.mjs').then(m=>m.kidlispWall(null,{...size,source:fireScore}))
      .then(piece=>{screen=piece;lastFrame=null;}).catch(error=>console.warn('Campfire',error));
  }
  const frame=Math.floor(time*24);
  if (lastFrame===frame) return flame;
  lastFrame=frame;
  screen?.sim();
  const live=screen && flameBlobs(screen.step());
  const blobs=live?.length ? live : coal;
  const mesh=model(({quad})=>{
    let last=ring(.32,.038), ink=0xffac26;
    for (const {x,y,z,r,heat} of blobs) {
      const next=ring(y,r*.76,x,z);
      const color=heat>.8 ? 0xfff192 : heat>.4 ? 0xff9c14 : 0xff4212;
      band(quad,last,next,[ink,ink,color,color]);
      last=next;
      ink=color;
    }
    const tip=blobs.at(-1);
    band(quad,last,ring(tip.y+.021,0,tip.x,tip.z),ink);
  });
  return flame={blobs,mesh};
}

export function drawTorch(draw,volumes,x,y,z,time,scale=1,turn=null) {
  const {mesh,blobs}=fireFrame(time);
  draw(handle,x,y,z,0,0,scale);
  draw(mesh,x,y,z,0,0,scale);
  if (!volumes) return;
  const light = turn ? turn.point : (x,y,z) => [x,y,z];
  const at=light(x,y+.4*scale,z);
  const pulse=.8+blobs.length*.017+.075*Math.sin(13*time)+.045*Math.sin(23*time);
  volumes.point(at,5.5*scale,[1,.37,.075],.51*pulse);
  volumes.glint(at,.55*scale,[1,.26,.02],.19*pulse);
  for (const b of blobs)
    volumes.blob(light(x+b.x*scale,y+b.y*scale,z+b.z*scale),b.r*1.75*scale,
      [1,.08+.48*b.heat,.02+.09*b.heat],.29);
  for (let i=0;i<5;i++) {
    const f=(time*(.76+i*.073)+i*.38)%1, angle=i*2.4+f*3;
    volumes.blob(light(x+Math.sin(angle)*f*.13*scale,y+(.44+.39*f)*scale,z+Math.cos(angle)*f*.09*scale),
      .012*scale,[1,.48,.08],1-f);
  }
}
