import {Lens} from './rail-stage.mjs';
import {FOCAL} from './rail-rules.mjs';
import {harbor} from './drift-harbor.mjs';
import {drawCart,shadow} from './drift-model.mjs';
import {road,point,length,tint,separation} from './drift-track.mjs';

const {sin,cos,atan2,hypot,floor,ceil,round,abs,min,max}=Math;
const ink=0x0b1125, white=0xfff8e4, gold=0xffd15a, red=0xff5a3e;
const lens=new Lens();
export const clock=frames=>{
  const hundredths=round(frames*100/60);
  return floor(hundredths/6000)+'.'+String(floor(hundredths/100)%60).padStart(2,'0')+'.'+String(hundredths%100).padStart(2,'0');
};
function camera(g,i) {
  const car=g.cars[i], p=road(car.s), opening=g.mode==='wait';
  const frame=g.frame, speed=car.v/39;
  const shock=car.impact**2, kick=car.boost>0?min(car.boost/22,1):0;
  const side=opening ? car.x*.37 : car.x-car.u*.043;
  const back=opening?5.65:4.16+speed*.59+kick*.44;
  const pos=road(car.s-back), h=opening?1.62:1.96+.26*speed;
  const [x,y,z]=point(pos,side+.14*shock*sin(frame*2.8),h+.14*shock*sin(frame*2.12));
  const target=point(road(car.s+5+speed*1.4),opening?0:car.x*.76,0);
  const yaw=atan2(target[0]-x,target[2]-z)+.031*shock*sin(frame*2.12);
  const pitch=opening?-.076:atan2(target[1]-y+.33,hypot(target[0]-x,target[2]-z))-.008;
  const roll=(opening?0:p.bank*.68+car.turn*.043*speed)+.036*shock*cos(frame*1.52);
  return {x,y,z,yaw,c:cos(yaw),s:sin(yaw),cp:cos(pitch),sp:sin(pitch),cr:cos(roll),sr:sin(roll)};
}
function label(p,text,x,y,size,color=white) {
  p.text(text,x+1,y+2,size,ink,{fat:1.3});
  p.text(text,x,y,size,color);
}
function banner(p,text,y,color) {
  const half=6*text.length+7;
  p.box(128-half,y,half*2,22,ink);
  p.box(128-half,y,3,22,color);
  p.text(text,128,y+4,2,color);
}
function start(p,g,i,occupied,local) {
  const {text,box,tri}=p;
  const c=tint[i];
  for(const [word,y,w] of [['DRIFT',22,5],['CARTS',61,5]]) {
    for(const [dx,dy,col,size] of [[3,5,ink,2],[0,0,ink,2],[1,2,c,1],[0,0,white,.3]])
      text(word,128+dx+(y===22?7:-7),y+dy,w,col,{fat:size});
  }
  for(let j=0;j<3;j++) {
    const x=37-j*7;
    tri(x,31,x+9,31,x-8,52,c);
    tri(256-x,88,247-x,88,264-x,67,c);
  }
  const joined=g.ready&(1<<i);
  const prompt=occupied ? 'IN USE' : joined ? 'WAIT FOR P'+(2-i) : local ? (i?'ARROW UP':'PRESS W') : 'GAS TO JOIN';
  box(22,208,212,32,ink);
  box(24,210,40,28,c);
  text('P'+(i+1),44,217,2,ink,{fat:.4});
  text(prompt,138,217,2,joined?gold:white);
}
function podium(p,g,i,local) {
  const {text,box}=p;
  const victory=g.winner===i;
  box(16,39,224,151,ink);
  const title=g.winner<0?'TIME UP':g.winner===2?'TIE':victory?'YOU WIN':'P'+(g.winner+1)+' WINS';
  text(title,128,54,4,victory?gold:white,{fat:.35});
  for(let j=0;j<2;j++) {
    const car=g.cars[j], y=106+37*j;
    box(29,y-5,33,24,tint[j]);
    text('P'+(j+1),46,y,2,ink);
    text(car.time?clock(car.time):'DNF',215,y,2,white,{align:'right'});
  }
  if(g.frame>=90)banner(p,local?(i?'UP TO RERUN':'W TO RERUN'):'GAS FOR REMATCH',210,tint[i]);
}
const mapPoint=s=>{const t=road(s);return [218+t.x*.121,56-t.z*.121];};
const route=Array.from({length:41},(_,j)=>mapPoint(length*j/40));
function race(p,g,i,eye) {
  const {text,box,dot,line}=p;
  const c=g.cars[i], rival=g.cars[1-i], paint=tint[i];
  const ahead=c.s>rival.s, delta=rival.s-c.s;
  box(18,9,46,22,ink); box(18,9,3,22,paint);
  text('P'+(i+1),42,13,2,paint);
  box(72,9,109,22,ink);
  text(clock(max(0,g.frame)),126,13,2,white);
  box(185,9,54,22,ink);
  text(c.lap?'L2/2':'L1/2',212,13,2,white);
  for(let k=1;k<route.length;k++)line(...route[k-1],...route[k],3,ink);
  for(let k=1;k<route.length;k++)line(...route[k-1],...route[k],1,white);
  for(const j of [1-i,i])dot(...mapPoint(g.cars[j].s),j===i?3.2:2.5,tint[j]);
  if(g.mode==='count') {
    box(83,54,90,30,ink);
    for(let j=0;j<3;j++)dot(100+28*j,69,10,g.frame>=-180+j*60?red:0x51394e);
    label(p,String(ceil(-g.frame/60)),128,94,6,white);
  } else if(c.time) banner(p,'FINISH '+clock(c.time),80,gold);
  else if(g.frame<44) label(p,'GO!',128,73,5,0xafff76);
  else if(c.lap && g.frame-c.lap<90)banner(p,'FINAL LAP',78,gold);
  else if(c.hard>15)label(p,'CRASH!',128,76,4,gold);
  else if(c.boost)label(p,'BOOST',128,78,3,0x9efff8);
  else if(c.slip>.32)label(p,'RELEASE!',128,78,2,gold);

  const charge=c.boost?c.boost/69:c.slip;
  box(19,215,96,30,ink);
  text(String(round(c.v*3.6)).padStart(3,'0'),52,219,3,white);
  text('KM/H',95,229,1,paint);
  box(19,210,96,4,ink);
  box(19,210,96*min(1,charge||c.v/39),4,charge?gold:paint);
  box(138,219,98,24,ink);
  text(abs(delta)<.05?'TIE':ahead?'1ST':'2ND',160,224,2,ahead?gold:white);
  const gap=abs(delta);
  const meters=gap<.05 ? '0' : gap<1 ? gap.toFixed(1) : round(gap);
  text((gap<.05?'':ahead?'+':'-')+meters+'M',230,228,1,white,{align:'right'});
  if(delta>4 && delta<54) {
    // Follow the other driver's helmet through banked corners.
    const [a,b,d]=point(road(rival.s),rival.x,1.74);
    const dx=a-eye.x,dy=b-eye.y,dz=d-eye.z;
    const side=dx*eye.c-dz*eye.s, forward=dz*eye.c+dx*eye.s;
    const up=dy*eye.cp-forward*eye.sp, depth=forward*eye.cp+dy*eye.sp;
    if(depth<=0)return;
    const x=128+(side*eye.cr+up*eye.sr)*FOCAL/depth;
    const y=125-(up*eye.cr-side*eye.sr)*FOCAL/depth;
    if(x>8 && x<248 && y>40 && y<208)p.tri(x-4,y-7,x+4,y-7,x,y,tint[1-i]);
  }
}
const shotVisible=(c,r)=>abs(separation(c.s,r.s))<148;
export function drawRace(p,g,side,{occupied=false,local=false}={}) {
  const c=g.cars[side], other=g.cars[1-side];
  const eye=camera(g,side);
  harbor(lens,eye,c.s,g.frame);
  const seen=shotVisible(c,other);
  if(seen)shadow(lens,other);
  shadow(lens,c);
  if(seen)drawCart(lens,other,1-side,g.frame);
  drawCart(lens,c,side,g.frame);
  p.bitmap(lens.pixels);
  if(g.mode==='wait')start(p,g,side,occupied,local);
  else if(g.mode==='podium')podium(p,g,side,local);
  else race(p,g,side,eye);
  return lens.triangles;
}
