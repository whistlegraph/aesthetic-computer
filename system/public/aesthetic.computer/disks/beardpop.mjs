// Beardpop
const { sin, cos, PI, hypot, round, min, max, sqrt } = Math;
const dark=[29,19,53], hair=[48,35,78], sheen=[87,65,120],
 skin=[255,172,112], blush=[247,99,76], cream=[255,246,203],
 red=[224,41,59], coral=[255,83,60], gold=[255,208,65];
let beat=0, sync, grab, dx=0,dy=0,vx=0,vy=0, off=false, age=0, grow=1, tick=0;
function layout({width:w,height:h}) {
  return [w/2,h/2,min(w/158,h/192)];
}
function boot({clock}) {
  clock.resync();
  sync=clock.time().getTime()+30000;
}
function sim({clock}) {
  const now=clock.time().getTime();
  beat=now/500;
  if(now>=sync){clock.resync();sync=now+30000}
  if(off) age++;
  if(grab)return;
  if(off){
    dy+=vy+=.55; dx+=vx;
    if(age>80 && dy>210){
      off=false;grow=dx=dy=vx=vy=0;
    }
  } else {
    grow=min(1,grow+.045);
    vx=(vx-dx*.19)*.78; vy=(vy-dy*.19)*.78;
    dx+=vx; dy+=vy;
  }
}
function act({event:e,screen,sound}) {
  const [cx,cy,s]=layout(screen);
  const x=(e.x-cx)/s,y=(e.y-cy)/s;
  function chirp(tone,slide,duration,volume,noise=0){
    sound.synth({type:"triangle",tone,slide,duration,volume,noise,attack:.002,decay:duration*.8});
  }
  if(e.is("touch")&&!off&&!grab&&grow>.7&&hypot((x-dx)/56,(y-dy-31)/49)<1){
    grab={x:x-dx,y:y-dy,id:e.pointerId};
    tick=0;chirp(145,245,.09,.16);
  }
  if(!grab||grab.id!==e.pointerId)return;
  if(e.is("draw")||e.is("lift")){
    const nx=x-grab.x,ny=y-grab.y;
    vx=max(-5,min(5,nx-dx));vy=max(-6,min(6,ny-dy));
    dx=nx;dy=ny;
    const pull=hypot(dx,dy);
    if(!off&&pull>=36){
      off=true; age=0;
      chirp(200,1200,.105,.35,.15);
      chirp(620,80,.3,.24);
    }else if(!off&&pull>tick+6){
      tick=pull;chirp(150+pull*9,200+pull*10,.065,.13,.08);
    }
    if(e.is("lift")){
      grab=null;
      if(!off){vy-=3;chirp(310,100,.18,.14)}
    }
  }
}
function paint({screen,ink,wipe,line,circle}){
  const [cx,cy,s]=layout(screen);
  let ox=0,oy=0;
  function oval(x,y,w,h,c,topHalf=false){
    const a=round(cx+(x+ox)*s),b=round(cy+(y+oy)*s);
    ink(c);
    if(w===h){circle(a,b,max(1,round(w*s)),true);return}
    const r=max(1,round(h*s));
    for(let j=-r;j<=(topHalf?0:r);j++){
      const k=round(w*s*sqrt(1-(j/r)**2));
      line(a-k,b+j,a+k,b+j);
    }
  }
  function dot(x,y,r,c){oval(x,y,r,r,c)}
  function stroke(x,y,u,v,r,c){
    const n=Math.ceil(hypot(u-x,v-y)/max(1,r));
    for(let i=0;i<=n;i++)dot(x+(u-x)*i/n,y+(v-y)*i/n,r,c);
  }
  const pulse=sin(beat*PI), pull=off?0:min(1,hypot(dx,dy)/36);
  const shock=off?max(0,1-age/36):0;
  wipe(45,195,185);
  dot(0,0,75,gold);
  for(const side of [-1,1]){
    for(let i=0;i<3;i++){
      const x=side*(59+i%2*8),y=-45+i*43,r=3+sin(beat*PI+i+side);
      oval(x,y,1,r*1.6,cream);oval(x,y,r,1,cream);
    }
  }
  // Striped jersey
  oval(0,71,61,21,dark);
  for(let row=0;row<=36*s;row++){
    const j=row/s;
    const w=57*sqrt(1-((j-18)/19)**2);
    ink(j%14<7?cream:hair).line(round(cx-w*s),round(cy+(53+j)*s),round(cx+w*s),round(cy+(53+j)*s));
  }
  oval(0,57,24,12,dark);oval(0,52,19,13,blush);
  ox=off?shock*4*sin(age*.8):dx*.11;
  oy=pulse*1.4+(off?-shock*6:dy*.1);
  for(const d of [-1,1]){
    dot(42*d,-6,13,dark);dot(42*d,-6,10,skin);dot(44*d,-6,5,blush);
  }
  oval(0,-9,46,60,dark);oval(0,-9,43,57,skin);
  oval(0,26,30,18,[255,196,137]);
  for(let i=-3;i<=3;i++)dot(i*6,36-i*i*.55,.8,blush);
  oval(0,21,7+pull*5,off?8+shock*5:4+pull*4,dark);
  oval(0,off?26:23,5,2,coral);
  // Fisherman's cap
  dot(-7,-73,14,dark);dot(-7,-73,11,coral);
  oval(0,-45,43,33,dark,true);oval(0,-45,40,30,red,true);
  stroke(-38,-44,38,-44,13,dark);
  stroke(-38,-44,38,-44,10,coral);
  for(let i=-40;i<=40;i+=6)stroke(i,-50,i-1,-38,1,red);
  dot(27,-44,8,dark);dot(27,-44,6,gold);dot(27,-44,2,cream);
  for(const d of [-1,1]){
    const x=d*17;
    oval(31*d,0,10,6,blush);
    const blink=!grab&&!off&&beat%7<.18;
    const h=blink?1:11+shock*4-pull*5;
    oval(x,-13,12,h+2,dark);
    if(!blink){
      oval(x,-13,10,h,cream);
      const px=x-d*2+dx/14/(1+Math.abs(dx)/70),py=-11+min(3,max(-3,dy/10));
      dot(px,py,off?3:5,dark);dot(px-1,py-2,1,cream);
    }
    stroke(d*9,-27+pull*6-shock*6,d*24,-26-shock*4,2.6,dark);
  }
  if(off&&age<21){
    for(let i=0;i<12;i++){
      const a=i*PI/6,r=33+age*1.8;
      dot(cos(a)*r,15+sin(a)*r,3-age*.12,i%2?cream:dark);
    }
  }
  // Curls near the ears resist the pull until the beard snaps free.
  const g=grow+.14*sin(grow*PI);
  function tuft(x,y,r,c){
    const f=off?1:min(1,.12+(y+4)/47);
    dot(x*g+dx*f,6+(y-6)*g+dy*f,r*g,c);
  }
  const locks=[[0,50,24],[0,65,15]];
  for(const d of [-1,1]){
    for(const [x,y,r] of [[39,8,10],[35,21,15],[28,35,17],[18,49,18],[10,59,15],[14,30,12]])
      locks.push([d*x,y,r]);
  }
  if(g>.01){
    if(!off&&pull>0)for(const d of [-1,1]){
      stroke(39*d,6,35*d+dx*.65,21+dy*.65,7,dark);
      stroke(35*d+dx*.65,21+dy*.65,18*d+dx,49+dy,10,dark);
    }
    for(const [x,y,r] of locks)tuft(x,y,r+2,dark);
    for(const [x,y,r] of locks)tuft(x,y,r,hair);
    for(const [x,y,r] of locks){
      tuft(x,y+3,r*.67,dark);tuft(x-2,y,r*.56,hair);
      tuft(x-4,y-3,2,sheen);
    }
    for(const d of [-1,1])for(let i=0;i<23;i++){
      const y=11+sin(i/7)*4,r=8-i*.28;
      tuft(d*(5+i),y,r+1,dark);
    }
  }
  oval(0,1,12,10,dark);oval(0,0,10,8,blush);oval(-3,-3,4,2,cream);
}
export {boot,sim,act,paint};
