// COP · a 60 Hz rail shooter for the irregular 256 × 256 Oskie stone.
// The cartridge runs without DOM access, network or wall clock.
import {radio,caption,effect} from './rail-radio.mjs';
const {sin,cos,hypot,abs,round,max,min,PI}=Math;
const clamp=(x,a,b)=>max(a,min(b,x));
const speed=.15, horizon=110;
const track=z=>3.6*sin(z*.061)+.9*sin(z*.112);
const altitude=z=>3.1+.48*sin(z*.097);
function camera(frame) {
  const z=frame*speed, x=track(z), y=altitude(z);
  const yaw=Math.atan2(track(z+13)-x,13);
  return {x,y,z,s:sin(yaw),c:cos(yaw)};
}
function project(eye,x,y,z) {
  x-=eye.x; z-=eye.z;
  const k=126/max(.8,z*eye.c+x*eye.s);
  return {x:128+k*(x*eye.c-z*eye.s),y:horizon+k*(eye.y-y),k};
}

// Each group has its own rhythm. A drone has a fixed station in the
// world and hovers across its lane as the train closes the distance.
const lanes=[0,-1,1,0,1,-1,0,1, -1,1,0,-1,0,1,1,-1, 0,-1,1,0,1,-1,0,1];
const fleet=lanes.map((lane,i)=>{
  const enter=12+min(i,8)*96+clamp(i-8,0,8)*75+max(0,i-16)*57;
  const z=enter*speed+35;
  return {id:i,lane,enter,z,x:track(z)+lane*4.6,y:3.3+(i*7%5)*.79};
});
export const duration=fleet.at(-1).enter+201;
export function targets(frame, broken) {
  const eye=camera(frame), visible=[];
  for (const d of fleet) {
    const age=frame-d.enter;
    if (age<0 || age>=158 || (broken & 1<<d.id)) continue;
    const phase=d.id*1.19+age*.034;
    const p=project(eye,d.x+1.2*sin(phase),d.y+.43*cos(phase*1.3),d.z);
    // The hull grows on approach. Give a fingertip some leeway at range.
    visible.push({...p,id:d.id,r:clamp(p.k*1.16,5,14),phase,age});
  }
  return visible;
}

export function boot() {
  game={slug:'cop',mode:'ready', frame:0, best:0, hits:0, score:0, broken:0, combo:0,
    x:128, y:110, down:false, bursts:[], cooldown:0, fired:0, missed:0};
  return game;
}
let game;
function control(api,g) {
  const keys=api.keys(), pad=api.pad(), p=api.pointer();
  const has=name=>keys.includes(name)||pad.down.includes(name);
  const axis=(left,right)=>abs(right)>.18 ? right : abs(left)>.18 ? left : 0;
  const dx=axis(pad.leftX,pad.rightX)+Number(has('ArrowRight')||has('KeyD'))-Number(has('ArrowLeft')||has('KeyA'));
  const dy=-axis(pad.leftY,pad.rightY)+Number(has('ArrowDown')||has('KeyS'))-Number(has('ArrowUp')||has('KeyW'));
  if (dx || dy) {
    g.x+=2.6*clamp(dx,-1,1);
    g.y+=2.6*clamp(dy,-1,1);
  } else if (p.active && (p.down || p.x!==g.px || p.y!==g.py)) {
    g.x=128+(p.x-api.view().width/2)*256/1080;
    g.y=p.y*256/1080;
  }
  g.px=p.x; g.py=p.y;
  g.y=clamp(g.y,42,165);
  // Keep the sight on the glass even when a stick runs into a bevel.
  g.x=clamp(g.x,max(38,107-.6*g.y),min(208,280-.64*g.y));
  return !!(p.down || has('Space') || has('Enter') || has('KeyF') || has('A') || has('RightTrigger'));
}
function shoot(api,g) {
  // The first matching drone is the nearest. A shot can never score twice.
  const hit=targets(g.frame,g.broken).find(d=>hypot(g.x-d.x,g.y-d.y)<d.r+5);
  g.cooldown=8;
  g.fired++;
  if (!hit) { effect(api,'fire'); api.tone(139,.032); return; }
  g.broken|=1<<hit.id;
  g.hits++;
  g.combo=min(5,g.combo+1);
  g.score+=100*g.combo;
  g.bursts.push({...hit,start:g.frame,value:g.combo*100});
  effect(api,'hit');
  api.tone(440*2**(g.combo/5),.08);
  api.tone(110,.055);
}

export function sim(api) {
  const g=game, down=control(api,g), press=down && !g.down;
  g.down=down;
  if (g.mode!=='ride') {
    if (!press) return;
    Object.assign(g,{mode:'ride',frame:0,broken:0,hits:0,score:0,combo:0,
      cooldown:0,fired:0,missed:0,bursts:[]});
    api.tone(440,.12);
    api.tone(660,.18);
    radio(api,g);
    return;
  }
  g.frame++;
  if (g.cooldown>0) g.cooldown--;
  if (down && !g.cooldown) shoot(api,g);
  for (const d of fleet) if (g.frame===d.enter+158 && !(g.broken & 1<<d.id)) {
    g.combo=0;
    g.missed=g.frame;
    effect(api,'miss');
    api.tone(87,.095);
  }
  while (g.bursts[0]?.start<=g.frame-26) g.bursts.shift();
  if (g.frame===960) g.ahead=g.hits>=9;
  if (g.frame>=duration) {
    g.mode='finish';
    g.best=max(g.best,g.score);
    api.tone(330,.32);
    api.tone(494,.4);
    api.tone(659,.5);
  }
  radio(api,g);
}

// Draw the original perspective scene in a square centered in the player.
// Keep the score, sight and fire prompt inside the southwest stone's bevel.
const dark=[13,11,38], deep=[29,22,63], purple=[58,40,102], lilac=[113,68,162],
  pink=[255,62,103], blush=[245,117,138], orange=[255,145,64], gold=[255,222,96],
  white=[255,250,212], aqua=[65,250,239], teal=[19,145,184], blue=[33,69,130];
const glyph={
  0:0o75557,1:0o26227,2:0o71747,3:0o71717,4:0o55711,5:0o74717,6:0o74757,
  7:0o71122,8:0o75757,9:0o75717,A:0o25755,B:0o65656,C:0o74447,D:0o65556,
  E:0o74647,F:0o74644,G:0o74557,H:0o55755,I:0o72227,K:0o55655,L:0o44447,
  M:0o57755,N:0o57775,O:0o75557,P:0o75744,R:0o75655,S:0o74717,T:0o72222,
  U:0o55557,V:0o55552,X:0o55255,Y:0o55222,'/':0o11244,'+':0o02720,
  W:0o55575,'!':0o22202,
};
function pens(api) {
  const scale=1080/256, offset=(api.view().width-1080)/2;
  const X=x=>offset+round(x)*scale, Y=y=>round(y)*scale;
  const box=(x,y,w,h,c)=>api.box(X(x),Y(y),Y(w),Y(h),...c);
  const circle=(x,y,r,c)=>api.circle(X(x),Y(y),r*scale,...c);
  const line=(x,y,u,v,w,c)=>api.line(X(x),Y(y),X(u),Y(v),w*scale,...c);
  const tri=(x,y,u,v,a,b,c)=>api.triangle(X(x),Y(y),X(u),Y(v),X(a),Y(b),...c);
  const quad=(a,b,c,d,color)=>{
    tri(a.x,a.y,b.x,b.y,c.x,c.y,color);
    tri(a.x,a.y,c.x,c.y,d.x,d.y,color);
  };
  const text=(str,x,y,k,ink)=>{
    x-=(str.length*4-1)*k/2;
    for (const ch of str) {
      const bits=glyph[ch]||0;
      for (let row=0;row<5;row++) for (let col=0;col<3;col++) {
        if ((bits>>(14-row*3-col))&1) box(x+col*k,y+row*k,k,k,ink);
      }
      x+=k*4;
    }
  };
  return {box,circle,line,tri,quad,text};
}
function background(api,pen,eye,t) {
  const {box,circle,tri}=pen;
  api.wipe(...dark);
  const shift=eye.s*25;
  // The distant city and striped sun pivot with the camera.
  box(0,0,256,110,purple);
  box(0,36,256,74,lilac);
  box(0,54,256,56,[188,74,142]);
  box(0,73,256,37,blush);
  box(0,90,256,20,[255,166,116]);
  for (let i=0;i<25;i++) box((i*37+55)%266-shift,9+(i*91%41),1+(i%4===0),1,white);
  circle(165-shift,79,29,gold);
  for (let i=0;i<6;i++) box(135-shift,76+i*5,60,i<2?1:i<4?2:3,blush);
  for (let i=-2;i<11;i++) {
    const x=i*29-shift*1.5;
    tri(x-36,110,x,68+((i+7)*13)%26,x+40,110,lilac);
    tri(x-12,110,x,68+((i+7)*13)%26,x+40,110,purple);
  }
  box(0,110,256,146,blue);
  for (let i=-3;i<=30;i++) {
    const x=i*10-shift*2, h=3+((i+4)*23)%19;
    box(x,110-h,9,h,deep);
    box(x,110-h,9,1,pink);
    if (i%3===0) box(x+2,103-h,1,7,dark);
    box(x+1,112,6,h*.62,teal);
  }
  for (let j=0;j<20;j++) {
    const y=(j*13+t*.44)%119;
    box(135-shift+sin(j*11+y*.36)*17,110+y,12+y*.23,1+y*.02,j%2?pink:orange);
  }
}
function bridge(pen,eye) {
  const {line,quad,box}=pen;
  const unit=4;
  const cross=z=>{
    const x=track(z), top=(lane,y=0)=>project(eye,x+lane,y,z);
    return {left:top(-3.5),right:top(3.5),a:top(-2),b:top(2),mid:top(0),top};
  };
  const first=Math.ceil((eye.z+1)/unit);
  let far=cross((first+16)*unit);
  for (let i=first+15;i>=first-1;i--) {
    const near=cross(max(eye.z+1,i*unit)), k=near.mid.k;
    quad(far.left,far.right,near.right,near.left,i%2?deep:dark);
    const beam=(a,b,c,w)=>line(a.x,a.y,b.x,b.y,w,c);
    beam(near.left,near.right,purple,k*.15);
    for (const key of ['a','b']) {
      beam(far[key],near[key],teal,max(.8,k*.18));
      beam(far[key],near[key],aqua,max(.7,k*.075));
    }
    for (const key of ['left','right']) beam(far[key],near[key],i%2?pink:lilac,max(.8,k*.125));
    if (i%2===0) for (const sign of [-1,1]) {
      const side=sign*5.7;
      const a=near.top(side,-1),b=near.top(side,7);
      beam(a,b,deep,max(1,k*.42));
      beam(near.top(side,4),b,i%6?orange:aqua,max(.9,k*.19));
      beam(b,near.top(side-sign*1.6,7),dark,max(1,k*.38));
      beam(b,near.top(side-sign*1.6,7),gold,max(.7,k*.14));
      if (i%6===0) {
        beam(near.top(side,7),near.top(side-sign*2,9.7),deep,k*.55);
        beam(near.top(side-sign*2,9.7),near.top(0,9.7),deep,k*.55);
        beam(near.top(side-sign*2,9.7),near.top(0,9.7),aqua,max(1,k*.18));
      }
    }
    if (i%3===0) {
      const x=near.mid.x,y=near.mid.y;
      box(x-.35*k,y,.7*k,max(1,k*.13),pink);
    }
    far=near;
  }
}
function drone(pen,d) {
  const {x,y,r,phase}=d, {circle,tri,box,line}=pen;
  const glow=d.age>130 && d.age%12>5 ? white : gold;
  for (const dir of [-1,1]) {
    const a=x+dir*r*1.65,b=y+sin(phase*3)*r*.37;
    line(x,y,a,b,r*.53,dark);
    tri(a-dir*r*.7,b,a+dir*r*.33,b-r*.8,a+dir*r*.21,b+r*.55,dark);
    tri(a-dir*r*.54,b,a+dir*r*.18,b-r*.50,a,b+r*.29,pink);
    box(a-r*.57,b-r*.8,r*1.17,1,white);
  }
  circle(x,y,r+1,dark);
  circle(x,y,r,pink);
  circle(x,y,r*.73,glow);
  circle(x,y,r*.43,dark);
  circle(x,y,r*.22,white);
}
function cockpit(pen,g,t) {
  const {line,box,text,tri}=pen, {x,y}=g;
  const flash=g.cooldown>=6;
  for (const dir of [-1,1]) {
    const barrel=128+dir*36, end=185+(flash?4:0);
    if (flash) {
      line(barrel,end,x,y,3,orange);
      line(barrel,end,x,y,1,white);
    }
    tri(barrel-10,end,barrel+10,end,128+dir*69,239,deep);
    tri(barrel,end,barrel+dir*28,210,128+dir*21,235,dark);
    box(barrel-6,end,13,6,dark);
    box(barrel-4,end+1,9,2,flash?white:aqua);
    box(barrel-1,end+6,3,11,teal);
  }
  // Draw a clean, hollow sight over both wings and the bright core.
  for (const sign of [-1,1]) {
    box(x+sign*7-2,y-1,5,3,dark);
    box(x-1,y+sign*7-2,3,5,dark);
    box(x+sign*7-2,y,5,1,aqua);
    box(x,y+sign*7-2,1,5,aqua);
  }
  box(x-1,y-1,3,3,dark);
  box(x,y,1,1,white);
  for (const b of g.bursts) {
    const age=t-b.start;
    for (let i=0;i<10;i++) {
      const u=i*PI/5, r=b.r*.6+age*(.5+i%3*.24);
      box(b.x+cos(u)*r,b.y+sin(u)*r+age*age*.019,age>12?2:3,2,i%2?gold:white);
    }
    text('+'+b.value,b.x+1,b.y-age-4,2,dark);
    text('+'+b.value,b.x,b.y-age-5,2,white);
  }
  box(85,24,98,19,dark);
  box(86,25,96,1,teal);
  text(String(g.score).padStart(5,'0'),109,29,2,gold);
  text('X'+g.combo,141,29,2,aqua);
  text(String(Math.ceil((duration-g.frame)/60)).padStart(2,'0'),168,29,2,white);
  box(85,43,98,2,deep);
  box(85,43,98*(1-g.frame/duration),2,pink);
  if (g.missed && g.frame-g.missed<18) {
    box(107,150,42,14,dark);
    text('MISS',128,152,2,pink);
  }
}
export function paint(api,alpha=1) {
  const g=game, playing=g.mode==='ride';
  const t=playing ? max(0,g.frame-1+alpha) : g.frame;
  const pen=pens(api),eye=camera(t),{text,box}=pen;
  background(api,pen,eye,t);
  bridge(pen,eye);
  function subtitle() {
    const line=caption(g).toUpperCase();
    if(!line) return;
    const half=line.length*4+5;
    box(110-half,176,half*2,16,dark);
    text(line,110,179,2,aqua);
  }
  if (playing) {
    for (const d of targets(t,g.broken).reverse()) drone(pen,d);
    cockpit(pen,g,t);
    subtitle();
    return;
  }
  if (g.mode==='ready') {
    text('COP',139,45,10,dark);
    text('COP',136,42,10,pink);
    text('COP',133,39,10,white);
    drone(pen,{x:126,y:114,r:15,phase:1,age:0});
  } else {
    box(78,48,114,82,dark);
    text('SCORE',134,55,2,pink);
    text(String(g.score).padStart(5,'0'),134,70,4,white);
    text(g.hits+'/'+fleet.length+' HIT',134,97,2,aqua);
    text('BEST '+g.best,134,113,2,gold);
    subtitle();
  }
  box(71,153,108,22,dark);
  box(73,155,104,17,gold);
  text(g.mode==='ready'?'FIRE TO PLAY':'FIRE AGAIN',125,159,2,dark);
}
