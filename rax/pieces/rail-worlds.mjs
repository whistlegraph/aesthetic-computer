import {eyeAt,floorAt,railX,FOCAL} from './rail-rules.mjs';
import {Lens,Mesh,blend,rgba} from './rail-stage.mjs';
import {cast,weapon,burst} from './rail-cast.mjs';

const {sin,cos,min,max,floor,ceil,sqrt,PI}=Math;
const sides=[-1,1];
const palettes={
  'ghost-post':[0x080729,0x635197,0x422345,29],
  'sock-hop':[0x156fc0,0xffedd9,0xcddcfa,48],
  'floss-boss':[0x421638,0xf42273,0xa52355,33],
  'egg-moon':[0x090829,0x4b2885,0x342067,54],
  croak:[0x493574,0xffbf76,0xf28f69,39],
  'cow-tow':[0x51a8da,0xffedc3,0xffdda2,51],
};
const tracks=new Map();
const actors=new Mesh(),hands=new Mesh();
let lens;

function sky(l,slug,t) {
  const [top,haze]=palettes[slug], {width:w,height:h,color:c,eye:e}=l;
  const dawn=slug==='croak', night=slug==='ghost-post', space=slug==='egg-moon', snow=slug==='sock-hop';
  const horizon=h/2+e.sp*FOCAL, shift=-e.s*FOCAL;
  for(let y=0;y<h;y++) {
    const k=max(0,min(1,(y-horizon+151)/151));
    c.fill(rgba(blend(top,haze,k)),y*w,(y+1)*w);
  }
  function disc(x,y,r,col) {
    const packed=rgba(col);
    for(let b=max(0,ceil(y-r));b<min(h,ceil(y+r));b++) {
      const reach=sqrt(r*r-(b-y)*(b-y));
      const a=max(0,ceil(x-reach)),end=min(w,ceil(x+reach));
      if(end>a)c.fill(packed,b*w+a,b*w+end);
    }
  }
  if(space||night||dawn) {
    for(let i=0;i<104;i++) {
      const x=floor((w*2+i*73.1+shift)%w),y=floor((i*i*3.71+5)%175+horizon-161);
      if(y>1&&y<h) {
        c[y*w+x]=rgba(i%4?0xffdfb9:0xff8bcc);
        if(i%9===0&&sin(i+t*.045)>.25) c[(y-1)*w+x]=c[(y+1)*w+x]=rgba(0xa4dcff);
      }
    }
  }
  const x=w*.5+shift+(space?42:dawn?-31:49),y=horizon-(space?59:night?70:43);
  if(space) {
    disc(x,y,43,0xa9146b); disc(x-2,y-3,41,0xf44949); disc(x-5,y-8,35,0xff8b31);
    disc(x-14,y-19,19,0xffb737);disc(x+7,y-14,6,0xf95e30);
    for(let i=-75;i<=75;i++) {
      const v=sqrt(1-(i/75)**2)*9;
      disc(x+i,y+v-.29*i,3.5,0xf8bc4d);
      disc(x+i,y+v-2-.29*i,1.8,0xfff4ae);
    }
    return;
  }
  if(snow||dawn||night||slug==='cow-tow') {
    disc(x,y,night?21:dawn?32:19,night?0x8bfefa:0xffcb76);
    disc(x-1,y-2,night?19:dawn?29:17,night?0xcdfffe:0xfff3c8);
    for(let layer=0;layer<2;layer++) for(let i=0;i<w;i++) {
      const u=i-shift+110*layer;
      const peak=absWave(u*.032)+.43*absWave(u*.058)+.2*absWave(u*.16);
      const top=floor(horizon+(layer-1)*12-(snow?45:24)*peak);
      const shade=snow ? (layer?0x7194c4:0x9fb5d9) : dawn ? (layer?0x473e68:0x885570) :
        night?(layer?0x231b42:0x443674):(layer?0x898c88:0xa8b5a3);
      const cap=snow?max(0,ceil((peak-1.05)*33+4*sin(.17*u))):0;
      for(let j=max(top,0);j<min(h,horizon+17);j++)
        c[j*w+i]=rgba(j<top+cap?(sin(u*.08)>0?0xfff3e4:0xd4daee):shade);
    }
  }
}
const absWave=t=>Math.abs((t/PI-2*floor(t/(2*PI)))-1);

// Each section is six metres long. The two samples at a seam are identical,
// including on inclines. No image is scrolled or stretched to simulate motion.
function section(slug,index) {
  const m=new Mesh(),z=index*6;
  const X=q=>railX(slug,q),Y=q=>floorAt(slug,q);
  const P=(u,h,q)=>[X(q)+u,Y(q)+h,q];
  const strip=(a,b,ha,hb,q,r,col)=>m.quad(P(a,ha,q),P(b,hb,q),P(b,hb,r),P(a,ha,r),col);
  const beam=(a,b,w,c)=>m.beam(P(...a),P(...b),w,c);
  const box=(u,v,q,w,h,d,col,yaw,roll)=>m.box(...P(u,v,q),w,h,d,col,yaw,roll);
  const ball=(u,v,q,rx,ry,rz,col,n)=>m.ball(...P(u,v,q),rx,ry,rz,col,n);
  const way={m,z,i:index,X,Y,P,strip,beam,box,ball};
  builders[slug](way);
  return m.finish();
}

function manor({m,z,i,X,Y,P,strip,beam,box,ball}) {
  const stair=z===12||z===18||z===60||z===66||z===96||z===102;
  const library=i>=5&&i<=9, crypt=i>=12&&i<=15;
  const oak=0x653034,brass=0xf49d43,wine=0xb01d40;
  const wall=crypt?0x2b394d:library?0x462039:0x362046;
  if(stair) {
    // Twelve distinct treads with vertical risers on each half flight.
    for(let j=0;j<12;j++) {
      const q=z+j*.5, y=Y(q+.25);
      m.box(X(q),y-.145,q+.25,10,.29,.502,j%2?0x613746:0x80464e);
      m.box(X(q),y-.113,q+.25,3.1,.26,.514,j%2?0xbc2340:0xa92042);
      for(const s of sides) m.box(X(q)+s*1.46,y+.026,q+.25,.062,.024,.51,brass);
      m.box(X(q),y+.03,q+.007,2.77,.03,.045,0xe34c47);
    }
  } else {
    for(let j=0;j<4;j++) {
      const q=z+1.5*j;
      for(let u=-4;u<4;u++) strip(u*1.5,(u+1)*1.5,0,0,q,q+1.5,
        (u+j)&1?crypt?0x212137:0x281c35:crypt?0x48506a:0x9e8494);
      strip(-1.47,1.47,.022,.022,q,q+1.5,crypt?0x3b716d:j%2?wine:0x9c1a3c);
      for(const s of sides) strip(s*1.32,s*1.39,.029,.029,q,q+1.5,crypt?0x6addbf:brass);
      if(!(j%2)) for(const s of sides) {
        const u=.27*s;
        m.quad(P(0,.03,q+.1),P(u,.03,q+.55),P(0,.03,q+1),P(.11*s,.03,q+.55),crypt?0x579692:0xdf4b48);
      }
    }
  }
  for(const s of sides) {
    const wallX=s*5;
    for(let k=0;k<2;k++) {
      const q=z+3*k;
      strip(wallX,wallX,-.5,7.9,q,q+3,wall);
      strip(wallX,s*2.4,6.25,8,q,q+3,crypt?0x131925:0x25152b);
      strip(s*2.4,0,8,8,q,q+3,crypt?0x1f243a:0x21162d);
      strip(s*4.94,s*4.94,0,1.26,q,q+3,crypt?0x223344:oak);
      beam([s*4.86,1.28,q],[s*4.86,1.28,q+3],.07,0xb8764b);
      beam([s*4.79,5.9,q],[s*4.79,5.9,q+3],.13,0x975051);
      if(stair) {
        beam([s*2.64,1.17,q],[s*2.64,1.17,q+3],.094,brass);
        for(let j=0;j<5;j++)box(s*2.64,.58,q+.6*j,.114,1.15,.114,j?oak:brass);
        box(s*2.64,.7,q,.26,1.4,.26,oak);
        ball(s*2.64,1.48,q,.19,.19,.19,brass,5);
      }
    }
    box(s*4.52,3,z,.65,6,.77,crypt?0x3b415a:0x632941);
    for(const y of [.32,1.3,5.55,5.94])
      box(s*4.52,y,z,.95,.19,1,y===1.3||y===5.55?0xc5814e:0x8e4650);
    beam([s*4.56,5.7,z],[s*2.5,7.77,z],.27,oak);
    beam([s*2.5,7.77,z],[0,7.77,z],.21,oak);
    // Paired sconces, burnt black at the wick, bright at the heart.
    box(s*4.05,2.7,z,.5,.14,.41,brass);
    box(s*3.91,3.01,z,.22,.6,.21,0xfce2ac);
    ball(s*3.91,3.49,z,.15,.28,.15,crypt?0x49ffdf:0xff8528,5);
    box(s*3.9,3.45,z-.12,.12,.24,.08,0xfffda8);
    // A library, a bone vault and tall luminous lancet windows.
    if(library&&(i%2===0 || s>0)) {
      const books=[0x7d2740,0xc26d3b,0x26565d,0x888a53,0x384268,0xa33d29];
      for(let j=0;j<5;j++) {
        const h=1.35+j*.82;
        beam([s*4.55,h,z+.59],[s*4.55,h,z+5.4],.11,0x8c4843);
        for(let n=0;n<13;n++) {
          const H=.43+.2*sin(207*n+j*4);
          box(s*4.65,h+H/2+.11,z+.91+n*.34,.39,H,.27,books[(n*5+j)%6]);
        }
      }
    } else {
      const lamp=crypt?0x4d90a6:i%3===0?0xf07737:0x468de4;
      for(let j=0;j<2;j++) {
        const q=z+j*3+.52,r=q+1.94;
        strip(s*4.85,s*4.85,1.6,4.3,q,r,0x15132a);
        const a=P(s*4.79,4.25,q),b=P(s*4.79,4.25,r);
        m.tri(a,b,P(s*4.79,5.43,(q+r)/2),0x19172f);
        m.tri(P(s*4.72,4.2,q+.13),P(s*4.72,4.2,r-.13),P(s*4.72,5.16,(q+r)/2),lamp);
        for(let k=0;k<3;k++) {
          const v=q+.14+.59*k;
          strip(s*4.75,s*4.75,1.77,4.09,v,v+.49,k===1?0xa9e1ef:lamp);
        }
        beam([s*4.63,2.83,q],[s*4.63,2.83,r],.066,0x181b35);
        beam([s*4.43,1.55,q],[s*4.43,1.55,r],.12,0x946579);
      }
    }
    if(crypt) {
      box(s*3.64,.49,z+3,1.45,.98,2.4,0x575672);
      box(s*3.64,1.04,z+3,1.56,.2,2.55,0x88819b);
      box(s*3.64,1.79,z+3.49,.23,1.53,.22,0x9690a1);
      box(s*3.64,2.04,z+3.49,1,.23,.24,0x9690a1);
    }
  }
  if(i%2===0) {
    box(0,6.87,z,.09,2.26,.09,0x92735a);
    for(let j=0;j<6;j++) {
      const a=j*PI/3,x=1.23*sin(a),v=z+1.23*cos(a);
      beam([0,5.88,z],[x,5.22,v],.06,brass);
      box(x,5.45,v,.19,.59,.19,0xffdb86);
      box(x,5.82,v,.12,.28,.12,0xfffbce);
    }
    ball(0,5.31,z,.23,.65,.23,crypt?0x60fbea:0xff9442);
  }
  if([1,5,9,13,16,19].includes(i)) {
    // Passing under a gilded arch reveals the next room.
    for(const s of sides) {
      box(s*4.28,2.7,z,1.4,5.4,1.13,0x422039);
      for(const y of [.36,4.01,4.5])box(s*4.18,y,z,1.54,.17,1.3,brass);
      beam([s*3.64,4.36,z],[s*1.66,6.31,z],.31,0x8f4952);
      beam([s*3.64,4.04,z-.22],[s*1.66,6,z-.22],.08,brass);
      box(s*3.55,2.22,z,.17,4.44,.6,brass);
    }
    box(0,7.1,z,10,1.82,.6,0x522138);
    box(0,6.08,z,3.61,.19,.78,brass);
    box(0,5.96,z-.32,.86,.86,.42,brass,0,PI/4);
    box(0,5.96,z-.57,.51,.51,.27,0xf33347,0,PI/4);
  }
}

function snow({m,z,i,X,Y,P,strip,beam,box,ball}) {
  const ice=i>=10&&i<14,village=i>=4&&i<10||i>=21&&i<26;
  for(let j=0;j<3;j++) {
    const q=z+2*j;
    strip(-5.55,5.55,0,0,q,q+2,ice?0x82d9f5:j%2?0xd4e8fe:0xdceaff);
    for(const s of sides) {
      strip(5.55*s,7.5*s,0,.75,q,q+2,0xfefafa);
      strip(7.5*s,18*s,.75,1.05,q,q+2,0xb0cced);
      strip(.67*s,.84*s,.012,.012,q,q+2,ice?0xbceffe:0xb7d2f0);
      strip(3.1*s,3.6*s,.014,.014,q+.3,q+1,0xf9f7ff);
    }
  }
  for(const s of sides) {
    if(ice) {
      for(let j=0;j<3;j++) {
        const q=z+j*2;
        box(5.74*s,.48,q,.24,1.44,.26,0x944444);
        box(5.74*s,1.24,q,.36,.15,.4,0xf7faff);
        for(const y of [.48,.94]) beam([5.74*s,y,q],[5.74*s,y,q+2],.09,0xcc4a39);
      }
      for(let j=0;j<4;j++) {
        const a=7+j*3, q=z+(i*j*2.31)%6;
        m.cone(...P(s*a,.26,q),1.9,3+sin(a*i)*1.4,0x5fbde4,5);
      }
    } else {
      // The warm village lights alternate with drifts and snow-laden firs.
      if(village&&(i+(s>0?1:0))%2===0) {
        const c=i%3?0xcc4437:0x247899;
        box(s*8.7,2.38,z+3,4.6,3.7,4.52,c);
        box(s*8.7,4.34,z+3,5.2,.33,5.26,0x743140);
        for(const dir of sides) {
          box(s*8.7+dir*1.28,5.22,z+3,3.22,.48,5.3,0xfffcf3,0,-dir*.59);
          box(s*8.7+dir*1.32,5.02,z+3,3.22,.23,5.31,0x873a51,0,-dir*.59);
          for(const off of [-1,1]) {
            box(s*8.7+dir,2.63,z+.68,.96,1.2,.16,0xffe083);
            box(s*6.35,2.46,z+3+off*1.04,.17,1.24,.86,0xffc862);
            box(s*6.18,2.46,z+3+off*1.04,.085,1.24,.085,0xb45142);
          }
        }
        box(s*9.78,5.88,z+4,.77,1.86,.75,c);
        box(s*9.78,6.85,z+4,.93,.22,.98,0xf8faff);
      }
      for(let j=0;j<5;j++) {
        const q=z+(i*5.6+j*1.3+54)%6,f=(village?12:7.5)+j%3*3;
        const h=5.3+2.1*sin(i*53+j*17+s);
        box(f*s,1.67,q,.41,3.7,.42,0x4d4053);
        for(let n=0;n<3;n++) {
          const r=h*(.31-.053*n),y=1.17+h*.215*n;
          m.cone(...P(f*s,y,q),r,h*.49,0x146372,6);
          m.cone(...P(f*s,y+.29,q),r*.96,h*.5,0xf4faff,6);
        }
      }
      ball(6.43*s,.26,z+2.7,1.6,1.04,2.87,0xf9fcff,6);
      box(s*5.61,1.1,z,.17,2.26,.18,0xd83a25);
      for(let j=0;j<3;j++) box(s*5.61,.55+j*.64,z,.19,.27,.19,0xfffcfa);
    }
  }
  if(i%5===2) {
    for(const s of sides) {
      box(5.52*s,3.27,z,.26,6.66,.26,0x3f526e);
      beam([s*5.56,6.52,z],[0,5.61,z],.045,0x403458);
      for(let n=0;n<6;n++) {
        const x=s*(.39+n*.91),y=5.62+Math.abs(x)*.16;
        m.tri(P(x-.35,y,z),P(x,y-.85,z),P(x+.35,y,z),[0xff4937,0xffb51c,0x00c2ab][n%3]);
      }
    }
  }
}

const builders={'ghost-post':manor,'sock-hop':snow,'egg-moon':orbit,'floss-boss':mouth,croak:marsh,'cow-tow':farm};
const front={x:0,y:0,z:0,c:1,s:0,cp:1,sp:0,cr:1,sr:0};
// Only the geometry within a few sections of a live ride stays resident.
// One depth and colour surface serve every remote cabinet in the pool.
export function world(p,g,t,list) {
  const {slug}=g;
  if (!lens||lens.width!==p.cols||lens.height!==p.rows) lens=new Lens(p.cols,p.rows);
  const e=eyeAt(t,slug),[, ,fog,range]=palettes[slug];
  lens.begin(e,fog,range);
  sky(lens,slug,t);
  let cache=tracks.get(slug);
  if(!cache)tracks.set(slug,cache=new Map());
  const first=floor(e.z/6)-1,last=ceil((e.z+range)/6);
  for(const i of cache.keys()) if (i<first||i>last) cache.delete(i);
  for(let i=first;i<=last;i++) {
    let mesh=cache.get(i);
    if(!mesh) cache.set(i,mesh=section(slug,i));
    lens.draw(mesh);
  }
  actors.clear();
  for (const d of list) {
    if(d.skull && (g.traps&(1<<d.i)))continue;
    cast(actors,slug,d,e,t);
  }
  if (slug==='sock-hop') {
    for(let i=0;i<89;i++) {
      const x=(i*17.51)%37-18,y=10-((i*3.52+t*.026)%11);
      const z=e.z+(i*19.3+40-t*.066%19)%19;
      const a=e.x+x+.5*sin(t*.025+i);
      actors.tri([a,e.y+y-2,z],[a+.063,e.y+y-1.95,z],[a,e.y+y-1.88,z],0xffffff);
    }
  }
  burst(actors,g,t);
  lens.draw(actors,true);
  if (g.mode==='ride') {
    hands.clear();
    weapon(hands,g,t);
    lens.eye=front;
    lens.draw(hands,true);
  }
  p.bitmap(lens.pixels);
  return lens;
}

function mouth({m,z,i,P,strip,beam,box,ball}) {
  // Tongue valley, braces, then a corridor of molars.
  const brace=i>=7&&i<14, rotten=i>=17&&i<24;
  const gum=rotten?0xd73460:0xeb5774;
  const white=rotten?0xffd979:0xfff5d8;
  for(let j=0;j<3;j++) {
    const q=z+2*j, r=q+2;
    for(const s of sides) {
      strip(0,s*3.7,.22,-.15,q,r,j===2?0xf36683:0xfb7193);
      strip(s*3.7,s*8,-.15,1.48,q,r,gum);
      strip(0,s*8,9.4,7.3,q,r,j===1?0x981551:0xac245f);
      strip(s*8,s*8,7.66,1.43,q,r,0x871345);
      strip(0,s*.11,.24,.22,q,r,0xd53f67);
      for(let b=0;b<4;b++) {
        const x=((i*7+j*7+b*3+203)%13)*.25+.39;
        const y=(q+b*.46);
        ball(x*s,.22-.089*x,y,.15,.094,.14,j%2?0xff9a9c:0xeb446c,4);
      }
    }
  }
  for (const s of sides) for (let k=0;k<2;k++) {
    const q=z+1.5+k*3, x=s*(5.9+.28*sin(q*4.3));
    for(const sign of [-1,1]) {
      const lower=sign===1;
      const root=lower ? .25 : 8.86;
      const length=(lower?3.42:3.28)+.47*sin(q*7+s*sign);
      const h=root+sign*(length-.56);
      const color=(rotten&&((i+k+(s===sign?1:0))%3===1))?0xad8642:white;
      box(x,root+sign*length*.5,q,2.8,length,2.61,color,0,s*.049);
      ball(x,h,q,1.42,.98,1.34,color,7);
      box(x-s*1.42,h-sign*.64,q-.42,.086,1.17,.39,0xfffcf4);
      if (brace) {
        box(x-s*1.55,h-sign*.19,q,.45,.87,.98,0x698db7);
        box(x-s*1.84,h-sign*.19,q,.15,.52,.68,0x7bffff);
        beam([s*4.13,lower?2.75:6.25,q-1.52],[s*4.13,lower?2.75:6.25,q+1.52],.068,0xb0d7ef);
      }
    }
  }
  if(i%4===1) {
    // Slick arch of gums and the hanging uvula.
    for(const s of sides) beam([s*6,6.57,z+2],[0,7.2,z+2],1.04,0xec4872);
    ball(0,6.17,z+2,.71,1.29,.82,0xfa3156);
    ball(-.24,5.67,z+1.37,.18,.33,.14,0xffacc4,5);
  }
}

function orbit({m,z,i,P,box,beam,strip,ball}) {
  const hangar=i>=8&&i<=13||i>=24&&i<=28;
  const panel=i%2?0x423963:0x534987;
  for(const s of sides) {
    for(let j=0;j<2;j++) {
      const q=z+3*j;
      strip(0,s*5.71,0,0,q,q+3,hangar?panel:0x352f69);
      strip(s*.061,s*.2,.016,.016,q,q+2.14,0x9472fc);
      strip(s*2.8,s*3,.026,.026,q,q+3,0x353671);
      strip(s*4.16,s*4.32,.035,.035,q,q+2.72,0x52f1ff);
      strip(s*4.45,s*5.71,.028,.028,q,q+.32,0x857cd1);
      if(hangar) {
        strip(s*5.62,s*6.51,0,1.2,q,q+3,panel);
        strip(s*6.5,s*6.5,1.2,7.2,q,q+3,0x221c40);
        strip(s*6.5,0,7.21,10.37,q,q+3,panel);
        strip(s*6.47,s*6.47,1.68,2.31,q,q+2.75,0xff4e55);
        strip(s*6.47,s*6.47,5.68,5.91,q,q+2.63,0x4aedff);
      }
    }
    if (!hangar) {
      for(let k=0;k<3;k++) {
        const x=s*(11+6*sin(i*4.7+k)), size=1.2+.83*sin(i*3+k*5.69);
        ball(x,4+6*cos(4.1*i+k*22),z+k*2,size,size*.93,size*.84,k?0x8560c3:0xea7c54,5);
      }
      if((i%5===0)===(s===1) && i%3===0) {
        box(s*10,2,z,1.3,9.7,2.6,0x7664bf);
        box(s*10,6.82,z,3,1.3,3.4,0xff504f);
        for(let j=0;j<3;j++)box(s*10,2+1.26*j,z,1.63,.62,2.79,0x81feff);
        beam([s*10,7,z],[s*10,11,z],.075,0xffd989);
      }
    }
  }
  if(i%2===1 || hangar) for(let k=0;k<10;k++) {
    const at=(j,r,d)=>[r*sin(j*PI/5),3.7+r*cos(j*PI/5),z+d];
    beam(at(k,6,0),at(k+1,6,0),.44,0x8575b6);
    beam(at(k,5.69,-.45),at(k+1,5.69,-.45),.089,i%4===1?0xff5964:0x9dfaff);
    if (!(k%2))box(...at(k,6,-.33),.92,.86,.93,0xf1a339,0,-k*PI/5);
  }
}

function marsh({m,z,i,P,strip,beam,box,ball}) {
  const woods=i>=5&&i<10||i>=16&&i<20;
  for(let j=0;j<3;j++) {
    const q=z+j*2;
    strip(-24,24,0,0,q,q+2,j%2?0x0c5f70:0x125870);
    for(let k=0;k<11;k++) {
      const x=8*sin(k*5+q*.8), w=.33+.43*cos((k+q)*13);
      box(x,.02,q+k*.174,.19+Math.abs(w),.024,.082,
        Math.abs(x+1.8)<1.33?0xffbe54:(k%2?0x588593:0x1d8793));
    }
  }
  for(const s of sides) {
    for(let j=0;j<4;j++) {
      const q=z+j*1.46,r=.74+.35*sin(i*107+s+j);
      const a=(4.4+((j*2+i+48)%3))*s;
      m.lathe(...P(a,.059,q),r,.08,r,[-1,0,-1,1,0,1,0,0],j%2?0x459559:0x267858,8);
      if (!(j%3)) {
        for(let k=0;k<6;k++) {
          const x=a+.16*sin(k*PI/3),v=q+.16*cos(k*PI/3);
          box(x,.28,v,.19,.43,.18,0xff7190,0,-sin(k*PI/3)*.6);
        }
        ball(a,.42,q,.18,.11,.18,0xffe557,5);
      }
      for(let k=0;k<2;k++) {
        const x=s*(5.5+k*1.81),h=1.5+sin(4*k+s+q)*.51;
        beam([x,0,q],[x+.26*s,h,q],.043,0x72b74c);
        box(x+.26*s,h,q,.18,.64,.19,0x9b492f);
      }
    }
    const x=s*(woods?6.6:9.2);
    for(let j=0;j<3;j++) {
      const u=x+s*j*3.7,v=z+(i*7.1+j*4+40)%6,h=4.6+2.7*sin(i*26+j);
      const leaf=j?0x193e54:0x216556;
      beam([u,.2,v],[u-s*.5,h+2,v],.43,0x462e47);
      for(const dir of sides) {
        beam([u+dir*1.32,-.25,v-.72],[u,2,v],.23,0x382339);
        beam([u,h*.6,v],[u+dir*1.5,h+1,v],.24,0x583749);
        ball(u+dir*1.55,h+1.5,v,2.4,1.33,2.57,leaf,5);
        if(woods)for(let k=0;k<4;k++) {
          const a=u+dir*2+s*k*.34;
          beam([a,h+1.5,v-.63],[a-.13,h-1+sin(8*k+v),v-.67],.095,0x428050);
        }
      }
    }
  }
  if (i%6===3) {
    for(const s of sides) {
      box(s*4.4,2.55,z,.26,5.37,.31,0x522641);
      box(s*4.4,4.55,z-.45,.56,.89,.57,0xffad45);
      box(s*4.4,5.01,z-.45,.76,.16,.74,0xba4340);
    }
    box(0,5,z,12.2,.51,1.81,0x8b3748);
    for(let k=-7;k<=7;k++)box(k*.81,5.64,z-.77,.13,.97,.13,0xdb4742);
    box(0,6.15,z-.77,12.23,.21,.23,0xff8242);
  }
}
function farm({m,z,i,P,strip,beam,box,ball}) {
  const barn=i>=8&&i<=10||i>=22&&i<=24;
  for(let j=0;j<3;j++) {
    const q=z+2*j;
    strip(-24,24,-.045,-.045,q,q+2,j===1?0xc09935:0xd0aa3b);
    strip(-3.15,3.15,0,0,q,q+2,j===1?0xcb7052:0xc97647);
    for(const s of sides) {
      strip(s*.98,s*1.54,.019,.019,q,q+2,0xe8945a);
      strip(s*3.18,s*4.42,.018,.018,q,q+1.93,0xb6a941);
      if(barn) {
        strip(s*5.6,s*5.6,0,6.4,q,q+2,j===1?0xb43135:0x96373b);
        strip(s*5.6,0,6.2,8.8,q,q+2,0x593542);
        beam([s*5.47,.15,q],[s*5.47,6.26,q],.14,0xf8c787);
        beam([s*5.47,6.26,q],[0,8.67,q],.17,0xd17b41);
        box(s*4.86,.59,q+1.3,1.32,1.19,1.34,0xffbc2c);
      } else {
        box(s*4.56,.66,q,.2,1.42,.22,0xffe7bd);
        for(const y of [.46,1.05])beam([s*4.56,y,q],[s*4.56,y,q+2],.072,0xf9cc97);
        for(let k=0;k<6;k++) {
          const x=s*(5.55+.71*(k%3)), h=1.16+.6*sin(k*1.42+q);
          m.cone(...P(x,0,q+.32*k),.63,h,k%2?0x958d2a:0xf6bc34,4);
        }
      }
    }
  }
  if(barn) {
    box(0,6.27,z,11.71,.39,.4,0xffcd91);
    box(0,5.94,z,.68,.43,.51,0xffff9b);
    for(const s of sides) beam([s*5.28,3.6,z],[s*2.84,6.28,z],.17,0xffdaad);
  } else {
    const side=i%2?1:-1,x=side*9.4;
    if (i%3===1) {
      m.lathe(...P(x,0,z),1.94,7.21,1.94,[0,1,1,1,1,0],0xb3b5bf);
      m.cone(...P(x,7.21,z),2.09,1.88,0xe33a2d,8);
      for(const a of [2,5])m.lathe(...P(x,a,z),1.99,.31,1.99,[0,1,1,1],0xf1472f);
    } else if (i%3===0) {
      box(x,2.33,z,6.87,4.68,5.68,0xd34235);
      box(x,1.36,z-2.91,2.51,2.74,.13,0x641f33);
      for (const s of sides) {
        box(x+s*1.78,5.52,z,4.47,.47,6.24,0x425169,0,-s*.58);
        beam([x-1.27,1.4+s*1.27,z-3.01],[x+1.27,1.4-s*1.27,z-3.01],.085,0xfff6ce);
      }
    } else {
      box(x,3.41,z,1.22,6.86,1.22,0x946049);
      ball(x,6.67,z,.72,.72,.82,0xd24029);
    }
    for(let k=0;k<2;k++) {
      const a=-side*(8+3*k);
      box(a,1.12,z+2,.48,3.12,.53,0x9c5e33);
      ball(a,3.68,z+2,1.94,2.64,1.77,k?0x939e2c:0xe27821,6);
    }
  }
}
