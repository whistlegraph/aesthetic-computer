// Breakwater at sunset. Static track geometry is cut into short sections.
// Both drivers see the same shore, bends, lighting and distance markers.
import {Mesh,rgba,blend} from './rail-stage.mjs';
import {road,point,roadHalf,angle,step,stations,clamp} from './drift-track.mjs';
import {FOCAL} from './rail-rules.mjs';

const {floor,round,sin,cos,atan,abs,max,min,PI}=Math;
const steel=0x242544, white=0xfff5d8, sunset=0xffaf68, ruby=0xee4344, gold=0xffc54f;
const dark=0x171936, water=0x214461;
const sides=[-1,1], perSection=6, sections=stations/perSection;
function noise(i) {
  let x=Math.imul(i|0,0x3d20adea);
  x=Math.imul(x^x>>>16,0x05526c56);
  return ((x^x>>>16)>>>0)/4294967296;
}
const sweep=Float32Array.from({length:256},(_,x)=>atan((x-128)/FOCAL));
const sky=Uint32Array.from({length:320},(_,d)=>{
  const a=clamp(d/65,0,1), b=clamp((d-58)/95,0,1);
  return blend(blend(0xffc875,0xcf5d81,a),0x282850,b**.73);
});
function skyline(lens,frame) {
  const {color,eye}=lens;
  const tilt=eye.sr, horizon=128+FOCAL*eye.sp/eye.cp;
  for(let x=0;x<256;x++) {
    const a=eye.yaw+sweep[x], ix=floor((a+PI*3)*165);
    const sun=angle(a-.23)*FOCAL, base=round(horizon+tilt*(x-128));
    const crest=base-round(6+4*sin(a*7)+3*sin(a*16)+1.6*sin(a*31)+.6*sin(a*110));
    const tower=noise(floor(ix/6)), block=abs(sin(a*3.5-1.05));
    const top=round(base-(tower*26+4)*block**3);
    const sea=base+max(2,round(7+.65*eye.y));
    for(let y=0;y<256;y++) {
      const d=base-y, r2=sun*sun+(d-29)*(d-29);
      let c=sky[max(0,d)];
      if(r2<5400)c=blend(c,0xffdd7a,.68*(1-r2/5400)**2);
      if(r2<22*22 && (d>23 || d%5))c=d>26?0xfffee3:0xffdb7c;
      if(y>crest)c=0x975674;
      if(y>top && y<base+1) {
        c=ix%6===0?0x79496a:0x553b60;
        if(ix%3===1 && y%3===1 && noise(ix+79*y)>.58)c=0xffcc81;
      } else if(y>=base+1)c=0x493858;
      if(y>sea) {
        const shimmer=noise(floor(ix/5)+y*7919+floor(frame/12));
        c=blend(0xb56b77,water,min(1,(y-sea)/38));
        if(abs(sun)<16+21*shimmer && shimmer>.48)c=shimmer>.83?0xffd279:0xef8a6b;
        else if(shimmer>.85)c=blend(c,0xd7758d,.32);
      }
      color[256*y+x]=rgba(c);
    }
  }
}

function gantry(m,p) {
  const at=(x,h,z=0)=>point(p,x,h,z);
  for(const side of sides) {
    const x=side*7.05;
    m.beam(at(x,.1),at(x,5.8),.2,steel);
    m.beam(at(x,3.1),at(side*4.7,5.05),.09,steel);
    m.beam(at(x,.8),at(x,2.7),.23,ruby);
  }
  m.beam(at(-7.3,5.45),at(7.3,5.45),.59,steel);
  for(let i=-18;i<18;i++)for(let j=0;j<2;j++) {
    const x=i*.4,h=5.05+j*.4;
    if((i+j)&1)m.quad(at(x,h,-.61),at(x+.4,h,-.61),at(x+.4,h+.4,-.61),at(x,h+.4,-.61),white);
  }
  for(const h of [4.88,6.02])m.beam(at(-7.3,h,-.61),at(7.3,h,-.61),.048,gold);
}
function arrow(m,p,side) {
  const at=(x,h)=>point(p,side*(6.45+x),h);
  m.quad(at(-.64,1.04),at(.64,1.04),at(.64,2.45),at(-.64,2.45),0x151330);
  for(const h of [1.2,2.3])m.quad(at(.16,h),at(.53,h),at(-.08,1.75),at(-.46,1.75),gold);
}
function lamp(m,p,side) {
  const x=side*7.4;
  m.beam(point(p,x,-.4),point(p,x,6),.055,steel);
  m.beam(point(p,x,6),point(p,x*.75,6.4),.065,steel);
  m.beam(point(p,x*.75,6.36),point(p,x*.57,6.36),.16,0x453959);
  m.beam(point(p,x*.74,6.17),point(p,x*.58,6.17),.08,0xfff9bf);
}
function palm(m,p,side,i) {
  const x=side*(9+noise(i)*4), h=4+noise(i+55)*4, lean=sin(i);
  const top=point(p,x+lean,h);
  m.beam(point(p,x,-2),top,.15,0x5b3348);
  for(let j=0;j<8;j++) {
    const a=i+j*2.4, c=cos(a),s=sin(a);
    const leaf=(r,y,w)=>[top[0]+c*r-s*w,top[1]+y,top[2]+s*r+c*w];
    const tip=leaf(2.8,(j%4)*.65-1,0);
    const l=leaf(1.35,j%3*.5+.28,-.4),r=leaf(1.35,j%3*.5+.28,.4);
    m.tri(top,l,r,j%2?0x164155:0x174b51);
    m.tri(l,r,tip,j%2?0x142c44:0x21575b);
  }
}
function lighthouse(m,p) {
  const [x,y,z]=point(p,20,0);
  m.lathe(x,y-5,z,2,19,2,[0,1.85,1,1],0xffddac,10);
  for(const h of [2,9])m.lathe(x,y+h,z,2,3,2,[0,1.6-h*.039,1,1.5-h*.039],ruby,10);
  m.lathe(x,y+14,z,3,1,3,[0,1,1,1],steel,10);
  m.lathe(x,y+15,z,1.4,2,1.4,[0,1,1,1],0xfff9af,10);
  m.cone(x,y+17,z,2.2,2.7,ruby,10);
}
function container(m,p,side,level,col) {
  const [x,y,z]=point(p,side*12,level*2.2-.2);
  const at=(u,h,d)=>[x+p.c*u+p.s*d,y+h,z-p.s*u+p.c*d];
  const shade=blend(col,dark,.42),rim=blend(col,sunset,.37);
  m.box(x,y,z,3.8,2.17,7,col,p.yaw);
  m.box(x,y+1.05,z,3.84,.09,7.05,rim,p.yaw);
  const wall=(u,h)=>at(-1.909*side,h,u);
  for(let j=-3;j<3.1;j+=.51)
    m.quad(wall(j,-.96),wall(j+.135,-.96),wall(j+.135,.99),wall(j,.99),shade);
  const door=(a,b,c,d,color)=>{
    const face=(u,h)=>at(u,h,-3.514);
    m.quad(face(a,b),face(c,b),face(c,d),face(a,d),color);
  };
  for(const a of [-1.86,-1.43,-.53,-.05,.44,1.34,1.77])
    door(a,-1,a+.095,1,a===-.05?dark:rim);
  door(.73,.27,1.24,.68,0xffe1a8);
  door(-1.85,-.98,1.86,-.87,shade);
}
function crane(m,p,side) {
  const origin=point(p,side*19);
  const at=(u,h,d=0)=>[origin[0]+p.c*u*side+p.s*d,origin[1]+h,origin[2]-p.s*u*side+p.c*d];
  for(const d of [-1.72,1.72]) {
    for(const u of [-1,1])m.beam(at(3*u,-4,d),at(u,14,d),.32,ruby);
    for(let k=0;k<4;k++)m.beam(at(k%2?-2:2,k*3,d),at(k%2?2:-2,3+k*3,d),.09,steel);
    m.beam(at(-14,13,d),at(9,13,d),.37,ruby);
    m.beam(at(-14,14,d),at(9,14,d),.22,gold);
    m.beam(at(-1,14,d),at(2,21,d),.22,steel);
    for(const end of [-13,8])m.beam(at(2,21,d),at(end,14,d),.07,steel);
  }
  m.box(...at(7,12.7),4,2.6,4,0x49405b,p.yaw);
  m.box(...at(-7,12.1),2.6,1.9,3.1,0xc84d44,p.yaw);
  m.box(...at(-7,12.5),2.7,.78,3.2,0x27445a,p.yaw);
  for(const d of [-1.28,1.28])m.beam(at(-10,13,d),at(-10,8,d),.042,dark);
  m.box(...at(-10,7.95),1,.65,3.2,gold,p.yaw);
}
function makeSection(k) {
  const ground=new Mesh(), detail=new Mesh();
  for(let j=0;j<perSection;j++) {
    const i=k*perSection+j, p=road(i*step), q=road((i+1)*step);
    const strip=(x,h,u,v,col,m=detail)=>m.quad(point(p,x,h),point(p,u,v),point(q,u,v),point(q,x,h),col);
    const shade=blend(0x28263b,0x504154,.25+.23*noise(i)+.26*cos(p.yaw));
    strip(-7,0,7,0,shade,ground);
    if(i%4<2)strip(-.067,.012,.067,.012,0xd3b998);
    for(const side of sides) {
      const h=roadHalf*side;
      // Paint, rumble strip, drainage, then the steel barrier.
      strip(h*.894,.011,h*.916,.011,white);
      strip(h*.916,.012,h,.09,(i&1)?ruby:white);
      strip(h,.09,h,.42,i%3?0x58506b:0x6d6379);
      strip(h,.42,h,.54,0x27293e);
      strip(h,.54,h,.62,i%3?0xf8c297:0xffedc6);
      strip(h,.62,h+side*.25,.62,0xb48685);
      if(!(i%2)) {
        detail.box(...point(p,h,.42),.16,.87,.19,steel,p.yaw);
        detail.box(...point(p,h-side*.09,.73),.16,.094,.09,side>0?0xff5040:0xffeca0,p.yaw);
      }
      if(!(i%9))lamp(detail,p,side);
      const outside=side*p.curve<-.014;
      if(outside && i%3===0)arrow(detail,p,side);
      if((i+side*3)%7===0 && i<stations-8 && !outside)palm(detail,p,side,i);
      if(i%18===7 && !outside && (i===7 || noise(45*i+side)>.27)) {
        const levels=2+floor(3*noise(i*17+side));
        detail.box(...point(p,side*11,-1.88),8,1.16,10,0x433554,p.yaw);
        for(let level=0;level<levels;level++) {
          const col=[0xa53547,0x247179,0xde7841,0x463c63][(floor(i/18)+level+side+2)%4];
          container(detail,p,side,level,col);
        }
      }
    }
    if(i===0) {
      for(let x=-12;x<12;x++)for(let z=0;z<2;z++){
        const at=(a,b)=>point(p,a*.5,.024,b*.5+1.9);
        detail.quad(at(x,z),at(x+1,z),at(x+1,z+1),at(x,z+1),(x+z)&1?white:dark);
      }
    }
    if(i===4)gantry(detail,p);
    if(i===59 || i===268)lighthouse(detail,p);
    if(i===36 || i===310)crane(detail,p,-1);
    if(i===143 || i===213)crane(detail,p,1);
    if(i>stations-8 || i<2)for(const side of sides) {
      const a=side*1.85;
      for(const x of [a-1.1,a+1.1])strip(x,.021,x+.085,.021,0xf9c03b);
    }
  }
  return {ground:ground.finish(),detail:detail.finish()};
}

const sectionsById=[];
function pavement(lens) {
  // Reconstruct the asphalt in world space so the grain stays fixed as
  // the camera moves. Vehicles and scenery are drawn after the reflections.
  const {pixels,depth,eye:e}=lens;
  const sx=sin(e.yaw-.23);
  for(let y=68;y<256;y++) {
    const dy=(128-y-.5)/FOCAL;
    for(let x=0;x<256;x++) {
      const i=y*256+x;
      if(depth[i]<.023)continue;
      const z=1/depth[i], dx=(x-127.5)/FOCAL;
      const lateral=(dx*e.cr-dy*e.sr)*z;
      const forward=(e.cp-e.sp*(dy*e.cr+dx*e.sr))*z;
      const wx=e.x+lateral*e.c+forward*e.s, wz=e.z-lateral*e.s+forward*e.c;
      const grit=noise(floor(wx*7)+131071*floor(wz*8));
      const wet=max(0,1-abs(dx+sx)*1.9)*max(0,e.c)*max(0,1-3.6/z);
      const lift=(grit-.5)*max(0,1-z/34)*.095+wet*(.1+grit*.17);
      // Add the reflected sunset to already fogged road colour.
      const j=i*4;
      pixels[j]+=lift*217;
      pixels[j+1]+=lift*112;
      pixels[j+2]+=lift*64;
    }
  }
}
export function harbor(lens,eye,station,frame) {
  lens.begin(eye,0xd27f88,166);
  skyline(lens,frame);
  const first=floor(station/(step*perSection))-1;
  for(let k=first;k<first+14;k++) {
    const id=(k+sections)%sections;
    const m=sectionsById[id]??=makeSection(id);
    lens.draw(m.ground);
  }
  pavement(lens);
  for(let k=first;k<first+14;k++)lens.draw(sectionsById[(k+sections)%sections].detail);
}
