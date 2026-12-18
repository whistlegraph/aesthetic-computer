// Open-wheel carts, built in axle space. Positive Z is the nose.
import {Mesh,blend} from './rail-stage.mjs';
import {road,point,tint} from './drift-track.mjs';
const {PI,sin,cos,abs,min,max}=Math;
const dark=0x111423, black=0x090c18, metal=0x858393, ivory=0xfff1cb, gold=0xffcf51;
const sides=[-1,1];
function body(side) {
  const m=new Mesh(), paint=tint[side], shade=blend(paint,0x270f30,.48);
  const accent=side?0x134dbe:0x911d39;
  // Chamfered tub with a long sloping nose.
  const rings=[[-1.04,.47,.57],[-.6,.62,.59],[.02,.53,.44],[.8,.38,.38],[1.31,.28,.28]];
  const ring=([z,w,h])=>[[-w,.17,z],[-w,h-.1,z],[.15-w,h,z],[w-.15,h,z],[w,h-.1,z],[w,.17,z]];
  for(let j=0;j<rings.length-1;j++) {
    const a=ring(rings[j]),b=ring(rings[j+1]);
    for(let k=0;k<5;k++)m.quad(a[k],a[k+1],b[k+1],b[k],[shade,paint,blend(paint,ivory,.27),paint,accent][k]);
  }
  m.box(0,.26,-.05,1.23,.18,2.03,black);
  m.box(0,.285,1.19,1.49,.13,.33,paint);
  m.box(0,.35,1.26,.37,.056,.21,ivory);
  m.box(0,.31,-1.08,1.47,.19,.28,dark);
  m.box(0,.54,-.985,.99,.35,.22,accent);
  for(const d of sides) {
    m.box(.634*d,.37,.04,.25,.25,.82,paint);
    m.box(.634*d,.505,.04,.26,.045,.65,ivory);
    for(const z of [-.73,.79])m.beam([0,.22,z],[d*.78,.32,z],.063,metal);
    // Spoiler uprights and tubular roll bar.
    m.beam([d*.41,.48,-.98],[d*.47,.79,-1.10],.047,metal);
    m.beam([d*.425,.43,-.57],[d*.33,1.38,-.54],.039,dark);
    m.beam([d*.33,1.38,-.54],[d*.17,1.56,-.54],.039,dark);
    m.box(d*.86,.81,-1.14,.055,.235,.4,accent);
    m.box(d*.69,.275,-1.205,.16,.12,.05,paint);
    m.box(d*.49,.496,-1.115,.26,.102,.034,0xff3728);
    m.box(d*.49,.502,-1.14,.21,.038,.032,0xffb962);
    m.box(d*.54,.342,1.351,.25,.068,.03,ivory);
    // Twin chrome exhausts, black cores.
    m.box(d*.268,.342,-1.25,.16,.15,.2,metal);
    m.box(d*.268,.342,-1.358,.115,.105,.03,black);
    m.box(d*.48,.221,-1.236,.044,.14,.185,black);
  }
  m.beam([-.17,1.56,-.54],[.17,1.56,-.54],.039,dark);
  m.box(0,.816,-1.15,1.76,.088,.3,paint);
  m.box(0,.852,-1.23,1.685,.044,.083,ivory);
  m.box(0,.83,-1.16,.3,.12,.316,accent);
  m.box(0,.59,-1.115,.32,.235,.035,ivory);
  for(let d=0;d<=side;d++)m.box((d-side/2)*.104,.59,-1.138,.062,.165,.026,dark);
  // Driver and seat with shoulder harnesses, steering wheel and helmet.
  m.box(0,.71,-.42,.65,.57,.2,dark);
  m.box(0,.77,-.215,.47,.55,.32,accent);
  m.box(0,.79,-.545,.33,.25,.047,black);
  m.beam([0,.54,.49],[0,.815,.25],.033,dark);
  m.beam([-.27,.82,.23],[.27,.82,.23],.038,dark);
  for(const d of sides) {
    m.beam([d*.15,.7,-.55],[d*.2,.987,-.42],.052,paint);
    m.ball(d*.25,.903,-.215,.143,.162,.15,paint);
    m.beam([d*.32,.92,-.2],[d*.36,.69,.02],.092,accent);
    m.beam([d*.36,.69,.02],[d*.24,.83,.245],.081,paint);
    m.ball(d*.24,.83,.25,.105,.087,.081,ivory);
  }
  m.ball(0,1.236,-.186,.357,.35,.375,ivory,12);
  m.lathe(0,1.23,-.173,.372,.29,.392,[-.65,.87,-.28,1,.13,1,.57,.91],paint,12);
  m.ball(0,1.246,.05,.341,.177,.217,0x121931,12);
  m.box(0,1.29,.245,.37,.036,.034,0x69ddec);
  m.beam([0,1.42,-.505],[0,1.564,-.328],.059,accent);
  m.beam([0,1.564,-.328],[0,1.577,-.093],.059,accent);
  for(const d of sides)m.box(d*.19,1.244,-.498,.113,.056,.055,ivory);
  return m.finish();
}
function wheel(mesh,d,front,turn,phase,paint) {
  const x=d*.767, z=front ? .795 : -.748, r=front ? .292 : .332;
  const yaw=front?turn*.32:0,c=cos(yaw),s=sin(yaw);
  const at=(u,v,k=1)=>[x+c*u+s*r*k*sin(v),r*(1+k*cos(v)),z+c*r*k*sin(v)-s*u];
  const hw=front ? .127 : .16;
  for(let i=0;i<12;i++) {
    const a=i*PI/6, b=a+PI/6, lit=max(0,cos(a+.32));
    mesh.quad(at(-hw,a),at(hw,a),at(hw,b),at(-hw,b),blend(black,0x494661,.71*lit));
    for(const side of sides) {
      const u=side*hw;
      mesh.quad(at(u,a),at(u,b),at(u,b,.6),at(u,a,.6),dark);
      mesh.tri(at(u,a,.6),at(u,b,.6),at(u,0,0),i%2?metal:paint);
    }
  }
  const h=phase%PI;
  mesh.beam(at(d*(hw+.018),h,.51),at(d*(hw+.018),h+PI,.51),.024,gold);
}
const models=[body(0),body(1)], moving=new Mesh();
function transform(m,p,car,side,frame) {
  const bounce=car.hard>0 ? .34*sin(PI*car.hard/42)**2 : 0;
  const heading=car.yaw-car.spin*2*PI*(car.hard/42)**2;
  const angle=p.yaw+heading;
  const co=cos(angle),s=sin(angle);
  // Resolve the road normal in the chassis frame. The nose can point
  // across the banking during a spin. Keep the wheelbase rigid as it rolls.
  const speed=min(1,car.v/23);
  const roll=Math.atan(p.bank*cos(heading)-p.grade*sin(heading))
    -.056*car.turn*speed+car.hitSide*bounce*.84;
  const pitch=Math.atan(p.grade*cos(heading)+p.bank*sin(heading))
    -(car.brake ? .027*speed : 0)+.021*min(1,car.boost/25);
  const cr=cos(roll),sr=sin(roll),cp=cos(pitch),sp=sin(pitch);
  const [ox,oy,oz]=point(p,car.x,bounce+.006+min(.012,car.v*.00045)*sin(frame*1.55+side));
  const xyz=m.xyz;
  for(let i=0;i<xyz.length;i+=3) {
    const x=cr*xyz[i]-sr*xyz[i+1],up=sr*xyz[i]+cr*xyz[i+1];
    const y=cp*up+sp*xyz[i+2],z=cp*xyz[i+2]-sp*up;
    xyz[i]=ox+co*x+s*z;
    xyz[i+1]=oy+y;
    xyz[i+2]=oz+co*z-s*x;
  }
}
export function drawCart(lens,car,side,frame) {
  const p=road(car.s), m=moving, base=models[side];
  m.clear();
  for(const v of base.xyz)m.xyz.push(v);
  // Reuse the immutable sections, even when a skid turns the whole chassis.
  for(const v of base.faces)m.faces.push(v);
  for(const d of sides) {
    wheel(m,d,true,car.turn,car.s*3.42,tint[side]);
    wheel(m,d,false,0,car.s*3.01,tint[side]);
    if(car.brake)m.box(d*.49,.5,-1.16,.33,.136,.027,0xffed83);
    if(car.boost) {
      const len=.52+.25*sin(frame*2+d);
      const flame=[d*.268,.342,-1.35-len];
      m.beam([d*.268,.342,-1.34],flame,.077,0x4dbaff);
      m.beam([d*.268,.375,-1.34],[...flame.slice(0,2),flame[2]-.15],.033,ivory);
    }
  }
  transform(m,p,car,side,frame);
  for(const d of sides) {
    if(car.slip>.02 || car.hard) {
      for(let i=0;i<8;i++) {
        const age=(frame*.057+i*.127+side*.43)%1;
        const x=car.x+d*(.82+.59*age)-car.u*age*.21;
        const pos=point(p,x,.18+age*.47,-.99-age*(.55+car.v*.18));
        const r=.07+age*.24;
        m.ball(...pos,r,r*.64,r,blend(0xf8ded3,0x48465b,age),5);
      }
    }
  }
  if(car.impact>.1)for(let i=0;i<23;i++) {
    const u=(frame*.081+i*.143)%1;
    const x=car.x+car.hitSide*(.87+u*1.61*cos(i*19.5)*car.impact);
    const y=.24+u*(1-u)*(1+4*abs(sin(i*5.31)))*car.impact;
    const z=-u*(1.7+car.v*.12)*abs(sin(i));
    m.beam(point(p,x,y,z),point(p,x+.12*cos(i),y+(.5-u)*.13,z-.13),.018,i%2?0xfff2a5:0xff9746);
  }
  lens.draw(m);
}
export function shadow(lens,car) {
  const m=moving,p=road(car.s);
  m.clear();
  for(let i=0;i<12;i++) {
    const at=a=>point(p,car.x+.14+1.12*sin(a),.028,-.14+1.54*cos(a));
    m.tri(point(p,car.x,.027),at(i*PI/6),at((i+1)*PI/6),0x17172b);
  }
  if(car.slip>0 || car.hard) {
    for(const d of sides) {
      const x=car.x+d*.72, end=-min(6,car.v*.23);
      m.quad(point(p,x,.019,-.71),point(p,x+.17,.019,-.71),
        point(p,x+.17-car.u*.2,.019,end),point(p,x-car.u*.2,.019,end),0x262336);
    }
  }
  lens.draw(m);
}
