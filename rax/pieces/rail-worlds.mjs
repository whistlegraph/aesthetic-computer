import {railX,eyeAt,project} from './rail-rules.mjs';
import {ink,milk,gold} from './rail-ink.mjs';
const {sin,cos,min,max,floor,PI}=Math;
const sides=[-1,1];

// Fixed stations in world space drift out past the camera. Draw back to
// front, including the last partial segment under the cockpit.
function stations(eye, gap, count, draw) {
  const near=floor(eye.z/gap)+1;
  for (let i=near+count-1;i>=near;i--) {
    const z=i*gap;
    const at=(dx=0,y=0)=>project(eye,railX(z)+dx,y,z);
    draw(at,i,at(0,4));
  }
}
function stripes({box},sky) {
  for (let i=0;i<sky.length;i++) box(0,i*130/sky.length,256,132/sky.length,sky[i]);
}
function stars({box,star},t,shift,col) {
  for(let i=0;i<46;i++) {
    const x=(i*53+16+shift+256)%256, y=(11+i*i*29)%108;
    if (i%7===0) star(x,y,2+sin(t*.057+i),col);
    else box(x,y,i%3 ? 1 : 2,1,col);
  }
}
function mouth(p,eye,t) {
  const {dot,line,oval,box}=p;
  box(0,0,256,256,0x561b50);
  const rings=[];
  stations(eye,5,9,(at,i,c)=>rings.push({...c,i}));
  for (let i=rings.length-1;i>=0;i--) {
    const {x,y,k,i:n}=rings[i],r=5.8*k;
    if (r>310) continue;
    dot(x,y,r,n%2 ? 0xc63468 : 0xe64868);
    dot(x,y,r*.89,n%2 ? 0x981952 : 0xb52359);
  }
  const {x,y}=rings[0];
  dot(x,y,18,0x3d163f);
  oval(x,y-13,4,9,0xff6381);
  for (const c of rings) {
    const r=6*c.k;
    if (r>285) continue;
    for (const s of sides) {
      const a=c.x+s*r, top=c.y-.84*r, bottom=c.y+.74*r;
      if (a>330 || a< -80) continue;
      const w=r*.28;
      for (const [b,dir] of [[top,1],[bottom,-1]]) {
        oval(a,b,w*1.1,w*1.61,0x6d1c43);
        oval(a,b,w,w*1.48,0x84bcd1);
        oval(a-w*.1,b+dir*w*.17,w*.89,w*1.22,milk);
        line(a-w*.52,b,a-w*.52,b+dir*w*.47,max(1,w*.17),0xffceaa);
      }
    }
  }
  let last;
  stations(eye,3,14,(at,i,c)=>{
    const a=at(-2.9,.1), b=at(2.9,.1);
    if (last) {
      p.quad(last.a,last.b,b,a,i%2 ? 0xf46580 : 0xff798a);
      const h=at(0,.1),w=max(1,c.k*.16);
      line(last.h.x,last.h.y,h.x,h.y,w,0xc63468);
      line(a.x,a.y,a.x+c.k*.7,a.y,w,0xffb1af);
    }
    last={a,b,h:at(0,.1)};
  });
  for(let i=0;i<12;i++) {
    const u=(i*37+t*.12)%256;
    dot(i*103%256,256-u,1+i%3,0x8cecea);
  }
}

function orbit(p,eye,t) {
  const {line,dot,tri,box}=p;
  box(0,0,256,256,0x161033);
  const s=eye.s*61;
  stripes(p,[0x130d31,0x191345,0x211b61,0x2f2581,0x55359e,0x8d4eac]);
  stars(p,t,-s,milk);
  const x=177-s, y=81+4*sin(t*.008);
  line(x-74,y+22,x+75,y-22,7,0xe85f69);
  dot(x,y,42,0xfc6b3b); dot(x-5,y-3,36,0xffb634);
  dot(x-17,y-17,8,0xef873e); dot(x+5,y-23,4,0xef873e);
  line(x-72,y+24,x+72,y-19,5,gold); line(x-72,y+25,x+72,y-18,1,milk);
  for (let i=0;i<65;i++) {
    const u=(i*7.9+t*.008)%1, a=i*3.7, r=24+u*u*175;
    const x=128-s*.57+r*cos(a), y=121+r*sin(a);
    line(x,y,x+cos(a)*u*12,y+sin(a)*u*12,1+u,i%5 ? 0x665cba : milk);
  }
  stations(eye,4,12,(at,i,c)=>{
    const r=c.k*(i%3 ? 1.06 : 1.46);
    if (r>45) return;
    const a=at(8*sin(i*7),2.8+5*cos(i*3.71));
    tri(a.x-r,a.y,a.x,a.y-r*1.24,a.x,a.y+r,0x8af9de);
    tri(a.x,a.y-r*1.24,a.x+r,a.y,a.x,a.y+r,0x197fae);
    tri(a.x-r,a.y,a.x+r,a.y,a.x,a.y+r,0x204382);
    for (const s of sides) {
      const b=at(3.2*s,-.9);
      line(b.x,b.y,b.x+s*r,b.y,r*.31,0x8185ff);
    }
  });
}

function laundry(p,eye,t) {
  const {dot,line,box}=p;
  box(0,0,256,256,0x2b1452);
  const rings=[];
  stations(eye,4,10,(at,i,c)=>rings.push({...c,i}));
  const n=14;
  let old;
  for (const c of rings) {
    const points=[];
    const r=min(340,c.k*6);
    for (let i=0;i<n;i++) {
      const a=i*2*PI/n+t*.006+c.i*.15;
      points.push({x:c.x+r*cos(a),y:c.y+r*sin(a)});
    }
    if (old) for (let i=0;i<n;i++) {
      const j=(i+1)%n;
      const col=[0x49237d,0x394bb9,0x5686e3,0x7858cb][(c.i+i%2*2)&3];
      p.quad(old[i],old[j],points[j],points[i],col);
      line(old[i].x,old[i].y,points[i].x,points[i].y,1.4,0x2f2a85);
      if (c.i%2===0 && r>45) dot(points[i].x,points[i].y,r*.034,0x162352);
    }
    old=points;
  }
  for (let i=0;i<25;i++) {
    const u=(i*.437+t*.0026)%1,a=i*9.99+u*2;
    const x=128+sin(a)*(50+u*118),y=128+cos(a)*(50+u*118),r=2+u*u*15;
    dot(x,y,r,.5<u ? 0xc6eaff : 0x80a9fb);
    dot(x,y,r*.86,0x715cc5); dot(x-r*.33,y-r*.38,r*.22,milk);
  }
}

function marsh(p,eye,t) {
  const {dot,box,line,oval,tri}=p;
  const s=eye.s*42;
  stripes(p,[0x09133a,0x222461,0x503680,0x9b5790,0xf07d73,0xffb65b]);
  stars(p,t,-s,0xffc66b);
  dot(100-s,77,36,0xffdd71); dot(99-s,76,32,0xffeeac);
  for (let i=-1;i<19;i++) {
    const x=i*16-s*1.5,y=104+12*sin(i*3.7);
    tri(x-16,126,x,y-4,x+16,126,0x2d3962);
    tri(x-8,126,x+7,y,x+16,126,0x141f46);
  }
  box(0,122,256,134,0x0c4858);
  for(let j=0;j<49;j++) {
    const y=(j*13+t*.4)%134;
    box(j*65%266-8,122+y,11+y*.13,1+y/74,0x0e6c77);
    box(90-s+sin(j*3+y*.03)*18,122+y,8+y*.14,1+y/69,j%2 ? 0xffab59 : 0xff8581);
  }
  stations(eye,5,8,(at,i,c)=>{
    if (c.k>55) return;
    for (const dir of sides) {
      const l=at((3+sin(i*4.5))*dir,0), h=c.k;
      oval(l.x,l.y+h*.23,h*1.58,h*.47,ink);
      oval(l.x,l.y,h*1.58,h*.46,i%2 ? 0x299761 : 0x58b653);
      tri(l.x,l.y,l.x+dir*h,l.y-h*.41,l.x+dir*h*1.6,l.y,0x0d4758);
      const a=at(dir*6.2,0);
      for (let n=0;n<3;n++) {
        const x=a.x+h*(n*.47-.4),y=a.y-h*(5+1.86*sin(n+i));
        line(a.x,a.y,x,y,h*.17,0x85bf4c);
        oval(x,y,h*.2,h*.77,0x652845);
        dot(x,y-.67*h,.17*h,0xff9d54);
      }
    }
  });
  for(let i=0;i<16;i++) dot(i*105%256+4*sin(t*.026+i),112+sin(i*45+t*.016)*65,1+sin(i+t*.12),gold);
}

function road(p,eye,meadow) {
  let old;
  stations(eye,3.75,14,(at,i,c)=>{
    const a=at(-2),b=at(2),u=at(-2.39),v=at(2.39);
    if (old) {
      const {quad,line}=p;
      quad(old.u,old.v,v,u,meadow ? 0x7d3945 : 0x211841);
      quad(old.a,old.b,b,a,meadow ? i%2 ? 0xffc250 : 0xffa340 : i%2 ? 0x7351aa : 0x614292);
      for (const s of sides) {
        const c=at(10*s),d=at(2.5*s);
        quad(old.at(10*s),old.at(2.5*s),d,c,meadow ? i%2 ? 0x8ece49 : 0x63ac49 : i%2 ? 0x254575 : 0x303775);
        if (!meadow) line(c.x,c.y,d.x,d.y,1,0x545893);
      }
    }
    old={a,b,u,v,at};
  });
}
function post(p,eye,t) {
  const {box,tri,dot,oval}=p;
  box(0,0,256,256,0x252553);
  stripes(p,[0x220f42,0x3b185c,0x67207e,0x912f91,0xc23a86,0xee6582,0xffaa8b]);
  const s=eye.s*49;
  stars(p,t,-s,0xffc6d5);
  dot(166-s,74,35,0xff9995); dot(166-s,74,31,0xffeee1);
  for(let i=-2;i<18;i++) {
    const x=19*i-2*s,y=58+37*Math.abs(sin(i*7));
    box(x,y,17,137-y,0x38205e); tri(x-2,y,x+9,y-23,x+18,y,0x2c174f);
    for (const n of [3,10]) box(x+n,y+6,3,7,0xffbb72);
  }
  road(p,eye,false);
  stations(eye,5,9,(at,i,c)=>{
    const k=c.k;
    if (k>45) return;
    for (const s of sides) {
      const a=at(s*(3.85+sin(i)),0),x=a.x,y=a.y;
      box(x-.99*k,y-k*.46,k*2,k*.46,ink);
      if ((i+s)%3) {
        box(x-.3*k,y-3*k,k*.6,3*k,ink);
        box(x-1.02*k,y-2.41*k,k*2.04,k*.45,ink);
        box(x-.12*k,y-2.72*k,k*.2,1.96*k,0xa261c5);
      } else {
        oval(x,y-k*1.6,k*.91,k*1.67,ink);
        oval(x,y-k*1.55,k*.69,k*1.42,0x624496);
        box(x-k*.5,y-1.9*k,k,.24*k,0xbc98d1);
        box(x-k*.36,y-1.41*k,k*.74,.17*k,0xbc98d1);
      }
    }
  });
}

function ranch(p,eye,t) {
  const {box,tri,dot,line}=p;
  const shift=eye.s*51;
  box(0,0,256,256,0x68ab47);
  stripes(p,[0x27b7db,0x51d8e4,0x82e4df,0xc3efce,0xffefa6]);
  dot(74-shift,64,26,0xffeb8d); dot(74-shift,64,22,0xfff7c0);
  for (let i=0;i<8;i++) {
    const x=(i*87+t*.14+256-shift)%302-23, y=26+(i*19)%54;
    box(x,y,34,5,milk); box(x+8,y-4,18,6,milk);
  }
  for (let i=-2;i<10;i++) {
    const x=i*35-shift*2,y=85+22*sin(i*7.7);
    tri(x-52,129,x,y-6,x+60,129,0xe97c4f);
    box(x-10,y-11,24,129-y,0xe97c4f);
    tri(x,129,x+15,y-6,x+57,129,0xab4143);
    box(x-10,y-13,25,4,0xffbd54);
    box(x+5,y-9,9,127-y,0xab4143);
  }
  road(p,eye,true);
  stations(eye,4,10,(at,i,c)=>{
    const k=c.k;
    if (k>49) return;
    for (const s of sides) {
      const a=at(s*3.2),b=at(s*3.2,1.4);
      line(a.x,a.y,b.x,b.y,k*.28,0x763833);
      const f=at(s*5.9),x=f.x,y=f.y;
      if ((i+s)%5===0) {
        box(x-2*k,y-k*3,k*4,k*3,0xde3640);
        tri(x-2.6*k,y-k*3,x,y-5*k,x+2.6*k,y-3*k,0x76273e);
        box(x-k*.86,y-2*k,k*1.72,k*2,milk);
        box(x-k*.69,y-1.86*k,k*1.38,k*1.86,0xb82f38);
        for (const side of sides) line(x+side*k*.69,y,x-side*k*.69,y-1.86*k,k*.14,milk);
      } else {
        line(x,y,x,y-2.6*k,.56*k,0x176a54);
        line(x-.7*k,y-1.2*k,x+.7*k,y-1.2*k,.41*k,0x176a54);
        for(const side of sides) line(x+.63*k*side,y-1.1*k,x+.63*k*side,y-2*k,.41*k,0x176a54);
        dot(x,y-2.6*k,.3*k,0xff5e53);
      }
    }
  });
}
const scenes={'floss-boss':mouth,'egg-moon':orbit,'sock-hop':laundry,croak:marsh,'ghost-post':post,'cow-tow':ranch};
export function world(p, slug, t) {
  scenes[slug](p,eyeAt(t),t);
}
