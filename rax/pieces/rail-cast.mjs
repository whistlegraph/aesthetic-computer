import {ink,milk,gold,coral} from './rail-ink.mjs';
const {sin,cos}=Math;
const sides=[-1,1];
function eyes({dot,oval},x,y,r,aim=0) {
  for (const s of sides) {
    const a=x+s*r*.36;
    dot(a,y,r*.39,ink); dot(a,y,r*.312,milk);
    oval(a+aim*r*.11,y+r*.03,r*.122,r*.2,ink);
    dot(a+r*(.06+aim*.11),y-r*.06,r*.048,milk);
  }
}

function bug(p,{x,y,r,phase,drill=0}) {
  const {dot,line,tri,oval}=p;
  const flap=sin(phase*6);
  for (const s of sides) {
    const a=x+s*r*1.27,b=y-r*(.69+.32*flap);
    dot(a,b,r*.58,ink); dot(a,b,r*.47,0x51fff2); dot(a-s*r*.16,b-r*.19,r*.16,milk);
    for (let i=0;i<3;i++) {
      const k=x+s*r*(1.25-.16*i),h=y+r*(i*.45-.4);
      line(x,y,k,h,.19*r,ink); line(k,h,k+s*r*.16,h+r*.24,.16*r,ink);
    }
    line(x,y,x+s*r*.55,y-r*1.31,.16*r,ink);
    dot(x+s*r*.55,y-r*1.31,.21*r,ink); dot(x+s*r*.55,y-r*1.31,.12*r,gold);
  }
  dot(x,y,r*1.1,ink); dot(x,y,r,0x651c91); dot(x,y-r*.12,r*.87,drill ? 0xff802c : 0xeb42b8);
  eyes(p,x,y-r*.3,r,cos(phase));
  oval(x,y+r*.38,r*.62,r*.33,ink);
  for (let i=-1;i<=1;i++) {
    const a=x+i*.31*r;
    tri(a-r*.17,y+r*.16,a+r*.17,y+r*.16,a,y+r*.55,milk);
  }
  if (drill) for (let n=0;n<3;n++) {
    dot(x+(n-1)*r*.46,y+1.16*r,r*.23,ink);
    dot(x+(n-1)*r*.46,y+1.16*r,r*.16,n<drill ? gold : 0x56367e);
  }
}

function egg(p,{x,y,r,phase,yolk}) {
  const {dot,line,tri,oval}=p;
  if (yolk) {
    for (const s of sides) {
      const a=x+s*r*1.35,b=y+sin(phase*5)*r*.52;
      line(x,y,a,b,r*.72,ink); dot(a,b,r*.36,ink);
      line(x,y,a,b,r*.5,milk); dot(a,b,r*.25,milk);
    }
    dot(x,y,1.08*r,ink); dot(x,y,r,0xff6c23); dot(x,y-.14*r,r*.81,gold);
    eyes(p,x,y,r*.93,-sin(phase));
    oval(x,y+.47*r,.18*r,.24*r,ink);
    return;
  }
  // The yolk peers through a row of chips in its shell.
  oval(x,y-r*.1,.91*r,1.24*r,ink); dot(x,y+.18*r,1.11*r,ink);
  oval(x,y-.1*r,.81*r,1.12*r,0xffd3a7); dot(x,y+.18*r,r,0xffd3a7);
  oval(x-.12*r,y-.17*r,.68*r,1.04*r,milk); dot(x-.11*r,y+.07*r,.84*r,milk);
  dot(x,y+.24*r,.72*r,0xff9425); dot(x,y+.14*r,.62*r,gold);
  eyes(p,x,y+.06*r,.91*r,cos(phase));
  for (let i=-1;i<=1;i++) {
    const a=x+i*r*.52;
    tri(a-r*.32,y+r*.8,a+r*.31,y+r*.8,a,y+r*.31,milk);
  }
  dot(x-.23*r,y-.85*r,r*.1,0xffbd82);
  dot(x+.3*r,y-.69*r,r*.07,0xffbd82);
}

const dyes=[0xff4864,0x50e6fc,0xffe454];
function sock(p,{x,y,r,phase,pattern,selected}) {
  const {dot,line,box,oval,star}=p;
  const c=dyes[pattern], s=pattern===1 ? -1 : 1;
  const a=x-s*.18*r, b=y+.67*r;
  const outer=selected ? milk : ink;
  if (selected) {
    dot(x,y,1.65*r,ink); dot(x,y,1.54*r,0x1d857c);
    star(x-r,y-r,r*.41,gold);
  }
  oval(a,y,.65*r,1.28*r,outer);
  oval(x+s*.23*r,b,1.08*r,.63*r,outer);
  oval(a,y,.53*r,1.16*r,c);
  oval(x+s*.23*r,b,.96*r,.5*r,c);
  dot(x+s*.7*r,b,.47*r,milk);
  box(a-r*.73,y-r*1.29,r*1.46,r*.58,ink);
  box(a-r*.61,y-r*1.19,r*1.22,r*.37,c);
  if (!pattern) {
    for (const i of [-1,1]) box(a-.52*r,y+(.51+.13*i)*r,r*.95,r*.13,milk);
  } else if (pattern===1) {
    for (const i of [-1,0,1]) dot(a+.28*i*r,y+(.4+.25*(i&1))*r,.129*r,ink);
  } else {
    line(a-r*.47,b,a,b-.36*r,r*.18,ink); line(a,b-.36*r,a+.42*r,b,r*.18,ink);
  }
  eyes(p,a,y-r*.27,r*.73,s);
}

function frog(p,{x,y,r,phase,open}) {
  const {dot,oval,line,box}=p;
  const leaf=0x38b86e, lime=0xb3f24c;
  oval(x,y+r*.82,r*1.68,r*.4,ink); oval(x,y+r*.77,r*1.55,r*.26,leaf);
  for (const s of sides) {
    const a=x+s*r*.66,b=y-r*.6;
    dot(a,b,.64*r,ink); dot(a,b,.54*r,lime);
    dot(x+s*r*.96,y+.61*r,r*.47,ink); dot(x+s*r*.99,y+.6*r,r*.35,leaf);
  }
  oval(x,y,r*1.29,r*.89,ink); oval(x,y,r*1.18,r*.76,lime);
  eyes(p,x,y-.6*r,r*1.52,sin(phase));
  if (open) {
    oval(x,y+.15*r,r*.9,r*.59,ink);
    oval(x,y+.43*r,r*.53,r*.2,coral);
    const a=x+r*1.16,b=y-r*(1.4+.22*sin(phase*3));
    dot(a,b,.19*r,gold); line(a+.15*r,b,a+.15*r,b-r*.6,r*.12,gold);
    box(a+.1*r,b-r*.6,r*.45,r*.17,gold);
  } else {
    line(x-r*.67,y+.13*r,x,y+.29*r,r*.15,ink);
    line(x+r*.67,y+.13*r,x,y+.29*r,r*.15,ink);
  }
  for(const s of sides) dot(x+s*.97*r,y-.04*r,.125*r,0xff964d);
}

export function letter({box,line},x,y,r) {
  box(x-r,y-.61*r,r*2,r*1.28,ink);
  box(x-.88*r,y-.52*r,r*1.76,r*1.07,milk);
  for (const s of sides) line(x+s*r*.85,y-r*.48,x,y+.1*r,.13*r,0xc53260);
  box(x-.15*r,y-.08*r,.32*r,.31*r,coral);
}
function ghost(p,{x,y,r,phase,skull}) {
  const {dot,box,oval,line,tri}=p;
  if (skull) {
    for (const s of sides) {
      tri(x+s*.4*r,y,x+s*1.31*r,y-r*1.27,x+s*1.03*r,y+.42*r,ink);
      tri(x+s*.58*r,y,x+s*1.13*r,y-r*.93,x+s*.93*r,y+.15*r,coral);
    }
    dot(x,y-r*.18,r*1.05,ink); box(x-r*.67,y,r*1.34,r*1.1,ink);
    dot(x,y-r*.18,r*.92,coral); box(x-r*.54,y,r*1.08,r*.98,coral);
    for (const s of sides) {
      dot(x+s*.42*r,y,.32*r,ink);
      line(x+s*r*.75,y-.5*r,x,y-.13*r,r*.14,ink);
      box(x+s*r*.21-r*.06,y+r*.65,r*.12,r*.43,ink);
    }
    tri(x,y+.22*r,x+r*.16,y+.5*r,x-r*.16,y+.5*r,ink);
    return;
  }
  const c=0x86f8ff;
  oval(x,y-r*.07,r,r*1.12,ink); oval(x,y-r*.13,r*.89,r*.95,c);
  dot(x,y-.28*r,r*.81,milk);
  for (let i=-1;i<=1;i++) {
    const a=x+r*i*.67,b=y+r*(.72+sin(phase*2+i)*.15);
    dot(a,b,r*.45,ink); line(a,y+r*.06,a,b,.68*r,c); dot(a,b,r*.34,c);
  }
  eyes(p,x,y-r*.44,r,cos(phase)); letter(p,x,y+r*.42,r*.62);
}

export function cow(p,x,y,r) {
  const {dot,tri,box,oval}=p;
  for (const s of sides) {
    box(x+s*r*.46-r*.17,y+r*.38,r*.34,r*.65,ink);
    tri(x+s*r*.41,y,x+s*r*.85,y-r*1.21,x+s*r*.91,y-r*.17,gold);
    dot(x+s*r*.94,y-r*.4,r*.36,ink); dot(x+s*r*.94,y-r*.4,r*.19,coral);
  }
  oval(x,y,r*1.06,r*.89,ink); oval(x,y,r*.93,r*.76,milk);
  dot(x-.43*r,y-r*.38,r*.39,ink); dot(x-.41*r,y-r*.27,r*.09,milk);
  dot(x+.41*r,y-r*.27,r*.14,ink);
  oval(x,y+r*.34,r*.79,r*.42,ink); oval(x,y+r*.34,r*.7,r*.33,0xff9c96);
  for (const s of sides) dot(x+s*r*.32,y+r*.37,r*.09,ink);
}
function saucer(p,{x,y,r,phase,beam}) {
  const {dot,oval,tri,line}=p;
  const top=y-beam, bottom=y+beam;
  tri(x,top-r*.72,x-r*1.43,bottom,x+r*1.43,bottom,0x52dfae);
  tri(x,top-r*.72,x-r*.88,bottom,x+r*.88,bottom,0xbeff97);
  for (let i=0;i<4;i++) {
    const u=(i*.25+1-(phase*.28%1))%1;
    line(x-r*u,top+u*beam*2,x+r*u,top+u*beam*2,1.75,milk);
  }
  dot(x,top-r*.47,r*1.04,ink); dot(x,top-.44*r,r*.89,0x49e1ee);
  dot(x-.29*r,top-.82*r,r*.25,milk);
  oval(x,top,r*1.93,r*.63,ink); oval(x,top-r*.1,r*1.76,r*.42,0x803ea6);
  for (let i=-2;i<=2;i++) dot(x+i*.63*r,top-r*.12,r*.2,i===Math.round(2*sin(phase*2)) ? milk : gold);
  cow(p,x,bottom+r*.46,r*1.03);
}

const cast={'floss-boss':bug,'egg-moon':egg,'sock-hop':sock,croak:frog,'ghost-post':ghost,'cow-tow':saucer};
export function drawTarget(p,slug,d) { cast[slug](p,d); }
