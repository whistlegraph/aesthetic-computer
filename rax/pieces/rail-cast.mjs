import {floorAt,eyeAt,hitAt} from './rail-rules.mjs';
const {sin,cos,PI,min,max,abs}=Math;
const sides=[-1,1], white=0xfff7e8,black=0x1b102b,gold=0xffcd42;
const cloth=[0xff294e,0x00cba8,0x8c35ff];

// Model coordinates centre on the point the scorekeeper projects. Turn a
// whole articulated figure toward the player, keeping its feet on the floor.
function pose(m,x,y,z,r,yaw) {
  const c=cos(yaw)*r,s=sin(yaw)*r;
  function point(a,b,d) { return [x+c*a+s*d,y+r*b,z+c*d-s*a]; }
  return {
    box(a,b,d,w,h,l,col,bank=0) {m.box(...point(a,b,d),w*r,h*r,l*r,col,yaw,bank);},
    ball(a,b,d,w,h,l,col,n=8) {m.ball(...point(a,b,d),w*r,h*r,l*r,col,n);},
    limb(a,b,d,u,v,k,radius,col) {m.beam(point(a,b,d),point(u,v,k),radius*r,col);},
    tri(a,b,c,col) {m.tri(point(...a),point(...b),point(...c),col);},
    point,
  };
}
function zombie({box,ball,limb},d,t) {
  const {i,phase}=d, stride=sin(t*.141+i*2.13), tilt=sin(phase)*.15;
  if (d.skull) {
    // A floating scarlet skull is the hazard. The cheek bones and clenched
    // teeth stay readable even when the skull is only twelve pixels tall.
    ball(0,.08,0,1.03,1.04,.81,0xff102c);
    box(0,-.45,-.32,1.44,.54,.92,0xfb2241);
    for(const s of sides) {
      box(s*.41,.22,-.717,.57,.54,.24,0x240d2e,-s*.23);
      box(s*.41,.14,-.89,.13,.15,.13,gold);
      box(s*.92,-.15,-.41,.28,.31,.36,0xff5446);
      limb(s*.64,.74,0,s*.91,1.21,.19,.135,0xffd071);
    }
    box(0,-.28,-.89,.23,.23,.1,black,PI/4);
    for(let j=-1;j<=1;j++)box(.31*j,-.81,-.58,.25,.34,.39,white);
    return;
  }
  const skin=[0x94ef61,0x79ebc3,0xafd340][i%3], jacket=d.boss?0x8a192d:[0x4261ba,0x994da0,0xaa531f][i%3];
  const b=.16*stride;
  for(const s of sides) {
    limb(.29*s,-.93,0,.32*s,-1.88+s*b,.45*stride*s,.202,0x292342);
    box(.32*s,-1.95+s*b,-.11+.45*stride*s,.52,.34,.75,0x231934);
  }
  box(0,-.49,.08,1.16,1.27,.72,jacket,tilt);
  box(-.12,-.4,-.32,.48,1.04,.08,0xe5ddc8,tilt);
  box(-.09,-.53,-.39,.21,.9,.13,0xcc2640,tilt-.19);
  box(0,.36,0,1.45,1.33,1.1,skin,tilt);
  box(-.12,.99,0,1.51,.39,1.14,0x28213a,tilt);
  for(let j=-1;j<=1;j++)box(.32*j-.1,.83+(j===1?.1:-.07),-.55,.34,.31,.2,0x28213a,tilt);
  if(d.boss) {
    box(0,1.21,.04,1.82,.49,1.32,0x812344,tilt);
    box(0,1.06,-.65,1.94,.13,.71,black,tilt);
    box(0,1.39,-.64,.42,.38,.12,0xffb53a,PI/4);
    for(const a of sides)box(1.11*a,.57,.11,.64,.31,.21,gold,a*.34);
    for(let j=0;j<3;j++) box((j-1)*.51,1.92,0,.41,.24,.16,j<d.armor?gold:0x5c394c);
  } else if(i%2) {
    box(-.13,1.23,.03,1.21,.43,1.08,jacket,tilt);
    box(-.13,1.1,-.53,1.51,.16,.87,0x252342,tilt);
    box(-.13,1.33,-.54,.32,.28,.14,gold,PI/4);
  }
  for (const s of sides) {
    const h=.38+s*tilt*.45;
    box(s*.37,h,-.566,.5,.45,.13,0x211529,-s*.21+tilt);
    box(s*.37,h-.043,-.657,.32,.25,.075,0xfff59c,-s*.16+tilt);
    box(s*.36,h-.072,-.712,.11,.2,.055,0xe92b22);
    box(s*.759,.23,-.04,.21,.38,.32,0x558852);
    const hand=.21+.33*s*stride+.53*max(0,(d.u-.69)*3);
    limb(s*.57,-.21,0,s*.93,-.22+hand*.6,-.72,.21,jacket);
    limb(s*.93,-.22+hand*.6,-.72,s*.97,hand,-1.18,.16,skin);
    box(s*.97,hand,-1.3,.47,.34,.41,skin,s*.17);
    for(let j=-1;j<=1;j++)box(s*.97+.15*j,hand+.1,-1.56,.103,.13,.31,skin);
  }
  box(.01,-.058,-.567,.81,.26,.15,0x241429,tilt);
  for (const j of [-1,0,2])box(j*.148,-.042,-.659,.123,.15,.058,white,tilt);
}
function snowman({box,ball,limb},d) {
  const {phase,pattern,j,u,selected}=d;
  const hat=cloth[pattern], tilt=.12*sin(phase+j);
  ball(0,-.81,0,.93,.89,.84,0xeffaff);
  ball(0,.23,0,.745,.728,.73,0xfffcf3);
  box(0,-.31,0,1.48,.29,1.33,hat,tilt);
  box(.44,-.79,-.78,.33,.97,.14,hat,.14);
  for(const h of [-.72,-1.17])box(-.114,h,-.892,.19,.19,.1,black,.7);
  for(const s of sides) {
    const lift=sin(phase+j*2)*.29;
    limb(.56*s,-.54,0,1.13*s,-.25+lift,-.15,.071,0x663438);
    ball(1.16*s,-.22+lift,-.15,.28,.31,.27,hat,6);
    box(.298*s,.32,-.655,.17,.26,.1,black);
    box(.31*s,.54,-.665,.34,.093,.1,0x422d3a,s*.23);
    box(s*.395,-.022,-.571,.19,.14,.114,0xf89881);
  }
  limb(0,.136,-.68,.16,.06,-1.14,.138,0xff6925);
  // Each pair has a colour and its own foot shape or stripe pattern.
  box(0,.87,0,1.54,.38,1.38,hat,tilt);
  box(-.15,1.32,0,.97,.91,1.01,hat,tilt);
  const dir=pattern===1?-1:1;
  box(.32*dir,1.66,.01,1.27,.59,1,hat,tilt);
  box(.87*dir,1.67,.01,.48,.56,.99,pattern===2?gold:white,tilt);
  for(let i=0;i<=pattern;i++)box(-.14,1.11+.23*i,-.002,1.01,.111,1.061,white,tilt);
  if(selected) {
    for(const s of sides) box(s*.98,.23,-.07,.15,1.34,.17,gold);
    box(-.23,2.38,0,.65,.23,.23,gold,-.65);
    box(.27,2.52,0,1.04,.26,.26,gold,.8);
  }
  if (u<.28&&j===d.i%3) ball(1.19,.21+.29*sin(phase+j*2),-.23,.36,.36,.36,white,6);
}


export function cast(m,slug,d,eye,t) {
  const yaw=Math.atan2(d.wx-eye.x,d.z-eye.z);
  const p=pose(m,d.wx,d.wy,d.z,d.scale,yaw);
  if(slug==='floss-boss')bug(p,d,t);
  if(slug==='egg-moon')egg(p,d,t);
  if(slug==='croak')frog(p,d);
  if(slug==='cow-tow')cow(p,d,t);
  if (slug==='ghost-post') {
    if (!d.skull) shadow(m,slug,d,.77,0x481c35);
    zombie(p,d,t);
  }
  if (slug==='sock-hop') {
    shadow(m,slug,d,.97,0x86b6df);
    snowman(p,d);
    if (d.j===d.i%3 && d.u>=.28 && d.u<.96) {
      const u=(d.u-.28)/.68;
      const launch=eyeAt(t+(1-u)*120,slug);
      const startZ=launch.z+.35;
      const x=d.wx+(launch.x-d.wx)*u+.83*(1-u);
      const y=d.wy+(launch.y-d.wy)*u+3.04*u*(1-u);
      m.ball(x,y,startZ+(1-u)*(-1.51),.205,.205,.205,0xfaffff,8);
    }
  }
}


function shadow(m,slug,d,w,col) {
  const x=d.wx,z=d.z,y=q=>floorAt(slug,q)+.044;
  m.quad([x-w,y(z-.31),z-.31],[x+w,y(z-.31),z-.31],
    [x+w,y(z+.37),z+.37],[x-w,y(z+.37),z+.37],col);
}

function bug({box,ball,limb},d,t) {
  const flap=.32*sin(t*.65+d.i),hue=d.drill===2?0xffdf43:d.drill?0xff8044:0x79f628;
  for(const s of sides) {
    ball(1.04*s,.58+flap,.19,.54,.57,.19,0x94feff,6);
    box(1.24*s,.77+flap,-.04,.31,.11,.11,0xf3ffff,.28*s);
    limb(s*.36,.42,0,s*.57,1.22+.14*flap,.13,.067,black);
    ball(s*.57,1.22+.14*flap,.13,.13,.13,.13,0xfff61f,5);
    for(let j=0;j<2;j++) {
      const dy=.18*sin(t*.31+j);
      limb(.56*s,-.16-j*.28,0,1.08*s,-.22-j*.35+dy,-.12,.069,black);
      limb(1.08*s,-.22-j*.35+dy,-.12,.91*s,-.62-j*.35+dy,-.22,.066,black);
    }
  }
  ball(0,0,0,.98,.87,.81,0x271840,10);
  ball(0,0,-.12,.86,.81,.82,hue,8);
  for (const s of sides) {
    ball(.34*s,.18,-.84,.37,.35,.19,white,6);
    box(.27*s,.18,-1.031,.19,.29,.11,black);
    box(.34*s,.49,-1.012,.68,.13,.13,black,s*.31);
  }
  box(0,-.3,-.88,.84,.3,.14,black);
  for(const s of sides)box(.24*s,-.25,-.99,.18,.16,.13,0xfff3dd);
  for(let j=0;j<3;j++)box((j-1)*.4,-1.09,-.21,.31,.18,.2,j<d.drill?gold:0x341734);
}
function egg({box,ball,limb},d,t) {
  if(d.yolk) {
    ball(0,0,0,.96,.93,.92,0xffaf12,10);
    for(const s of sides) {
      box(.29*s,.065,-.89,.17,.39,.11,black);
      box(s*.59,-.17,-.65,.32,.14,.24,0xff6233);
      const flap=.32*sin(t*.21+d.i);
      limb(.71*s,-.09,0,1.34*s,flap,-.21,.22,0xff8225);
    }
    box(0,-.3,-.99,.48,.16,.27,0xff4d18);
    return;
  }
  ball(0,-.12,0,.89,.94,.9,white,10);
  ball(0,.34,0,.75,.8,.79,0xffffec,10);
  box(0,.2,-.795,1.4,.61,.25,0x148baa);
  box(0,.2,-.93,1.17,.42,.13,0x241344);
  for(const s of sides) {
    box(s*.26,.21,-1.018,.145,.28,.09,0x91ffff);
    box(s*.87,.14,0,.3,.52,.62,0xff6352);
  }
  box(0,-.36,-.899,.45,.15,.12,0xd79a6a);
  limb(.33,.97,0,.58,1.37,0,.042,0xffe285);
  ball(.58,1.37,0,.14,.14,.14,0xff4c54,5);
}
function frog({box,ball,limb},d) {
  const green=0x9fee27;
  ball(0,.07,0,1.17,.75,.8,0x44b739,9);
  ball(0,-.4,-.11,.84,.52,.74,0xdfea75);
  for (const s of sides) {
    ball(.65*s,.62,0,.46,.49,.47,green);
    ball(.65*s,.72,-.35,.336,.35,.31,white);
    box(.58*s,.75,-.661,.2,.29,.1,black);
    limb(.62*s,-.49,0,1.28*s,-.17,.3,.2,0x5baf23);
    limb(1.28*s,-.17,.3,.98*s,-.68,-.31,.15,0x56cc2f);
    box(1.13*s,-.72,-.38,.76,.21,.43,0x8ded40);
  }
  if(d.open) {
    ball(0,0,-.64,.93,.62,.39,green,10);
    ball(0,-.04,-.75,.83,.52,.4,0x431632,10);
    ball(0,-.33,-1.09,.48,.21,.17,0xfe5875,8);
  } else {
    ball(0,-.11,-.69,.88,.48,.42,green,10);
    box(0,-.21,-1.108,1.18,.082,.057,0x3c3336);
    box(0,-.75,-.84,.86,.38,.51,0xdaf784);
  }
}
function cow({box,ball,limb},d,t) {
  const turn=sin(t*.085);
  ball(0,1.85,0,1.67,.4,1.43,0x663ec2,10);
  ball(0,2.18,0,.91,.76,.99,0x39deec,9);
  for (const s of sides) {
    box(.31*s,2.28,-.918,.21,.31,.15,black);
    box(s*1.19,1.89,-.97,.27,.18,.22,gold);
  }
  box(0,1.87,-1.41,1.62,.17,.15,0xfa6390);
  // A hollow beam around the cow. Its middle is the precision bonus.
  for(const s of sides) {
    limb(.49*s,1.57,.04,.84*s,-1.5,.04,.101,0x70ffff);
    limb(.3*s,1.59,.21,.62*s,-1.43,.21,.064,0x21bcd8);
  }
  for (let j=0;j<4;j++) {
    const y=1.48-(j+t*.046)%4*.76;
    box(0,y,.26,1.24-y*.16,.092,.26,0x8bffff);
  }
  box(0,0,0,1.34,.19,.41,0xf7f8f8);
  box(0,-1.45,0,1.53,.74,.78,white,turn*.18);
  box(-.14,-1.43,-.42,.55,.49,.086,black);
  box(.61,-1.17,-.43,.93,.74,.68,white,-.16);
  for (const s of sides) {
    box(.62+.24*s,-1.12,-.8,.12,.15,.12,black);
    box(.63+.41*s,-.78,-.5,.26,.13,.17,0xffcc71,.5*s);
    box(s*.54,-1.98,.02,.23,.48,.23,black,turn*s*.42);
  }
  box(.63,-1.39,-.862,.8,.32,.22,0xff8990);
  for(const s of sides)box(.63+.17*s,-1.39,-.991,.13,.13,.09,0x5d253f);
  limb(-.75,-1.36,0,-1.15,-1.08+turn*.31,.13,.051,black);
}

const tools={
  'ghost-post':[0x4c394e,0xc77a38,0x9bffe2],
  'floss-boss':[0x278bab,0xe1f6ff,0xb1fff3],
  'egg-moon':[0xdf4b28,0xffbc2e,0x8eefff],
  'cow-tow':[0x773c36,0xdddbe7,0xff9344],
  'croak':[0x187355,0x79b137,0xff77a8],
};
export function weapon(m,g,t) {
  const age=t-g.fired,kick=max(0,1-age/7);
  const x=(g.x-128)/1540+.259+.035*kick;
  const y=(128-g.y)/1700-.337+.009*cos(.082*t)+.028*kick;
  const z=.817-.109*kick;
  if (g.slug==='sock-hop') {
    const flick=sin(min(1,max(0,age/8))*PI);
    const glove=pose(m,x-.091*flick,y+.124*flick,z+.155*flick,1,-.24);
    glove.ball(.033,-.144,0,.133,.129,.152,0xb2223e);
    glove.ball(-.076,-.1,0,.058,.075,.077,0xff4a3b);
    glove.box(.04,-.217,-.051,.218,.086,.231,0x274681,-.29);
    glove.box(.04,-.189,-.048,.228,.035,.238,0xeaffff,-.29);
    if(age>=6)glove.ball(0,0,0,.124,.128,.122,0xf6fdff,10);
    return;
  }
  const [body,trim,light]=tools[g.slug];
  const {box,limb,ball}=pose(m,x,y,z,1,-.44+(g.x-128)*.0032);
  box(0,-.096,-.13,.19,.197,.41,body);
  box(0,-.015,-.07,.153,.117,.34,trim);
  box(0,-.036,.095,.183,.156,.101,black);
  box(0,-.036,.108,.148,.128,.112,trim);
  box(0,-.047,-.226,.176,.181,.076,black);
  box(0,-.047,-.267,.123,.138,.028,body);
  for(let i=0;i<3;i++) box(0,-.012-i*.032,-.287,.083,.016,.017,light);
  for(const a of sides) {
    box(.057*a,.046,-.19,.026,.071,.053,black);
    box(.057*a,.071,-.19,.027,.022,.056,light);
    limb(a*.083,-.077,-.19,a*.087,-.077,.03,.014,trim);
  }
  box(0,.036,.06,.022,.049,.026,light);
  if(g.slug==='ghost-post') {
    // The brass mail slot and the envelope in the side of the stock.
    box(-.102,-.079,-.087,.017,.086,.148,white);
    for(const a of sides) limb(-.116,-.046,-.087+a*.067,-.116,-.083,-.087,.008,0xa63536);
  }
  if(g.slug==='floss-boss') {
    for(let j=0;j<6;j++) box(0,-.024,.17+.038*j,.139-j*.019,.12-j*.016,.053,j%2?black:light);
  }
  if(age<3) {
    ball(0,.008,.214,.122,.113,.192,light,6);
    for(let j=0;j<5;j++) {
      const angle=j*PI*.4+age;
      limb(0,.008,.214,.168*sin(angle),.168*cos(angle),.24,.014,0xfff99a);
    }
  }
}

const fragments={
  'ghost-post':[0xafff8c,0x54fbdd,0xffc557],
  'sock-hop':[0xffffff,0xa3f5ff,0xeaf1ff],
  'floss-boss':[0x77ff34,0x36f5fa,0xf7ffe2],
  'egg-moon':[0xffd54b,0xff932a,0xfff3d4],
  'croak':[0x8ff9ff,0x1ae3ee,0x97f83d],
  'cow-tow':[0xfad851,0x7dfeff,0xee8659],
};
export function burst(m,g,t) {
  const f=g.flash;
  if (!f || f.hit==null || t-f.frame>=26) return;
  const d=hitAt(g), n=max(0,t-f.frame), v=n/26;
  const {wx:x,wy:y,z}=d, palette=fragments[g.slug];
  for(let j=0;j<17;j++) {
    const angle=j*2.4, dist=(1+n*.1)*(1+(j%4)*.23);
    const s=(.258+j%3*.056)*(1-v);
    m.box(x+cos(angle)*dist,y+sin(angle)*dist+.113*n-.008*n*n,z+.057*n*(j%5-2)-.3,
      s,s*.82,s*.91,palette[j%3],angle+v*3,v*5);
  }
  if(g.slug==='ghost-post') {
    const h=y+n*.126,w=1-v;
    m.ball(x,h,z,.58*w,.66*w,.46*w,0xb9fff3,7);
    for(const dir of sides)m.box(x+dir*.21*w,h,z-.46*w,.13*w,.21*w,.12*w,0x272446);
    for(let k=-1;k<2;k++)m.box(x+.32*k*w,h-.55*w,z,.31*w,.63*w,.42*w,0xb9fff3,0,k*.11);
  }
  if(g.slug==='cow-tow') {
    const a=pose(m,x,max(floorAt(g.slug,z)+.6,y-1.16-n*n*.01),z,.88,v*1.9);
    a.box(0,0,0,1.54,.76,.73,white);
    a.box(0,0,-.39,.51,.44,.08,black);
    a.box(.65,.31,0,.77,.79,.8,white);
    a.box(.81,.11,-.35,.68,.3,.29,0xff847c);
    for(const dir of sides) {
      a.box(.65+dir*.19,.39,-.399,.15,.18,.09,black);
      a.box(dir*.54,-.46,0,.22,.48,.65,black,dir*.26);
    }
  }
}
