// 🌴 The animated parts of the trail. Draw the same cut of gold on the
// chest, the coins and the runner's chain. All meshes are made once.
import { JUNGLE_CHEST, JUNGLE_COINS, JUNGLE_HOLE, hasCoin, trailY } from './jungle.mjs';
import { model } from './paint.mjs';
import { wornChain } from './jungle-medallion.mjs';

const TAU = Math.PI*2;
const gold=0xffcf23, light=0xffee71, shine=0xffffda, amber=0xf28709, bronze=0xa64709;
const glow=[1,.66,.085], jade=[.11,1,.78];
const wood=0x9a3324, end=0x531f24, plank=0xcd5127, iron=0x24192b;
const unit = n => Math.max(0,Math.min(1,n));

// Bevelled 12-sided coin. Both faces get a rim and a raised four-point star.
function disc({quad,tri}, x,y,z,r, jewel=false) {
  const at=(i,k,d) => [x+r*k*Math.sin(i*TAU/12),y+r*k*Math.cos(i*TAU/12),z+r*d];
  for (let i=0;i<12;i++) {
    const j=i+1;
    quad(at(i,1,-.14),at(j,1,-.14),at(j,1,.14),at(i,1,.14),i%2 ? amber : gold);
    for (const side of [-1,1]) {
      const p=(i,k,d)=>at(i,k,side*d);
      quad(p(i,1,.14),p(j,1,.14),p(j,.82,.23),p(i,.82,.23),[shine,light,gold,amber,bronze,amber,amber,gold,gold,light,shine,light][i]);
      tri(p(i,.82,.23),p(j,.82,.23),p(0,0,.23),jewel ? [0xe27d04,0xf29408,gold] : [0xffad0a,0xf49200,gold]);
      if (jewel) tri(p(i-.15,.76,.25),p(i+.15,.76,.25),p(i,.53,.26),i%2 ? light : gold);
    }
  }
  for (const side of [-1,1]) for (let i=0;i<8;i++) {
    const a=at(1.5*i,i%2 ? .3 : .76,side*.24);
    const b=at(1.5*(i+1),i%2 ? .76 : .3,side*.24);
    tri(a,b,at(0,0,side*.33),i%2 ? light : shine);
    if (jewel) tri(at(i*1.5,.35,side*.32),at((i+1)*1.5,.35,side*.32),at(0,0,side*.52),
      [0xd7fff0,0x7affea,0x00c59f,0x007675,0x009d89,0x13eabe,0x5cffe0,0xffffff][i]);
  }
}

function chain(mesh,r,offsets) {
  const {box}=mesh;
  // The chest shows the whole prize. On the body each link gets its
  // own origin so the two strands can follow the weight of the stone.
  for (const side of [-1,1]) for (let k=1;k<=8;k++) {
    if (offsets) offsets.push(mesh.inkOffset());
    const t=k/8, px=offsets ? 0 : side*t*r*1.53, py=offsets ? 0 : r*(.96+t*1.83), pz=offsets ? 0 : -r*.95*t*t;
    box(px,py,pz,r*(k%2 ? .28:.17),r*.36,r*.24,k%2 ? gold : light,amber,shine);
    if (k%2) box(px,py,pz+r*.13,r*.12,r*.16,r*.025,bronze);
  }
  if (offsets) offsets.push(mesh.inkOffset());
  box(0,r,0,.38*r,.5*r,.25*r,gold,amber,light);
  disc(mesh,0,0,0,r,true);
}
export function wornMedallion() {
  const offsets=[];
  const source=model(mesh=>{
    // Keep the full arc inside the cached mesh bounds.
    for (const p of [[-.32,.87,0],[.32,1.43,.52]]) mesh.tri(p,p,p,gold);
    chain(mesh,.113,offsets);
  });
  return wornChain(source,offsets);
}

function chestBase({box}) {
  box(0,.45,0,2.27,.87,1.29,end,iron,wood);
  for (let k=0;k<3;k++) box(0,.23+.22*k,0,2.29,.197,1.32,k===1 ? wood : plank,wood,plank);
  box(0,.088,0,2.38,.17,1.41,gold,amber,light);
  box(0,.84,0,2.37,.12,1.39,gold,amber,light);
  box(0,.91,0,2.12,.035,1.16,iron,iron,iron);
  for (const side of [-1,1]) {
    for (const x of [side*.73,side*1.09]) {
      box(x,.47,0,.14,.82,1.41,gold,amber,light);
      for (const y of [.25,.65]) box(x,y,-.718,.065,.065,.036,shine,amber,light);
    }
    box(side*1.2,.51,0,.13,.1,.61,bronze,bronze,gold);
    box(side*1.25,.43,0,.1,.1,.45,gold,amber,light);
  }
  box(0,.67,-.698,.53,.46,.095,bronze,bronze,light);
  box(0,.68,-.75,.42,.42,.07,gold,amber,light);
  box(0,.727,-.791,.14,.13,.023,iron);
  box(0,.608,-.791,.074,.13,.023,iron);
  for (let i=-4;i<=4;i++) for (let j=-1;j<=1;j++)
    box(i*.22,.921+.025*Math.sin(i*7+j*3),j*.32,.21,.07,.28,amber,bronze,(i+j)%3 ? gold : light);
}

// Hinge origin on the rear edge so the gold rolls into view as the lid rises.
function chestLid({box}) {
  for (const [y,w,d] of [[.058,2.37,1.4],[.205,2.31,1.34],[.35,2.27,1.08],[.45,2.18,.72]]) {
    box(0,y,-.68,w,.15,d,y<.1 ? gold : wood,y<.1 ? amber : end,y<.1 ? light : plank);
    for (const x of [-1.06,-.73,.73,1.06]) box(x,y+.014,-.68,.14,.175,d+.06,gold,amber,light);
  }
  box(0,.16,-1.38,.24,.31,.08,gold,bronze,light);
  box(0,-.027,-.68,1.92,.06,.98,iron,iron,iron);
}

const TIGER = {fur:0xff8317, shade:0xcb4111, sun:0xffb22e, chin:0xffedc8, stripe:0x231625, eye:0xfff584};
const PANTHER = {fur:0x282440, shade:0x110f23, sun:0x595180, chin:0x635c8a, stripe:0x130e21, eye:0x71ffbe};

function catParts(coat) {
  const {fur,shade,sun,chin,stripe,eye}=coat, tiger=coat===TIGER;
  const body=model(({box})=>{
    box(0,-.08,-.14,.74,.59,1.27,fur,fur,sun);
    box(0,-.29,-.14,.56,.22,1.14,chin,chin,fur);
    box(0,.01,.27,.82,.74,.55,fur,fur,sun);
    box(0,0,-.67,.78,.64,.48,fur,fur,sun);
    box(0,-.08,.45,.49,.49,.34,chin,fur,chin);
    if (tiger) for(let i=0;i<6;i++) {
      const z=-.76+i*.214;
      box(0,.31,z,.79,.15,.068,stripe,stripe,stripe);
      for(const side of [-1,1]) box(side*.39,.14,z+.03,.065,i%2 ? .37:.54,.078,stripe,stripe,stripe);
    }
  });
  const face=model(({box,tri})=>{
    box(0,0,0,.85,.655,.65,fur,shade,sun);
    box(0,-.1,.21,.99,.35,.43,fur,shade,fur);
    box(0,-.25,.31,.63,.14,.35,0x3b0d1d,iron,iron);
    for(const side of [-1,1]) {
      const ear=side*.326;
      box(ear,.349,-.11,.213,.25,.16,stripe,shade,stripe);
      box(ear,.35,-.018,.12,.14,.05,tiger ? 0xffac67 : 0x9d739a);
      box(side*.22,.103,.345,.295,.154,.06,stripe);
      box(side*.209,.103,.384,.175,.08,.027,eye,eye,light);
      box(side*.205,.098,.404,.04,.087,.018,iron);
      box(side*.25,.215,.341,.23,.047,.04,tiger ? chin : sun);
      box(side*.34,-.091,.437,.26,.16,.092,chin,fur,chin);
      box(side*.139,-.121,.5,.289,.185,.233,chin,chin,chin);
      box(side*.202,-.254,.55,.087,.198,.071,shine,chin,shine);
      tri([side*.155,-.343,.585],[side*.245,-.343,.585],[side*.195,-.416,.59],shine);
      for (let j=0;j<2;j++) {
        const x=side*(.364+.05*j);
        box(x,.023-j*.124,.442,.169,.061,.02,stripe);
        box(side*(.137+.059*j),-.125-j*.035,.622,.029,.027,.014,stripe);
      }
    }
    box(0,.044,.398,.166,.162,.229,fur,shade,sun);
    box(0,-.034,.583,.184,.107,.13,tiger ? 0x471f2c : 0x090611,iron,0xba6262);
    if(tiger) for(let j=0;j<3;j++) box(0,.308-j*.062,.334,.36-.102*j,.052,.055,stripe,stripe,stripe);
  });
  const jaw=model(({box})=>{
    box(0,-.032,.17,.47,.132,.456,chin,chin,0x641532);
    box(0,.033,.25,.26,.043,.24,0xee5776);
  });
  const leg=model(({box})=>{
    box(0,-.188,0,.288,.432,.31,fur,fur,sun);
    box(0,-.495,0,.197,.386,.202,fur,shade,fur);
    box(0,-.675,.067,.25,.152,.35,chin,chin,chin);
    if(tiger) for (const y of [-.212,-.336]) box(0,y,0,.298,.058,.328,stripe,stripe,stripe);
    for(const x of [-.052,.052]) box(x,-.69,.239,.021,.094,.028,shade);
  });
  const tail=model(({box})=>{
    box(0,.008,-.176,.132,.133,.41,fur,fur,sun);
    box(0,.014,-.248,.138,.14,.093,stripe,stripe,stripe);
  });
  return {body,face,jaw,leg,tail,eyes:tiger ? glow : jade};
}

// Four articulated paws, shoulder and hip pairs out of phase in the bound.
// The warning crouches low, then the forelegs extend and the jaws open.
function drawCat(draw,parts,x,y,z,yaw,phase,time,volumes) {
  const crouch=phase===1, leap=phase===3, moving=phase>=2;
  const pace=time*17, swing=moving ? Math.sin(pace) : 0;
  const c=Math.cos(yaw), s=Math.sin(yaw);
  const bob=crouch ? -.17 : moving ? .058*Math.sin(2*pace) : .018*Math.sin(time*3);
  const part=(mesh,dx,dy,dz,pitch=0,turn=0) =>
    draw(mesh,x+dx*c+dz*s,y+dy+bob,z+dz*c-dx*s,yaw+turn,pitch);
  part(parts.body,0,0,0,leap ? -.1 : .055*swing);
  part(parts.face,0,.127+.015*swing,.626,crouch ? -.2 : leap ? -.1 : 0);
  part(parts.jaw,0,-.088,.797,crouch ? .69+.06*Math.sin(time*41) : leap ? .74 : moving ? .27+.078*swing : .04);
  if (volumes && phase) for (const side of [-1,1]) {
    const eye=[x+side*.21*c+1.04*s, y+.23+bob, z+1.04*c-side*.21*s];
    volumes.glint(eye,.27,parts.eyes,.42);
  }
  for(const side of [-1,1]) for (const end of [-1,1]) {
    const pitch=leap ? -.98*end : crouch ? .79*end : .69*end*Math.sin(pace+.37*side)*(moving?1:0);
    part(parts.leg,side*.282,-.11,end*.49-.11,pitch);
  }
  const wag=.27*Math.sin(time*5);
  part(parts.tail,0,.098,-.835,.37,wag);
  part(parts.tail,-.35*Math.sin(wag),.235,-1.15,.25,2*wag);
  part(parts.tail,-.35*(Math.sin(wag)+Math.sin(2*wag)),.32,-1.15-.356*Math.cos(2*wag),.86,2*wag);
}

export function jungleArt() {
  const coin=model(mesh=>disc(mesh,0,0,0,.335));
  const sparkle=model(({box})=>{
    box(0,0,0,.048,.35,.048,shine,light,shine);
    box(0,0,0,.26,.047,.048,shine,light,shine);
  });
  const shadow=model(({box})=>box(0,0,0,.49,.01,.245,0x6b492e,0x6b492e,0x65472c));
  const base=model(chestBase), lid=model(chestLid);
  const medallion=model(mesh=>chain(mesh,.36));
  const parts = {tiger:catParts(TIGER),panther:catParts(PANTHER)};
  return {
    cat(draw,kind,x,y,z,yaw,phase,time,volumes) {
      drawCat(draw,parts[kind],x,y,z,yaw*Math.PI/180,phase,time,volumes);
    },
    trail(draw,run,eye,time,openedFor,still,volumes) {
      const t=still ? 0 : time;
      // Thin shafts through the gaps in the palms, motes in the light.
      if (volumes) for(let z=-57,i=0;z<58;z+=13,i++) {
        if (Math.abs(z-eye.z)>33) continue;
        const side=i%2 ? -1 : 1;
        const floor=trailY(z);
        volumes.beam([.6*side,floor+6,z-2],[-3*side,floor+.13,z],.39,1.48,[.64,.99,.76],.063,i+40);
      }
      if (!run?.opened) for (const [i,p] of JUNGLE_COINS.entries()) {
        if (hasCoin(run,i) || Math.abs(p.z-eye.z)>42) continue;
        const a = t*3.35+i*.81, y=p.y+.074*Math.sin(a);
        draw(shadow,p.x,trailY(p.z)+.039,p.z);
        draw(coin,p.x,y,p.z,still ? .2 : a,0,1,0,false);
        const glint=Math.max(0,Math.cos(2*a))**12;
        if (volumes) volumes.glint([p.x,y,p.z],.84,glow,.22+glint*.19);
        if (glint>.18 && !still) draw(sparkle,p.x+.21,y+.255,p.z-.16,0,0,glint,0,false);
      }
      const {x,y,z}=JUNGLE_CHEST;
      const open = run?.opened, k = open ? (still ? 1 : unit(openedFor/.55)) : 0;
      draw(base,x,y,z);
      draw(lid,x,y+.91,z+.68,0,1.82*(1-(1-k)**3),1,0,false);
      if (volumes) {
        volumes.glint([x,y+.7,z-.82],.81,glow,.22);
        for (const side of [-1,1]) {
          volumes.beam([side*2.86,6,z+2],[side*.52,y+1,z],.24,.92,glow,.14+.17*k,side+7);
        }
      }
      if (!open) return;
      // The large jewel swings about the midpoint of its top links
      // as the lid rises, then settles under its own weight.
      const age=Math.max(0,openedFor-.22), rise=still ? 1 : unit(age/.7);
      const length=.36*2.79, swing=still ? 0 : .39*Math.exp(-age*1.22)*Math.sin(age*Math.sqrt(9.81/length));
      const offset=length*rise*Math.sin(swing);
      const height=y+.88+.79*(1-(1-rise)**3)+length*rise*(1-Math.cos(swing));
      if (rise>0) draw(medallion,x-offset,height,z,Math.PI,0,rise,swing,false);
      if (volumes) {
        volumes.glint([x,y+1.08,z],1.27,glow,.64*k);
        volumes.glint([x-offset,height,z-.17],.56,jade,.53*rise);
        volumes.glint([JUNGLE_HOLE.x,.3,JUNGLE_HOLE.z],1.73,jade,.57);
      }
      for (let i=0;i<10;i++) {
        const a=i*TAU/10, size=.6+.4*Math.cos(i*13+t*5);
        const sx=x+.85*Math.cos(a), sy=height+.75*Math.sin(a)+.24;
        draw(sparkle,sx,sy,z-.25,i,0,rise*size,0,false);
        if (volumes) volumes.glint([sx,sy,z-.25],.45,glow,.55*rise*size);
      }
      for(let i=0;i<6;i++) {
        const a=i*TAU/6+t*.6;
        draw(sparkle,JUNGLE_HOLE.x+.8*Math.sin(a),.25+(i/6+t*.66)%1,JUNGLE_HOLE.z+.8*Math.cos(a),a,0,.6,0,false);
      }
    }
  };
}

export function jungleSound(sfx, event, seat) {
  const own = event.seat===seat, place=event.at;
  if (event.type==='jungle-coin' && own) {
    const hz=[880,1109,1319,1760,1319,1109][(event.gold-1)%6];
    sfx.voice(hz,.105,{type:'sine',volume:.074,slide:1.012});
    sfx.voice(hz*1.5,.13,{type:'triangle',at:.034,volume:.041});
  } else if(event.type==='jungle-roar') {
    sfx.jungleRoar(event.kind,place);
  } else if(event.type==='jungle-hit') {
    sfx.noise(.14,{place,from:900,to:122,volume:.1});
    if (own) sfx.voice(370,.15,{slide:2,volume:.06});
  } else if(event.type==='jungle-bite' && own) {
    sfx.noise(.23,{from:1500,to:90,volume:.22});
  } else if(event.type==='jungle-chest' && own) {
    sfx.voice(125,.28,{slide:.5,volume:.075});
    [523,659,784,1047,1319,1568,2093].forEach((hz,i)=>
      sfx.voice(hz,.56,{type:'triangle',at:.14+i*.097,volume:.056}));
  }
}
