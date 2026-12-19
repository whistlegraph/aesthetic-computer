// The room still routes play by game and driver. All of those addresses
// occupy one physical cabinet, with only the current title on the glass.
import {panelAxes,panelHit} from './panel.mjs';
import {OSKIE_PANEL} from './bowl-walk.mjs';
import {rides} from './pieces/rail-rules.mjs';

const {w:width,cut}=OSKIE_PANEL;
function cabinet(ride,id='rail-'+ride.slug) {
  const face=Object.freeze({...OSKIE_PANEL,id,label:ride.title});
  return Object.freeze({ride,face});
}
export const cabinets=Object.freeze(rides.map(ride=>cabinet(ride)));
export const driftCabinets=Object.freeze([0xff5033,0x22deff].map((tint,side)=>
  cabinet({title:'Drift Carts P'+(side+1),slug:'drift-carts',side,tint},'drift-carts-'+(side+1))));
export const allCabinets=Object.freeze([...cabinets,...driftCabinets]);
export const cabinetAt=id=>allCabinets.find(c=>'panel:'+c.face.id===id);
export const cabinetFor=slug=>cabinets.find(c=>c.ride.slug===slug);

export const stoneGames = new Map([['cop','COP'],['bell-garden','Bell Garden'],['island-crisis','Island Crisis']]);
export const jukebox = Object.freeze(['cop',...rides.map(r=>r.slug),'drift-carts','bell-garden','island-crisis']);
export const gameAddress = slug => stoneGames.has(slug) ? 'oskie-panel' :
  slug==='drift-carts' ? 'drift-carts-1' : /^drift-carts-[12]$/.test(slug) ? slug : cabinetFor(slug)?.face.id;
export const rotationMs = 12000;
export const jukeboxAt = utc => jukebox[Math.floor(utc/rotationMs)%jukebox.length];
export const nextGame = (slug,step) => jukebox[(jukebox.indexOf(slug)+step+jukebox.length)%jukebox.length];

const buttons={...OSKIE_PANEL,w:OSKIE_PANEL.fw,cols:352,contains:null};
export function jukeboxStepAt(eye,dir,reach) {
  const hit=panelHit(buttons,eye,dir,reach);
  if (!hit || Math.abs(hit.y-128)>36) return 0;
  return hit.x<48 ? -1 : hit.x>=304 ? 1 : 0;
}

const rim=[[cut,0],[256-cut,0],[256,cut],[256,256-cut],[256-cut,256],[cut,256],[0,256-cut],[0,cut]];
function project(face) {
  const {across,up,through}=panelAxes(face);
  return (u,v,extra=0,depth=0)=>[face.x,face.y,face.z].map((n,j)=>n+
    across[j]*(.5-u/256)*(width+extra)+up[j]*(.5-v/256)*(width+extra)+through[j]*depth);
}
export function railGlass(tri,face,texture,glaze=false) {
  const at=project(face);
  // The GPU lens adds 30% of nearby screen light. A snowfield fills that
  // whole neighbourhood. Give smaller highlights a little more brightness.
  const white=!glaze ? 0xffffff : face.id==='rail-sock-hop' ? 0xbebebe : 0xdadada;
  for (let i=0;i<8;i++) {
    const a=rim[i], b=rim[(i+1)%8];
    const uv=([x,y])=>[(.5+x*255/256)/256,(.5+y*255/256)/256];
    tri(at(128,128),at(...a),at(...b),white,{texture,uv:[[.5,.5],uv(a),uv(b)]});
  }
}
export function railCases({quad}) {
  const at=project(OSKIE_PANEL);
  const ring=(size,z)=>rim.map(a=>at(...a,size,z));
  const lip=ring(0,0),band=ring(.042,-.008),outer=ring(.106,.017),back=ring(.106,.18);
  for (let i=0;i<8;i++) {
    const j=(i+1)%8;
    const strip=(a,b,c)=>quad(a[i],a[j],b[j],b[i],c);
    strip(lip,band,0x242323);
    strip(band,outer,i===0 ? 0x999489 : i===4 ? 0x383639 : 0x676462);
    strip(outer,back,0x363432);
  }
  for (const side of [-1,1]) {
    const x=128+side*156;
    const pad=(dx,dy,z)=>at(x+dx,128+dy,0,z);
    const corners=[[-17,-30],[17,-30],[17,30],[-17,30]];
    const front=corners.map(([dx,dy])=>pad(dx,dy,-.013));
    const base=corners.map(([dx,dy])=>pad(dx*1.18,dy*1.12,.018));
    for (let i=0;i<4;i++) {
      const j=(i+1)%4;
      quad(front[i],front[j],base[j],base[i],i===0 ? 0xaba799 : 0x393634);
      quad(base[i],base[j],pad(...corners[j],.17),pad(...corners[i],.17),0x343230);
    }
    quad(...front,0x504e4a);
    for (const dy of [-13,13])
      quad(pad(-8*side,dy,-.016),pad(-2*side,dy,-.016),pad(10*side,0,-.016),pad(4*side,0,-.016),0xffedc3);
  }
}
