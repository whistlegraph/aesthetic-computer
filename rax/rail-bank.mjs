// Six chamfered screens follow the southwest bank from COP toward the ball
// hatch. The glass, pointer, dock and spectator lens all use this plane.
import {panelAxes} from './panel.mjs';
import {rides} from './pieces/rail-rules.mjs';

const width=1.32, cut=14;
const edge=y=>Math.max(0,cut-y,y-256+cut);
function contains(x,y) {
  return y>=0 && y<256 && x>=edge(y) && x<256-edge(y);
}
function cabinet(ride,yaw,id='rail-'+ride.slug) {
  const a=yaw*Math.PI/180;
  const face=Object.freeze({
    id, label:ride.title, x:13.34*Math.sin(a), y:3.34, z:13.34*Math.cos(a),
    yaw,pitch:13.6,w:width,h:width,cols:256,rows:256,contains,
  });
  return Object.freeze({ride,face});
}
export const cabinets=Object.freeze(rides.map((ride,i)=>cabinet(ride,-152.3+(rides.length-i)*6.8)));
// Two adjacent faces on the other side of COP, each with its own driver.
export const driftCabinets=Object.freeze([0xff5033,0x22deff].map((tint,side)=>
  cabinet({title:'Drift Carts P'+(side+1),slug:'drift-carts',side,tint},-159.9-side*6.8,'drift-carts-'+(side+1))));
export const allCabinets=Object.freeze([...cabinets,...driftCabinets]);
export const cabinetAt=id=>allCabinets.find(c=>'panel:'+c.face.id===id);
export const cabinetFor=slug=>cabinets.find(c=>c.ride.slug===slug);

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
  for (const {ride,face} of allCabinets) {
    const at=project(face);
    const ring=(size,z)=>rim.map(a=>at(...a,size,z));
    const lip=ring(0,0),band=ring(.042,-.008),outer=ring(.106,.017),back=ring(.106,.16);
    for (let i=0;i<8;i++) {
      const j=(i+1)%8;
      const strip=(a,b,c)=>quad(a[i],a[j],b[j],b[i],c);
      strip(lip,band,i%2 ? ride.tint : 0x15142a);
      strip(band,outer,i===0 ? 0x827990 : i===4 ? 0x221f39 : 0x423b55);
      strip(outer,back,0x201d32);
    }
  }
}
