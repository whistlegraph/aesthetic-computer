// The deck is the multiplayer coordinate frame. The bowl sails a great
// circle, so a reconnect or another observer gets the same position.
export const SHIP_SEA = Object.freeze({water:true, level:-3.1, bottom:-72});
const epoch = Date.UTC(2026,11,13)/1000, speed = 1.8, radius = 6371000;
export function voyage(seconds) {
  const distance=(seconds-epoch)*speed, angle=(distance/radius)%(2*Math.PI);
  const latitude=Math.asin(.5*Math.sin(angle));
  return {latitude:latitude*180/Math.PI, longitude:Math.atan2(Math.sqrt(.75)*Math.sin(angle),Math.cos(angle))*180/Math.PI,
    heading:Math.atan2(Math.sqrt(.75),.5*Math.cos(angle))*180/Math.PI, speed,
    offset:distance%(20*Math.PI), crestOffset:distance%32, ...adrift(seconds-epoch)};
}
// 🌊 A raft has no keel (2026-12-12, @jeffrey: "wave dynamics … compass heading … drift … spin in the bowl itself … with the skybox"). It turns slowly as the swell takes it, slips to either side of its course and rides up and down on the sea. All of it is the clock's alone, so every eye in the room sees the same turn.
// `spin`: the deck's +z, in degrees clockwise from the course. `drift`: metres off the course's own line, across it and along it. `heave`: metres the sea stands above its level against the tub.
function adrift(t) {
  return {spin:(t*.3+16*Math.sin(t/97)+7*Math.sin(t/41+1.3))%360,
    drift:[7*Math.sin(t/53)+3*Math.sin(t/23+.7), 4*Math.sin(t/71+2)],
    heave:.16*Math.sin(t*.62)+.07*Math.sin(t*1.07+1)};
}
const RAD=Math.PI/180;
// The compass bearing of the deck's +z, 0 to 360.
export const bowBearing = course => ((course.heading+course.spin)%360+360)%360;
// A direction in the world (the sun's, the moon's), as the turned deck sees it. `skyYaw` is the same turn for a drawn dome (project.mjs draw: radians).
export const skyYaw = course => -bowBearing(course)*RAD;
export function fromDeck(course, v) {
  const yaw=skyYaw(course), c=Math.cos(yaw), n=Math.sin(yaw);
  return {...v, x:v.x*c+v.z*n, z:v.z*c-v.x*n};
}
// Where the sea's own squares fall round the deck: the crests' mesh is laid in the water's frame (its +z the course), 160 m wide and repeating every 32 m along. `eye` is the eye on the deck; `water` is that eye in the water's frame, for the wave shader.
export function seaFrame(course, eye) {
  const s=course.spin*RAD, c=Math.cos(s), n=Math.sin(s), [dx,dz]=[course.drift[0], course.crestOffset+course.drift[1]];
  const wx=dx+eye.x*c+eye.z*n, wz=dz-eye.x*n+eye.z*c;
  const onDeck=(x,z)=>[(x-dx)*c-(z-dz)*n, (x-dx)*n+(z-dz)*c];
  const tx=Math.round(wx/160)*160, tz=Math.floor(wz/32)*32;
  return {yaw:-s, water:[wx, wz+course.offset-course.crestOffset], tiles:[tx-160,tx,tx+160].map(x=>onDeck(x,tz))};
}

// 🛟 The bowl is its own raft (2026-12-12, @jeffrey: "can we remove the boat elements … i just wanted the raxbowl in water … like it itself was a raft"). There is no hull, bridge or mast: the bowl's outside runs on down from the walkway as a round tub that sits in the sea, and a stair on the port side comes up out of the water to the walkway.
const TURN=Math.PI*2, at=(angle,r)=>[Math.sin(angle)*r,Math.cos(angle)*r]; // (the rim's own angle: 0 north (+z), a quarter turn east)
// The tub's cross-section from the walkway's outer edge down and in to the keel: [radius, height, colour of the band below].
const tub=[[16.4,3.88,0x6d6a68],[16.25,2.3,0x625f5e],[15.5,.4,0x595757],[14.1,-1.5,0x4d4c4e],[13.3,-2.75,0xb65946],[12.6,-3.45,0x3d3f45],[10.4,-4.7,0x34363c],[0,-5.1,0]];
const parts=[];
function plate(x,z,w,d,lo,hi,color,top=color,drawn=true) {
  parts.push({type:'box',ship:true,xMin:x-w/2,xMax:x+w/2,zMin:z-d/2,zMax:z+d/2,yMin:lo,yMax:hi,color,top,drawn});
}
// What a swimmer meets under the bowl: square posts shoulder to shoulder on the tub's circle at the waterline (a ring cannot be one box), not drawn.
const posts=96, wall=13.1, side=wall*Math.sin(Math.PI/posts)*2+.06;
for(let k=0;k<posts;k++) { const [x,z]=at(k*TURN/posts,wall); plate(x,z,side,side,-5.2,-.4,0,0,false); }
// The stair: thirty treads along the port side from under the water up to the walkway's edge.
const treads=30, run=.43, rise=(3.88+4.2)/(treads-1);
for(let k=0;k<treads;k++) plate(-17,-(treads-1-k)*run,1.2,run+.05,-4.2+(k-1)*rise,-4.2+k*rise,0x707b79,0x8b9591);
export const shipBoxes=Object.freeze(parts.flatMap(b=>[b,{...b,yMin:b.yMax-.03,platform:true}]));
export function paintShip({box,quad}) {
  for(const b of parts) if(b.drawn) box((b.xMin+b.xMax)/2,(b.yMin+b.yMax)/2,(b.zMin+b.zMax)/2,
    b.xMax-b.xMin,b.yMax-b.yMin,b.zMax-b.zMin,b.color,b.color,b.top);
  if(!quad) return;
  const sides=64;
  for(let band=0;band+1<tub.length;band++) {
    const [r0,y0,color]=tub[band], [r1,y1]=tub[band+1];
    for(let k=0;k<sides;k++) {
      const a=k*TURN/sides, b=(k+1)*TURN/sides, [ax,az]=at(a,r0), [bx,bz]=at(b,r0), [cx,cz]=at(a,r1), [dx,dz]=at(b,r1);
      quad([ax,y0,az],[cx,y1,cz],[dx,y1,dz],[bx,y0,bz],k%2?color:color+0x050505); // (seen from outside)
    }
  }
}

// Tiled wave crests for the mirror and renderers without the per-pixel water
// pass. The mesh repeats every 32 metres, with a finer patch near the deck.
export function paintSea({quad}) {
  const level=SHIP_SEA.level;
  for(let x=-8;x<8;x++) for(let z=-8;z<8;z++) {
    const a=x*240,b=z*240;
    quad([a,level,b],[a,level,b+240],[a+240,level,b+240],[a+240,level,b],0x235963);
  }
}
export function paintCrests({quad}) {
  let seed=17;
  const random=()=>((seed=Math.imul(1664525,seed)+1013904223>>>0)/4294967296);
  for(let k=0;k<350;k++) {
    const x=random()*160-80,z=random()*32,h=SHIP_SEA.level+.035,w=.3+random()*1.8;
    for(let repeat=-3;repeat<=3;repeat++) {
      const at=z+32*repeat;
      quad([x,h,at],[x+w*.43,h,at+.12],[x+w,h,at+.08],[x+w*.4,h,at+.035],k%4?0x447982:0x87aead);
    }
  }
}
