import { WALK } from './bowl-walk.mjs';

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
const RAD=Math.PI/180;
export const SEA_PERIOD = 60;
export const WASH_AT = 10;
export function tide(seconds) {
  const t = seconds - epoch, cycle = Math.floor(t / SEA_PERIOD);
  return { cycle, age: t - cycle * SEA_PERIOD };
}

// Steady-state response of a damped floating body to two crossing swells.
// Average the slope across the waterline beam. Long swells lift the whole
// tub, short ones partly cancel. No integration history is needed on join.
const swells = [[.53, 11, .28], [.28, 7.3, 1.96]].map(([height,period,bearing]) => {
  const w=2*Math.PI/period, k=w*w/9.81, beam=k*13.1;
  const response = natural => {
    const r=w/natural, spring=1-r*r, damping=1.3*r;
    return [height/Math.hypot(spring,damping), Math.atan2(damping,spring)];
  };
  return {w, k, x:Math.sin(bearing), z:Math.cos(bearing), heave:response(1.45),
    tilt:response(1.05), spread:Math.sin(beam)/beam};
});
function adrift(t) {
  const spin=(t*.36+16*Math.sin(t/97)+7*Math.sin(t/41+1.3))%360;
  const drift=[7*Math.sin(t/53)+3*Math.sin(t/23+.7),4*Math.sin(t/71+2)];
  let lift=0, sx=0, sz=0;
  for (const {w,k,x,z,heave,tilt,spread} of swells) {
    const phase=w*t+k*(x*drift[0]+z*(t*speed+drift[1]));
    lift+=heave[0]*Math.cos(phase-heave[1])*spread;
    const slope=-k*tilt[0]*Math.sin(phase-tilt[1])*spread;
    sx+=x*slope; sz+=z*slope;
  }
  const wash=tide(t+epoch);
  // The approaching crest raises the bow, then the shipped water weighs
  // down that side. The hull settles with a damped return swing.
  const hit=wash.age-5, rise=Math.exp(-hit*hit/2.8);
  const ring=hit>0 ? Math.sin(hit*1.55)*Math.exp(-hit*.38) : 0;
  const load=Math.max(0,Math.min(1,(hit-1)/3,(16-hit)/11));
  sz+=.105*rise-.12*ring;
  lift+=.87*rise-.52*ring-.32*load;
  const pitch=Math.atan(sz), roll=-Math.atan(sx), yaw=-spin*RAD;
  const c=Math.cos(yaw), s=Math.sin(yaw), cp=Math.cos(pitch), sp=Math.sin(pitch), cr=Math.cos(roll), sr=Math.sin(roll);
  // Columns of the sea-to-deck rotation, in the renderer's Y-X-Z order.
  const right=[c*cr+s*sp*sr,cp*sr,-s*cr+c*sp*sr];
  const up=[-c*sr+s*sp*cr,cp*cr,s*sr+c*sp*cr];
  const forward=[s*cp,-sp,c*cp];
  return {spin,drift,heave:-lift,pitch,roll,right,up,forward,wash};
}
export const bowBearing = course => ((course.heading+course.spin)%360+360)%360;
export function fromDeck(course, v) {
  const {right,up,forward}=course, a=-course.heading*RAD, c=Math.cos(a), s=Math.sin(a);
  const x=v.x*c+v.z*s, z=v.z*c-v.x*s;
  const component=i=>right[i]*x+up[i]*v.y+forward[i]*z;
  return {...v,x:component(0),y:component(1),z:component(2)};
}
export function skyFrame(course) {
  const n=fromDeck(course,{x:0,y:0,z:1}), e=fromDeck(course,{x:1,y:0,z:0});
  return {yaw:Math.atan2(n.x,n.z),pitch:-Math.asin(n.y),roll:Math.atan2(e.y,course.up[1])};
}
export function seaLevel({up,heave},x,z) {
  return SHIP_SEA.level+heave-(x*up[0]+z*up[2])/up[1];
}
const smooth = x => {
  const t=Math.min(1,Math.max(0,x));
  return t*t*(3-2*t);
};
// Polar cross section shared by the wave mesh and swimmer buoyancy.
export function breaker(t,a) {
  const crest=WALK.outer+(5-t)*6+3*(1-Math.cos(a))+.45*Math.sin(7*a+t);
  const height=(14.8+.85*Math.cos(19*a+3*t))*(.42+.58*Math.cos(a)**2)*smooth((1.48-Math.abs(a))/.45)*smooth(t/2)*smooth((8-t)/2);
  return {crest,height};
}
export function breakerRise({crest,height},r) {
  const band=(r-crest)/(r<crest?3.7:8.5);
  return height*Math.exp(-band*band)-.4;
}
export function waterSurface(course,x,z) {
  const level=seaLevel(course,x,z), t=course.wash.age;
  if(t>=8) return level;
  const r=Math.hypot(x,z);
  if(r<WALK.outer) return level;
  const a=Math.atan2(x,z)+course.spin*RAD;
  const wave=breaker(t,Math.atan2(Math.sin(a),Math.cos(a)));
  return level+Math.max(0,breakerRise(wave,r));
}
// Outside the rail a drone can keep the horizon level. Rotate its basis
// from deck up toward sea up without changing its compass heading.
export function stabilize(camera,course,weight) {
  const [x,y,z]=course.up;
  const length=Math.hypot(x*weight,1+(y-1)*weight,z*weight);
  const a=x*weight/length, b=(1+(y-1)*weight)/length, c=z*weight/length;
  for(const key of ['right','up','forward']) {
    const [u,v,w]=camera[key], dot=a*u+c*w, k=v-dot/(1+b);
    camera[key]=[u+a*k,b*v-dot,w+c*k];
  }
}
export function seaFrame(course,eye) {
  const {right,up,forward,drift,crestOffset}=course;
  const vector=([x,y,z])=>[right,up,forward].map(axis=>axis[0]*x+axis[1]*y+axis[2]*z);
  const level=SHIP_SEA.level+course.heave;
  const [ex,ey,ez]=vector([eye.x,(eye.y ?? 0)-level,eye.z]);
  const wx=ex+drift[0], wz=ez+drift[1]+crestOffset;
  const tx=Math.round(wx/160)*160, tz=Math.floor(wz/32)*32;
  const point=(x,z)=>[0,1,2].map(i=>right[i]*x+forward[i]*z+(i===1?level:0));
  const tiles=[tx-160,tx,tx+160].map(x=>point(x-drift[0],tz-drift[1]-crestOffset));
  return {yaw:-course.spin*RAD,vector,water:[wx,wz+course.offset-crestOffset],height:ey,tiles};
}

// 🛟 The bowl is its own raft (2026-12-12, @jeffrey: "can we remove the boat elements … i just wanted the raxbowl in water … like it itself was a raft"). There is no hull, bridge or mast: the bowl's outside runs on down from the walkway as a round tub that sits in the sea. (A stair came up out of the water on the port side until 2026-12-13, @jeffrey: "lets remove the stairs for now": a swimmer leaps out of the sea and flaps up on the wings, basement.mjs LEAP.)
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
  const level=0;
  for(let x=-8;x<8;x++) for(let z=-8;z<8;z++) {
    const a=x*240,b=z*240;
    quad([a,level,b],[a,level,b+240],[a+240,level,b+240],[a+240,level,b],0x235963);
  }
}
export function paintCrests({quad}) {
  let seed=17;
  const random=()=>((seed=Math.imul(1664525,seed)+1013904223>>>0)/4294967296);
  for(let k=0;k<350;k++) {
    const x=random()*160-80,z=random()*32,h=.035,w=.3+random()*1.8;
    for(let repeat=-3;repeat<=3;repeat++) {
      const at=z+32*repeat;
      quad([x,h,at],[x+w*.43,h,at+.12],[x+w,h,at+.08],[x+w*.4,h,at+.035],k%4?0x447982:0x87aead);
    }
  }
}
