// The deck is the multiplayer coordinate frame. The ship sails a great
// circle, so a reconnect or another observer gets the same position.
export const SHIP_SEA = Object.freeze({water:true, level:-3.1, bottom:-72});
const epoch = Date.UTC(2026,11,13)/1000, speed = 1.8, radius = 6371000;
export function voyage(seconds) {
  const distance=(seconds-epoch)*speed, angle=(distance/radius)%(2*Math.PI);
  const latitude=Math.asin(.5*Math.sin(angle));
  return {latitude:latitude*180/Math.PI, longitude:Math.atan2(Math.sqrt(.75)*Math.sin(angle),Math.cos(angle))*180/Math.PI,
    heading:Math.atan2(Math.sqrt(.75),.5*Math.cos(angle))*180/Math.PI, speed,
    offset:distance%(20*Math.PI), crestOffset:distance%32};
}

// The cross sections taper from a broad stern to a pointed bow. Each solid
// doubles as the source of the corresponding painted plate.
const parts=[];
function plate(x,z,w,d,lo,hi,color,top=color) {
  parts.push({type:'box',ship:true,xMin:x-w/2,xMax:x+w/2,zMin:z-d/2,zMax:z+d/2,yMin:lo,yMax:hi,color,top});
}
for (const [stern,bow,beam] of [[-40,-37,5],[-37,-32,8],[-32,-24,11],[-24,-18,14],[-18,13,16.5],[13,18,15],[18,22,12],[22,26,9],[26,30,6],[30,33,3],[33,35,1]]) {
  const z=(stern+bow)/2, length=bow-stern;
  plate(0,z,beam*1.3,length,-5.4,-3.3,0x533b42);
  plate(0,z,beam*1.8,length,-3.3,-2.6,0xb65946);
  plate(0,z,beam*2,length,-2.6,-.63,0x253e50,0xa88c65);
  for(const side of [-1,1]) plate(side*(beam-.04),z,.08,length,-1.16,-.99,0xdcd4b6);
}
plate(0,-32,9,8,-.63,4.08,0x52636a);
plate(0,-31,8,5,4.1,6.7,0xe2d9bc);
plate(0,-31,8.2,5.2,6.7,6.85,0x344d5c);
for(let x=-3;x<=3;x+=1.5) plate(x,-28.46,1.15,.08,5.36,6.21,0x315764);
plate(0,-32,1.5,1.4,6.85,8.55,0xaa5344);
plate(0,-32,1.6,1.5,8.55,8.84,0x263c4b);
plate(0,26,.2,.2,-.63,6,0xe8dec2);
plate(0,26,3.7,.14,4.7,4.85,0xd3cab2);
// Port-side boarding steps reach below the waterline.
for (let k=0;k<13;k++) plate(-17.05,-6+k*.43,1.2,.48,-4.2,-3.99+k*.28,0x707b79);
export const shipBoxes=Object.freeze(parts.flatMap(b=>[b,{...b,yMin:b.yMax-.03,platform:true}]));
export function paintShip({box}) {
  for(const b of parts) box((b.xMin+b.xMax)/2,(b.yMin+b.yMax)/2,(b.zMin+b.zMax)/2,
    b.xMax-b.xMin,b.yMax-b.yMin,b.zMax-b.zMin,b.color,b.color,b.top);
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
