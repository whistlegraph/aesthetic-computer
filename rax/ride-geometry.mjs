import {BIKE} from './bike.mjs';

export const HINGE = {y:.02,z:-.64};
export function cabinGeometry(box, body, part, trim, side, top) {
  if (part==='lid') {
      const glass = 0x9fd8ff;
      for (const x of [-0.34, 0.34]) for (const z of [-0.62, 0.62]) box(x, 0.92 - HINGE.y, z - HINGE.z, 0.05, 1.82, 0.05, trim, trim); // the cabin's posts
      box(0, 1.85 - HINGE.y, -HINGE.z, 0.74, 0.06, 1.3, body, side); // its roof
      box(0, 1.05 - HINGE.y, 0.64 - HINGE.z, 0.66, 0.03, 0.02, glass, glass, glass); // the windscreen's rail
    return;
  }
      const dark = 0x1d2230, keel = -BIKE.seat;
      box(0, keel + 0.22, 0, 0.62, 0.3, 1.9, body, side, top); // the body
      box(0, keel + 0.42, 0.98, 0.5, 0.5, 0.26, body, side); // the nose
      box(0, keel + 0.4, -0.98, 0.56, 0.42, 0.3, trim, trim); // the tail
      box(0, keel + 0.5, 1.12, 0.3, 0.12, 0.04, 0xfff1b0, 0xfff1b0, 0xfff1b0); // the lamp
      for (const z of [-0.78, 0.78]) { // the wheels, hovering, a glow under each
        box(0, keel + 0.08, z, 0.16, 0.52, 0.52, dark, dark, 0x3a4256);
        box(0, keel - 0.2, z, 0.14, 0.02, 0.4, 0x7ff6ff, 0x7ff6ff, 0x7ff6ff);
      }
      box(0, 0.02, -0.2, 0.42, 0.1, 0.5, 0x2b2f3d, 0x2b2f3d); // the seat
  const y0=keel+.4, y1=.62;
  for(const side of [-1,1]) box(side*.31,(y0+y1)/2,0,.03,y1-y0,1.2,trim,trim);
}
export function rowboatGeometry({quad,box}) {
    const rim=[[-0.38,-0.54],[0,-0.92],[0.38,-0.54],[0.38,0.53],[0,0.92],[-0.38,0.53]];
    for (let i=0;i<rim.length;i++) {
      const [x,z]=rim[i],[xx,zz]=rim[(i+1)%rim.length];
      quad([x,0.25,z],[xx,0.25,zz],[xx*0.62,-0.11,zz*0.8],[x*0.62,-0.11,z*0.8],i%2?0xe0904b:0xb66a3e);
    }
    box(0,0.03,0,0.53,0.08,1.22,0x5b4235);
    for (const z of [-0.34,0.32]) box(0,0.17,z,0.71,0.07,0.16,0xe6c18c);
}

export function rideSource(type) {
  const rows=['; '+(type==='rowboat'?'Rowboat':'Cabin hoverbike')];
  const write=(ink,op,values)=>{
    rows.push('(ink '+[(ink>>16)&255,(ink>>8)&255,ink&255].join(' ')+')');
    rows.push('('+op+' '+values.map(v=>Number(v.toFixed(4))).join(' ')+')');
  };
  const box=(x,y,z,w,h,d,ink)=>write(ink,'slab',[x-w/2,y-h/2,z-d/2,x+w/2,y+h/2,z+d/2]);
  if(type==='rowboat') rowboatGeometry({box,quad:(a,b,c,d,ink)=>write(ink,'quad',[...a,...b,...c,...d])});
  else {
    cabinGeometry(box,0x527a9a,'hull',0x2d4355,0x42627b,0x5a86a9);
    cabinGeometry((x,y,z,...rest)=>box(x,y+HINGE.y,z+HINGE.z,...rest),0x527a9a,'lid',0x2d4355,0x42627b,0x5a86a9);
  }
  return rows.join('\n');
}
