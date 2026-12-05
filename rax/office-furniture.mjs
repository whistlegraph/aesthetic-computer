// Furnish the side aisles; the central route connects the door to the rear wall.
export function buildOfficeFurniture(floor, box) {
  const piece = (x,y,z,w,h,d,ink) => box(x,floor+y,z,w,h,d,ink);
  const wood=0xb88c63, legs=0x65676e, shell=0x47585d;
  for (const side of [-1,1]) for (const row of [-3,3]) {
    const x=side*7, z=row;
    piece(x,.76,z,2.8,.12,1.25,wood);
    for (const leg of [-1,1]) piece(x+leg*1.24,.35,z,.12,.70,1.08,legs);
    piece(x,.87,z+.18,.13,.14,.14,legs);
    piece(x,1.12,z+.18,.78,.45,.10,shell);
    piece(x,1.12,z+.116,.68,.33,.016,0x69a79b);
    piece(x,.842,z-.23,.58,.037,.21,0x45515b);
    piece(x,.44,z-1.13,.56,.12,.54,0x385e62);
    piece(x,.22,z-1.13,.15,.38,.15,legs);
    piece(x,.75,z-1.39,.56,.60,.075,0x446e6e);
  }
  for (const x of [-3,-1.9,1.9,3]) {
    piece(x,.76,9.4,.96,1.52,.75,0x787665);
    for (const y of [.28,.77,1.26]) {
      piece(x,y,9.01,.85,.43,.045,0x95917f);
      piece(x,y+.06,8.978,.22,.04,.04,0x434e4f);
    }
  }
}
export function officeFurnitureBoxes(floor) {
  const out=[];
  buildOfficeFurniture(floor,(x,y,z,w,h,d) => {
    out.push({type:'box',office:'furniture',xMin:x-w/2,xMax:x+w/2,yMin:y-h/2,yMax:y+h/2,zMin:z-d/2,zMax:z+d/2});
  });
  return out;
}
