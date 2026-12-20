// Each player buys Pop once with banked bops. It is never a checkout SKU.
export const POP_COST = 8;

// Strawberry swirl, shared by the shop and the corner of a player's mouth.
const candy = [
  '   ppppp   ',
  '  phhhwwp  ',
  ' phwwwppwp ',
  ' phwpppwpd ',
  'ppwpwwpwpdp',
  'pwwpwpwwpdp',
  'pwpwppppwdp',
  ' ppwwwwwpd ',
  ' pppppppdd ',
  '  ppppddd  ',
  '   ddddd   ',
];
const inks = {p:0xff387b, h:0xffc4df, w:0xfff7da, d:0xb41157};
export function drawPop(pixel) {
  for(let i=0;i<8;i++) pixel(5-Math.floor(i/2),10+i,2,1,0xfff7da);
  candy.forEach((row,y)=>{
    for(const m of row.matchAll(/([a-z])\1*/g)) pixel(m.index,y,m[0].length,1,inks[m[1]]);
  });
}

export function popOnFace(rect) {
  // The stick starts at the lips and points out and down to the side.
  drawPop((x,y,w,h,color)=>rect(.018+x*.014,1.51+(y-17)*.012,
    y>=11?.197:.199,w*.014,h*.012,color));
}
