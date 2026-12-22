// A single purchase unlocks the full set. A saved 'off' still owns it.
export const SUNGLASSES_COST = 16;
export const lenses = Object.freeze([
  { name:'rose',   ink:0x9e2857, opacity:.26, color:0xff5594, translucent:true },
  { name:'dark',   ink:0x101421, opacity:.42, color:0x39425b },
  { name:'blue',   ink:0x174b99, opacity:.28, color:0x369dff },
  { name:'yellow', ink:0xc9a51b, opacity:.23, color:0xffde39 },
  { name:'orange', ink:0xc65b14, opacity:.27, color:0xff842f },
].map(Object.freeze));
const clear = Object.freeze({name:'off', opacity:0});
const cycle = [clear, ...lenses];
export const lensFor = name => cycle.find(lens => lens.name === name);

// The bowl command never buys anything. The server checks the saved set
// before changing the lens worn by the body and seen by the local camera.
export function bowlSunglasses(text, current = 'off') {
  const match = /^\/(?:shades|sunglasses)(?:\s+(.*))?$/i.exec(text.trim());
  if (!match) return null;
  const worn = lensFor(current) || clear;
  const lens = match[1] ? lensFor(match[1].toLowerCase()) : cycle[(cycle.indexOf(worn)+1) % cycle.length];
  return lens
    ? {lens, message:'Sunglasses: '+lens.name}
    : {lens:worn, message:'/shades rose, dark, blue, yellow, orange or off'};
}

// Mark only the pane, after the eyes it covers. Both world and HUD
// shaders read coverage in eighths from the red channel.
export function paneRect({rect,inkOffset,inkSince}) {
  return (x,y,z,w,h,color,coverage)=>{
    const from=coverage && inkOffset();
    rect(x,y,z,w,h,color);
    if (!coverage) return;
    const vertices=inkSince(from);
    for(let i=3;i<vertices.length;i+=6) vertices[i]+=2*(1+coverage);
  };
}

// Shared stepped frames on a 44 by 12 grid. The tabletop model and the
// player's face use the same bridge, bevels and two little reflections.
export function drawSunglasses(rect, lens) {
  const rim = 0x151325, edge = 0x494661;
  rect(-22,4,44,2,rim,0);
  rect(-4,2,8,2,rim,0);
  for (const side of [-1,1]) {
    const bar = (x,y,w,h,color,layer=0,coverage) => rect(side<0 ? -x-w : x,y,w,h,color,layer,coverage);
    // Leave an actual opening in the rim. A pane over a dark backing
    // would still hide the pupils, even if it were perfectly clear.
    bar(2,-1,2,5,rim);
    bar(18,-1,2,5,rim);
    bar(3,-3,2,2,rim);
    bar(17,-3,2,2,rim);
    bar(3,-4,3,1,rim);
    bar(16,-4,3,1,rim);
    bar(5,-6,12,2,rim);
    bar(3,5,16,1,edge,1);
    bar(20,4,1,1,0xffe196,1);
    const coverage=lens.translucent ? 3 : 0;
    bar(4,-1,14,5,lens.color,1,coverage);
    bar(5,-3,12,2,lens.color,1,coverage);
    bar(6,-4,10,1,lens.ink,1,lens.translucent ? 5 : 0);
    const x = lens.translucent ? 14 : side<0 ? 13 : 6;
    bar(x,2,3,1,0xfff8e8,2);
    bar(lens.translucent ? x+2 : x-side*2,0,2,2,0xfff8e8,2);
  }
}

export function sunglassesOnFace(rect, lens, box) {
  if (!lens?.opacity) return;
  drawSunglasses((x,y,w,h,ink,layer,coverage)=>rect(x*.01,1.625+y*.01,.2+layer*.002,w*.01,h*.01,ink,coverage),lens);
  if (box) for (const s of [-1,1]) {
    box(s*.21,1.674,.076,.018,.022,.248,0x151325,0x29283b,0x494661);
    box(s*.21,1.65,-.052,.018,.048,.022,0x151325);
  }
}
