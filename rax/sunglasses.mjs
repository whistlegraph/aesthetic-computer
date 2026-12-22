// A single purchase unlocks the full set. A saved 'off' still owns it.
export const SUNGLASSES_COST = 16;
export const lenses = Object.freeze([
  { name:'rose',   ink:0x9e2857, opacity:.26, color:0xff5594 },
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

// Shared stepped frames on a 44 by 13 grid. The tabletop model and the
// player's face use the same bridge, bevels and two little reflections.
export function drawSunglasses(rect, lens) {
  const rim = 0x151325, edge = 0x494661;
  rect(-22,4,44,2,rim,0);
  rect(-4,2,8,2,rim,0);
  for (const side of [-1,1]) {
    const bar = (x,y,w,h,color,layer=0) => rect(side<0 ? -x-w : x,y,w,h,color,layer);
    bar(2,-1,18,5,rim);
    bar(3,-4,16,3,rim);
    bar(5,-6,12,2,rim);
    bar(3,5,16,1,edge,1);
    bar(20,4,1,1,0xffe196,1);
    bar(4,-1,14,5,lens.color,1);
    bar(5,-3,12,2,lens.color,1);
    bar(6,-4,10,1,lens.ink,1);
    const x = side<0 ? 13 : 6;
    bar(x,2,3,1,0xfff8e8,2);
    bar(x-side*2,0,2,2,0xfff8e8,2);
  }
}

export function sunglassesOnFace(rect, lens, box) {
  if (!lens?.opacity) return;
  drawSunglasses((x,y,w,h,ink,layer)=>rect(x*.01,1.625+y*.01,.2+layer*.002,w*.01,h*.01,ink),lens);
  if (box) for (const s of [-1,1]) {
    box(s*.21,1.674,.076,.018,.022,.248,0x151325,0x29283b,0x494661);
    box(s*.21,1.65,-.052,.018,.048,.022,0x151325);
  }
}
