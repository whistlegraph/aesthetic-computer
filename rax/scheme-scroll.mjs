import {hintSpans,drawSpans,spanWidth} from './highlight.mjs';
// The scroll uses the normal AC font, with six pixels of advance per letter.
const ICONS_PER_ROW = 8;
const ICON_ADVANCE = 11;

export function schemeScore(kills, goal) {
  const first = Math.floor(Math.min(kills, goal - 1) / ICONS_PER_ROW) * ICONS_PER_ROW;
  return { count: Math.min(ICONS_PER_ROW, goal - first), crossed: kills - first };
}

export function schemeScrollLayout(title, rows, score, width, height, hud, obstacles) {
  const label = Math.max(...rows.map(([name]) => name.length)) * 6;
  const value = Math.max(...rows.map(([,text],i) => text.length * 6 + (i===0 ? score.count * ICON_ADVANCE + 2 : 0)));
  const cols = Math.max(title.length * 6 + 14, label + value + 17);
  const lines = rows.length * 9 + 20, unit = hud.unit;
  const w = cols * unit, h = lines * unit, gap = 2 * unit;
  const x = hud.safeX;
  if (x + w > width) return null;
  let y = hud.safeY;
  const across = obstacles.filter(r => x < r.x + r.w + gap && r.x < x + w + gap).sort((a,b) => a.y-b.y);
  for (const r of across) {
    if (y + h + gap <= r.y) break;
    y = Math.max(y, Math.ceil(r.y + r.h + gap));
  }
  return y + h <= height - hud.safeY ? { x, y, w, h, unit, label } : null;
}

export function drawSchemeScroll({rect, text}, box, width, height, title, rows, score, pulse) {
  const {unit:u, w, h} = box, left = box.x-width/2, top = height/2-box.y;
  const band = (x,y,bw,bh,color,z=0.000004) => rect(left+x,top-y-bh,z,bw,bh,color);
  const edge = 0x704427, shade = 0xba8750, paper = 0xecd296, light = 0xffe8b1;
  band(4*u,2*u,w-8*u,h-4*u,edge);
  band(5*u,3*u,w-10*u,h-6*u,paper,0.000003);
  // Short fibres and rolled ends leave the writing surface clear.
  for (let y=8*u; y<h-7*u; y+=9*u) {
    band(5*u,y,2*u,u,0xd7b77b,0.000002);
    band(w-7*u,y+u,2*u,u,0xd7b77b,0.000002);
  }
  for (const y of [0,h-5*u]) {
    band(u,y,w-2*u,5*u,edge,0.000002);
    band(0,y+u,w,3*u,shade,0.000001);
    band(2*u,y+u,w-4*u,u,light,0);
    band(3*u,y+2*u,u,2*u,edge,0);
    band(w-4*u,y+2*u,u,2*u,edge,0);
  }
  const write = (s,x,y,color) => {
    const center = left + (x+s.length*3)*u;
    text(s,center+u,y-u,0.000001,u,0xc4a36c,true);
    text(s,center,y,0,u,color,true);
  };
  write(title,7,top-6*u,0x46301f);
  if (pulse) band(5*u,14*u,w-10*u,10*u,light,0.000002);
  rows.forEach(([name,value,ink],i) => {
    const baseline = 16+9*i, y = top-baseline*u;
    write(name,7,y,ink);
    let x=10+box.label;
    if (i===0) {
      for (let j=0;j<score.count;j++,x+=ICON_ADVANCE) {
        const done=j<score.crossed, shell=done ? 0xb39360 : 0x374b51;
        const pixel=(dx,dy,w,h,color,z=0.000001)=>band((x+dx)*u,(baseline+dy)*u,w*u,h*u,color,z);
        pixel(0,0,3,1,shell); pixel(6,0,3,1,shell);
        pixel(1,1,1,2,shell); pixel(7,1,1,2,shell);
        pixel(2,2,5,2,shell); pixel(3,4,3,1,shell);
        if (done) for (let k=0;k<7;k++) {
          pixel(1+k,k-1,1,1,0x8b2e35,0);
          pixel(7-k,k-1,1,1,0x8b2e35,0);
        }
      }
      x+=2;
    }
    if (name==='Retry' && value.includes('[Y]')) {
      const spans=hintSpans(value,0x302820);
      drawSpans({rect,text},spans,left+x*u+spanWidth(spans,u)/2,y,u,{shadow:0xc4a36c});
    } else write(value,x,y,i===0 ? 0x624017 : 0x302820);
  });
}
