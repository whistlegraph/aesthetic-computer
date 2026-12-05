// The scroll uses the normal AC font, with six pixels of advance per letter.
export function schemeScrollLayout(rows, width, height, hud, obstacles) {
  const label = Math.max(...rows.map(([name]) => name.length)) * 6;
  const value = Math.max(...rows.map(([,text]) => text.length)) * 6;
  const cols = label + value + 20, lines = rows.length * 10 + 14;
  const unit = Math.max(1, Math.min(2 * hud.unit, Math.floor((width - 2 * hud.safeX) / cols),
    Math.floor(height * .36 / lines)));
  const w = cols * unit, h = lines * unit, gap = 2 * hud.unit;
  const x = Math.round((width - w) / 2);
  if (x < 0) return null;
  let y = Math.max(hud.safeY, Math.round(height * .12));
  const across = obstacles.filter(r => x < r.x + r.w + gap && r.x < x + w + gap).sort((a,b) => a.y-b.y);
  for (const r of across) {
    if (y + h + gap <= r.y) break;
    y = Math.max(y, Math.ceil(r.y + r.h + gap));
  }
  return y + h <= height - hud.safeY ? { x, y, w, h, unit, label } : null;
}

export function drawSchemeScroll({rect, text}, box, width, height, rows, pulse) {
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
  if (pulse) band(5*u,6*u,w-10*u,10*u,light,0.000002);
  rows.forEach(([name,value,ink],i) => {
    const y = top-(8+10*i)*u;
    const write = (s,x,color) => {
      const center = left + (x+s.length*3)*u;
      text(s,center+u,y-u,0.000001,u,0xc4a36c,true);
      text(s,center,y,0,u,color,true);
    };
    write(name,8,ink);
    write(value,12+box.label,i===0 ? 0x624017 : 0x302820);
  });
}
