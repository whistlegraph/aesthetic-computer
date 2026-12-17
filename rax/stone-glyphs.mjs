// Two small Whistlegraphs, redrawn for chisel-width lines.
// Butterfly Cosplayer (whistlegraph.org/imab), after the traced score in
// aesel/media/whistlegraph/examples/imab.whistlegraph.
const butterfly = [
  [71,225,62,268,48,267,22,252,6,228,1,198,3,170,16,152,51,144],
  [51,144,28,126,12,98,8,78,16,60,45,52,77,62,102,86],
  [102,86,105,41,99,1,141,5,143,88,102,86],
  [143,88,170,74,203,67,230,78,240,109,234,135,214,151,185,154],
  [185,154,211,181,224,219,219,245,199,264,168,270,145,254,133,220],
  [133,220,125,276,125,311,117,340,74,340,79,269,71,225,133,220],
  [102,86,91,134,88,172,71,225],
  [143,88,137,132,133,220],
  [53,86,74,100,96,122],
  [138,134,161,121,181,102],
  [106,226,100,277,92,337],
  [115,20,115,26], [129,21,129,27],
  [113,45,121,53,132,43],
];

// Lately When I Fly (whistlegraph.org/l8ly), from the pen drawing in
// system/public/whistlegraph.org/glyphs/l8ly.jpg.
const flight = [
  [144,152,154,168,170,150],
  [140,208,116,205,101,199,99,192,103,184,115,177,136,171,178,168,197,170,208,180,207,189,198,198,180,204],
  [148,190,141,203,140,216,145,224,153,222,165,211,178,191],
  [126,186,126,189], [193,181,193,184],
  [126,207,126,237], [181,207,181,233],
  [124,210,115,226,113,241,118,257,109,274],
  [119,257,121,275], [119,257,131,268],
  [183,208,197,221,202,234,200,249,189,261],
  [200,249,195,269], [200,249,206,266],
  [83,257,111,244,140,239,172,235,190,229,204,219],
  [123,292,142,269,156,258,168,254,175,256,174,262,160,275,173,272,181,277,181,284,177,289,123,292],
  [60,207,84,197], [69,187,81,185],
];

function trace(lines,cx,cy,span) {
  return lines.map(path=>{
    const points=[];
    for (let i=0;i<path.length;i+=2) points.push([(path[i]-cx)/span,(cy-path[i+1])/span]);
    return points;
  });
}
export const IMAB = trace(butterfly,120,170,340);
export const L8LY = trace(flight,134,221,149);

// The pads pair fragments of the two drawings. Each pair reads as one sign.
export function padGlyph(i) {
  const parts = [IMAB[i%11], L8LY[(5*i+1)%L8LY.length]];
  const points=parts.flat(), xs=points.map(p=>p[0]), ys=points.map(p=>p[1]);
  const left=Math.min(...xs),bottom=Math.min(...ys);
  const w=Math.max(...xs)-left,h=Math.max(...ys)-bottom, scale=Math.max(.32,w,h);
  return parts.map(line=>line.map(([x,y])=>[(x-left-w/2)/scale,(y-bottom-h/2)/scale]));
}

// Continuous ribbons, with a dark cut under the lighter inlay. Short spans
// also let the strokes follow the curvature of the rolling ball.
export function engrave(quad,project,paths,ink,shade,curved=false) {
  for (const [width,layer,color] of [[.033,0,shade],[.017,1,ink]]) {
    for (const path of paths) {
      let prev;
      for (let i=0;i<path.length;i++) {
        const [x,y]=path[i], a=path[Math.max(0,i-1)], b=path[Math.min(path.length-1,i+1)];
        const dx=b[0]-a[0], dy=b[1]-a[1], scale=width/(Math.hypot(dx,dy)||1);
        const cap=i===0 ? -1 : i===path.length-1 ? 1 : 0;
        const edge=[-1,1].map(side=>[x+scale*(cap*dx-side*dy),y+scale*(cap*dy+side*dx)]);
        if (prev) {
          const count=curved ? Math.ceil(Math.hypot(x-a[0],y-a[1])/.085) : 1;
          const cross = t=>edge.map(([u,v],j)=>project(prev[j][0]*(1-t)+u*t,prev[j][1]*(1-t)+v*t,layer));
          let pair=cross(0);
          for (let k=1;k<=count;k++) {
            const next=cross(k/count);
            quad(pair[0],pair[1],next[1],next[0],color);
            pair=next;
          }
        }
        prev=edge;
      }
    }
  }
}
