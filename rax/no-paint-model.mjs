import {panelAxes} from './panel.mjs';
import {glyphs,ascent} from './chunky-font.mjs';
import {paintPads,paintScreen as face} from './no-paint.mjs';

const {across,up,through}=panelAxes(face);
const center=[face.x,face.y,face.z];
const ink=0x20172e, white=0xfffaeb;
const glass=(size,d)=>[[-1,1],[1,1],[1,-1],[-1,-1]].map(([x,y])=>
  center.map((v,i)=>v+size*(up[i]*y-across[i]*x)/2+d*through[i]));
function strip(quad,a,b,color) {
  for (let i=0;i<a.length;i++) {
    const j=(i+1)%a.length;
    quad(a[i],a[j],b[j],b[i],color);
  }
}

export function paintGlass(tri,texture) {
  const [a,b,c,d]=glass(face.w,0);
  const l=.5/256,r=1-l;
  tri(a,b,c,0xffffff,{texture,uv:[[l,l],[r,l],[r,r]]});
  tri(a,c,d,0xffffff,{texture,uv:[[l,l],[r,r],[l,r]]});
}
export function paintCase({quad}) {
  const lip=glass(face.w+.06,-.012), rim=glass(face.w+.18,-.012);
  const edge=glass(face.w+.26,.03);
  strip(quad,glass(face.w,0),lip,ink);
  strip(quad,lip,rim,white);
  strip(quad,rim,edge,0x504260);
  strip(quad,edge,glass(face.w+.26,.72),ink);
}

// A thin base on the skateable floor, with a separate travelling cap.
// The chamfer at each corner matches the footprint used for landing.
function button(pad) {
  const {through,across}=panelAxes(pad);
  const at=(x,z,h)=>[pad.x-x*across[0]-z*through[0],h,pad.z-x*across[2]-z*through[2]];
  const cap=(inset,h)=>{
    const w=pad.w/2-inset, d=pad.d/2-inset, c=.12-inset*.45;
    return [[-w+c,-d],[w-c,-d],[w,-d+c],[w,d-c],[w-c,d],[-w+c,d],[-w,d-c],[-w,-d+c]]
      .map(([x,z])=>at(x,z,h));
  };
  return {
    base({quad}) {
      const bottom=cap(-.04,.006),edge=cap(-.025,.027);
      strip(quad,bottom,edge,ink);
      strip(quad,edge,cap(.05,.027),0x483e57);
    },
    top({quad,tri},color) {
      const rim=cap(0,pad.y-.018), face=cap(.047,pad.y);
      strip(quad,cap(0,.02),rim,0x30233d);
      strip(quad,rim,face,white);
      strip(quad,face,cap(.081,pad.y),white);
      const inner=cap(.081,pad.y);
      for(let i=1;i<inner.length-1;i++) tri(inner[0],inner[i],inner[i+1],color);
      // Chunky's rows are stretched along the viewing direction. Join runs
      // of ink so each stroke can be drawn as a single quad.
      const type=Array.from(pad.text,c=>glyphs[c]);
      const width=type.reduce((n,g)=>n+g[4],-1);
      const sx=Math.min(.098,1.26/width), sz=.102, y=pad.y+.004;
      let start=-width/2;
      for (const [w,h,dx,dy,advance,bits] of type) {
        for(let j=0;j<h;j++) for(let i=0;i<w;) {
          if (!(bits[j]&(128>>i))) { i++; continue; }
          const a=(start+dx+i)*sx;
          while(i<w && bits[j]&(128>>i)) i++;
          const b=(start+dx+i)*sx, z=(j+ascent-dy-h-3.5)*sz;
          quad(at(a,z,y),at(b,z,y),at(b,z+sz,y),at(a,z+sz,y),white);
        }
        start+=advance;
      }
    },
  };
}

export function paintPadsModel(model,screen) {
  let pads;
  return (draw,panel,disabled)=>{
    pads??=paintPads.map(pad=>{
      const part=button(pad);
      const top=color=>screen(model(m=>part.top(m,color)));
      return {pad,base:model(part.base),cap:top(pad.color),lit:top(pad.flash),off:top(0x655f71)};
    });
    for(const {pad,base,cap,lit,off} of pads) {
      const pulse=panel?.pulse, pressed=pulse?.action===pad.action;
      const travel=pressed ? Math.min(1,Math.max(0,(400-pulse.age)/250)) : 0;
      draw(base);
      draw(disabled || panel?.closed ? off : pressed || panel?.aim===pad.action ? lit : cap,0,-.055*travel,0);
    }
  };
}
