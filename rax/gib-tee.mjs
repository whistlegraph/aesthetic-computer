// The front of an @handle tee: the player's own head, hair and face from the
// HUD portrait, over their name. The shirt on the wall and the print file
// draw the same list of ink cells, so what hangs there is what arrives.
import { gibHandle, drawHandle } from './gib-handle.mjs';
import { gibT } from './gib-t-product.mjs';

const face={x:.1,y:0,side:.8}, name={y:.83,width:.96,unit:.0165};

// Rectangles on a unit square, y down from the collar. `lift` stacks the ink.
export function teeInk(item,picture) {
  const cells=[], n=picture?.width || 0, cell=face.side/n;
  for(let row=0;row<n;row++) for(let col=0;col<n;) {
    const at=i=>{
      const k=(row*n+i)*4;
      return picture.rgba[k+3] ? picture.rgba[k]<<16 | picture.rgba[k+1]<<8 | picture.rgba[k+2] : -1;
    };
    const first=col, ink=at(col++);
    while(col<n && at(col)===ink) col++;
    if(ink>=0) cells.push({x:face.x+first*cell,y:face.y+row*cell,w:(col-first)*cell,h:cell,ink,lift:0});
  }
  const handle=gibHandle({handle:item.handle,colors:item.colors});
  // Whole print pixels, or rounding leaves hairlines inside a letter.
  const dots=gibT.width, unit=Math.floor(dots*Math.min(name.unit,name.width/handle.width))/dots;
  drawHandle((x,y,w,h,ink,outline)=>cells.push({x,y,w,h,ink,lift:outline?0:1}),
    handle,Math.round(dots*(1-unit*handle.width)/2)/dots,Math.round(dots*name.y)/dots,unit);
  return cells;
}

// The shirts worn in rax share one texture, three to a row, so all of them
// use a single layer and its cloth lighting (view.mjs softLayers). A cell is
// one chest wide. Two dots to a portrait pixel and one to a letter's keep the
// print sharp. The cloth around it is the colour of the whole shirt.
export const teeCell=index=>[index%3/3,Math.floor(index/3)/3,1/3];
export function teeCloth(items,picture) {
  const paint=(pixels,w,h)=>{
    const side=Math.floor(w/3);
    const fill=(x,y,cw,ch,ink)=>{
      for(let b=y;b<y+ch;b++) for(let a=x;a<x+cw;a++) {
        const i=4*(b*w+a);
        pixels[i]=ink>>16; pixels[i+1]=ink>>8&255; pixels[i+2]=ink&255; pixels[i+3]=255;
      }
    };
    fill(0,0,w,h,0xffffff);
    for(const [index,item] of items.entries()) {
      const [u,v,size]=teeCell(index), left=Math.round(u*w), top=Math.round(v*h);
      fill(left,top,Math.round((u+size)*w)-left,Math.round((v+size)*h)-top,parseInt(item.hex.slice(1),16));
      const {width:n,rgba}=picture(item), x=left+Math.floor((side-2*n)/2), y=top+8;
      for(let row=0;row<n;row++) for(let col=0;col<n;col++) {
        const i=4*(row*n+col);
        if(rgba[i+3]) fill(x+2*col,y+2*row,2,2,rgba[i]<<16|rgba[i+1]<<8|rgba[i+2]);
      }
      const handle=gibHandle({handle:item.handle,colors:item.colors});
      drawHandle((a,b,cw,ch,ink)=>fill(Math.round(a),Math.round(b),Math.round(cw),Math.round(ch),ink),
        handle,left+Math.floor((side-handle.width)/2),y+2*n+4,1);
    }
  };
  paint.still=true;
  return paint;
}

export function teePrint(item,picture) {
  const canvas=document.createElement('canvas'), n=gibT.width;
  canvas.width=canvas.height=n;
  const c=canvas.getContext('2d'), dot=v=>Math.round(v*n);
  for(const {x,y,w,h,ink} of teeInk(item,picture)) {
    c.fillStyle='#'+ink.toString(16).padStart(6,'0');
    c.fillRect(dot(x),dot(y),dot(x+w)-dot(x),dot(y+h)-dot(y));
  }
  return canvas;
}
