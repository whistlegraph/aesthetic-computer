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
