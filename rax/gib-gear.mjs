import { gearWidth } from './gib-t-product.mjs';
import { drawHandle } from './gib-handle.mjs';
import { joinPatchNight, joinPatchQr, labelFuzz, drawQr } from './hud.mjs';
import { raxMark, raxMarkTiny } from './rax-mark.mjs';
import { qrcode, ErrorCorrectLevel } from './qr.mjs';

// The HUD's night patch, frozen at frame zero. Only the permanent game
// address is printed. Keep the mark, the fuzz and the modules on one grid.
let badge;
function nightPatch() {
  if(!badge) {
    const cells=qrcode('https://rax.ac/',{errorCorrectLevel:ErrorCorrectLevel.M}).modules;
    const qr=joinPatchQr(cells), mark=raxMarkTiny({suffix:'.ac'});
    const {plate,sides}=joinPatchNight;
    badge=document.createElement('canvas');
    badge.width=qr.width+2;
    const rows=mark.h+4, top=qr.size+2, inset=(qr.width-mark.w)/2;
    badge.height=top+rows+2;
    const c=badge.getContext('2d');
    const rect=(x,y,w,h,color)=>{
      c.fillStyle='#'+color.toString(16).padStart(6,'0');
      c.fillRect(x,y,w,h);
    };
    for(const [y,h] of [[0,qr.size],[top,rows]]) {
      rect(0,y+1,1,h,sides[0]);
      rect(qr.width+1,y+1,1,h,sides[1]);
      rect(1,y+h+1,qr.width,1,sides[2]);
      rect(1,y,qr.width,1,sides[3]);
    }
    drawQr((x,y,z,w,h,ink)=>rect(x,-y-h,w,h,ink),cells,1,-1,qr);
    rect(1,top+1,qr.width,rows,plate);
    const quiet=[[inset-1,1,inset+mark.w+1,rows-1]];
    for(const [x,y,w,ink] of labelFuzz(qr.width,rows,{plate,sides,quiet}))
      rect(1+x,top+1+y,w,1,ink);
    for(const dot of mark.pixels) rect(1+inset+dot.x,top+3+dot.y,1,1,parseInt(dot.color.slice(1),16));
  }
  return badge;
}

function printLabel(ctx,right,bottom,step,handle,left) {
  const badge=nightPatch();
  const w=badge.width*step, h=badge.height*step;
  ctx.imageSmoothingEnabled=false;
  ctx.drawImage(badge,right-w,bottom-h,w,h);
  if(!handle) return;
  // A second woven label on the same baseline. Fit the longest name
  // between the trim margin and the permanent badge, outside its QR.
  const max=right-w-left-4*step;
  const unit=Math.floor(Math.min(bottom/85,max/(handle.width+5)));
  const width=(handle.width+4)*unit, height=13*unit, top=bottom-height;
  const {plate,sides}=joinPatchNight;
  const rect=(x,y,w,h,ink)=>{
    ctx.fillStyle='#'+ink.toString(16).padStart(6,'0');
    ctx.fillRect(Math.round(x),Math.round(y),Math.round(x+w)-Math.round(x),Math.round(y+h)-Math.round(y));
  };
  const rim=Math.max(2,Math.round(unit/2));
  rect(left,top,width,height,plate);
  rect(left,top+rim,rim,height-2*rim,sides[0]);
  rect(left+width-rim,top+rim,rim,height-2*rim,sides[1]);
  rect(left+rim,bottom-rim,width-2*rim,rim,sides[2]);
  rect(left+rim,top,width-2*rim,rim,sides[3]);
  drawHandle(rect,handle,left+2*unit,top+2*unit,unit);
}

export function shirtPrint(art,handle) {
  const canvas=document.createElement('canvas');
  canvas.width=canvas.height=art.width;
  const context=canvas.getContext('2d');
  context.drawImage(art,0,0);
  printLabel(context,1650,1650,9,handle,150);
  return canvas;
}

// Shared by the close-up and the physical display in the room.
export function gearPreview(art,item,width=gearWidth(item),handle) {
  const canvas=document.createElement('canvas');
  const w=gearWidth(item), h=Math.round(w/item.aspect);
  canvas.width=width; canvas.height=Math.round(width/item.aspect);
  const c=canvas.getContext('2d');
  c.scale(canvas.width/w,canvas.height/h);
  if(item.section!=='Gear') {
    drawPanel(c,art,item,w,h);
    return canvas;
  }
  if(item.sku==='art') {
    // One source pixel becomes a 2 × 2 square on the 12-inch print.
    c.fillStyle=item.hex;
    c.fillRect(0,0,w,h);
    c.drawImage(art,0,0,w,h);
    printLabel(c,w-99,h-99,6,handle,99);
    return canvas;
  }
  const ink=c.createLinearGradient(0,h,w,0);
  const palette=item.catalog===673 ? ['#ff9ac4','#9ce7ff','#fffaae','#77ffca','#ce98fe']:
    [item.hex,'#110f28',item.hex];
  palette.forEach((color,i)=>ink.addColorStop(i/(palette.length-1),color));
  c.fillStyle=ink; c.fillRect(0,0,w,h);
  const wide=item.aspect>1.8;
  if (wide) {
    c.fillStyle=item.catalog===853?'#64efaf':'#ad85ff';
    for(let j=0;j<17;j++) {
      const x=Math.round(w*(.06+.022*j)), y=Math.round(h*(.37+.11*Math.cos(j*.5)));
      c.fillRect(x,y,Math.round(.015*w),10+j*4);
      c.fillRect(x,Math.round(.72*h)-y,Math.round(.015*w),9);
    }
  }
  const side=Math.round(h*(wide?.94:.88));
  c.drawImage(art,wide?w-side-Math.round(h*.07):Math.round((w-side)/2),Math.round(h*.03),side,side);
  // Keep the code clear of stitched edges and the central impact. The mats
  // have space below the waveform, so the badge needn't cover the art.
  const inset=Math.round(h*(item.sku==='sleeve'?.115:.075));
  const step=Math.round(h/(wide?174:item.aspect===1?141:180));
  printLabel(c,wide?Math.round(w*.43):w-inset,h-inset,step,handle,inset);
  return canvas;
}

// Position the square shot independently of the print's aspect ratio. The
// canvases here are Printful panels, including the bleed around each cut.
function drawPanel(c,art,item,w,h) {
  const {sku,hex}=item;
  const unit=Math.min(w,h);
  function fill(color) {
    c.fillStyle=color;
    c.fillRect(0,0,w,h);
  }
  function picture(x,y,scale) {
    const size=Math.round(scale*unit);
    c.imageSmoothingEnabled=true;
    c.drawImage(art,Math.round(x*w-size/2),Math.round(y*h-size/2),size,size);
  }
  function stamp(x,y,scale) {
    const label=nightPatch(), step=Math.max(1,Math.round(scale*unit/label.width));
    printLabel(c,Math.round(x*w+label.width*step/2),Math.round(y*h+label.height*step/2),step);
  }
  function logo(x,y,scale) {
    const mark=raxMark(), step=Math.max(1,Math.round(unit*scale/mark.w));
    const left=Math.round(x*w-mark.w*step/2), top=Math.round(y*h-mark.h*step/2);
    for(const dot of mark.pixels) {
      c.fillStyle=dot.color;
      c.fillRect(left+dot.x*step,top+dot.y*step,step,step);
    }
  }

  // Carry the colours of this frame out to the trim and wrapped sides.
  function tiledEdge() {
    fill(hex);
    const tiles=document.createElement('canvas');
    tiles.width=tiles.height=27;
    const ctx=tiles.getContext('2d');
    ctx.drawImage(art,230,230,art.width-460,art.height-460,0,0,27,27);
    c.imageSmoothingEnabled=false;
    c.globalAlpha=.47;
    c.drawImage(tiles,0,0,w,h);
    c.globalAlpha=1;
  }
  function stripe(y,color) {
    const s=unit/48;
    c.fillStyle=color;
    for(let i=0;i<Math.ceil(w/s);i++) {
      const rise=(i%8===2 || i%8===5 ? 2 : i%8===3 || i%8===4 ? 3 : 1)*s;
      c.fillRect(Math.round(i*s),Math.round(y*h-rise/2),Math.ceil(s),Math.round(rise));
    }
  }

  if(item.cut) {
    // Draw a connected silhouette beneath the perforated edges. A detached
    // ink dot would otherwise turn into another cut on a sticker or magnet.
    const sheet=sku==='sheet';
    const colors=sheet ? ['#ff78b5','#5becd8','#bc94ff','#ffcb62','#89bfff','#f6f6ff'] : [hex];
    const side=sheet ? Math.floor(.40*w) : w;
    for(const [i,color] of colors.entries()) {
      const x=sheet ? [.25,.75][i%2] : .5;
      const y=sheet ? [.18,.5,.82][Math.floor(i/2)] : .5;
      c.save();
      c.beginPath();
      c.roundRect(Math.round(x*w-side/2),Math.round(y*h-side/2),side,side,side*(sku==='diecut'?.22:.1));
      c.clip();
      fill(color);
      picture(x,y,side/unit);
      stamp(x+.29*side/w,y+.27*side/h,.23*side/unit);
      c.restore();
    }
    return;
  }
  switch(sku) {
    case 'mug':
    case 'blackmug':
      // Both sides of the handle, with the badge opposite the handle.
      fill(hex);
      picture(.23,.5,.89);
      picture(.77,.5,.89);
      stamp(.5,.5,.29);
      break;
    case 'card':
    case 'postcard':
      fill(hex);
      picture(.35,.5,.99);
      logo(.81,.33,.36);
      stamp(.81,.66,.23);
      break;
    case 'pins':
    case 'ornament':
      // Keep the badge inside the button face. The ribbon pierces the top.
      fill(hex);
      picture(.5,sku==='pins'?.435:.465,sku==='pins'?.7:.75);
      stamp(.5,.695,.20);
      break;
    case 'clock':
      // The black hands mount at the centre. Leave a light chapter ring.
      fill(hex);
      picture(.5,.46,.66);
      stamp(.5,.744,.151);
      c.fillStyle='#170e26';
      for(let i=0;i<60;i++) {
        const major=i%5===0;
        c.save();
        c.translate(w/2,h/2);
        c.rotate(i*Math.PI/30);
        const d=w*(major?.025:.009);
        c.fillRect(-d/2,-h*.438,d,major?d*1.56:d);
        c.restore();
      }
      break;
    case 'tag':
    case 'notebook':
    case 'deck':
      // Room for the strap slot or spiral above and beside the shot.
      fill(hex);
      stripe(.155,'#78f5de');
      picture(.5,.475,.88);
      stamp(.5,.82,.255);
      break;
    case 'socks':
      // The central 60% of each panel stays clear of both leg seams.
      fill(hex);
      for(const y of [.17,.395,.62,.835]) stripe(y,'#88ffcf');
      picture(.5,.28,.73);
      picture(.5,.51,.73);
      stamp(.5,.732,.44);
      break;
    case 'pennant':
    case 'garden':
      // Clear the rod pocket, the side seams and the pennant's taper.
      fill(hex);
      stripe(sku==='garden'?.244:.125,'#ffe580');
      picture(.5,sku==='garden'?.48:.425,sku==='garden'?.69:.74);
      stamp(.5,sku==='garden'?.763:.734,.223);
      break;
    case 'flag':
      fill(hex);
      logo(.25,.34,.44);
      stamp(.25,.655,.23);
      picture(.688,.5,.91);
      break;
    case 'canvas':
    case 'pillow':
      tiledEdge();
      picture(.5,.5,sku==='canvas'?.77:.88);
      stamp(.74,.745,.163);
      break;
    case 'puzzle':
    case 'tin':
    case 'blanket':
      tiledEdge();
      picture(.5,.5,1);
      stamp(.811,.735,.184);
      break;
    default:
      throw Error('Missing Gib Room layout');
  }
}
