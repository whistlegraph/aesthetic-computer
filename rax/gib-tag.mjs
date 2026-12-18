// A price tag belongs to a projected sample in one seat. Its ink and native
// buttons share coordinates, independent of the world's render density.
import { smallGlyphs, smallWidth } from './paint.mjs';
import { drawHandle } from './gib-handle.mjs';
import { gibT, shirtColors, shopName } from './gib-t-product.mjs';
import { POP_COST } from './pop.mjs';

export const sizes=Object.keys(gibT.variants);
export const amounts=[1,4,8,16];
export const price=(item,amount=8)=>item.sku==='pop' ? POP_COST+' bops' :
  item.sku==='handle-colors' ? '$'+amount+'/mo' : '$'+item.cents/100;

const clamp=(v,min,max)=>Math.max(min,Math.min(max,v));
export function sampleRect(hit,{W,H,pixelScale}) {
  if(!hit) return null;
  const w=W*pixelScale,h=H*pixelScale;
  const x=Math.max(0,(1+hit.left)*w/2),y=Math.max(0,(1-hit.top)*h/2);
  const right=Math.min(w,(1+hit.right)*w/2),bottom=Math.min(h,(1-hit.bottom)*h/2);
  return right>x && bottom>y ? {x,y,w:right-x,h:bottom-y} : null;
}

export function tagPosition({W,H,pixelScale,safeX,safeY},sample,tag,tv,dpr=1) {
  const left=Math.ceil(safeX*pixelScale),top=Math.ceil(safeY*pixelScale);
  const width=Math.floor(W*pixelScale)-2*left,height=Math.floor(H*pixelScale)-2*top;
  // One whole device dot per QR module at minimum, even on split screens.
  const fit=Math.min(width/tag.w,height/tag.h);
  const preferred=tv ? Math.max(2,Math.round(Math.min(width/420,height/240))) :
    Math.max(2,Math.round(Math.min(width/560,height/380)));
  const scale=Math.floor(Math.min(fit,preferred)*dpr)/dpr || fit;
  const w=tag.w*scale,h=tag.h*scale,gap=5*scale;
  const cx=sample.x+sample.w/2,cy=sample.y+sample.h/2;
  const center=cx-w/2,middle=cy-h/2;
  // Keep the art visible. Prefer the tabletop below it, then the space
  // above it, leaving the aisle and the opposite sample clear.
  const sides=[
    ['top',center,sample.y+sample.h+gap],
    ['bottom',center,sample.y-h-gap],
    ['left',sample.x+sample.w+gap,middle],
    ['right',sample.x-w-gap,middle],
  ];
  let best,loss=Infinity;
  for(const [index,[edge,a,b]] of sides.entries()) {
    const x=clamp(Math.round(a*dpr)/dpr,left,left+width-w);
    const y=clamp(Math.round(b*dpr)/dpr,top,top+height-h);
    // Horizontal clamping is harmless underneath a product, as is vertical
    // clamping alongside one. Penalize covering the sample first.
    const vertical=edge==='top'||edge==='bottom';
    const cost=Math.max(0,Math.abs(vertical?y-b:x-a)-gap)*10+
      Math.abs(vertical?x-a:y-b)*.25+index*scale;
    if(cost<loss) {
      loss=cost;
      const pin=clamp(vertical?cx-x:cy-y,6*scale,(vertical?w:h)-6*scale);
      best={x,y,w,h,edge,pin,scale};
    }
  }
  return best;
}

// Rows are also the focus order for keyboard and controller navigation.
export function tagLayout({item,handle,qr=0,proof=false,tv=false,touch=false,landscape=false}) {
  // In landscape, one row of nine touch targets leaves the aisle open
  // below the shirt without shrinking the buttons.
  const wide=touch && landscape && item.color && !qr && !proof;
  const w=wide?222:136, gap=touch?2:1, inset=4, span=w-2*inset;
  const line=touch?22:15;
  const targets={}, rows=[];
  let y=3;
  const row=(ids,h=line)=>{
    const dx=(span+gap)/ids.length;
    ids.forEach((id,i)=>{
      targets[id]={x:inset+Math.round(i*dx),y,w:Math.round((i+1)*dx)-Math.round(i*dx)-gap,h};
    });
    rows.push(ids);
    y+=h+gap;
  };
  const head=touch?22:17;
  targets.close={x:w-3-head,y,w:head,h:head};
  rows.push(['close']);
  y+=head+gap;
  let signature,detail;
  if(handle && wide) {
    signature={x:64,y:6,w:104,h:16};
  } else if(handle && !proof) {
    signature={x:inset,y,w:span,h:touch?16:13};
    y+=signature.h+gap;
  }
  if(qr) {
    const side=qr*Math.floor(span/qr);
    targets.qr={x:Math.floor((w-side)/2),y,w:side,h:side};
    y+=side+gap;
    row(tv?['back']:['back','pay']);
  } else if(proof) {
    const h=Math.round(span/(item.aspect||1));
    targets.image={x:inset,y,w:span,h};
    rows.push(['image']);
    y+=h+gap;
  } else {
    if(item.color) {
      row(shirtColors.map(s=>s.color));
      if(wide) row(sizes);
      else {
        row(sizes.slice(0,5));
        row(sizes.slice(5));
      }
    } else if(item.sku==='handle-colors') {
      row(amounts.map(n=>'$'+n));
    } else {
      detail=y;
      y+=15;
    }
    if(item.sku==='pop') row(['pop']);
    else row([...(item.sku==='handle-colors'?[]:['proof']),...(tv?[]:['buy']), 'scan']);
  }
  const footer=y;
  return {w,h:y+13,targets,rows,signature,detail,footer,wide};
}

const mint=0x9ef1d9, paper=0xfafffa, gold=0xffdf87, ink=0x0d1225, rim=0x416074, dim=0xbad9de;
const hex=c=>'#'+c.toString(16).padStart(6,'0');
function pen(canvas,w,h,scale) {
  canvas.width=Math.round(w*scale);
  canvas.height=Math.round(h*scale);
  const c=canvas.getContext('2d');
  const rect=(x,y,w,h,color)=>{
    const dot=n=>Math.round(n*scale);
    c.fillStyle=hex(color);
    c.fillRect(dot(x),dot(y),dot(x+w)-dot(x),dot(y+h)-dot(y));
  };
  const text=(word,b,color=paper,max=1)=>{
    const length=smallWidth(word);
    const k=Math.min(max,b.w/length);
    let x=Math.round(b.x+(b.w-length*k)/2);
    const y=b.y+Math.floor((b.h-8*k)/2);
    for(const ch of word) {
      const {advance,rects}=smallGlyphs[ch] || smallGlyphs['?'];
      for(const f of rects) rect(x+f.left*k,y+(1-f.y-f.h)*k,(f.right-f.left)*k,f.h*k,color);
      x+=advance*k;
    }
  };
  return {rect,text};
}

export function paintHint(canvas,word) {
  const w=smallWidth(word)+10,h=15;
  const {rect,text}=pen(canvas,w,h,1);
  rect(0,0,w,h,ink);
  rect(0,h-1,w,1,mint);
  text(word,{x:0,y:0,w,h:h-1});
  return {w,h};
}

export function paintTag(canvas,tag,state,scale) {
  const {item,handle,size,amount,focus,labels,disabled,localOnly,proof,qr,message,bops,owned}=state;
  const {w,h,targets,signature,detail,footer}=tag;
  const {rect,text}=pen(canvas,w,h,scale);
  const fill=(b,c)=>rect(b.x,b.y,b.w,b.h,c);
  const colors=item.sku==='handle-colors', pop=item.sku==='pop';
  rect(0,0,w,h,mint);
  rect(1,1,w-2,h-2,ink);
  const title=localOnly?'Gib pic':colors?'Custom handle colors':shopName(item);
  const cost=localOnly?'':price(item,amount);
  const costWidth=smallWidth(cost)+5;
  const head=targets.close;
  const titleWidth=tag.wide && signature?signature.x-8:head.x-10-costWidth;
  text(title,{x:4,y:3,w:titleWidth,h:head.h},paper,colors?1:2);
  if(cost) text(cost,{x:head.x-2-costWidth,y:3,w:costWidth,h:head.h},gold);
  if(signature) {
    fill(signature,0x221633);
    const dot=Math.min(signature.h===16?1.5:1,(signature.w-4)/handle.width);
    drawHandle(rect,handle,signature.x+(signature.w-dot*handle.width)/2,signature.y+signature.h/2-5*dot,dot);
  }
  if(detail!==undefined) text(pop ? (owned?'Equipped':bops+' bops in bank') : item.size+' / '+item.detail,
    {x:4,y:detail,w:w-8,h:13},dim);
  for(const id of tag.rows.flat()) {
    if(id==='image') {
      // Show the transparent print against the chosen shirt fabric.
      if(item.color) fill(targets.image,parseInt(item.hex.slice(1),16));
      continue;
    }
    const b=targets[id], shirt=shirtColors.find(s=>s.color===id);
    const chosen=shirt ? item===shirt : id===size || id==='$'+amount;
    const active=focus===id;
    const action=!disabled.has(id) && ['scan','buy','pay','pop'].includes(id);
    const bg=shirt ? parseInt(shirt.hex.slice(1),16) : chosen ? mint : action ? gold : 0x192d40;
    fill(b,active?paper:chosen?mint:action?gold:rim);
    const border=active?2:1;
    rect(b.x+border,b.y+border,b.w-border*2,b.h-border*2,bg);
    if(shirt) {
      if(chosen) for(let j=0;j<8;j++) rect(b.x+Math.floor(b.w/2)+j-4,b.y+Math.floor(b.h/2)-1+(j<3?j-1:5-j),
        1,2,shirt.color==='ash'?ink:paper);
    } else if(id==='close') {
      const d=Math.floor((b.w-8)/2);
      for(let i=0;i<7;i++) for(const col of [i,6-i]) rect(b.x+d+col,b.y+d+i,2,2,paper);
    } else {
      text(labels[id] || id,{...b,x:b.x+3,w:b.w-6},chosen||action?ink:disabled.has(id)?dim:paper);
    }
  }
  const guide=proof ? 'Back to '+(localOnly?'room':shopName(item)) :
    qr ? (colors?'Scan to subscribe':(item.color?item.name+'  '+size:item.size)+' / Scan to pay') :
    colors ? 'Renews monthly. Cancel anytime.' : pop ? 'Wear until you leave' : 'US shipping incl. + tax';
  text(message || guide,{x:3,y:footer,w:w-6,h:12},message?gold:dim);
}
