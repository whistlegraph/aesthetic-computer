import { handleInk, smallGlyphs, smallWidth, textGlyphs } from './paint.mjs';
import { ballSwatch } from './soccer-panels.mjs';

const ink=0x090e22, white=0xf3f7ff, cool=0xa5bbd9;
const mint=0x58ffda, pink=0xff74b6, gold=0xffd561, violet=0xc498ff, blue=0x72baff;

// The first character of a saved palette belongs to the @. Lift dark inks
// against the night court while retaining the player's hue and case.
function handleColors(name,colors) {
  return Array.from(name,(_,i)=>{
    const rgb=handleInk(colors,i);
    const r=rgb>>16, g=rgb>>8&255, b=rgb&255;
    const light=(3*r+6*g+b)/10;
    if (light>=145) return rgb;
    const lift=c=>Math.round(c+(255-c)*(145-light)/(255-light));
    return lift(r)<<16 | lift(g)<<8 | lift(b);
  });
}

const measure=(s,wide)=>wide ? Array.from(s).length*6+Number(s.startsWith('@')) : smallWidth(s)+1;
function fit(s,width,wide) {
  if (measure(s,wide)<=width) return s;
  const letters=Array.from(s);
  while (letters.length && measure(letters.join('')+'.',wide)>width) letters.pop();
  return letters.length ? letters.join('')+'.' : '';
}

// Positions are whole HUD pixels, independent of the density of the lens.
// The score, timer and columns stay put through the serve, kick and result.
const sizes=[
  // header, play, column headings, player pitch, art
  [22,15,13,16,16],
  [20,14,12,14,14],
  [16,12,10,12,12],
  [14,12,0,12,12],
  [12,11,0,11,0],
  [10,10,0,10,0],
];

export function raxballBoard({theme,action,progress,timer,remaining,result,won,leaders,credit,width,height,unit}) {
  const longest=Math.max(0,...leaders.map(p=>measure(p.name,true)));
  const w=Math.min(Math.max(162,86+longest),186,Math.floor(width/unit)), h=Math.floor(height/unit);
  if (w<78 || h<(leaders.length ? 30 : 24)) return null;
  const places=Math.min(leaders.length,4,Math.floor((h-20)/10));
  const [head,play,labels,pitch,foot]=sizes.find(([a,b,c,d,e])=>
    a+b+(places ? c+places*d : 0)+(credit ? e : 0)<=h);
  const columns=places ? labels : 0, art=credit ? foot : 0;
  const players=leaders.slice(0,places);
  const mine=leaders.find(p=>p.own);
  if (places>1 && mine && !players.includes(mine)) players[places-1]=mine;
  const active=leaders.find(p=>p.active);
  const accent=won ? gold : result ? pink : remaining>0 ? violet : mint;
  const fill=won ? 0x48321f : result ? 0x411633 : remaining>0 ? 0x302453 : 0x0d363f;
  const compact=w<120;
  const scale=head>=20 && !compact ? 2 : 1;
  const line=(spans,scale=1)=>({spans,unit:unit*scale});
  const span=(text,x,color,wide=false)=>({text,x,color,wide});
  const name=(s,x,room,colors,wide)=>{
    if (wide && measure(s,true)>room) wide=false;
    const text=fit(s,room,wide);
    const token=span(text,x,white,wide);
    if (s.startsWith('@')) token.inks=handleColors(text,colors);
    return token;
  };
  const clock=remaining>0 ? String(remaining) : timer;
  const clockWidth=Math.max(14,measure(timer || '',false))*scale+(compact ? 8 : 12);
  const clockX=clock==null ? w : w-clockWidth;
  const points=span(progress,clockX-6-measure(progress),cool);
  const heading=[span(points.x<40 ? 'BALL' : 'RAX BALL',6,white),points];
  const face=clock && span(clock,clockX+Math.floor((clockWidth-measure(clock)*scale)/2),accent);
  if (clock && remaining<=0) heading.push(face);
  const title=line(heading,scale);

  // A play names the actual kicker, even when they are below the cut.
  const tag=active ? won ? 'GOAL' : 'LAST KICK' : '';
  const split=tag ? 15+measure(tag) : 0;
  const task=line(tag ? [span(tag,6,ink),name(active.name,split+5,w-split-9,active.colors,play>=13)]
    : [span(fit(action,w-14,false),8,white)]);
  const wide=pitch>=12 && !compact;
  const nameX=compact ? 16 : 20;
  // Align the units column, then make room for a chain after it. Both
  // scores and the player's seat take priority on a very narrow split.
  const chains=players.map(p=>p.chain>1 ? 'x'+p.chain : '');
  const extra=Math.max(0,...chains.map(s=>s ? measure(s)+2 : 0));
  const stat=(key,suffix)=>{
    const values=players.map(p=>p[key]+(columns?'':suffix));
    const big=wide && !!columns && values.every(s=>s.length<=3);
    const lengths=values.map(s=>measure(s,big));
    const half=Math.ceil(Math.max(0,...lengths)/2);
    return {values,big,lengths,half};
  };
  const bops=stat('bops','B'), goals=stat('goals','G');
  const gap=Math.max(compact ? 19 : 31,goals.half+bops.half+2);
  const showChains=w-gap-bops.half-extra-goals.half>=nameX+15;
  bops.center=w-Math.max(compact ? 12 : 20,bops.half+(showChains ? extra : 0)+2);
  goals.center=bops.center-gap;
  const namesEnd=goals.center-Math.max(compact ? 7 : 13,goals.half+1);
  const number=(col,i,color)=>span(col.values[i],col.center+col.half-col.lengths[i],color,col.big);
  const headers=columns ? line([
    span(goals.center<34 ? '#' : 'PLAYER',compact ? 5 : nameX,cool),
    span(compact?'G':'GOALS',goals.center-(compact?2:11),mint),
    span(compact?'B':'BOPS',bops.center-(compact?2:9),pink),
  ]) : null;
  const rows=players.map((p,i)=>{
    const lead=p.rank===1 && (p.goals>0 || p.bops>0);
    const rank=String(p.rank);
    const room=namesEnd-nameX;
    const spans=[
      span(rank,nameX-3-measure(rank),lead?gold:cool),
      name(room<15 ? 'P'+(p.seat+1) : p.name,nameX,room,p.colors,wide),
      number(goals,i,mint),number(bops,i,pink),
    ];
    if (showChains && chains[i]) spans.push(span(chains[i],bops.center+bops.half+2,gold));
    return {...line(spans),own:p.own,active:p.active,lead,
      stripe:p.active ? accent : p.own ? blue : lead ? gold : 0x495176};
  });

  let caption;
  if (art) {
    const [code,artist='']=credit.split(' ',2);
    const x=19+measure(code)+4;
    const author=leaders.find(p=>p.name===artist);
    caption=line([span(code,19,0x8cdcff),name(artist,x,w-x-4,author?.colors,art>=14)]);
  }
  return {theme,frame:unit,width:w*unit,height:(head+play+columns+places*pitch+art)*unit,
    title,task,headers,rows,caption,head,play,pitch,columns,art,clockX,split,accent,fill,won,
    digit:remaining>0 ? line([face],scale) : null};
}

// A forward-sloping mark in the court's two rail colours.
const mark={
  R:[126,127,99,99,126,124,110,103,99],
  A:[62,127,99,99,127,127,99,99,99],
  X:[99,99,54,62,28,62,54,99,99],
  B:[126,127,99,126,126,99,99,127,126],
  L:[96,96,96,96,96,96,96,127,127],
};

export function drawRaxballBoard(rect,card,left,top,open=1) {
  const {frame:u,head,play,columns,art,pitch,title,task,rows,caption,headers,clockX,split,accent,fill}=card;
  const w=card.width/u, h=card.height/u;
  // Reveal the rows without scaling the type or moving the clock.
  const edge=Math.round(h-(h-head)*(1-open)**3);
  function band(x,y,width,height,color,z=6) {
    const end=Math.min(edge,y+height);
    if (width>0 && end>y) rect(left+x*u,top-end*u,z*.000001,width*u,(end-y)*u,color);
  }
  function word({text,x,wide,color,inks},y,scale=1) {
    let i=0;
    for (const ch of text) {
      const glyph=smallGlyphs[ch] || smallGlyphs['?'];
      const faces=wide ? textGlyphs[ch] || textGlyphs['?'] : glyph.rects;
      for (const f of faces)
        band(x+f.left*scale,y+(1-f.y-f.h)*scale,(f.right-f.left)*scale,f.h*scale,inks?.[i]??color,0);
      x+=(wide ? ch==='@' ? 7 : 6 : glyph.advance)*scale;
      i++;
    }
  }
  const print=(line,y,height)=>line.spans.forEach(s=>word(s,y+Math.floor((height-(s.wide?10:8))/2)));
  const [brand,points,clock=card.digit?.spans[0]]=title.spans;
  band(0,0,w,head,ink);
  if (head>=14 && points.x>=87) {
    const top=Math.floor((head-9)/2);
    [...'RAXBALL'].forEach((ch,i)=>{
      mark[ch].forEach((bits,y)=>{
        const x=6+9*i+Math.floor((9-y)/3);
        for (let j=0;j<7;j++) if (bits&(64>>j)) band(x+j,top+y,1,1,i<3 ? white : mint,1);
      });
    });
    for (let y=0;y<9;y++) {
      const x=71+Math.floor((9-y)/3);
      band(x,top+y,3,1,pink,1);
      band(x+5,top+y,3,1,0xb22c75,1);
    }
  } else word(brand,Math.floor((head-8)/2));
  word(points,Math.floor((head-8)/2));
  if (clock) {
    const scale=title.unit/u;
    band(clockX,0,w-clockX,head,fill,4);
    word(clock,Math.floor((head-7*scale)/2),scale);
  }
  band(0,head,w,play,fill);
  if (split) {
    band(0,head,split-3,play,accent,3);
    for (let i=0;i<play;i++) band(split-3,head+i,Math.floor(5*(1-i/play)),1,accent,3);
  } else band(0,head,3,play,accent,3);
  print(task,head,play);

  let y=head+play;
  if (headers) {
    band(0,y,w,columns,ink);
    print(headers,y,columns);
    y+=columns;
  }
  if (rows.length) band(0,y,w,pitch*rows.length,ink,7);
  for (const row of rows) {
    const base=row.active ? fill : row.own ? 0x182c50 : 0x131932;
    band(0,y,w,pitch-1,base);
    band(0,y,row.active || row.own ? 3 : 2,pitch-1,row.stripe,2);
    if (row.own) {
      const cy=y+Math.floor((pitch-1)/2);
      for (let i=0;i<3;i++) band(i+3,cy-2+i,1,5-2*i,blue,2);
    }
    print(row,y,pitch-1);
    y+=pitch;
  }
  if (caption) {
    const [code]=caption.spans;
    const side=Math.min(12,art-2), pixels=new Uint8ClampedArray(side*side*4);
    ballSwatch(code.text.slice(1))?.(pixels,side,side);
    const end=caption.spans.at(-1);
    band(0,y,end.x+measure(end.text,end.wide)+4,art,ink);
    for (let i=0;i<side*side;i++) {
      const k=i*4;
      band(3+i%side,y+Math.floor((art-side)/2)+Math.floor(i/side),1,1,
        pixels[k]<<16 | pixels[k+1]<<8 | pixels[k+2],2);
    }
    print(caption,y,art);
  }
}
