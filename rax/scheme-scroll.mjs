import {hintSpans,drawSpans,spanWidth} from './highlight.mjs';
import { drawSchemeLine as initialLine } from './scheme-line.mjs';
import { drawRaxballBoard as initialBoard } from './raxball-board.mjs';
import { SYMBOLS, symbolSquares } from './symbols.mjs';
import { obbyScore, strokeCut } from './stone-glyphs.mjs';
import { fireLetters } from './fire-lettering.mjs';
import { smallGlyphs, smallWidth } from './paint.mjs';
import { seatColor } from './world.mjs';

// Pixel version of the inlay. The climber can read it even when looking
// ahead to the next jump. Keep the two tiny eyes a pixel apart.
function drawWhistlegraph(stamp,cx,cy,frame,size=24,karaoke=false) {
  const {paths}=obbyScore(frame.song), fire=frame.song==='fire';
  const thick=Math.max(1,Math.round(size/(karaoke ? 33 : 26))), shift=Math.floor(thick/2);
  function trace(path,color,layer,width=thick,through=Infinity) {
    const offset=Math.floor(width/2);
    const dot=(x,y)=>stamp(x-offset,y-offset,width,width,color,layer);
    let x,y;
    for (let j=0;j<path.length;j++) {
      const [u,v]=path[j];
      // Widen the head slightly at this resolution so each eye and the
      // mouth get a row of breathing room inside its outline.
      const head=v>.24 && Math.abs(u)<.08, face=head && v<.48 && Math.abs(u)<.035;
      let a=cx+Math.round(u*size), b=cy-Math.round(v*size);
      if (!fire && size===24) {
        const column=head ? Math.max(-3,Math.min(3,Math.round(u*60))) : Math.round(u*30);
        a=cx+(face ? Math.sign(u) : column);
        // Reserve a pixel above the feet for the last bend of the body.
        b=cy+(v<-.14 ? Math.round(2-v*20) : -Math.round(v*(face ? 21.5 : 24)));
      } else if (!fire && head) {
        const eye=shift+1, half=Math.max(eye+thick+1,Math.round(size*.09));
        a=cx+Math.sign(u)*(face ? eye : half);
        const top=cy-Math.round(.5*size);
        if (v>.48) b=top;
        if (face) b=top+(v>.43 ? thick+1 : Math.max(2*(thick+1),Math.round(size*.13)));
      }
      if (!j) {
        x=a;
        y=b;
        dot(x,y);
      } else {
        // Round the guide once, then uncover its pixels in order. Rounding
        // a moving endpoint instead would change the slope as the pen moves.
        const x0=x, y0=y, dx=a-x0, dy=b-y0, steps=Math.max(Math.abs(dx),Math.abs(dy));
        const end=Math.round(steps*Math.min(1,through-j+1));
        for(let k=1;k<=end;k++) {
          x=x0+Math.round(dx*k/steps);
          y=y0+Math.round(dy*k/steps);
          dot(x,y);
        }
      }
      if (j>=through) break;
    }
    return [x,y];
  }
  if (karaoke) {
    // A quiet guide shows where the song is headed, even on the first note.
    for (const path of paths) trace(path,0x170f21,9,thick+2*Math.ceil(size/60));
    for (const path of paths) trace(path,0x807383,8,Math.max(1,thick-1));
  }
  if (frame.i>=0 && frame.phase<1 && !(frame.settled & (1<<frame.i))) {
    trace(paths[frame.i],0x80688e,6,thick+2);
    trace(paths[frame.i],0x07081c,5);
  }
  for (let i=0;i<paths.length;i++) if (frame.settled & (1<<i)) trace(paths[i],0xffefa7,4);
  if (!frame.phase) return;
  const [x,y]=trace(paths[frame.i],fire ? 0xff963c : 0xff89c6,3,thick,strokeCut(frame));
  if(frame.phase<1) {
    stamp(x-thick,y-shift,2*thick+1,thick,fire ? 0xff963c : 0xff89c6,2);
    stamp(x-shift,y-thick,thick,2*thick+1,fire ? 0xff963c : 0xff89c6,2);
    stamp(x-shift,y-shift,thick,thick,0xffffff,1);
  }
}

// One drawing and one syllable above the aim point. The pen and the
// colour across the letters follow the same playhead as the speaker.
export function drawKaraoke(rect,top,size,frame) {
  const stamp=(x,y,w,h,color,layer)=>rect(x,top-y-h,layer*.000001,w,h,color);
  drawWhistlegraph(stamp,0,Math.round(size*.53),frame,size,true);
  const letters=frame.song==='fire' && fireLetters[frame.i];
  const unit=letters ? Math.min(size*.0105,size*1.48/letters.width) : Math.max(1,Math.round(size/31));
  const width=letters ? letters.width : smallWidth(frame.syllable);
  const y0=size*1.14, edge=Math.max(1,Math.round(size*.024));
  const run=(x,y,w,h)=>{
    const left=(x-width/2)*unit, y1=y0+y*unit;
    stamp(left-edge,y1-edge,w*unit+2*edge,h*unit+2*edge,0x100b15,5);
    const lit=Math.max(0,Math.min(w,width*frame.phase-x));
    if (lit) stamp(left,y1,lit*unit,h*unit,letters ? 0xffda44 : 0xffa3cf,1);
    if (lit<w) stamp(left+lit*unit,y1,(w-lit)*unit,h*unit,0xfff8e3,2);
  };
  if (letters) {
    const r=letters.rects;
    for (let i=0;i<r.length;i+=4) run(r[i],r[i+1],r[i+2],r[i+3]);
  } else {
    let x=0;
    for (const ch of frame.syllable) {
      const {rects,advance}=smallGlyphs[ch];
      for (const r of rects) run(x+r.left,-r.y-r.h,r.right-r.left,r.h);
      x+=advance;
    }
  }
}

// Coordinates inside the scroll start at its top left. The rolls move over
// fixed ink, so the text never stretches or shifts while the paper opens.
export function drawSchemeCard(rect, card, left, top, open = 1, drawSchemeLine = initialLine, drawRaxballBoard = initialBoard) {
  if (card.theme.paper === 'court') return drawRaxballBoard(rect,card,left,top,open);
  const { frame:u, theme, title, task, caption, digit, inset } = card;
  const w = card.width/u, height = card.height/u;
  const h = theme.paper==='marquee' ? height : Math.round(15+(height-15)*(1-(1-open)**3));
  const edge = 0x121429, light = 0xffefab;
  const band = (x,y,bw,bh,color,layer=6) =>
    rect(left+x*u,top-(y+bh)*u,layer*.000001,bw*u,bh*u,color);
  if (card.traceSize) {
    const edge=card.won ? 0xffcb55 : 0x8bfbe2;
    band(3,0,w-6,h,0x11132b,12);
    band(0,3,w,h-6,0x11132b,12);
    band(2,2,w-4,h-4,0x211e41,10);
    band(1,3,2,h-6,edge,8);
    if (!card.karaoke) band(inset/u-3,6,1,h-12,0x554771,8);
  } else if (theme.paper === 'notebook') {
    // A folded page, narrow red margin and the wire through each punched hole.
    band(2,4,w-3,h-4,0x172744,13);
    band(1,3,w-3,h-4,0x5986a9,12);
    band(2,4,w-5,h-7,0xfffef2,11);
    band(3,h-3,w-7,1,0xc4d6e9,10);
    const rule = 9+title.height/u;
    for (let y=rule; y<h-4; y+=task.height/u) band(2,y,w-5,1,0xa2d2f3,10);
    band(34,4,1,h-7,0xf39794,9);
    for (let x=7; x<w-8; x+=10) {
      band(x,5,4,2,0x59759b,8);
      band(x,0,3,6,0x16284b,7);
      band(x+1,1,1,4,0xc3e3ec,6);
    }
    for (let k=0;k<6;k++) {
      band(w-9+k,h-9+k,6-k,1,0xb3d0ea,8);
      band(w-9+k,h-9+k,1,1,0x6082a3,7);
    }
  } else if (theme.paper === 'marquee') {
    // Chamfered arcade cabinet with a string of chase lights on entry.
    band(3,0,w-6,h,0x120f25,12);
    band(0,3,w,h-6,0x120f25,12);
    band(4,1,w-8,h-2,0x9e44d5,11);
    band(1,4,w-2,h-8,0xff519d,11);
    band(3,5,w-6,h-10,0x1e143d,10);
    for (let x=6; x<w-7; x+=6) {
      const lit=(x/6+Math.floor(open*12))%3===0;
      for (const y of [2,h-4]) band(x,y,3,2,lit ? 0xffec76 : 0x461e70,9);
    }
    for (let y=8; y<h-6; y+=3) band(4,y,w-8,1,0x2c1949,9);
    band(35,7,1,h-14,0xb056ec,8);
  } else {
    // Enamel scoreboard with a mint rail, two bolts and a coral end cap.
    band(3,0,w-6,h,edge,12);
    band(0,3,w,h-6,edge,12);
    band(4,1,w-8,h-2,0x427994,11);
    band(1,4,w-2,h-8,0x427994,11);
    band(5,2,w-10,h-4,0x1b2644,10);
    band(2,5,w-4,h-10,0x1b2644,10);
    band(6,1,w-27,2,0x69f3df,9);
    band(w-20,1,14,2,0xff82b0,9);
    for (const x of [5,w-7]) band(x,h-6,2,2,0x92a6c7,8);
  }
  // The compact score has no scroll rolls. Leave room for both the
  // bottom of the feet and the nib in the shortest 36-pixel card.
  const margin=card.traceSize ? 4 : 6;
  const clipped = (x,y,z,bw,bh,ink) => {
    const bottom = Math.max(top-(h-margin)*u,y);
    const end = Math.min(top-margin*u,y+bh);
    if (end>bottom) rect(x,bottom,z,bw,end-bottom,ink);
  };
  const stamp = (x,y,bw,bh,ink,layer) =>
    clipped(left+x*u,top-(y+bh)*u,layer*.000001,bw*u,bh*u,ink);
  if (card.traceSize) {
    const cx=17, cy=Math.floor((height-(card.stack ? 11 : 0))/2);
    if (!card.karaoke) drawWhistlegraph(stamp,cx,cy,card.butterfly,card.traceSize);
    if (card.stack && !card.karaoke)
      drawSchemeLine(clipped,task,left+cx*u-Math.floor(task.width/(2*u))*u,top-(height-15)*u,theme.shade,u);
    const y=Math.floor((height-11*card.rows.length-9)/2);
    drawSchemeLine(clipped,title,left+inset,top-y*u,theme.shade,u);
    card.rows.forEach((entry,i)=>{
      const line=y+11*(i+1);
      if (entry.own) stamp(inset/u-1,line,w-inset/u-2,10,0x343354,8);
      if (entry.seat!=null) {
        const x=inset/u;
        stamp(x,line+2,5,5,seatColor(entry.seat),5);
        for (const dx of [1,3]) stamp(x+dx,line+3,1,2,edge,3);
        if (entry.won) for (const dx of [0,2,4]) stamp(x+dx,line,1,2,theme.score,4);
      }
      drawSchemeLine(clipped,entry,left+inset,top-line*u,theme.shade,u);
    });
    return;
  }
  const cx=theme.paper==='scoreboard' ? 19 : 18;
  const cy=Math.floor(height/2);
  if (card.flowers) {
    // FF 1–16 across the top, FF 113–128 along the bottom.
    card.flowers.forEach((ink,i)=>{
      const x=6+3*(i%16), y=cy-11+3*Math.floor(i/16);
      stamp(x,y,2,ink===theme.time ? 1 : 2,ink || 0x495579,4);
    });
  } else if (theme.paper==='scoreboard') {
    const seal = (r,dy,ink,layer) => {
      stamp(cx-r+4,cy-r+dy,2*r-8,2*r,ink,layer);
      stamp(cx-r+2,cy-r+2+dy,2*r-4,2*r-4,ink,layer);
      stamp(cx-r,cy-r+4+dy,2*r,2*r-8,ink,layer);
    };
    const r=card.butterfly ? 16 : 13;
    const layer=card.butterfly ? 7 : 5;
    seal(r,1,0x030d25,layer+3);
    seal(r,0,edge,layer+2);
    seal(r-1,0,card.won ? 0xffce64 : 0x69f3df,layer+1);
    seal(r-2,0,card.won ? 0x156951 : card.butterfly ? 0x272048 : 0x344878,layer);
  } else if (theme.paper==='notebook') {
    // A sticker held down by a strip of tape.
    stamp(cx-12,cy-12,25,25,0xa0b6c5,8);
    stamp(cx-12,cy-12,24,24,card.pulse ? 0x057357 : 0x204b7f,7);
    stamp(cx-11,cy-11,22,22,0x193156,6);
    stamp(cx-6,cy-14,13,4,card.pulse ? 0x62e3ad : 0xf7ce72,5);
  }
  if (digit) {
    drawSchemeLine(clipped,digit,left+cx*u+digit.offset,top-(cy-11)*u,edge,u);
  } else if (card.butterfly) {
    drawWhistlegraph(stamp,cx,cy,card.butterfly,card.traceSize);
  } else if (!card.flowers) {
    const icon = card.won ? 'trophy' : theme.icon;
    const rows=SYMBOLS[icon];
    symbolSquares(icon,theme.paper==='marquee' ? 0xff5999 : light,(x,y,color)=>stamp(cx-rows[0].length+2*x,cy-rows.length+2*y,2,2,color,3));
  }
  const titleTop = top-9*u, taskTop = titleTop-title.height-u;
  const ink = (line,y) => drawSchemeLine(clipped,line,left+inset,y,theme.shade,u);
  ink(title,titleTop);
  ink(task,taskTop);
  if (card.fighters) {
    const length=Math.floor((w-inset/u-11)/2);
    card.fighters.forEach(({hp,color},i)=>{
      const x=inset/u+i*(length+3), filled=Math.round(length*hp/100);
      stamp(x,height-10,length,3,edge,6);
      if (filled) stamp(x+(i ? 0 : length-filled),height-10,filled,3,color,5);
    });
  }
  if (caption) ink(caption,taskTop-task.height);
}

// Keep the former drill API for clients draining across a release.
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
