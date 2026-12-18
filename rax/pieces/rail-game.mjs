// Each .oskie carries the same input, art and scoring modules used in Rax.
// The manifest chooses the ride. Nothing in the file needs network access.
import {controls,duration,fresh,rideFor,targets} from './rail-rules.mjs';
import {brush,ink,milk,gold,coral} from './rail-ink.mjs';
import {world} from './rail-worlds.mjs';
import {drawTarget,cow,letter} from './rail-cast.mjs';

let game;
export function boot(api) {
  return game=fresh(api.manifest.slug);
}
export function sim(api) {
  controls(game,{...api.view(),keys:api.keys(),pad:api.pad(),pointer:api.pointer()},api.tone);
}
export function paint(api,alpha=1) {
  api.wipe(15,10,34);
  render(brush(api),game,alpha);
}
const {sin,cos,PI,max,min,round}=Math;
const pad=n=>String(n).padStart(5,'0');
// Keep a pixel between letters even for a 64-character account name.
const shorten=name=>name.length>22 ? name.slice(0,14)+'..'+name.slice(-6) : name;
function stamp({text},str,y,k,c) {
  const arc=15;
  text(str,130,y+6,k,ink,{fat:3,arc});
  text(str,128,y,k,ink,{fat:3,arc});
  text(str,129,y+3,k,c,{fat:1,arc});
  text(str,128,y,k,milk,{fat:.45,arc});
}
function play(p,again,tint) {
  const {box,text}=p;
  box(46,212,164,31,ink);
  box(49,215,158,24,tint);
  box(49,215,158,2,milk);
  text(again ? 'FIRE AGAIN' : 'FIRE TO PLAY',128,220,2,ink,{fat:.38});
}
function marquee(p,r,champion) {
  const {slug,title,tint}=r, {box,text,star}=p;
  stamp(p,title,21,title.length>8 ? 4 : title.length>6 ? 4.5 : 6,tint);
  const mascot={x:128,y:champion ? 108 : 115,r:champion ? 29 : 32,phase:1.28,beam:29,open:true};
  if (slug==='sock-hop') {
    for (const dir of [-1,1]) drawTarget(p,slug,{...mascot,x:128+dir*32,y:111+dir*6,r:26,pattern:0});
  } else if (slug==='cow-tow') drawTarget(p,slug,{...mascot,r:champion ? 16 : 19,y:champion ? 103 : 113,beam:champion ? 19 : 28});
  else drawTarget(p,slug,mascot);
  for (const [x,y,r] of [[52,116,6],[69,84,4],[187,109,3],[196,135,6],[175,76,4]]) star(x,y,r,milk);
  box(14,171,228,38,ink);
  text(r.rule,128,175,2,milk);
  text('GET '+r.goal+' '+r.unit,128,192,2,tint);
  play(p,false,tint);
  if (champion) {
    box(19,149,218,19,ink);
    const name=shorten(champion[0]);
    text(name,26,152,name.length>11 ? 1 : 2,milk,{align:'left'});
    text(pad(champion[1]),230,152,2,gold,{align:'right'});
  }
}

function result(p,g,r,board) {
  const {text,box,star}=p;
  const win=g.hits>=r.goal;
  if (g.mode!=='board') {
    for (let i=0;i<36;i++) {
      const u=(i*.47+g.result*.009)%1;
      star(128+sin(i*17.42)*u*167,128+cos(i*17.42)*u*167,2+u*4,i%2 ? milk : r.tint);
    }
    box(24,76,208,104,ink);
    stamp(p,win?'YOU WIN':'YOU LOSE',86,4,win ? r.tint : coral);
    text(g.hits+'/'+r.goal+' '+r.unit,128,132,2,milk);
    text(win ? '+5000 CLEAR' : 'TIME UP',128,153,2,win ? gold : coral);
    return;
  }
  box(11,14,234,190,ink);
  text(win ? 'YOU WIN' : 'YOU LOSE',128,23,3,win ? r.tint : coral);
  text(pad(g.score),128,52,4,milk);
  if (board) {
    text('HIGH SCORES',128,92,2,r.tint);
    for (const [i,[name,score]] of board.rows.entries()) {
      const y=113+i*21;
      text(shorten(name),20,y,name.length>12 ? 1 : 2,i===0 ? gold : milk,{align:'left'});
      text(pad(score),236,y,2,i===0 ? gold : milk,{align:'right'});
    }
    if (!board.rows.length) text('NO SCORES YET',128,132,2,milk);
    const [name,...tail]=board.note.split(' ');
    const note=[shorten(name),...tail].join(' ');
    text(note,128,180,note.length>18 ? 1 : 2,r.tint);
  } else {
    text('BEST',128,110,2,r.tint);
    text(pad(g.best),128,132,4,gold);
    text(g.hits+'/'+r.goal+' '+r.unit,128,176,2,milk);
  }
  if (!board?.watching) play(p,true,r.tint);
}

function cockpit(p,g,r,t) {
  const {x,y}=g,{box,tri,line,dot,text,star}=p;
  const fired=t-g.fired,lit=fired<4;
  // The small paired nozzles leave the whole field clear for a fingertip.
  for (const s of [-1,1]) {
    const a=128+s*65,b=225+(lit ? 6 : 0);
    tri(a-18,256,a,b-6,a+18,256,ink);
    box(a-9,b,18,33,ink); box(a-6,b+3,12,24,0x593762); box(a-6,b+2,12,5,lit ? milk : r.tint);
    box(a-4,b+12,3,14,r.tint);
    if (lit) {
      line(a,b,x,y,3,r.tint);
      line(a,b,x,y,1,milk);
      star(a,b,5,gold);
    }
  }
  if (g.slug==='ghost-post' && fired<8) {
    const u=min(1,(fired+1)/6);
    letter(p,128+(x-128)*u,256+(y-256)*u,10-u*4);
  }
  const f=g.flash;
  if (f && t-f.frame<26) {
    const age=max(0,t-f.frame);
    if (!f.bad) {
      for (let i=0;i<12;i++) {
        const u=i*PI/6, dist=9+age*(.67+i%4*.29);
        const x=f.x+cos(u)*dist,y=f.y+sin(u)*dist+age*age*.026;
        box(x,y,4-age*.11,3,i%2 ? gold : milk);
      }
      if (g.slug==='cow-tow') cow(p,f.x,f.y+22+age*age*.13,14-age*.28);
    }
    const x=max(40,min(216,f.x)),y=f.y-age*.74-14;
    text(f.word,x,y,2,ink,{fat:2});
    text(f.word,x,y,2,f.bad ? coral : gold);
  }
  for (const dir of [-1,1]) {
    box(x+dir*10-3,y-2,7,5,ink); box(x-2,y+dir*10-3,5,7,ink);
    box(x+dir*10-2,y-1,5,3,milk); box(x-1,y+dir*10-2,3,5,milk);
  }
  dot(x,y,2,ink); dot(x,y,1,milk);
  box(21,8,214,23,ink);
  text(pad(g.score),31,12,2,gold,{align:'left'});
  text(g.hits+'/'+r.goal,128,12,2,g.hits>=r.goal ? gold : milk);
  text(Math.ceil((duration-g.frame)/60)+'S',223,12,2,r.tint,{align:'right'});
  box(22,30,212*(1-g.frame/duration),3,r.tint);
  box(98,229,60,19,ink);
  text('X'+g.combo,128,232,2,r.tint);
}

export function render(p,g,alpha=1,board) {
  const playing=g.mode==='ride', r=rideFor(g.slug);
  const t=playing ? max(0,g.frame-1+alpha) : g.frame;
  world(p,g.slug,t);
  if (g.mode==='ready') marquee(p,r,board?.rows[0]);
  else if (playing) {
    const list=targets(g,t);
    for (let i=list.length-1;i>=0;i--) {
      const d=list[i];
      if (d.skull && g.traps & (1<<d.i)) continue;
      drawTarget(p,r.slug,d);
    }
    cockpit(p,g,r,t);
  } else result(p,g,r,board);
}
