// Each .oskie carries the same input, art and scoring modules used in Rax.
// The manifest chooses the ride. Nothing in the file needs network access.
import {controls,duration,fresh,rideFor,targets,eyeAt,FOCAL} from './rail-rules.mjs';
import {brush,ink,milk,gold,coral} from './rail-ink.mjs';
import {world} from './rail-worlds.mjs';
import {radio,caption,effect} from './rail-radio.mjs';

let game;
export function boot(api) {
  return game=fresh(api.manifest.slug);
}
export function sim(api) {
  const before=game.mode;
  controls(game,{...api.view(),keys:api.keys(),pad:api.pad(),pointer:api.pointer()},api.tone,name=>effect(api,name));
  if (game.mode==='ride' || before==='ride') radio(api,game);
}
export function paint(api,alpha=1) {
  api.wipe(15,10,34);
  render(brush(api),game,alpha);
}
const {sin,cos,max,min}=Math;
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
  const {title,tint}=r, {box,text}=p;
  stamp(p,title,21,title.length>8 ? 4 : title.length>6 ? 4.5 : 6,tint);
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
    subtitle(p,g,r);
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

function subtitle({box,text},g,r) {
  const line=caption(g);
  if(!line) return false;
  const half=6*line.length+7;
  box(128-half,226,half*2,22,ink);
  box(128-half,226,3,22,r.tint);
  text(line,128,230,2,milk);
  return true;
}
function cockpit(p,g,r,t) {
  const {x,y}=g,{box,line,dot,text,star}=p;
  const fired=t-g.fired;
  if (fired>=0 && fired<6) {
    const u=(fired+1)/7, a=179+(x-179)*u,b=198+(y-198)*u;
    if (g.slug==='sock-hop') {
      const radius=21-16*u,cy=b-77*u*(1-u);
      dot(a,cy,radius,0x93bae8);dot(a-1,cy-2,radius*.92,0xfaffff);
    } else if (g.slug==='ghost-post') {
      const w=12-7*u,h=.63*w;
      box(a-w-1,b-h-1,w*2+2,h*2+2,ink);
      box(a-w,b-h,w*2,h*2,milk);
      for(const s of [-1,1]) line(a-w*s,b-h,a,b+1,1.3,0xde3344);
    } else if (fired<3) {
      line(a,b,x,y,3,r.tint);line(a,b,x,y,1,milk);
      star(a,b,4,gold);
    }
  }
  const f=g.flash;
  if (f && t-f.frame<26) {
    const age=max(0,t-f.frame);
    if (f.word==='SPLAT') {
      for(let j=0;j<21;j++) dot(128+cos(4*j)*117,128+sin(4*j)*112,(1-age/26)*(27+j%4*6),0xebf7ff);
    } else if (f.word==='BITTEN') {
      for(let j=0;j<3;j++) {
        const a=16+j*21;
        line(a,83,a+50,141,7*(1-age/26),0xe92436);
        line(a+1,83,a+45,136,2*(1-age/26),0xffad7c);
      }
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
  if(!subtitle(p,g,r)) {
    box(98,229,60,19,ink);
    text('X'+g.combo,128,232,2,r.tint);
  }
}

// Covers use the actual level and posed models. All six share one frozen
// frame per cover until its leading @handle changes.
function cover(slug,champion) {
  const t=slug==='ghost-post' ? 87 : slug==='sock-hop' ? 410 : slug==='croak' ? 214 : 82;
  const e=eyeAt(t,slug);
  function actor(x,y,r,j=0) {
    const depth=FOCAL/r;
    const h=(x-128)/r, v=(128-y)/r;
    const side=h*e.cr-v*e.sr, up=v*e.cr+h*e.sr;
    const forward=depth*e.cp-up*e.sp;
    return {wx:e.x+side*e.c+forward*e.s,wy:e.y+up*e.cp+depth*e.sp,z:e.z-side*e.s+forward*e.c,
      scale:1,phase:.85,pattern:0,u:.3,i:1,j,open:true};
  }
  const y=champion?102:111;
  const list=slug==='sock-hop' ? [actor(93,y+6,21),actor(159,y+6,21)] :
    slug==='ghost-post' ? [actor(111,y-1,26),{...actor(179,y-12,17,1),skull:true}] :
    [actor(128,y,slug==='cow-tow'?17:32)];
  return {list,t};
}
export function render(p,g,alpha=1,board) {
  const playing=g.mode==='ride',r=rideFor(g.slug);
  if (g.mode==='ready') {
    const champion=board?.rows[0],{list,t}=cover(g.slug,champion);
    world(p,g,t,list);
    marquee(p,r,champion);
  } else {
    const t=playing ? max(0,g.frame-1+alpha) : g.frame;
    world(p,g,t,playing?targets(g,t):[]);
    if(playing)cockpit(p,g,r,t);
    else result(p,g,r,board);
  }
}
