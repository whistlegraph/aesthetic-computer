// Two linked stones in Rax, two adjacent screens in a portable .oskie.
// A Rax screen presents the room's race. Only the offline game owns a clock.
import {advance,drive,grid} from './drift-rules.mjs';
import {drawRace} from './drift-view.mjs';
import {brush} from './rail-ink.mjs';

let game,screen,view;
export function boot() {
  view=screen=null;
  return game=grid();
}
export function shared(packet) {
  screen=packet;
  game=packet.race;
}
const left=['KeyW','KeyA','KeyS','KeyD','Space'];
const right=['ArrowUp','ArrowLeft','ArrowDown','ArrowRight'];
export function sim(api) {
  if(api.sharedDisplay)return;
  const keys=api.keys();
  // The standalone player also mirrors keyboard arrows onto missing pads.
  // Partition the physical keys explicitly so one driver cannot ready both.
  const hands=[left,right].map((set,i)=>drive(keys.filter(k=>set.includes(k)),keys.length?null:api.pad(i)));
  const before=game.mode;
  advance(game,hands);
  if(game.mode==='count' && game.frame%60===0)api.tone(430,.18);
  if(game.mode==='race') {
    if(before==='count')api.tone(910,.33);
    for(const [i,c] of game.cars.entries()) {
      if(c.time)continue;
      if(game.frame%9===4*i)api.tone(57+3.7*c.v+12*i,.15);
      if(c.hard===42 || c.impact===1) {api.tone(71,.32);api.tone(139,.18);}
      if(c.slip && game.frame%16===0)api.tone(1180-300*c.slip,.1);
    }
  }
  if(game.mode==='podium' && before!=='podium')for(const hz of [330,494,660])api.tone(hz,.34);
}
function inset(api,x,y,size) {
  const k=size/256;
  return brush({
    view:()=>({width:256,height:256}),
    bitmap:api.bitmap && ((px,w,h)=>api.bitmap(px,w,h,x,y,size,size)),
    box:(a,b,w,h,...c)=>api.box(x+a*k,y+b*k,w*k,h*k,...c),
    circle:(a,b,r,...c)=>api.circle(x+a*k,y+b*k,r*k,...c),
    line:(a,b,u,v,w,...c)=>api.line(x+a*k,y+b*k,x+u*k,y+v*k,w*k,...c),
    triangle:(a,b,u,v,s,t,...c)=>api.triangle(x+a*k,y+b*k,x+u*k,y+v*k,x+s*k,y+t*k,...c),
  });
}
export function paint(api) {
  if(api.sharedDisplay) {
    if(screen)drawRace(view??=brush(api),game,screen.side,screen);
    return;
  }
  api.wipe(9,12,26);
  const {width,height}=api.view();
  if(!view || view.width!==width || view.height!==height) {
    const stack=width<height, size=Math.min(stack?width:height,(stack?height:width)/2-3);
    view={width,height,pens:[0,1].map(i=>{
      const d=(i-.5)*(size+6);
      return inset(api,(width-size)/2+(stack?0:d),(height-size)/2+(stack?d:0),size);
    })};
  }
  for(const [i,pen] of view.pens.entries())drawRace(pen,game,i,{local:true});
}
