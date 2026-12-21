import {panelAxes} from './panel.mjs';
import {stoneTrim} from './bowl-walk.mjs';
import {paintPads,paintScreen as face} from './no-paint.mjs';

const {across,up,through}=panelAxes(face);
const center=[face.x,face.y,face.z];
const glass=(border,d)=>[[-1,1],[1,1],[1,-1],[-1,-1]].map(([x,y])=>
  center.map((v,i)=>v+(face.h+border)*up[i]*y/2-(face.w+border)*across[i]*x/2+d*through[i]));
export function paintGlass(tri,texture,ambient=false) {
  const [a,b,c,d]=glass(0,0);
  const l=.5/256,r=1-l, tint=ambient ? 0x887b6f : 0xffffff;
  tri(a,b,c,tint,{texture,uv:[[l,l],[r,l],[r,r]]});
  tri(a,c,d,tint,{texture,uv:[[l,l],[r,r],[l,r]]});
}
export function paintCase({quad},distant) {
  stoneTrim(quad,glass,.26,distant);
}
export const paintRing=glass; // (the trim's outline, for neon.mjs)

// 👆 No Paint's own hand, from its public cursor sheet: leaning left, upright
// and leaning right. The palm keeps its place and only the finger wags.
const HAND=[`
.###.........
#yyy#........
#yyy#........
.#yyy#.......
.#yyy#.......
.#yyy#.##.##.
..#yyy#yy#yy#
..#yyy#yy#yy#
.###yyyyyyyy#
#yy#yyyyyyyy#
#yyyyyyyyyyy#
#yyyyyyyyyyy#
.##yyyyyyyy#.
..#yyyyyyyy#.
...########..`,`
..###........
.#yyy#.......
.#yyy#.......
.#yyy#.......
.#yyy#.......
.#yyy#.##.##.
..#yyy#yy#yy#
..#yyy#yy#yy#
.###yyyyyyyy#
#yy#yyyyyyyy#
#yyyyyyyyyyy#
#yyyyyyyyyyy#
.##yyyyyyyy#.
..#yyyyyyyy#.
...########..`,`
....###......
...#yyy#.....
...#yyy#.....
...#yyy#.....
..#yyy#......
..#yyy###.##.
..#yyy#yy#yy#
..#yyy#yy#yy#
.###yyyyyyyy#
#yy#yyyyyyyy#
#yyyyyyyyyyy#
#yyyyyyyyyyy#
.##yyyyyyyy#.
..#yyyyyyyy#.
...########..`].map(frame=>frame.trim().split('\n'));
const WAG=[0,1,2,1];
// Over No the finger says no. Over Paint it stays up and bobs. `beat` counts twelfths of a second.
export const handPose=(action,beat)=>action==='no' ? WAG[(beat>>1)%4] : 1;
function hand({ink},at,action,beat,down) {
  const rows=HAND[handPose(action,beat)], top=face.cols;
  const bob=down ? 1 : action==='paint' && beat%4<2 ? -1 : 0;
  const x0=Math.round(at.x)-3, y0=Math.max(top,Math.min(face.rows-12,Math.round(at.y)-1+bob));
  rows.forEach((row,j)=>{
    for (let i=0;i<row.length;i++)
      if (row[i]!=='.') ink(row[i]==='#' ? '#000000' : down ? '#fdc62e' : '#fdefb1').plot(x0+i,y0+j);
  });
}
// Six hues around the wheel, one per kept mark in turn.
const HUES=['#ff4d6d','#ff9f1c','#ffe14d','#48e697','#4dc3ff','#b388ff'];
const pips=37, pipLeft=(face.cols-(pips*3-1))/2;
// A cheap, repeatable scatter. The same press bursts alike on every screen.
const scatter=(i,n)=>{ const v=Math.sin(i*127.1+n*311.7)*43758.5453; return v-Math.floor(v); };

// The release flash is shared. Only the local pointer or keys highlight a choice.
// `fx` animates the strip: {now, since, action, kept, limit, celebrate, complete, number, hand, total}.
// Without it the strip is still, as a sleeping or distant screen shows it.
export function paintButtons(g,aim,pressed,closed,fx) {
  const {ink,text}=g, top=face.cols, tall=face.rows-top;
  const now=fx?.now ?? 0, since=fx?.since ?? Infinity, beat=Math.floor(now/83);
  ink('#20172e').box(0,top,face.cols,tall);
  if (fx?.celebrate) return finished(g,fx,beat);
  for (const [n,{box:b,action,text:name}] of paintPads.entries()) {
    const x=b.x, y=b.y+4, w=b.w, h=b.h-4, yes=action==='paint';
    const label=fx?.complete && !closed ? 'New' : name;
    const down=!closed && pressed===action, hot=!closed && aim===action;
    const color=closed ? '#504963' : yes ? '#08784e' : '#c72145';
    const light=yes ? '#48e697' : '#ff7383';
    const shade=yes ? '#064131' : '#771432';
    const lift=down ? 0 : 3;
    ink(closed ? color : shade).box(x,y,w,h);
    ink(down ? light : color).box(x,y,w,h-lift);
    // Each new suggestion sends one glint across No, then Paint. A resting wall draws nothing.
    const glint=fx && !closed ? since-n*140 : Infinity;
    if (glint>=0 && glint<520) {
      const lead=x-6+(w+18)*glint/520;
      for (let j=1;j<h-lift-1;j++) for (let k=0;k<4;k++) {
        const px=Math.floor(lead-j*.4-k);
        if (px>x && px<x+w-1) ink(255,255,255,k%3 ? 70:34).plot(px,y+j);
      }
    }
    if (hot) ink('#fffbea').box(x+1,y+1,w-2,h-2-lift,'outline').box(x+2,y+2,w-4,h-4-lift,'outline');
    // No shakes its head on release. Paint settles from a hop.
    const live=fx && down && since<400, fade=live ? 1-since/400 : 0;
    const sway=live && !yes ? Math.round(Math.sin(since/26)*3*fade) : 0;
    const left=Math.floor(x+(w-text.width(label,2))/2)+sway;
    const y1=Math.floor(y+(h-text.height(2))/2)+(down ? 1 : -1)-(live && yes ? Math.round(2*fade) : 0);
    if (!closed && !down) ink(shade).write(label,{x:left,y:y1+1,size:2});
    ink(closed ? '#bbb4ce' : down ? '#20172e' : '#fffbea').write(label,{x:left,y:y1,size:2});
    // The winning side throws a dozen flecks. Paint's are every colour kept so far.
    if (fx && fx.action===action && since<620) {
      const t=since/620, cx=x+w/2, cy=y+h/2-2;
      for (let i=0;i<12;i++) {
        const a=scatter(i,n)*Math.PI*2, reach=10+scatter(i,n+7)*26;
        const px=cx+Math.cos(a)*reach*t, py=cy-Math.abs(Math.sin(a))*14*t+22*t*t;
        if (py<top+4 || py>=face.rows) continue;
        ink(yes ? HUES[i%HUES.length] : i%2 ? '#ff7383':'#fffbea').box(Math.floor(px),Math.floor(py),t<.5 ? 2:1,t<.5 ? 2:1);
      }
    }
  }
  progress(g,fx,since,beat);
  if (fx?.hand && aim && !closed) hand(g,fx.hand,aim,beat,pressed===aim);
}
// One pip per mark, lit in the order kept. The newest blinks in.
function progress({ink},fx,since,beat,turn=0) {
  const kept=fx?.kept ?? 0, y=face.cols+1;
  for (let i=0;i<pips;i++) {
    const fresh=i===kept-1 && fx?.action==='paint' && since<640 && beat%2;
    ink(i>=kept ? '#3a3050' : fresh ? '#fffbea' : HUES[(i+turn)%HUES.length]).box(pipLeft+i*3,y,2,2);
  }
}
// The finished picture's ten seconds: every pip runs through the colours, the
// painting's number bobs letter by letter and a line counts down to the next round.
function finished(g,fx,beat) {
  const {ink,text}=g, top=face.cols, label='DONE #'+fx.number;
  progress(g,{kept:pips},Infinity,beat,beat>>1);
  let x=Math.floor((face.cols-text.width(label,2))/2);
  [...label].forEach((ch,i)=>{
    const y=top+11+Math.round(Math.sin((beat+i*2)/2.2)*2);
    if (ch!==' ') {
      ink('#000000').write(ch,{x:x+1,y:y+1,size:2});
      ink(HUES[(i+(beat>>2))%HUES.length]).write(ch,{x,y,size:2});
    }
    x+=text.width(ch,2)+2;
  });
  for (let i=0;i<10;i++) {
    if ((beat+i*3)%7>2) continue;
    const sx=2+Math.floor(scatter(i,1)*(face.cols-5)), sy=top+5+Math.floor(scatter(i,2)*22);
    ink('#fffbea').box(sx,sy-1,1,3).box(sx-1,sy,3,1);
  }
  const left=Math.max(0,1-fx.since/fx.total);
  ink('#48e697').box(0,face.rows-2,Math.round(face.cols*left),2);
}
