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

// The release flash is shared. Only the local pointer or keys highlight a choice.
export function paintButtons({ink,text},aim,pressed,closed) {
  ink('#20172e').box(0,face.cols,face.cols,face.rows-face.cols);
  for (const {box:b,action,text:label} of paintPads) {
    const {x,y,w,h}=b, yes=action==='paint';
    const down=!closed && pressed===action, hot=!closed && aim===action;
    const color=closed ? '#504963' : yes ? '#08784e' : '#c72145';
    const light=yes ? '#48e697' : '#ff7383';
    const shade=yes ? '#064131' : '#771432';
    const lift=down ? 0 : 3;
    ink(closed ? color : shade).box(b);
    ink(down ? light : color).box(x,y,w,h-lift);
    if (hot) ink('#fffbea').box(x+1,y+1,w-2,h-2-lift,'outline').box(x+2,y+2,w-4,h-4-lift,'outline');
    const left=Math.floor(x+(w-text.width(label,2))/2);
    const top=Math.floor(y+(h-text.height(2))/2)+(down ? 1 : -1);
    if (!closed && !down) ink(shade).write(label,{x:left,y:top+1,size:2});
    ink(closed ? '#bbb4ce' : down ? '#20172e' : '#fffbea').write(label,{x:left,y:top,size:2});
  }
}
