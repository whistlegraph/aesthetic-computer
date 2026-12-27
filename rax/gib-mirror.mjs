// 🪞 A dressing mirror on the shop's wall, across the aisle from the
// sunglasses. It borrows the bowl glass's second camera and its surface on
// the card (glass.mjs), on a plane of its own, in the room's metres.
import { shopCentre } from './gib-place.mjs';
import { GLASS, FULL, cropTo, aimCrop } from './glass.mjs';
import { mirrorAbout } from './marble-mirror.mjs';
import { showroom, tables } from './midlife.mjs';
import { model } from './paint.mjs';
import { acrossPlane } from './platform-material.mjs';
import { GLASS_SURFACE, setSkin } from './skin.mjs';

// The glasses' table is drawn at -x, so its side of the aisle is +x here.
const side=Math.sign(tables[2].x);
export const shopMirror=Object.freeze({x:side*(showroom.width-.13),y:.14,z:tables[2].z-shopCentre,w:2.1,h:2.7});
const {x,y,z,w,h}=shopMirror;
const corners=[[x,y,z-w/2],[x,y,z+w/2],[x,y+h,z+w/2],[x,y+h,z-w/2]];

let meshes;
export function mirrorMeshes() {
  if(meshes) return meshes;
  const pane=ink=>model(({quad})=>quad(...corners,ink));
  const live=pane(0xffffff);
  // Fit the bowl glass's bevel to this pane's edges.
  const {rim}=GLASS, at=([, v, u])=>[
    rim+(GLASS.w-2*rim)*((u-z)/w+.5), rim+(GLASS.h-2*rim)*(v-y)/h];
  setSkin(live,new Float32Array([[0,1,2],[0,2,3]].flatMap(t=>[GLASS_SURFACE,...t.flatMap(i=>at(corners[i]))])));
  const frame=model(({box})=>{
    const metal=0xb9ccd6, edge=0x758899, light=0xf4f9fb, b=.09;
    for(const s of [-1,1]) {
      box(x,y+h/2,z+s*(w+b)/2,.12,h+2*b,b,metal,edge,light);
      box(x,y+h/2+s*(h+b)/2,z,.12,b,w,metal,edge,light);
    }
  });
  return meshes={live,plain:pane(0xa9bac4),frame};
}

export const mirrorInSight=view=>(x-view.eye.x)*side>.05 && view.eye.y>0 && view.eye.y<showroom.ceiling-showroom.exit.y &&
  !!cropTo(view,corners) && !view.unseen(mirrorMeshes().plain,0,0,0,0,0,1,0);
export const mirrorCrop=view=>cropTo(view,corners) || FULL;
export function mirrorEye(target,source,crop) {
  mirrorAbout(target,source,[1,0,0],x);
  aimCrop(target,crop);
}

// Keep only what stands in front of the pane.
const cuts=new WeakMap();
export function beforeMirror(made,...pose) {
  const was=cuts.get(made);
  if(was && pose.every((v,i)=>v===was.pose[i])) return was.out;
  const out=acrossPlane(made,-side,0,0,-side*x+.01,...pose);
  if(out && out!==made) cuts.set(made,{pose,out});
  return out;
}
