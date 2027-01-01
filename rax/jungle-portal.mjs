// The view through a window turns by the same angle as the step.
// Render only the part of the other room subtended by the visible opening.
// The main depth buffer keeps the rim and everything on this side in front.
import { Projector } from './project.mjs';
import { boxesOf } from './paint.mjs';
import { groundShadow, reach, SLAB_TRIANGLES } from './shadow.mjs';
import { PORTAL_SURFACE } from './skin.mjs';
import { acrossPlane, DECK_MIRROR_LAYER } from './platform-material.mjs';
import { JUNGLE_DOOR } from './jungle.mjs';
import { portalPoint, portalVector } from './bowl-windows.mjs';
import { windowMouth } from './jungle-door-paint.mjs';

const shadows = new WeakMap(), slab = new Float32Array(SLAB_TRIANGLES*18);
export function trailShadows(cam, ground, lamp, shade) {
  if (!shade || cam.overflow) return null;
  if (!shadows.has(ground)) shadows.set(ground,boxesOf(ground).filter(b=>
    b.z < JUNGLE_DOOR.z+16 && b.h >= .06 && b.y+b.h/2 >= .05 && Math.max(b.w,b.d) >= .06));
  const light = {x:-lamp.x,y:-lamp.y,z:-lamp.z};
  const first = cam.scene.triangleCount;
  for (const box of shadows.get(ground)) {
    const end = groundShadow(slab,0,box,0,0,0,0,1,light,0,reach(box.y+box.h/2,light));
    if (!end) continue;
    const before = cam.scene.triangleCount;
    cam.draw(slab.subarray(0,end));
    if (cam.overflow) {
      cam.scene.triangleCount = before;
      break;
    }
  }
  return {first,count:cam.scene.triangleCount-first,shade};
}

export function portalCamera(camera, source, w, back, {left,right,bottom,top}) {
  // Level part of the downward sightline over the canted bank. Pivot
  // about the exit so moving sideways still reveals the opposite jamb
  // and swimming high above the socket still shows the far court.
  const here=back ? w.home : w.site, there=back ? w.site : w.home;
  const depth=Math.hypot(here.x-source.eye.x,here.z-source.eye.z);
  const rise=source.eye.y-here.y;
  const angle=Math.min(.98,Math.max(-.32,Math.atan2(.82*rise,Math.max(.55,depth))));
  const c=Math.cos(angle), s=Math.sin(angle);
  const nx=back ? -w.n.x : 0, nz=back ? -w.n.z : 1;
  const lift=(x,y,z)=>{
    const f=x*nx+z*nz, dz=f*(c-1)-y*s;
    return [x+dz*nx,y*c+f*s,z+dz*nz];
  };
  const turn=([x,y,z])=>{
    const v=portalVector(w,x,z,back);
    return lift(v.x,y,v.z);
  };
  const p=portalPoint(w,source.eye,back);
  const [x,y,z]=lift(p.x-there.x,p.y-there.y,p.z-there.z);
  camera.eye={x:there.x+x,y:there.y+y,z:there.z+z};
  camera.forward = turn(source.forward);
  camera.up = turn(source.up);
  camera.right = turn(source.right);
  // A card bends the whole frame afterwards. The software projector
  // applies the bend before the scale and shift of this off-axis crop.
  const wide = source.card ? source.stretch || 1 : 1;
  camera.sx = source.sx*wide*2/(right-left);
  camera.sy = source.sy*wide*2/(top-bottom);
  camera.shiftX = (2*(source.shiftX || 0)-right-left)/(right-left);
  camera.shiftY = (2*(source.shiftY || 0)-top-bottom)/(top-bottom);
  camera.card = source.card;
  camera.immersive = source.immersive;
  camera.lens = source.card ? 0 : source.lens;
  camera.halvings = 3;
  camera.fine = .35;
  camera.textures = source.textures;
  camera.marks = !source.immersive;
  camera.overflow = false;
  camera.nearest = 0;
  camera.frame();
}

function crop(scene, first) {
  let left=1, right=-1, bottom=1, top=-1;
  const v = scene.vertices;
  for (let i=first*18; i<scene.triangleCount*18; i+=6) {
    left=Math.min(left,v[i]); right=Math.max(right,v[i]);
    bottom=Math.min(bottom,v[i+1]); top=Math.max(top,v[i+1]);
  }
  left=Math.max(-1,left); right=Math.min(1,right);
  bottom=Math.max(-1,bottom); top=Math.min(1,top);
  if (right-left<.001 || top-bottom<.001) return null;
  return {left,right,bottom,top};
}

function projectThrough(scene, first, {left,right,bottom,top}, flip, card, wash) {
  const {vertices:v,uvs} = scene;
  const [r,g,b,blend] = wash || [0,0,0,0];
  for (let i=first*18,k=first*12; i<scene.triangleCount*18; i+=6,k+=4) {
    // The other eye already divided by depth. Interpolate linearly in
    // screen space while keeping the original plane depth for occlusion.
    uvs[k]=(v[i]-left)/(right-left);
    uvs[k+1]=(flip ? v[i+1]-bottom : top-v[i+1])/(top-bottom);
    if (card) {
      v[i+3]=r; v[i+4]=g; v[i+5]=b;
      uvs[k+2]=blend;
      uvs[k+3]=PORTAL_SURFACE;
    } else {
      // Canvas uses an unlit atlas image. The raised decks never share
      // a room with either end of this door.
      v[i+3]=1; v[i+4]=5; v[i+5]=9;
      uvs[k+2]=1;
      uvs[k+3]=DECK_MIRROR_LAYER;
    }
  }
}

export function roomWindows(host) {
  let target, flat, stereo;
  const byPlane=new WeakMap();
  return {
    draw(source,w,back,beyond) {
      const {face,stone,seam}=windowMouth(w,back);
      source.draw(stone);
      source.draw(seam);
      const {scene}=source, first=scene.triangleCount;
      source.draw(face);
      if (!source.immersive && !scene.uvs) return null;
      const bounds = crop(scene,first);
      if (!bounds) return null;
      let camera, resident;
      if (source.immersive) {
        // Keep actual depths for the headset. The two eyes each clip
        // these triangles to their own view of the opening.
        camera=stereo ||= new Projector(new scene.constructor({maxTriangles:32768}));
        camera.scene.beginFrame();
        portalCamera(camera,source,w,back,{left:-1,right:1,bottom:-1,top:1});
      } else {
        target ||= host.replayTarget({portal:true});
        camera=flat ||= new Projector(target.scene);
        resident=target.beginFrame ? target.beginFrame() : target.scene.beginFrame();
        portalCamera(camera,source,w,back,bounds);
      }
      // Discard the thicket / bank between the virtual eye and the exit.
      // The same half-space clips a limb crossing the far threshold.
      const plane=back ? w.bankPlane : w.roomPlane;
      // A view of the bowl from another socket needs a different cut.
      if (!byPlane.has(plane)) byPlane.set(plane,[new WeakMap(),new WeakMap()]);
      const clipped=byPlane.get(plane)[source.card ? 1 : 0];
      const terrain = mesh => {
        if (!clipped.has(mesh)) {
          // The bowl slopes under the glass. Trim the stonework back a
          // further metre so the bottom of the socket cannot cover the
          // return view. Bodies still reach the exact plane of the hole.
          const [x,y,z,d]=plane;
          const near = acrossPlane(mesh,x,y,z,d+(back ? 1 : 0));
          // On the small software target reserve space for coins and
          // cats by omitting foliage beyond the first two bends.
          clipped.set(mesh,back || w.id!=='jungle' || source.card || !near ? near : acrossPlane(near,0,0,-1,-(JUNGLE_DOOR.z+52)));
        }
        const made=clipped.get(mesh);
        if (made) {
          camera.resident=resident;
          camera.draw(made);
          camera.resident=null;
        }
      };
      const draw = (mesh,...pose) => {
        if (!mesh?.length) return;
        const made=acrossPlane(mesh,...plane,...pose);
        if (made) camera.draw(made,...pose);
      };
      const frame = beyond(camera,terrain,draw);
      if (source.immersive) {
        source.stereoPortal={first,count:scene.triangleCount-first,scene:camera.scene};
      } else {
        // Bounds are in the wide picture (-1 to 1). Undo its stretch for
        // the display footprint, then budget twice that span for filtering.
        if (source.card && !back) {
          const wide = source.stretch || 1;
          frame.portalSpan = [(bounds.right-bounds.left)/wide, (bounds.top-bounds.bottom)/wide];
        }
        target.present(frame,DECK_MIRROR_LAYER);
        projectThrough(scene,first,bounds,target.flipY,source.card,frame.portalWash);
      }
      return {id:w.id,back,eye:camera.eye,bounds,triangles:camera.scene.triangleCount+(resident?.faces||0),overflow:camera.overflow};
    },
    destroy() { target?.destroy(); },
  };
}
