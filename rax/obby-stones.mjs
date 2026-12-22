import { HZ, seatColor } from './world.mjs';
import { obbyScore, strokeFrame, engrave, IMAB, penStroke, strokeCut, strokeDuration } from './stone-glyphs.mjs';
import { model, smallGlyphs, smallWidth, tint } from './paint.mjs';
import { fireLetters } from './fire-lettering.mjs';
import { fireHeading } from './obby-shapes.mjs';
import { drawTorch } from './torch.mjs';
import { FIRE_BUTTON, OBBY_BUTTON, stonesFor, POOL_SPIKES, buttonDepth, heldPads, obbyWater, padVolume, spikeRise, stoneAt, stoneFoldAt, stoneRise, visitedPads, wingDrop } from './obby.mjs';
import { band, stonePlane, stonePlug, STONE_INK } from './stone-plug.mjs';
import { stoneSign } from './neon.mjs';
import { keyOf } from './texture-keys.mjs';
import { blend } from './sky.mjs';
import { lightTransform } from './light-volume.mjs';
import { PAD_UV } from './light-shader.mjs';

const gold = 0xffcb55, light = 0xffef9e;
const turn = Math.PI*2;
const butterflyPlug=stonePlug(OBBY_BUTTON), firePlug=stonePlug(FIRE_BUTTON);
export const obbySocket=butterflyPlug.socket, fireSocket=firePlug.socket;

// Retract the engraved stone into its own socket. The lining follows the
// irregular cut in the bank all the way down to the black opening.
function wingHatch(ready) {
  const {rim,point,normal}=stonePlane(OBBY_BUTTON);
  const tunnel=model(({quad,tri})=>{
    const lip=rim(.95,-.032), edge=rim(.91,-.047), throat=rim(.76,-.18), back=rim(.73,-.23);
    band(quad,lip,edge,light);
    band(quad,edge,throat,i=>tint(0x79375e,.65+.3*Math.cos(i*1.9)));
    band(quad,throat,back,0xff75b6);
    for (let i=0;i<back.length;i++)
      tri(point(0,0,-.26),back[i],back[(i+1)%back.length],0x070415);
  });
  return (draw,age,still)=>{
    const {open}=wingDrop(age);
    const depth=still ? +(open>.5) : open;
    if (depth>0) draw(tunnel,0,0,0);
    if (depth>=1) return;
    const {x,y,z}=OBBY_BUTTON;
    draw(ready,(x-.26*normal.x)*depth,(y-.26*normal.y)*depth,(z-.26*normal.z)*depth,0,0,1-depth);
  };
}

// Keep the original aspect ratio and set the lyric below the feet.
// Both face the next jump and ride the same spring as the stone.
// Give the eyes and mouth an extra pixel below the head on small pads.
const faceOffset=(i,fire)=>!fire && i>=IMAB.length-3 ? .02 : 0;
const figure=(project,i,fire)=>(u,v,h,mark=i)=>project(.78*u,.14+.78*(v-faceOffset(mark,fire)),h);
function lyric(quad,{project,text,width,letters},tip) {
  if (letters) {
    const pixel=Math.min(.009,1/width);
    const at=(x,y)=>project((x-width/2)*pixel,-.354+(letters.height/2-y)*pixel,tip==null ? 0 : 2);
    for (let i=0;i<letters.rects.length;i+=4) {
      const x=letters.rects[i], y=letters.rects[i+1];
      const r=x+letters.rects[i+2], b=y+letters.rects[i+3];
      const ink=tip==null ? 0xffcc46 : x<=tip ? 0xfff8ba : 0xff902f;
      quad(at(x,b),at(r,b),at(r,y),at(x,y),ink);
    }
    return;
  }
  const pixel=Math.min(.03,1/width);
  const at=(x,y)=>project((x-width/2)*pixel,-.325+y*pixel,tip==null ? 0 : 2);
  let x=0;
  for (const ch of text) {
    const {advance,rects}=smallGlyphs[ch];
    for (const {left,right,y,h} of rects) {
      const a=x+left, b=x+right;
      const ink=tip==null ? 0x9589b4 : a<=tip && tip<b ? 0xfffbbe : 0xff9bd3;
      quad(at(a,y),at(b,y),at(b,y+h),at(a,y+h),ink);
    }
    x+=advance;
  }
}

// Use the same ribbon for the empty groove, moving pen and gold inlay.
// Thinner cuts keep the eyes separate from each other and the head.
const strokeWeight=(i,fire)=>fire ? (i>=14 && i<=20 || i>=30 ? .56 : .9)
  : i>=IMAB.length-3 ? .57 : i>=2 && i<=4 ? .79 : 1.04;
function carving(quad,{paths,project:face,fire},i) {
  const guide=[paths[i]], project=figure(face,i,fire), weight=strokeWeight(i,fire);
  engrave(quad,project,guide,null,0x685681,false,weight*.8);
  engrave(quad,(u,v)=>project(u,v,.5),guide,0x060618,null,false,weight);
  for (let j=0;j<i;j++) {
    const prior=figure(face,j,fire);
    engrave(quad,(u,v)=>prior(u,v,2),[paths[j]],paper,null,false,strokeWeight(j,fire));
  }
}

// A small bright nib leads the pink stroke. Lift the ink above the groove
// so it stays legible from a grazing angle across the pool.
function write(quad,project,frame) {
  if (!frame.phase) return;
  const cut=strokeCut(frame), fire=frame.song==='fire';
  engrave(quad,project,[obbyScore(frame.song).paths[frame.i]],fire ? ember : rose,null,false,strokeWeight(frame.i,fire),cut);
  if (frame.phase===1) return;
  const [x,y] = penStroke(frame,cut).at(-1);
  for (const [r,h,ink] of [[.042,2,0xca276a],[.027,3,0xfffbbe]])
    quad(project(x-r,y,h),project(x,y+r,h),project(x+r,y,h),project(x,y-r,h),ink);
}

// Read clockwise from the first flower to the sun. The little stones have
// the same outlines as the platforms, even for the last tiny facial marks.
function scoreMap({quad,tri,face},visited,players,stones,paths,fire) {
  const spacing=fire ? .65 : 1;
  const point=(x,y,h)=>face(-x,y,h);
  const rect=(x,y,w,h,d,ink)=>quad(point(x,y,d),point(x+w,y,d),
    point(x+w,y+h,d),point(x,y+h,d),ink);
  for (let i=0;i<stones.length;i++) {
    const stone=stones[i], down=players[i], passed=visited & (1<<i);
    const a=(i/(stones.length-1)-.5)*4.88;
    const x=.666*Math.sin(a), y=.035+.696*Math.cos(a);
    if (passed) {
      const stroke=(u,v,h)=>point((fire ? 1 : 1.26)*u,.055+1.04*(v-faceOffset(i,fire)),.013+.004*h);
      engrave(quad,stroke,[paths[i]],down ? null : 0xd89a63,0x241d30,false,
        fire ? strokeWeight(i,true) : i>=stones.length-3 ? .65 : .87);
    }
    const adjacent=players[i-1] || players[i+1];
    const r=spacing*(down ? adjacent ? .084 : .098 : .071)/stone.radius;
    const pad=stone.outline.map(([u,v])=>point(x+r*u,y+r*v,.009));
    const centre=point(x,y,.014);
    const colors=down ? [0x29dabb,0xcffff6,0xcffff6] :
      passed ? [0x281d2a,0xb37656,0xb37656] : [0x675361,0x251d31,0x251d31];
    for (let j=0;j<pad.length;j++) tri(centre,pad[j],pad[(j+1)%pad.length],colors);
    if (!down) continue;

    // Each occupied stone has one light, with a separate face per player.
    const seats=[];
    for (let bits=down,s=0;bits;bits>>>=1,s++) if (bits&1) seats.push(s);
    const cols=Math.ceil(Math.sqrt(seats.length)), rows=Math.ceil(seats.length/cols);
    const size=spacing*Math.min(.104,(adjacent ? .116 : .19)/cols);
    seats.forEach((seat,j)=>{
      const count=Math.min(cols,seats.length-Math.floor(j/cols)*cols);
      const u=x+(j%cols-count/2)*size, v=y+(rows/2-Math.floor(j/cols)-1)*size;
      rect(u,v,size,size,.018,0x19152a);
      rect(u+.1*size,v+.1*size,.8*size,.8*size,.022,seatColor(seat));
      for (const dx of [.24,.6]) rect(u+dx*size,v+.46*size,.16*size,.23*size,.026,0x19152a);
    });
  }

  // The highest landing survives a jump, a fall or a player leaving.
  const score=(32-Math.clz32(visited))+'/'+stones.length, unit=.03;
  let left=.075-smallWidth(score)*unit/2;
  for (const ch of score) {
    for (const r of smallGlyphs[ch].rects)
      rect(left+r.left*unit,-.64+r.y*unit,(r.right-r.left)*unit,r.h*unit,.01,0xecc990);
    left+=smallGlyphs[ch].advance*unit;
  }
}

// Cache the moving ink separately from the room's faces and high score.
// Two people can draw their strokes without rebuilding the stone.
function wallStroke(frame,north) {
  const fire=frame.song==='fire';
  const point=(u,v,h)=>north.face(-(fire ? 1 : 1.26)*u,.055+1.04*(v-faceOffset(frame.i,fire)),.021+.004*h);
  const cut=strokeCut(frame), path=penStroke(frame,cut);
  const mesh=model(({quad})=>engrave(quad,point,[obbyScore(frame.song).paths[frame.i]],0xf4ffec,0x29dabb,false,
    fire ? strokeWeight(frame.i,true) : frame.i>=IMAB.length-3 ? .65 : 1.1,cut));
  return {mesh,path:path.map(([u,v])=>point(u,v,2))};
}

// One floor mesh, raised as a unit. Its centres, reach and heights are
// the same red teeth that the match checks on a missed jump.
function spikeBed({tri,quad}) {
  for (const {x,z,h,r} of POOL_SPIKES) {
    const ring = (w,y) => [[x+w,y,z],[x,y,z+w],[x-w,y,z],[x,y,z-w]];
    const foot=ring(r,.003), rim=ring(r*.33,h*.67);
    band(quad,foot,rim,j=>[0x691332,0xba1330,0xff2e31,0xfd6035][j]);
    for(let j=0;j<4;j++) tri(rim[j],rim[(j+1)%4],[x,h,z],[0xff6451,0xffc176,0xfffee6]);
  }
}

// Put the head towards the next landing. The summit faces the direction
// of arrival. A common scale leaves room for the completed figure and nib
// even at the deepest notch of an irregular rim.
function stoneFace(stone,i,stones,score,fire) {
  const next=stones[i+1] ?? stone, from=stone.summit ? stones[i-1] : stone;
  const bearing=Math.atan2(next.x-from.x,next.z-from.z);
  const yaw=fire ? fireHeading(i,bearing) : bearing, dx=Math.sin(yaw), dz=Math.cos(yaw);
  const inner=Math.min(...stone.outline.map(([x,z])=>Math.hypot(x,z)));
  const size=inner*1.63;
  const project=(u,v,h)=>[size*(-dz*u+dx*v),.012+.005*h,size*(dx*u+dz*v)];
  const text=score.marks[i][0], letters=fire && fireLetters[i];
  return {project,figure:figure(project,i,fire),yaw,size,text,letters,width:letters?.width ?? smallWidth(text),
    fire,paths:score.paths,pose:fire ? flame : wings};
}

const ember=0xff903a, mint=0x8bfbe2, rose=0xff80c7, paper=0xfff1b2, blue=0x342a59;
const vinyl=keyOf('fn:vinyl:128');
const clamp=t=>Math.min(1,Math.max(0,t));
const ease=t=>clamp(t)**2*(3-2*clamp(t));
const rim=(stone,scale,h)=>stone.outline.map(([x,z])=>[x*scale,h,z*scale]);

// Use the very same perimeter fan for a whole stone and the pieces that
// peel off it. The flat drawing surface has just one narrow coloured edge.
function shell({tri,quad},stone,ink,lo=0,hi=stone.outline.length) {
  const face=rim(stone,.965,0), edge=rim(stone,1,-.043);
  const seam=rim(stone,.996,-.15), foot=rim(stone,.91,-.4);
  const top=[0,0,0], bottom=[0,-.4,0];
  const uv=([x,,z])=>[PAD_UV+.5*x/stone.radius,PAD_UV+.5*z/stone.radius];
  const bevel=face.map(([x,,z])=>{
    const a=Math.atan2(x,z);
    return blend(tint(ink,.65+.35*Math.sin(2*a)**2),0xfffafa,.82*Math.cos(a-.9)**36);
  });
  for (let j=lo;j<hi;j++) {
    const k=(j+1)%face.length;
    tri(top,face[j],face[k],[blue,0x101632,0x101632],
      {texture:vinyl,uv:[uv(top),uv(face[j]),uv(face[k])]});
    quad(face[j],face[k],edge[k],edge[j],[bevel[j],bevel[k],ink,ink]);
    quad(edge[j],edge[k],seam[k],seam[j],[ink,ink,tint(bevel[k],.56),tint(bevel[j],.56)]);
    quad(seam[j],seam[k],foot[k],foot[j],[0x372f58,0x372f58,0x16142b,0x16142b]);
    tri(bottom,foot[k],foot[j],0x1b1936);
  }
  if (hi-lo<face.length) {
    for (const j of [lo,hi%face.length]) {
      quad(top,face[j],foot[j],bottom,[0xffffdf,ink,0xc85389,0xffb967]);
      quad(face[j],edge[j],seam[j],foot[j],ink);
    }
  }
}

// Keep the part that moves with the music underneath, out of the ink.
const circle=(radius,y)=>Array.from({length:16},(_,i)=>{
  const a=turn*i/16;
  return [Math.sin(a)*radius,y,Math.cos(a)*radius];
});
function cone({quad,tri},stone,ink,level) {
  const ring=(r,h)=>circle(stone.radius*r,h);
  const h=-.44-.12*level;
  const lip=ring(.46,h), inside=ring(.38,h-.02), dome=ring(.155,h-.06);
  band(quad,lip,inside,[ink,ink,0x19142c,0x19142c]);
  band(quad,inside,dome,[0x12162b,0x12162b,0x677795,0x677795]);
  for(let j=0;j<dome.length;j++)
    tri(dome[(j+1)%dome.length],dome[j],[0,h-.11,0],[ink,ink,paper]);
}

// A section of scorched wood. Broken growth rings surround the inlay.
// The cuts run down the bark and open into an orange seam underneath.
function charcoal({tri,quad},stone,ink) {
  const top=rim(stone,.965,0), lip=rim(stone,1,-.046);
  const crack=rim(stone,.98,-.24), coal=rim(stone,.96,-.28), foot=rim(stone,.89,-.4);
  const grain=(r,j)=>.034*Math.sin(j*1.94+stone.n+r*3)+.02*Math.sin(j*4.91-r);
  const rings=[.39,.59,.78,.91].map(r=>[0,.014].map(w=>stone.outline.map(([x,z],j)=>{
    const t=r+w+grain(r,j);
    return [x*t,.002,z*t];
  })));
  for (let j=0;j<top.length;j++) {
    const k=(j+1)%top.length;
    const hot=(j+stone.n)%5===0;
    const bark=tint(0x633129,.56+.42*Math.sin(1.7*j+stone.n));
    const seam=hot ? 0xffed8a : ink;
    tri([0,0,0],top[j],top[k],[0x331c2a,0x4b2423,0x4b2423]);
    for (const [a,b] of rings)
      quad(a[j],a[k],b[k],b[j],hot ? 0x89402b : 0x271623);
    quad(top[j],top[k],lip[k],lip[j],[ink,seam,0xff8a27,0xe64b1c]);
    quad(lip[j],lip[k],crack[k],crack[j],[bark,0x211524,bark,hot ? ink : 0x421a1d]);
    quad(crack[j],crack[k],coal[k],coal[j],[ink,seam,seam,ink]);
    quad(coal[j],coal[k],foot[k],foot[j],[bark,0x2c1926,0x180e18,0x221321]);
    tri([0,-.4,0],foot[k],foot[j],0x26131b);
  }
}

function slab(stone,i,face) {
  const ink=stone.summit ? gold : face.fire ? blend(0xe04833,0xffad37,stone.heat) : stone.heat>.54 ? 0xe274ae : 0x58baba;
  return model(mesh=>{
    if (face.fire) charcoal(mesh,stone,ink);
    else shell(mesh,stone,ink);
    cone(mesh,stone,tint(ink,.55),0);
    carving(mesh.quad,face,i);
    lyric(mesh.quad,face);
  });
}

function keyLight(stone,fire) {
  const ink=fire ? ember : rose, base=0x63336a, white=0xfffadd;
  const ring=(s,y)=>rim(stone,s,y);
  const lit=model(({quad})=>{
    band(quad,ring(.926,.004),ring(1.005,-.01),[ink,ink,white,white]);
    band(quad,ring(1.005,-.01),ring(1.005,-.18),[white,white,ink,ink]);
    band(quad,ring(1.005,-.18),ring(.92,-.407),[ink,ink,base,base]);
    const lens=stone.outline.map(([x,z])=>{
      const k=.46*stone.radius/Math.hypot(x,z);
      return [x*k,-.516,z*k];
    });
    band(quad,ring(.92,-.407),lens,[ink,ink,base,base]);
  });
  // The Rax lens reads transparency in eighths from the red channel.
  // Put the shafts through the late pass so players remain visible in them.
  const lightThrough = (mesh,eighths)=>{
    for (let j=3;j<mesh.length;j+=6) mesh[j]+=2*(1+eighths);
    return mesh;
  };
  const length = Math.min(3.0,stone.y-.58);
  const rays = lightThrough(model(({quad})=>{
    const at=(a,d)=>[Math.sin(a)*stone.radius*(.56+.54*d),-.47-length*d,
      Math.cos(a)*stone.radius*(.56+.54*d)];
    for (let j=0;j<12;j++) {
      const a=j*turn/12, b=a+.205, d=.65+.35*Math.cos(j*8)**2;
      quad(at(a,0),at(b,0),at(b-.046,d),at(a+.046,d),[white,white,ink,ink]);
    }
  }),1);
  const spill = lightThrough(model(({tri,quad})=>{
    const rim = ring(.78,.013);
    band(quad,rim,ring(1.17,.013),[ink,ink,base,base]);
    for (let j=0;j<rim.length;j++)
      tri([0,.013,0],rim[j],rim[(j+1)%rim.length],[white,ink,ink]);
  }),2);
  return {lit,rays,spill,cones:[]};
}

const dockLight=[.04,1,.77], pinkLight=[1,.14,.54], amberLight=[1,.54,.17], warmWhite=[1,.89,.68];
function padLight(volumes,stone,face,pose,frame,down,level) {
  const {eye}=volumes.camera;
  const color=face.fire ? amberLight : pinkLight;
  const {x,y,z,pitch,roll}=pose, {n,radius}=stone;
  const distance=Math.hypot(eye.x-x,eye.y-y,eye.z-z);
  if (!down && !frame?.phase && (eye.y<y || distance>12 || volumes.quality>=2)) return;
  const world=lightTransform(x,y,z,pose.yaw,pitch,1,roll);
  if (down) {
    const lamp=world([0,-.66,0]);
    volumes.beam(lamp,world([0,face.fire ? -3.6 : -Math.min(y,3.6),0]),.27*radius,.81*radius,color,.39+.14*level,n);
    if (eye.y<y-.42) volumes.glint(lamp,.75*radius,color,.68);
  }
  if (eye.y<y-.25 || distance>24) return;
  function path(points,color,width,power,i=n-1) {
    let last;
    for (const [u,v] of points) {
      const p=world(face.figure(u,v,4,i));
      if (last) volumes.line(last,p,width*face.size,color,power);
      last=p;
    }
    return last;
  }
  // Only lit ribbons scatter. A dark groove never projects a future mark.
  if (volumes.quality<2 && distance<12)
    for (let i=0;i<n-1;i++) path(face.paths[i],amberLight,.084,down ? .28 : .13,i);
  if (frame?.phase) {
    const tip=path(penStroke(frame),color,.124,.74);
    const pulse=volumes.still ? .5 : .5+.5*Math.sin(4*volumes.time+n);
    volumes.glint(tip,face.size*(.18+.05*pulse),warmWhite,.88);
    if (down && distance<10) volumes.beam(tip,[tip[0],tip[1]+.84,tip[2]],.19,.43,color,.27,n+32);
  }
}

function crystal() {
  return model(({tri}) => {
    const at = i => [.28*Math.sin(i*turn/6),0,.28*Math.cos(i*turn/6)];
    const hues = [light,0xffb02d,0xfffbd0,gold,0xff9948,0xffe887];
    for (let i=0; i<6; i++) {
      tri(at(i),at(i+1),[0,.54,0],hues[i]);
      tri(at(i+1),at(i),[0,-.4,0],tint(hues[i],.73));
    }
  });
}

// On a win the finished Whistlegraph takes off. Bend just the two wings
// about the edges of the body. The face, feet and wing roots stay together.
// Each pose is shared by the leader and every freed drawing in the spiral.
const poses=[];
function wings(flap) {
  const index=Math.round(40*clamp(flap));
  if (poses[index]) return poses[index];
  const outlines=[];
  const mesh=model(({quad,tri})=>{
    const a=index/40*1.12, c=Math.cos(a), s=Math.sin(a);
    for (const [i,path] of IMAB.entries()) {
      const left=i===0 || i===1 || i===14, right=i===5 || i===6 || i===15;
      const project=(u,v,h)=>{
        const t=clamp((.247-v)/.406);
        const hinge=left ? (-18-31*t)/340 : (23-10*t)/340;
        const d=left || right ? u-hinge : 0;
        return [-u+d*(1-c),v,-Math.abs(d)*s-h*.004];
      };
      // Stretch a coloured membrane inside each wing so even the
      // small, distant ones read against the sky. Ink both sides.
      if ((left || right) && i<7) {
        const root=project(left ? -.09 : .055,.07,0);
        const edge=left ? 0x147898 : 0xc12883;
        outlines.push({points:path.map(([u,v])=>project(u,v,0)),color:left ? [.08,1,.83] : pinkLight});
        for (let j=1;j<path.length;j++)
          tri(root,project(...path[j-1],0),project(...path[j],0),[0x26184c,edge,edge]);
      }
      const ink=left ? mint : right ? rose : paper;
      const weight=i>=17 ? .67 : .94;
      for (const side of [-1,1])
        engrave(quad,(u,v,h)=>project(u,v,side*(h+1)),[path],ink,0x281336,false,weight);
    }
  });
  return poses[index]={mesh,outlines};
}

// The log and face stay still as the three tips flicker independently.
const flames=[];
function flame(pulse) {
  const index=Math.round(32*clamp(pulse));
  if (flames[index]) return flames[index];
  const outlines=[];
  const mesh=model(({quad})=>{
    const project=(u,v,h)=>{
      const tip=clamp((v-.19)/.26)**2, wave=Math.sin(8*u+index/7);
      return [-u+.042*tip*wave,v+.09*tip*wave,h*.004];
    };
    for (const [i,path] of obbyScore('fire').paths.entries()) {
      const ink=i>=21 ? paper : i>=14 ? gold : ember;
      if (i>=8 && i<=13) outlines.push({points:path.map(([u,v])=>project(u,v,0)),color:amberLight});
      for (const side of [-1,1])
        engrave(quad,(u,v,h)=>project(u,v,side*(h+1)),[path],ink,0x37152e,false,strokeWeight(i,true));
    }
  });
  return flames[index]={mesh,outlines};
}

function flight(draw,volumes,pose,flap,x,y,z,yaw,pitch,scale,roll) {
  const {mesh,outlines}=pose(flap);
  draw(mesh,x,y,z,yaw,pitch,scale,roll);
  if (!volumes || volumes.quality>=2 || scale<.2) return;
  const {eye}=volumes.camera;
  if (Math.hypot(x-eye.x,y-eye.y,z-eye.z)>scale*8) return;
  const world=lightTransform(x,y,z,yaw,pitch,scale,roll);
  for (const {points,color} of outlines) {
    let a=world(points[0]);
    for (let i=1;i<points.length;i++) {
      const b=world(points[i]);
      volumes.line(a,b,.094*scale,color,.38);
      if (i===5) volumes.glint(b,.15*scale,color,.55);
      a=b;
    }
  }
}

// Bake the resting drawing into pad coordinates once so it can tilt
// with the gold stone until it lifts off.
function restingFigure(face) {
  const mesh=face.pose(0).mesh.slice();
  for (let j=0;j<mesh.length;j+=6) {
    const [x,,z]=face.project(-mesh[j],mesh[j+1],0);
    mesh[j]=x;
    mesh[j+1]=.025-mesh[j+2]*face.size;
    mesh[j+2]=z;
  }
  return mesh;
}

const hatch=.78;
function takeOff(draw,volumes,face,summit,age,left) {
  const t=age-hatch;
  if (t<=0 || left<=0) return;
  const lift=ease((t-.12)/.62), fly=ease((t-1)/3);
  const a=face.yaw-1.35*fly, d=5.3*ease(t/.55)+6*fly;
  const size=(face.size+1.85*lift+3.4*fly)*ease(left/.48);
  const flap=(.47-.43*Math.cos(t*9.5))*lift;
  flight(draw,volumes,face.pose,flap,summit.x+d*Math.sin(a),summit.y+.03+(2.3+.21*Math.sin(t*5))*lift+6*fly,
    summit.z+d*Math.cos(a),a+.22*Math.sin(t*2.4),Math.PI/2*(1-lift),size,.14*Math.sin(t*3));
}

// Split on existing contour vertices. Each solid piece has its own
// centre of rotation, bright cut faces and a slightly different launch.
function fragments(stone) {
  const {outline}=stone, count=Math.min(7,outline.length);
  return Array.from({length:count},(_,j)=>{
    const lo=Math.round(j*outline.length/count), hi=Math.round((j+1)*outline.length/count);
    const [x,z]=outline[Math.floor((lo+hi)/2)];
    const yaw=Math.atan2(x,z)+.08*Math.sin(5*j);
    const mesh=model(m=>shell(m,stone,gold,lo,hi));
    const dx=.56*x, dz=.56*z;
    for (let k=0;k<mesh.length;k+=6) {
      mesh[k]-=dx;
      mesh[k+1]+=.19;
      mesh[k+2]-=dz;
    }
    return {mesh,dx,dz,yaw,spin:Math.sin(17*j+stone.n)};
  });
}

function release(draw,volumes,stone,face,place,t,left) {
  const {x,y,z}=place;
  if (t<.65) {
    const fade=ease((.65-t)/.44)*ease(left/.24);
    for (const {mesh,dx,dz,yaw,spin} of face.shards ??= fragments(stone)) {
      const d=t*(2.6+spin), pitch=t*(3.4+spin*2);
      draw(mesh,x+dx+Math.sin(yaw)*d,y-.19+t*(2.2+spin-8*t),z+dz+Math.cos(yaw)*d,
        t*spin*3,pitch,fade,t*spin*4);
    }
  }
  if (stone.summit) return; // its drawing already leads the flock
  const u=ease(t/1.58), lift=ease(t/.52);
  const scale=face.size*(1+.65*lift)*ease((1.58-t)/.55)*ease(left/.4);
  const flap=(.48-.42*Math.cos(11*t+stone.n))*lift;
  const a=stone.angle-1.22*u, d=(stone.track+place.shift)*(1-.64*u);
  flight(draw,volumes,face.pose,flap,Math.sin(a)*d,y+.03+2.12*lift+4.2*u,Math.cos(a)*d,
    face.yaw-2.6*u,Math.PI/2*(1-lift),scale,.26*Math.sin(t*5)*lift);
}

// Each key has one playhead, even in a chord or with multiple riders.
// Muted clients and replays travel the same distance on the room clock.
export function padStrokes() {
  const heads=new Map(), frames=new Map();
  let start, last;
  return (run,tick,held,still,speakers)=>{
    frames.clear();
    if (!run || start!==run.startedAt || tick<last-HZ/2) {
      heads.clear();
      start=run?.startedAt;
      last=tick;
      if (!run) return frames;
    }
    const prior=last;
    last=Math.max(last,tick);
    for (const {n} of stonesFor(run)) {
      if (!held.has(n)) { heads.delete(n); continue; }
      const length=strokeDuration(n,run.song);
      let from=speakers?.get(n)?.position;
      if (from==null) {
        // The newest foot needn't be the first. Keep drawing when a
        // rider joins, but start over after even a missed lift frame.
        const at=held.get(n), prev=heads.get(n);
        const heldOver=at<=prior || run.steps.some(([,k,t])=>k===n && t!=null && t<=prior);
        from=prev!=null && heldOver ? prev+(last-prior)/HZ : (tick-at)/HZ;
      }
      const position=still ? length : Math.min(length,Math.max(0,from));
      heads.set(n,position);
      frames.set(n,strokeFrame(n,position,still,run.song));
    }
    return frames;
  };
}

export function obbyStones(texture,song='imab') {
  const north=song==='fire' ? firePlug : butterflyPlug;
  const plain=north.plug(texture);
  let render;
  return (draw,run,tick,still,lights,speakers,pressure,popAt,volumes,enabled=true,goal)=>{
    if (!enabled) return draw(plain,0,0,0);
    render ??= course(texture,song,north);
    return render(draw,run,tick,still,lights,speakers,pressure,popAt,volumes,goal);
  };
}

// The destination wears the same mint as its scheme pointers. Trace the
// cut edge on top and underneath so a higher berth reads from below too.
function dockingLight(stone) {
  return model(({quad})=>{
    const ring=(s,y)=>rim(stone,s,y);
    band(quad,ring(.87,.016),ring(.93,.028),[0x095056,0x095056,mint,mint]);
    band(quad,ring(.93,.028),ring(1.025,.028),[mint,mint,0xffffff,0xffffff]);
    band(quad,ring(1.025,.028),ring(1.025,-.23),[0xffffff,0xffffff,0x16e4c9,0x16e4c9]);
    band(quad,ring(1.025,-.23),ring(.92,-.43),[0x16e4c9,0x16e4c9,0x082137,0x082137]);
  });
}

function course(texture,song,north) {
  const stones=stonesFor({song}), score=obbyScore(song), fire=song==='fire';
  const ready=north.plug(texture,({quad,mark})=>
    engrave(quad,(u,v)=>mark(-(fire ? 1.18 : 1.4)*u,1.18*v+.115),score.paths,STONE_INK,null,false,.8));
  stoneSign(fire ? 'campfire' : 'obby',north.plane,[ready],[ready],{pitch:.075,...(fire && {ink:ember,bulbs:0xe84e22})});
  const drawHatch=!fire && wingHatch(ready), gem=crystal(), players=new Uint16Array(stones.length);
  const faces=stones.map((stone,i)=>stoneFace(stone,i,stones,score,fire));
  const strokes=padStrokes();
  let bed,wall;
  return (draw,run,tick,still,lights,speakers,pressure,popAt,volumes,goal) => {
    if (!run || popAt!=null) {
      if (wall) { strokes(null,tick); wall=null; }
      if (popAt!=null) return drawHatch(draw,tick-popAt,still);
      return draw(ready,0,0,0);
    }
    const held=heldPads(run,players), visited=visitedPads(run);
    if (wall?.visited!==visited || players.some((bits,i)=>bits!==wall.players[i]))
      wall={visited,players:players.slice(),mesh:north.plug(texture,m=>scoreMap(m,visited,players,stones,score.paths,fire))};
    const frames=strokes(run,tick,held,still,speakers);
    north.press((mesh,x,y,z)=>{
      draw(mesh,x,y,z);
      for (const frame of frames.values()) {
        if (!frame.phase) continue;
        const marks=faces[frame.i].wall ??= [];
        const mark=marks[Math.round(score.frames[frame.i]*frame.phase)] ??= wallStroke(frame,north);
        draw(mark.mesh,x,y,z);
        if (!volumes || volumes.quality>=2) continue;
        let last;
        for (const [u,v,w] of mark.path) {
          const p=[x+u,y+v,z+w];
          if (last) volumes.line(last,p,.086,[.14,1,.74],.55);
          last=p;
        }
        volumes.glint(last,.14,warmWhite,.65);
      }
    },wall.mesh,buttonDepth(run,tick));
    const rise=spikeRise(run,tick);
    if (rise===1 || (!still && rise>0)) draw(bed ??= model(spikeBed),0,-.75*(1-rise),0);

    const win=!fire && run.summitAt!=null && !still, age=(tick-run.summitAt)/HZ, left=(run.until-tick)/HZ;
    for (let i=0;i<stones.length;i++) {
      const stone=stones[i], face=faces[i];
      const {angle,track,radius,n}=stone;
      // The cascade follows the room's actual loss of footholds. Idle
      // resets still fold quietly, and reduced motion has no debris.
      const fold=stoneFoldAt(run,i);
      if (win && tick>fold) {
        const t=(tick-fold)/HZ;
        if (t<1.58 && left>0) release(draw,volumes,stone,face,stoneAt(stone,run,fold),t,left);
        continue;
      }
      const t=stoneRise(run,tick,i);
      if (t<=0 || (still && t<1)) break;
      const pose=stoneAt(stone,run,tick);
      const {x,y,z,shift,yaw=0,pitch=0,roll=0}=pose;
      face.slab ??= slab(stone,i,face);
      if (t<1) {
        if (fire) {
          draw(face.slab,x,y-2*(1-t),z,yaw,0,t);
          continue;
        }
        const a=angle+.38*(1-t), r=(track+shift)*(.76+.24*t);
        const start=Math.max(.96,obbyWater(run,tick)+.14);
        draw(face.slab,r*Math.sin(a),y-Math.min(y-start,4.5)*(1-t),
          r*Math.cos(a),a-angle,0,.22+.78*t);
        continue;
      }
      // The rim, ink, speaker and light turn as one rigid body.
      const place=mesh=>yaw || pitch || roll ? draw(mesh,x,y,z,yaw,pitch,1,roll) : draw(mesh,x,y,z);
      const down=held.has(n), voice=down && speakers?.get(n);
      // A wave of completed drawings runs down the spiral before it opens.
      const finished=win && age>hatch+.071*(stones.length-n);
      if (finished) {
        place(face.gold ??= model(m=>shell(m,stone,gold)));
        if (!stone.summit) {
          if (pitch || roll) place(face.resting ??= restingFigure(face));
          else draw(face.pose(0).mesh,x,y+.025,z,face.yaw,Math.PI/2,face.size);
        }
      } else place(face.slab);

      if (fire && n===goal && run.summitAt==null) {
        place(face.dock ??= dockingLight(stone));
        if (volumes && volumes.quality<2) {
          const world=lightTransform(x,y,z,yaw,pitch,1,roll);
          const ring=(face.edge ??= rim(stone,1.02,.03)).map(p=>world(p));
          for (let j=0;j<ring.length;j++)
            volumes.line(ring[j],ring[(j+1)%ring.length],.12,dockLight,.65);
        }
      }
      const frame=frames.get(n);
      if (volumes && !finished) padLight(volumes,stone,face,pose,frame,down,voice?.level ?? 0);
      if (!finished && frame?.phase) {
        const marks=face.strokes ??= [];
        const mark=marks[Math.round(score.frames[i]*frame.phase)] ??= model(({quad})=>
          write(quad,(u,v,h)=>face.figure(u,v,h+2),frame));
        place(mark);
      }
      // The syllable changes only at a new column of pixels. Reuse
      // those letters across pen positions.
      if (!finished && frame) {
        const step=fire ? Math.round(frame.phase*12) : Math.floor(frame.phase*face.width);
        const words=face.words ??= [];
        place(words[step] ??= model(({quad})=>lyric(quad,face,fire ? step*face.width/12 : step)));
      }
      if (down) {
        const key=face.key ??= keyLight(stone,fire);
        place(key.lit);
        if (!fire) lights?.push([key.spill,x,0,z]);
        if (!volumes) lights?.push(yaw || pitch || roll ? [key.rays,x,y,z,yaw,pitch,roll] : [key.rays,x,y,z,0]);
        if (!still) {
          const level=voice?.level ?? padVolume(run,n)*.48;
          const index=Math.round(level*10);
          place(key.cones[index] ??= model(m=>cone(m,stone,mint,.4+index*.1)));
          if (level>.08) pressure?.(x,y,z,radius,level);
        }
      }
      if (stone.summit && run.summitAt==null && !run.steps.some(([,step])=>step===n)) {
        const height=y+1.4+(still ? 0 : .1*Math.sin(tick/22));
        if (fire) drawTorch(draw,volumes,x,height,z,still ? 0 : tick/HZ,1.7);
        else draw(gem,x,height,z,still ? 0 : tick/45);
      }
    }
    if (win) takeOff(draw,volumes,faces.at(-1),stones.at(-1),age,left);
    return frames;
  };
}
