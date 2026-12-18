import { HZ, seatColor } from './world.mjs';
import { butterfly, butterflyFrame, engrave, IMAB, padGlyph, penStroke } from './stone-glyphs.mjs';
import { model, smallGlyphs, smallWidth, tint } from './paint.mjs';
import { OBBY_BUTTON, STONES, POOL_SPIKES, buttonDepth, heldPads, obbyWater, padVolume, spikeRise, stoneAt, stoneFoldAt, stoneRise, visitedPads, wingDrop } from './obby.mjs';
import { band, stonePlane, stonePlug, mutedStone } from './stone-plug.mjs';

const gold = 0xffcb55, light = 0xffef9e, shadow = 0x392937;
const turn = Math.PI*2;
const north = stonePlug(OBBY_BUTTON);
export const obbySocket = north.socket;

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
const figure=project=>(u,v,h)=>project(.78*u,.14+.78*v,h);
function lyric(quad,project,i,phase) {
  const text=butterfly[i][0], width=smallWidth(text), pixel=.03;
  const at=(x,y)=>project((x-width/2)*pixel,-.325+y*pixel,phase==null ? 0 : 2);
  const tip=Math.floor(phase*width);
  let x=0;
  for (const ch of text) {
    const {advance,rects}=smallGlyphs[ch];
    for (const {left,right,y,h} of rects) {
      const a=x+left, b=x+right;
      const ink=phase==null ? 0x9589b4 : a<=tip && tip<b ? 0xfffbbe : 0xff9bd3;
      quad(at(a,y),at(b,y),at(b,y+h),at(a,y+h),ink);
    }
    x+=advance;
  }
}

// Leave the entire figure in the stone. A thin, lit lip round a deep
// channel distinguishes this stroke from the faint lines still to come.
function carving(quad,project,i) {
  const guide=[IMAB[i]];
  engrave(quad,(u,v)=>project(u,v,-.5),IMAB.slice(i+1),0x494369,null,false,.65);
  engrave(quad,project,guide,null,0x685681,false,1.06);
  engrave(quad,(u,v,h)=>project(u,v,h+.5),guide,null,0x060618,false,.77);
  engrave(quad,(u,v,h)=>project(u,v,h+1),padGlyph(i-1),paper,null,false,.87);
}

// A small bright nib leads the pink stroke. Lift the ink above the groove
// so it stays legible from a grazing angle across the pool.
function write(quad,face,frame) {
  lyric(quad,face,frame.i,frame.phase);
  const project=figure((u,v,h)=>face(u,v,h+2));
  const path = penStroke(frame);
  engrave(quad,project,[path],rose,null,false,1.02);
  if (frame.phase===1) return;
  const [x,y] = path.at(-1);
  for (const [r,h,ink] of [[.042,2,0xca276a],[.027,3,0xfffbbe]])
    quad(project(x-r,y,h),project(x,y+r,h),project(x+r,y,h),project(x,y-r,h),ink);
}

// Read clockwise from the first flower to the sun. The little stones have
// the same outlines as the platforms, even for the last tiny facial marks.
function scoreMap({quad,tri,face},visited,players) {
  const point=(x,y,h)=>face(-x,y,h);
  const rect=(x,y,w,h,d,ink)=>quad(point(x,y,d),point(x+w,y,d),
    point(x+w,y+h,d),point(x,y+h,d),ink);
  for (let i=0;i<STONES.length;i++) {
    const stone=STONES[i], down=players[i], passed=visited & (1<<i);
    const a=(i/(STONES.length-1)-.5)*4.88;
    const x=.666*Math.sin(a), y=.035+.696*Math.cos(a);
    const stroke=(u,v,h)=>point(1.26*u,.055+1.04*v,(down ? .021 : passed ? .013 : .005)+.004*h);
    // Leave a gap between the two eyes and the mouth, even in a chord.
    const weight=i>=STONES.length-3 ? .65 : down ? 1.1 : passed ? .87 : .62;
    engrave(quad,stroke,[IMAB[i]],down ? 0xf4ffec : passed ? 0xd89a63 : 0x8e7a87,
      down ? 0x29dabb : 0x241d30,false,weight);
    const adjacent=players[i-1] || players[i+1];
    const r=(down ? adjacent ? .084 : .098 : .071)/stone.radius;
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
    const size=Math.min(.104,(adjacent ? .116 : .19)/cols);
    seats.forEach((seat,j)=>{
      const count=Math.min(cols,seats.length-Math.floor(j/cols)*cols);
      const u=x+(j%cols-count/2)*size, v=y+(rows/2-Math.floor(j/cols)-1)*size;
      rect(u,v,size,size,.018,0x19152a);
      rect(u+.1*size,v+.1*size,.8*size,.8*size,.022,seatColor(seat));
      for (const dx of [.24,.6]) rect(u+dx*size,v+.46*size,.16*size,.23*size,.026,0x19152a);
    });
  }

  // The highest landing survives a jump, a fall or a player leaving.
  const score=(32-Math.clz32(visited))+'/'+STONES.length, unit=.03;
  let left=.075-smallWidth(score)*unit/2;
  for (const ch of score) {
    for (const r of smallGlyphs[ch].rects)
      rect(left+r.left*unit,-.64+r.y*unit,(r.right-r.left)*unit,r.h*unit,.01,0xecc990);
    left+=smallGlyphs[ch].advance*unit;
  }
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
function stoneFace(stone,i) {
  const next=STONES[i+1] ?? stone, from=stone.summit ? STONES[i-1] : stone;
  const yaw=Math.atan2(next.x-from.x,next.z-from.z), dx=Math.sin(yaw), dz=Math.cos(yaw);
  const inner=Math.min(...stone.outline.map(([x,z])=>Math.hypot(x,z)));
  const size=inner*1.63;
  const project=(u,v,h)=>[size*(-dz*u+dx*v),.012+.005*h,size*(dx*u+dz*v)];
  return {project,yaw,size};
}

const mint=0x8bfbe2, rose=0xff80c7, paper=0xfff1b2, blue=0x201e42;
const clamp=t=>Math.min(1,Math.max(0,t));
const ease=t=>clamp(t)**2*(3-2*clamp(t));
const rim=(stone,scale,h)=>stone.outline.map(([x,z])=>[x*scale,h,z*scale]);

// Use the very same perimeter fan for a whole stone and the pieces that
// peel off it. The flat drawing surface has just one narrow coloured edge.
function shell({tri,quad},stone,ink,lo=0,hi=stone.outline.length) {
  const face=rim(stone,.965,0), edge=rim(stone,1,-.043);
  const seam=rim(stone,.996,-.15), foot=rim(stone,.91,-.4);
  const top=[0,0,0], bottom=[0,-.4,0];
  for (let j=lo;j<hi;j++) {
    const k=(j+1)%face.length;
    tri(top,face[j],face[k],[blue,0x10142e,0x10142e]);
    quad(face[j],face[k],edge[k],edge[j],ink);
    quad(edge[j],edge[k],seam[k],seam[j],[ink,ink,tint(ink,.65),tint(ink,.65)]);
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

function slab(stone,i,project,filled=false) {
  const ink=stone.summit ? gold : stone.heat>.54 ? 0xe274ae : 0x58baba;
  return model(mesh=>{
    shell(mesh,stone,ink);
    cone(mesh,stone,tint(ink,.55),0);
    carving(mesh.quad,figure(project),i);
    if (filled) write(mesh.quad,project,{i,phase:1});
    else lyric(mesh.quad,project,i);
  });
}

function keyLight(stone) {
  const ink=rose, base=0x63336a, white=0xfffadd;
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
  return poses[index] ??= model(({quad,tri})=>{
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
        for (let j=1;j<path.length;j++)
          tri(root,project(...path[j-1],0),project(...path[j],0),[0x26184c,edge,edge]);
      }
      const ink=left ? mint : right ? rose : paper;
      const weight=i>=17 ? .67 : .94;
      for (const side of [-1,1])
        engrave(quad,(u,v,h)=>project(u,v,side*(h+1)),[path],ink,0x281336,false,weight);
    }
  });
}

// Bake the resting butterfly into pad coordinates once. A tilted gold
// stone can then carry the entire drawing until the wings lift off.
function restingWings(face) {
  const mesh=wings(0).slice();
  for (let j=0;j<mesh.length;j+=6) {
    const [x,,z]=face.project(-mesh[j],mesh[j+1],0);
    mesh[j]=x;
    mesh[j+1]=.025-mesh[j+2]*face.size;
    mesh[j+2]=z;
  }
  return mesh;
}

const summit=STONES.at(-1), hatch=.78;
function takeOff(draw,face,age,left) {
  const t=age-hatch;
  if (t<=0 || left<=0) return;
  const lift=ease((t-.12)/.62), fly=ease((t-1)/3);
  const a=face.yaw-1.35*fly, d=5.3*ease(t/.55)+6*fly;
  const size=(face.size+1.85*lift+3.4*fly)*ease(left/.48);
  const flap=(.47-.43*Math.cos(t*9.5))*lift;
  draw(wings(flap),summit.x+d*Math.sin(a),summit.y+.03+(2.3+.21*Math.sin(t*5))*lift+6*fly,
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

function release(draw,stone,face,place,t,left) {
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
  draw(wings(flap),Math.sin(a)*d,y+.03+2.12*lift+4.2*u,Math.cos(a)*d,
    face.yaw-2.6*u,Math.PI/2*(1-lift),scale,.26*Math.sin(t*5)*lift);
}

export function obbyStones(texture) {
  const ready=north.plug(texture,({quad,face})=>
    engrave(quad,(u,v,h)=>face(-1.4*u,1.18*v+.115,.006+.005*h),IMAB,light,shadow,false,.69));
  const drawHatch=wingHatch(ready), gem=crystal(), players=new Uint16Array(STONES.length);
  const faces=STONES.map(stoneFace);
  let bed,wall;
  return (draw,run,tick,still,lights,speakers,pressure,popAt,enabled = true) => {
    if (!enabled) return north.press(draw,mutedStone(ready),.6);
    if (popAt!=null) return drawHatch(draw,tick-popAt,still);
    if (!run) return draw(ready,0,0,0);
    const held=heldPads(run,players), visited=visitedPads(run);
    if (wall?.visited!==visited || players.some((bits,i)=>bits!==wall.players[i]))
      wall={visited,players:players.slice(),mesh:north.plug(texture,m=>scoreMap(m,visited,players))};
    north.press(draw,wall.mesh,buttonDepth(run,tick));
    const rise=spikeRise(run,tick);
    if (rise===1 || (!still && rise>0)) draw(bed ??= model(spikeBed),0,-.75*(1-rise),0);

    const win=run.summitAt!=null && !still, age=(tick-run.summitAt)/HZ, left=(run.until-tick)/HZ;
    for (let i=0;i<STONES.length;i++) {
      const stone=STONES[i], face=faces[i];
      const {angle,track,radius,n}=stone;
      // The cascade follows the room's actual loss of footholds. Idle
      // resets still fold quietly, and reduced motion has no debris.
      const fold=stoneFoldAt(run,i);
      if (win && tick>fold) {
        const t=(tick-fold)/HZ;
        if (t<1.58 && left>0) release(draw,stone,face,stoneAt(stone,run,fold),t,left);
        continue;
      }
      const t=stoneRise(run,tick,i);
      if (t<=0 || (still && t<1)) break;
      const {x,y,z,shift,pitch=0,roll=0}=stoneAt(stone,run,tick);
      face.slab ??= slab(stone,i,face.project);
      if (t<1) {
        const a=angle+.38*(1-t), r=(track+shift)*(.76+.24*t);
        const start=Math.max(.96,obbyWater(run,tick)+.14);
        draw(face.slab,r*Math.sin(a),y-Math.min(y-start,4.5)*(1-t),
          r*Math.cos(a),a-angle,0,.22+.78*t);
        continue;
      }
      // The rim, ink, speaker and light turn as one rigid body.
      const place=mesh=>pitch || roll ? draw(mesh,x,y,z,0,pitch,1,roll) : draw(mesh,x,y,z);
      const down=held.has(n), voice=speakers?.get(n);
      const played=down || run.steps.some(([,step])=>step===n);
      // A wave of completed drawings runs down the spiral before it opens.
      const finished=win && age>hatch+.071*(STONES.length-n);
      if (finished) {
        place(face.gold ??= model(m=>shell(m,stone,gold)));
        if (!stone.summit) {
          if (pitch || roll) place(face.resting ??= restingWings(face));
          else draw(wings(0),x,y+.025,z,face.yaw,Math.PI/2,face.size);
        }
      } else if (still && played) place(face.filled ??= slab(stone,i,face.project,true));
      else place(face.slab);

      const next=run.summitAt==null && (run.steps.length ? run.steps.some(([,step])=>step===i) : !i);
      if (!still && !finished && (played || next)) {
        // Finish the stroke in the air, as on the score. Only a pad
        // ahead of a climber demonstrates its stroke on repeat.
        const frame=played ? butterflyFrame(n,down ? (tick-held.get(n))/HZ : null)
          : {i,phase:Math.min(1,Math.floor(((tick-run.startedAt)/HZ%1.74)*24)/24)};
        // Both the HUD and this pen cut the same path by distance.
        const strokes=face.strokes ??= [];
        const mark=strokes[Math.round(24*frame.phase)] ??= model(({quad})=>write(quad,face.project,frame));
        place(mark);
      }
      if (down || voice) {
        const key=face.key ??= keyLight(stone);
        if (down) {
          place(key.lit);
          lights?.push([key.spill,x,0,z],pitch || roll ? [key.rays,x,y,z,0,pitch,roll] : [key.rays,x,y,z,0]);
        }
        if (!still) {
          const level=voice?.level ?? padVolume(run,n)*.48;
          const index=Math.round(level*10);
          place(key.cones[index] ??= model(m=>cone(m,stone,mint,.4+index*.1)));
          if (level>.08) pressure?.(x,y,z,radius,level);
        }
      }
      if (stone.summit && run.summitAt==null && !run.steps.some(([,step])=>step===n))
        draw(gem,x,y+1.4+(still ? 0 : .1*Math.sin(tick/22)),z,still ? 0 : tick/45);
    }
    if (win) takeOff(draw,faces.at(-1),age,left);
  };
}
