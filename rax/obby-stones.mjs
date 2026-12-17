import { HZ } from './world.mjs';
import { butterflyFrame, engrave, IMAB, padGlyph, penStroke } from './stone-glyphs.mjs';
import { model, tint } from './paint.mjs';
import { OBBY_BUTTON, STONES, POOL_SPIKES, buttonDepth, heldPads, padVolume, stoneAt, stoneRise } from './obby.mjs';
import { edgePoint } from './obby-shapes.mjs';

const gold = 0xffcb55, light = 0xffef9e, shadow = 0x392937;
const turn = Math.PI*2;
const c = Math.cos(.34), s = Math.sin(.34);
const {x:bx, y:by, z:bz, edge, bearing} = OBBY_BUTTON;
const nx = Math.sin(bearing), nz = Math.cos(bearing);
const face = (u,v,d) => [bx+nz*u+nx*(s*v-c*d), by+c*v+s*d, bz-nx*u+nz*(s*v-c*d)];
const rim = (scale,d) => edge.map(([x,y,z]) => {
  const u = (x-bx)*nz-(z-bz)*nx;
  const v = (y-by)*c+((x-bx)*nx+(z-bz)*nz)*s;
  return face(u*scale,v*scale,d);
});

function band(quad, a, b, ink) {
  for (let i=0; i<a.length; i++) {
    const j = (i+1)%a.length;
    quad(a[i],a[j],b[j],b[i],typeof ink === 'function' ? ink(i) : ink);
  }
}

// The socket stays in the bank. The whole plug, including its sides, slides
// in along the normal. Its outline follows the split grout of the actual cell.
export function obbySocket({quad,tri}) {
  const lip = rim(.96,.18), back = rim(.91,-.61);
  band(quad,edge,lip,i=>tint(0x847268,.82+.16*Math.sin(i)));
  band(quad,lip,back,0x27202d);
  for (let i=0; i<back.length; i++) tri(face(0,0,-.61),back[i],back[(i+1)%back.length],0x191620);
}

// A small bright nib leads the pink stroke. Lift the ink above the groove
// so it stays legible from a grazing angle across the pool.
function write(quad,project,frame) {
  const path = penStroke(frame);
  engrave(quad,project,[path],0xff80c7,null,false,.78);
  if (frame.phase===1) return;
  const [x,y] = path.at(-1);
  for (const [r,h,ink] of [[.046,2,0xa7206b],[.029,3,0xfffbbe]])
    quad(project(x-r,y,h),project(x,y+r,h),project(x+r,y,h),project(x,y-r,h),ink);
}

function button(texture, frame) {
  return model(({quad,tri}) => {
    const base = rim(.86,-.05), shoulder = rim(.88,.69), top = rim(.77,.8);
    band(quad,base,shoulder,i=>tint(0x776054,.85+.22*Math.cos(i*.9)));
    band(quad,shoulder,top,i=>tint(0xeac392,.87+.17*Math.cos(i*.55+2)));
    for (let i=0; i<top.length; i++) {
      const pts = [face(0,0,.8),top[i],top[(i+1)%top.length]];
      tri(...pts,[0x74645d,0x594a46,0x66524a],{texture,uv:pts.map(([x,y])=>[x/1.7,y/1.7])});
    }
    const project=(u,v,h)=>face(-1.4*u,1.18*v+.115,.806+.005*h);
    if (!frame) engrave(quad,project,IMAB,light,shadow,false,.69);
    else {
      engrave(quad,project,padGlyph(frame.i-1),0x7fffe1,shadow,false,.69);
      engrave(quad,project,[IMAB[frame.i]],null,shadow,false,.69);
      write(quad,project,frame);
    }
  });
}

// Crown, shade, new growth. Clumps are baked once with each slab.
const moss = [
  [0x90c949,0x39723c,0xf5fa87],[0x58ab76,0x214e45,0x99f1b2],
  [0xa5be42,0x415b2d,0xf3e769],[0x63b455,0x285f44,0xb8e56d],
  [0x6db6a0,0x235057,0xa3f5ce],[0x9ab761,0x415029,0xe3f887],
  [0x609551,0x284d47,0xcbf586],
];
const petals = [0xfffcdf,0xffb4d9,0xffe679,0x81dbff,0xffb679];

function meadow(tri,stone,i,[leaf,shade,tip]) {
  let state = 77153*(i+1);
  const noise = () => (state = Math.imul(state,1664525)+1013904223 >>> 0)/4294967296;
  const {outline}=stone, bloom=petals[i%petals.length];
  const density = Math.ceil(56*(1-stone.heat));
  for (let j=0;j<density;j++) {
    // Scatter the high grass along the perimeter. Leave the sign clear.
    const [u,v] = edgePoint(outline,(j+noise())/density), reach = Math.hypot(u,v);
    const dx = u/reach, dz = v/reach;
    const d = reach*(.71+.22*noise());
    const x = d*dx, z = d*dz;
    const size = .065+noise()*.115;
    for (let k=-1;k<=1;k++) {
      const h = size*(.6+noise()), w=.04+.055*noise(), lean=.10*k;
      tri([x-w*dz,.005,z+w*dx],[x+w*dz,.005,z-w*dx],
        [x+lean*dz+.035*dx,h,z-lean*dx+.035*dz],[shade,leaf,noise()<.6?tip:leaf]);
    }
    if (stone.heat<.45 && j%5===i%5) {
      // Tip the flowers out to the player coming up from below.
      const y=size+.14+noise()*.12, width=.135+noise()*.085;
      tri([x-.026*dz,0,z+.026*dx],[x+.026*dz,0,z-.026*dx],[x,y,z],shade);
      tri([x,y*.35,z],[x-.05,y*.6,z],[x+.15*dz,y*.81,z-.15*dx],tip);
      const point = (u,v,h) => [x+width*(u*dz-.55*v*dx+h*dx),y+width*(v*.84+h*.55),z+width*(-u*dx-.55*v*dz+h*dz)];
      for(let k=0;k<6;k++) {
        const b=k*turn/6, u=Math.sin(b), v=Math.cos(b);
        const ink = j%2 ? bloom : 0xfff18c;
        const l=point(.76*u-.34*v,.76*v+.34*u,0), r=point(.76*u+.34*v,.76*v-.34*u,0);
        tri(point(0,0,0),l,r,[0xff913c,ink,ink]);
        tri(l,point(u,v,.16),r,[ink,0xfffdef,ink]);
        tri(point(0,0,.35),point(.31*u,.31*v,.12),point(.31*Math.sin(b+turn/6),.31*Math.cos(b+turn/6),.12),[light,gold,0xff8439]);
      }
    }
  }
  // Soft overhanging tufts can be read from below, before the next jump.
  for (let j=0;j<80;j++) {
    const [x,z]=edgePoint(outline,j/80), [u,v]=edgePoint(outline,(j+1)/80);
    const h=.12+noise()**2*.23;
    tri([x,-.045,z],[u,-.045,v],[(x+u)*.519,-h,(z+v)*.519],
      [leaf,noise()<.3?tip:leaf,shade]);
  }
}

// Black crusts split along the edge of the landing. Fissures end before
// the engraved sign.
function basalt({tri,quad},stone,i) {
  const count = Math.ceil(14*stone.heat);
  for (let j=0;j<count;j++) {
    const t=(j+.27+Math.sin(i*3+j)*.21)/count;
    const p=(d,u,h)=>{
      const [x,z]=edgePoint(stone.outline,1+t+u*.09);
      return [x*d,h,z*d];
    };
    const length=.62+.1*Math.sin(i+j*4);
    const ink = j%2 ? 0xff4419 : 0xff8721;
    quad(p(.93,-.074,.004),p(.77,.045,.004),p(.77,.142,.004),p(.93,.065,.004),
      [0xb41226,ink,light,0xff5312]);
    tri(p(.77,.045,.004),p(.77,.142,.004),p(length,-.12,.004),[ink,light,0xcf1427]);
    tri(p(.8,.109,.004),p(.83,.08,.004),p(.71,.33,.004),ink);
    // Split chunks of the underside hang over a bright cross-section.
    const l=p(.96,-.22,-.22), m=p(1,0,-.1), b=p(.87,.07,-.51-.27*Math.sin(i+j)**2);
    tri(l,m,b,[0x702134,ink,0x201421]);
    tri(m,p(.95,.28,-.2),b,[0x551f35,0x261929,0x120f1b]);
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

// Right and forward from the climber's point of view. The last landing
// faces the direction of arrival, with room for the finished drawing.
function stoneFace(stone,i) {
  const next=STONES[i+1] ?? stone, from=stone.summit ? STONES[i-1] : stone;
  const a=Math.atan2(next.x-from.x,next.z-from.z), dx=Math.sin(a), dz=Math.cos(a);
  const r=stone.radius, size=stone.summit ? 1.26 : .94;
  const at=(x,z,h)=>[r*(-dz*x+dx*z),h,r*(dx*x+dz*z)];
  const project=(u,v,h)=>at(size*u,size*v-(stone.summit ? 0 : .11),.011+.005*h);
  return {at,project};
}

// A flat target under the drawing, with a down-firing speaker facing the
// pool. The rubber surround stays bolted to the moving slab.
const circle=(radius,y)=>Array.from({length:20},(_,i)=>{
  const a=turn*i/20;
  return [Math.sin(a)*radius,y,Math.cos(a)*radius];
});
function speaker({quad,tri},stone,seam) {
  const ring=(r,y)=>circle(r*stone.radius,y);
  const rim=ring(.4,.004), rubber=ring(.36,.006), paper=ring(.30,.005), cap=ring(.115,.006);
  band(quad,rim,rubber,i=>i%5===0 ? 0xe9f8fa : tint(seam,.74));
  band(quad,rubber,paper,[0x12162a,0x12162a,0x595367,0x595367]);
  band(quad,paper,cap,i=>[0x1a1a34,0x1a1a34,tint(seam,.39+.18*Math.cos(i*turn/20)),0x555673]);
  const lip=ring(.49,-.424), surround=ring(.45,-.48), inner=ring(.37,-.455), dome=ring(.17,-.43);
  band(quad,lip,surround,i=>i%5 ? seam : 0xf6ffff);
  band(quad,surround,inner,0x101427);
  band(quad,inner,dome,[0x58657e,0x58657e,0x151a30,0x151a30]);
  for(let j=0;j<cap.length;j++) {
    const k=(j+1)%cap.length;
    tri(cap[j],cap[k],[0,.007,0],[0x121a31,0x121a31,seam]);
    tri(dome[k],dome[j],[0,-.50,0],[0x525971,0x525971,seam]);
  }
}

// The voice drives the cone, the level bars around the target and the
// air above or below it. Keep the inlaid drawing readable at the centre.
function diaphragm(stone,ink,level) {
  return model(({quad,tri})=>{
    const ring=(r,h)=>circle(stone.radius*r,h);
    const lip=ring(.45,-.515), inside=ring(.38,-.535), dome=ring(.155,-.54-.12*level);
    band(quad,lip,inside,[ink,ink,0x19142c,0x19142c]);
    band(quad,inside,dome,[0x12162b,0x12162b,0x677795,0x677795]);
    const center=[0,-.60-.13*level,0];
    for(let j=0;j<20;j++) {
      const k=(j+1)%20;
      tri(dome[k],dome[j],center,[ink,ink,0xfffbeb]);
      const a=j*turn/20, b=a+turn/26;
      const at=(a,r)=>[r*stone.radius*Math.sin(a),.009,r*stone.radius*Math.cos(a)];
      const r=.4+.123*level*(j%2 ? .56 : 1);
      quad(at(a,.358),at(b,.358),at(b,r),at(a,r),[0xffffff,0xffffff,ink,ink]);
    }
  });
}

function slab(stone, i, texture) {
  const {summit,heat} = stone;
  const hot = heat>=.54;
  const turf = hot ? [0x49303c,0x180f21,0xff8841] : heat>.23 ?
    [0xc27937,0x68243a,0xffd460] : moss[(i*3)%moss.length];
  const [stoneInk,shade] = turf;
  const seam = summit ? light : hot ? 0xff4717 : heat>.2 ? 0xff9833 : [gold,0x7bfad4,0xffafdc][i%3];
  // A broken arris above a vein of colour. Keep the walkable surface flat.
  const ring = (scale,y,rough=0) => stone.outline.map(([x,z],j) =>
    [x*scale,y+rough*Math.sin(i*3+j*5),z*scale]);
  return model(({quad,tri}) => {
    const top = ring(.95,0), edge = ring(1,-.055);
    const vein = ring(.99,-.19,.024), line = ring(.99,hot ? -.29 : -.234,.024), low = ring(.91,-.36,.047);
    band(quad,top,edge,k=>tint(stoneInk,.67+.18*Math.cos(k*.78+i)));
    band(quad,edge,vein,k=>tint(hot ? 0x351830 : 0x8d7569,.85+.24*Math.cos(k*.78)));
    band(quad,vein,line,hot ? [0xffab24,seam,0xbc0924,seam] : seam);
    band(quad,line,low,k=>tint(hot ? 0x241321 : 0x615365,.85+.2*Math.cos(k*.78)));
    for (let j=0; j<top.length; j++) {
      const k = (j+1)%top.length;
      const pts = [[0,0,0],top[j],top[k]];
      const grass = heat<.25;
      tri(...pts,[grass ? tint(stoneInk,.78) : shade,tint(stoneInk,.86+.13*Math.cos(j+i)),stoneInk],
        grass ? null : {texture,uv:pts.map(([x,,z])=>[(x+i*.4)/1.7,z/1.7])});
      tri([0,-.42,0],low[k],low[j],hot ? [0x1a1424,0x401527,0x7d1e25] : tint(0x493f53,.95+.14*Math.cos(j)));
    }
    if (heat<.72) meadow(tri,stone,i,turf);
    if (heat>.25) basalt({tri,quad},stone,i);
    speaker({tri,quad},stone,seam);
    const {at,project}=stoneFace(stone,i);
    engrave(quad,project,padGlyph(i-1),light,shadow,false,.68);
    engrave(quad,project,[IMAB[i]],0xff9bd3,shadow,false,.78);
    if (!summit) {
      // Cut one chevron towards the next foothold, even on the bends.
      for (const [b,h,color] of [[.04,.006,0x4b3840],[0,.014,light]]) for (const sign of [-1,1]) {
        const x = (.23+b)*sign;
        quad(at(0,.67+b,h),at(x,.54+b,h),at(x,.43-b,h),at(0,.56-b,h),color);
      }
    }
  });
}

// A lit key changes the surface under the engraving. A separate expanding
// band makes a quiet pulse, and points out the next jump across the gap.
function keyLight(stone,ink,base) {
  const ring = (scale,h)=>stone.outline.map(([x,z])=>[x*scale,h,z*scale]);
  const white=0xffffed;
  const lit = model(({tri,quad})=>{
    const face=ring(.89,.001), rim=ring(1.012,-.025);
    for (let j=0;j<face.length;j++) tri([0,.001,0],face[j],face[(j+1)%face.length],[base,ink,ink]);
    band(quad,face,rim,[ink,ink,white,white]);
    band(quad,rim,ring(1.012,-.126),[white,white,ink,ink]);
    band(quad,ring(1.012,-.126),ring(.98,-.166),[ink,ink,base,base]);
    // Leave the speaker exposed in the middle of the lantern. Its frame
    // follows the stone's outline on the outside and the cone on the inside.
    const lip=ring(1.003,-.28), outer=ring(.93,-.415);
    const lens=stone.outline.map(([x,z])=>{
      const k=.46*stone.radius/Math.hypot(x,z);
      return [x*k,-.51,z*k];
    });
    band(quad,ring(1.003,-.17),lip,[base,base,ink,ink]);
    band(quad,lip,outer,[ink,ink,white,white]);
    band(quad,outer,lens,[ink,ink,base,base]);
  });
  const wave = model(({quad})=>{
    const crest = ring(.94,0);
    band(quad,ring(.84,0),crest,[ink,ink,white,white]);
    band(quad,crest,ring(.98,0),[white,white,ink,ink]);
  });
  // The Rax lens reads transparency in eighths from the red channel.
  // Put the shafts through the late pass so players remain visible in them.
  const lightThrough = (mesh,eighths)=>{
    for (let j=3;j<mesh.length;j+=6) mesh[j]+=2*(1+eighths);
    return mesh;
  };
  const length = Math.min(4.6,stone.y-.58);
  const rays = lightThrough(model(({quad})=>{
    const at=(a,d)=>[Math.sin(a)*stone.radius*(.56+.54*d),-.47-length*d,
      Math.cos(a)*stone.radius*(.56+.54*d)];
    for (let j=0;j<24;j++) {
      const a=j*turn/24, b=a+.145, d=.65+.35*Math.cos(j*8)**2;
      quad(at(a,0),at(b,0),at(b-.046,d),at(a+.046,d),[white,white,ink,ink]);
    }
  }),1);
  const spill = lightThrough(model(({tri,quad})=>{
    const rim = ring(.78,.013);
    band(quad,rim,ring(1.17,.013),[ink,ink,base,base]);
    for (let j=0;j<rim.length;j++)
      tri([0,.013,0],rim[j],rim[(j+1)%rim.length],[white,ink,ink]);
  }),2);
  return {lit,wave,rays,spill,ink,cones:[]};
}

// One drift of sparks per hot stone, shared across the last turn.
function embers() {
  return model(({tri})=>{
    for (let j=0;j<19;j++) {
      const a=turn*j/19, x=Math.cos(a),z=Math.sin(a), r=1.05+.13*Math.cos(j*43);
      const y=.37+.35*Math.sin(j*12.9), h=.035+.045*Math.cos(j*15)**2;
      const bottom=[x*r,y-h,z*r], top=[x*r+.026,y+h,z*r-.015];
      for (const [dx,dz] of [[.024,0],[0,.024]])
        for (const side of [-1,1]) tri(bottom,top,[x*r+dx*side,y,z*r+dz*side],[0xf92114,0xff7221,0xffec62]);
    }
  });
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

export function obbyStones(texture) {
  const ready = button(texture);
  const gem = crystal(), sparks = embers();
  const lamps = [[0xffe653,0x67aa33],[0x62ffef,0x148685],[0xffa2e7,0xa34e9c],[0xff9919,0xb5223c]];
  const slabs = [], keys = [];
  let bed, wall;
  return (draw,run,tick,still,lights,speakers,pressure) => {
    const depth = .53*buttonDepth(run,tick);
    if (!run) return draw(ready,0,0,0);
    const demo = butterflyFrame(0,(tick-run.startedAt)/HZ,still);
    if (wall?.i!==demo.i || wall.phase!==demo.phase)
      wall = {...demo,mesh:button(texture,demo)};
    draw(wall.mesh,nx*c*depth,-s*depth,nz*c*depth);
    const rise = stoneRise(run,tick,0);
    if (rise===1 || (!still && rise>0)) draw(bed ??= model(spikeBed),0,-.75*(1-rise),0);
    const held = heldPads(run);
    for (let i=0; i<STONES.length; i++) {
      const t = stoneRise(run,tick,i);
      if (t<=0 || (still && t<1)) break;
      const stone=STONES[i], {angle,summit,track,radius,heat} = stone;
      const {x,y,z,shift} = stoneAt(stone,run,tick);
      slabs[i] ??= slab(stone,i,texture);
      if (t===1) draw(slabs[i],x,y,z);
      else {
        const a = angle+.38*(1-t), r = (track+shift)*(.76+.24*t);
        draw(slabs[i],r*Math.sin(a),y-Math.min(y-.96,4.5)*(1-t),
          r*Math.cos(a),a-angle,0,.22+.78*t);
        continue;
      }
      const down = held.has(i+1), next = held.has(i) || (!i && !run.steps.length);
      const voice=speakers?.get(i+1);
      const key = (down || next || voice) && (keys[i] ??= keyLight(stone,...lamps[heat>.55 ? 3 : i%3]));
      if (down) {
        draw(key.lit,x,y,z);
        const frame=butterflyFrame(i+1,(tick-held.get(i+1))/HZ,still);
        if (frame.phase<1) {
          if (key.stroke?.phase!==frame.phase) {
            const {project}=stoneFace(stone,i);
            const above=(u,v,h)=>project(u,v,h+2);
            key.stroke={phase:frame.phase,mesh:model(({quad})=>{
              engrave(quad,above,[IMAB[i]],null,shadow,false,.78);
              write(quad,above,frame);
            })};
          }
          draw(key.stroke.mesh,x,y,z);
        }
        if (lights) {
          lights.push([key.spill,x,0,z]);
          const swivel = still ? 0 : .16*Math.sin((tick-held.get(i+1))/HZ*2.4);
          lights.push([key.rays,x,y,z,swivel]);
        }
      }
      if (!still && (down || voice)) {
        const age=voice?.age ?? Math.max(0,tick-held.get(i+1))/HZ;
        const heldLevel=down ? padVolume(run,i+1) : 0;
        const level=voice?.level ?? heldLevel*.64*Math.exp(-age*5);
        const excursion=Math.min(1,level+heldLevel*(.07+.05*Math.cos(age*28)));
        const index=Math.round(excursion*10);
        draw(key.cones[index] ??= diaphragm(stone,key.ink,index/10),x,y,z);
        if (excursion>.08) pressure?.(x,y,z,radius,excursion);
      }
      if (!still && (down || next)) {
        const phase = Math.max(0,tick-(held.get(i+1) ?? held.get(i) ?? run.startedAt))/(HZ*1.24)%1;
        if (phase<.86) draw(key.wave,x,y+.008,z,0,0,down ? .18+.9*phase : .58+.43*phase);
      }
      if (!still && heat>.55) {
        const lift = tick/HZ*.83+i*2.3;
        draw(sparks,x,y-.25+.42*Math.sin(lift),z,angle+.17*Math.cos(lift),0,radius);
      }
      if (!summit) continue;
      const age = (tick-run.summitAt)/HZ;
      if (!still && age>=0 && age<1.6) {
        for (let j=0; j<12; j++) {
          const a = turn*j/12+age, r = .4+age*2.3;
          draw(gem,x+r*Math.sin(a),y+1.4+age*(5-age*3.4),z+r*Math.cos(a),a,age,.33*(1-age/1.6));
        }
      } else if (!run.steps.some(([,n])=>n===STONES.length)) {
        // Keep the summit clear at eye level until the last climber leaves.
        draw(gem,x,y+1.4+(still ? 0 : .1*Math.sin(tick/22)),z,still ? 0 : tick/45);
      }
    }
  };
}
