import { HZ } from './world.mjs';
import { engrave, IMAB, padGlyph } from './stone-glyphs.mjs';
import { model, tint } from './paint.mjs';
import { OBBY_BUTTON, STONES, SPIRAL, buttonDepth, heldPads, stoneAt, stoneRise } from './obby.mjs';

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

function button(texture, ink) {
  return model(({quad,tri}) => {
    const base = rim(.86,-.05), shoulder = rim(.88,.69), top = rim(.77,.8);
    band(quad,base,shoulder,i=>tint(0x776054,.85+.22*Math.cos(i*.9)));
    band(quad,shoulder,top,i=>tint(0xeac392,.87+.17*Math.cos(i*.55+2)));
    for (let i=0; i<top.length; i++) {
      const pts = [face(0,0,.8),top[i],top[(i+1)%top.length]];
      tri(...pts,[0x74645d,0x594a46,0x66524a],{texture,uv:pts.map(([x,y])=>[x/1.7,y/1.7])});
    }
    engrave(quad,(u,v,h)=>face(-1.4*u,1.18*v+.115,.805+.009*h),IMAB,ink,shadow);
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
  const r=stone.radius, bloom=petals[i%petals.length];
  const density = Math.ceil(56*(1-stone.heat));
  for (let j=0;j<density;j++) {
    // Scatter the high grass along the perimeter. Leave the sign clear.
    const a = turn*(j+noise())/density, dx=Math.cos(a), dz=Math.sin(a);
    const d = r*(.63+.28*noise())/Math.max(Math.abs(dx),Math.abs(dz));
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
  for (let k=0;k<4;k++) {
    const dx=Math.round(Math.cos(k*turn/4)), dz=Math.round(Math.sin(k*turn/4));
    for (let j=0;j<18;j++) {
      const u=r*(j-8.5)/10, x=dx*r-dz*u,z=dz*r+dx*u;
      const h=.12+noise()**2*.23;
      tri([x-.14*dz,-.06,z+.14*dx],[x+.14*dz,-.06,z-.14*dx],
        [x+dx*.045,-h,z+dz*.045],[leaf,noise()<.3?tip:leaf,shade]);
    }
  }
}

// Black crusts split along the edge of the landing. Fissures end before
// the engraved sign. The ivory-tipped spikes are the only lethal surface.
function basalt({tri,quad},stone,i) {
  const {radius:r,heat} = stone;
  for (let j=0;j<Math.ceil(14*heat);j++) {
    const a=turn*(j+Math.sin(i*3+j)*.21)/Math.ceil(14*heat)+i*.93;
    const dx=Math.cos(a), dz=Math.sin(a), reach=r/Math.max(Math.abs(dx),Math.abs(dz));
    const p=(d,u,h)=>[dx*d*reach-dz*u,h,dz*d*reach+dx*u];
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

function thorns({tri,quad},spikes) {
  for (const {x,z,h,r} of spikes) {
    const ring = (w,y) => Array.from({length:6},(_,i)=>[x+w*Math.sin(turn*i/6),y,z+w*Math.cos(turn*i/6)]);
    const root=ring(r*1.16,.004), collar=ring(r,.125), rim=ring(r*.47,h*.63);
    band(quad,root,collar,j=>j%2 ? 0x461432 : 0x811332);
    band(quad,collar,rim,j=>[0xff5540,0xfd113d,0x9e1234,0xc40e39,0xff2843,0xff7854][j]);
    for(let j=0;j<6;j++) tri(rim[j],rim[(j+1)%6],[x,h,z],[0xff5840,0xff9172,0xffffce]);
  }
}

function slab(stone, i, texture) {
  const {radius:r, summit,heat} = stone;
  const hot = heat>=.54;
  const turf = hot ? [0x49303c,0x180f21,0xff8841] : heat>.23 ?
    [0xc27937,0x68243a,0xffd460] : moss[(i*3)%moss.length];
  const [stoneInk,shade] = turf;
  const seam = summit ? light : hot ? 0xff4717 : heat>.2 ? 0xff9833 : [gold,0x7bfad4,0xffafdc][i%3];
  // A broken arris above a vein of colour. Keep the walkable surface flat.
  const corner = .12+.035*(i%3);
  const outline = [[-1+corner,-1],[.79,-1],[1,-.78],[1,1-corner],
    [.85,1],[-.82,1],[-1,.82],[-1,-1+corner]];
  const ring = (scale,y,rough=0) => outline.map(([x,z],j) =>
    [x*r*scale,y+rough*Math.sin(i*3+j*5),z*r*scale]);
  return model(({quad,tri}) => {
    const top = ring(.94,0), edge = ring(1,-.074);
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
    thorns({tri,quad},stone.spikes);
    if (summit) engrave(quad,(u,v,h)=>[-2.5*u,.012+.01*h,2.5*v],IMAB,light,shadow);
    else {
      // Cut one chevron towards the next foothold, even on the bends.
      const next = STONES[i+1];
      const a = Math.atan2(next.x-stone.x,next.z-stone.z), dx = Math.sin(a), dz = Math.cos(a);
      const at = (x,z,h) => [r*(dz*x+dx*z),h,r*(dx*x-dz*z)];
      engrave(quad,(u,v,h)=>at(.62*u,.61*v-.075,.011+.01*h),padGlyph(i),light,shadow);
      for (const [b,h,color] of [[.07,.006,0x4b3840],[0,.014,light]]) for (const sign of [-1,1]) {
        const x = (.33+b)*sign;
        quad(at(0,.76+b,h),at(x,.5+b,h),at(x,.35-b,h),at(0,.61-b,h),color);
      }
    }
  });
}

// A lit key changes the surface under the engraving. A separate expanding
// band makes a quiet pulse, and points out the next jump across the gap.
function keyLight(ink,base) {
  const ring = (size,h)=>Array.from({length:24},(_,i)=>{
    const dx=Math.sin(i*turn/24), dz=Math.cos(i*turn/24);
    const d = size/Math.max(.78,Math.abs(dx),Math.abs(dz));
    return [dx*d,h,dz*d];
  });
  const white=0xffffed;
  const lit = model(({tri,quad})=>{
    const face=ring(.89,.001), rim=ring(1.012,-.025);
    for (let j=0;j<face.length;j++) tri([0,.001,0],face[j],face[(j+1)%face.length],[base,ink,ink]);
    band(quad,face,rim,[ink,ink,white,white]);
    band(quad,rim,ring(1.012,-.126),[white,white,ink,ink]);
    band(quad,ring(1.012,-.126),ring(.98,-.166),[ink,ink,base,base]);
  });
  const wave = model(({quad})=>{
    const crest = ring(.94,0);
    band(quad,ring(.84,0),crest,[ink,ink,white,white]);
    band(quad,crest,ring(.98,0),[white,white,ink,ink]);
  });
  return {lit,wave};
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
  const ready = button(texture,light), pressed = button(texture,0x7fffe1);
  const gem = crystal(), sparks = embers();
  const keys = [keyLight(0xffe653,0x67aa33),keyLight(0x62ffef,0x148685),
    keyLight(0xffa2e7,0xa34e9c),keyLight(0xff9919,0xb5223c)];
  const slabs = [];
  return (draw,run,tick,still) => {
    const depth = .53*buttonDepth(run,tick);
    draw(run ? pressed : ready,nx*c*depth,-s*depth,nz*c*depth);
    if (!run) return;
    const held = heldPads(run);
    for (let i=0; i<STONES.length; i++) {
      const t = stoneRise(run,tick,i);
      if (t<=0 || (still && t<1)) break;
      const stone=STONES[i], {angle,summit,radius,heat} = stone;
      const {x,y,z,shift} = stoneAt(stone,run,tick);
      slabs[i] ??= slab(stone,i,texture);
      if (t===1) draw(slabs[i],x,y,z);
      else {
        const a = angle+.48*(1-t), r = (SPIRAL.radius+shift)*(.67+.33*t);
        draw(slabs[i],SPIRAL.x+r*Math.sin(a),y-Math.min(y+.38,4.5)*(1-t),
          SPIRAL.z+r*Math.cos(a),a-angle,0,.22+.78*t);
        continue;
      }
      const down = held.has(i+1), next = held.has(i) || (!i && !run.steps.length);
      const key = keys[heat>.55 ? 3 : i%3];
      if (down) draw(key.lit,x,y,z,0,0,radius);
      if (!still && (down || next)) {
        const phase = Math.max(0,tick-(held.get(i+1) ?? held.get(i) ?? run.startedAt))/(HZ*1.24)%1;
        if (phase<.86) draw(key.wave,x,y+.008,z,0,0,radius*(down ? .18+.9*phase : .58+.43*phase));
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
