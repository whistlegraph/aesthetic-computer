import { eyeHeightOf, HZ, SCHEME_LEAD, STAGE_HALF } from './world.mjs';
import { SERVE } from './bowl-soccer.mjs';
import { BALL } from './ball.mjs';
import { model } from './paint.mjs';
import { arrival } from './bowl-ship.mjs';
import { bowlDome } from './skate-bowl.mjs';

const mint = 0x58ffda, pink = 0xff438e, gold = 0xffcc42;
const party = [gold, mint, pink, 0x91aeff, 0xff762d, 0xfff8bd];
const clamp = n => Math.max(0, Math.min(1, n));
const smooth = n => clamp(n)**2 * (3-2*clamp(n));

export const raxballRival = p => p?.alive && p.raxball !== false && !p.midlife && !p.skyEntry && !p.seaTicks &&
  Math.hypot(p.x,p.z) < STAGE_HALF+1;

export function raxballFrame(sample, tick, still) {
  const panel = sample?.panels;
  if (panel?.scheme !== 'soccer' || panel.phase === 'ready') return null;
  const {phase, winner} = panel;
  const play = phase === 'play' || phase === 'pop';
  const elapsed = Math.max(0, (tick-panel.startedAt)/HZ);
  const pop = elapsed - SCHEME_LEAD/HZ;
  const done = phase === 'drop' || phase === 'close' || phase === 'scored';
  const scored = done && winner != null;
  const end = done ? Math.max(0, (tick-panel.endedAt)/HZ) : -1;
  const hit = sample.contacts;
  const hitAge = h => h && play && !still ? Math.max(0,(tick-h.tick)/HZ) : -1;
  const strike = hitAge(hit?.kick), bop = hitAge(hit?.bop);
  const kick = strike < 0 ? 0 : clamp(1-strike/.42);
  const power = still ? 1 : done ? clamp(((scored ? 2.96 : 1.10)-end)/.48)
    : phase === 'countdown' ? .5 + .26*clamp(elapsed/3) + .22*(1-elapsed%1)**3 : .86 + .14*kick;
  return {
    phase, still, power, elapsed, pop, play, scored, end, winner,
    ball:play ? sample : null, kick, strike, bop,
    wave:scored && !still && end<1.7 ? end*17 : 0,
    // 🔮 The glass goes up with the count and comes down once the ball is home.
    dome:still ? 1 : smooth(elapsed/1.7) * (done ? 1-smooth((end-(scored ? 2.25 : .45))/.65) : 1),
  };
}

// 🔮 The glass over the bowl (skate-bowl.mjs bowlDome; ball.mjs turns the ball
// back off it): panes from the lip up to wherever it has closed to, ribs on
// their joints and a lit edge while it is still closing. A red of 2k over
// the colour says how far each is seen through (lens-host.mjs).
const DOME = bowlDome(STAGE_HALF), DOME_FOOT = Math.atan2(DOME.lip-DOME.y, DOME.rim);
const AROUND = 48, UP = 14, glass = 0xbfeaff, rib = 0xeafcff;
const domePoint = (turn, lift, out = 0) => {
  const r = DOME.radius - out, flat = r*Math.cos(lift);
  return [flat*Math.cos(turn), DOME.y + r*Math.sin(lift), flat*Math.sin(turn)];
};
function sheer(mesh, from, to, k) {
  for (let i = from+3; i < to; i += 6) mesh[i] += 2*k;
}
const outsideDome = eye => eye && Math.hypot(eye.x,Math.max(0,eye.y-DOME.y),eye.z)>DOME.radius;
// The top is a single panorama. The six low courses are four score
// screens, centred on the cardinal axes and readable from the walk too.
// Reserve UV ranges -96 and -94 for LED glass and sky in all three lenses.
function pane(i,j,open,display,flip) {
  if (!display) return;
  const band=display.band ? 6 : 0, led=j<band;
  // With live coverage, the first course carries the score strip and
  // the five above it sample the camera's full render target directly.
  const live=led && display.camera!=null;
  const camera=live && j>0;
  const texture=camera ? display.camera : led ? display.film : display.sky;
  if (texture==null) return;
  const span=led ? AROUND/4 : AROUND, offset=led ? -96 : -94;
  const start=(i+(led ? span/2 : 0))%span;
  const point=(u,row)=>{
    const x=u/span, v=Math.min(row,open*UP);
    let y=1-(v-(led ? 0 : band))/(led ? band : UP-band);
    if (camera) {
      y=(v-1)/(band-1);
      if (!display.flipY) y=1-y;
    } else if (live) y=1-v*27/128;
    // Stay within the first and last texel at the seam (the lens repeats).
    return [offset+.002+.996*(led && flip ? 1-x : x),offset+.004+.992*y];
  };
  return {texture,uv:[point(start,j),point(start+1,j),point(start+1,j+1),point(start,j+1)]};
}
let whole, wholeKey;
export function domeMesh(game,display,eye) {
  const open = game.dome;
  if (!(open > .004)) return;
  const closed = open > .999, ball = game.ball;
  const gap = ball ? DOME.radius - Math.hypot(ball.x, ball.y-DOME.y, ball.z) - BALL.r : 9;
  const touch = !game.still && ball?.y > DOME.lip && gap < 1.6 ? 1-Math.max(0,gap)/1.6 : 0;
  // An observer at the rail sees both faces. Draw the far half first
  // and reverse only the near screens, keeping the far scores legible.
  const facing=outsideDome(eye) ? (4+Math.round(Math.atan2(eye.z,eye.x)*2/Math.PI))%4 : -1;
  const key=[display?.sky,display?.film,display?.camera,display?.flipY,display?.band,facing].join('/');
  if (closed && !touch && whole && key===wholeKey) return whole;
  const top = DOME_FOOT + (Math.PI/2-DOME_FOOT)*open, tau = 2*Math.PI;
  const rows = Math.max(1, Math.ceil(UP*open));
  const mesh = model(({quad,tri}) => {
    const lift = j => DOME_FOOT + (Math.PI/2-DOME_FOOT)*Math.min(j/UP,open);
    for (let k = 0; k < AROUND; k++) for (let j = 0; j < rows; j++) {
      const i = (k+(facing+1)*AROUND/4)%AROUND;
      const a = tau*i/AROUND, b = tau*(i+1)/AROUND, low = lift(j), high = lift(j+1);
      quad(domePoint(a,low), domePoint(b,low), domePoint(b,high), domePoint(a,high),
        (i+j)%2 ? glass : 0xa9dcf8,pane(i,j,open,display,facing>=0 && k>=AROUND*5/8 && k<AROUND*7/8));
    }
    // Keep the ribs at the edges of the live picture, clear of the ball.
    for (let j = 0; j < rows; j++) {
      const screens=display?.camera!=null && j<6;
      const step=screens ? AROUND/4 : 4;
      for (let i = screens ? step/2 : 0; i < AROUND; i += step) {
        const a = tau*i/AROUND, w = .045/DOME.radius/Math.max(.08,Math.cos(lift(j)));
        quad(domePoint(a-w,lift(j),.01), domePoint(a+w,lift(j),.01), domePoint(a+w,lift(j+1),.01), domePoint(a-w,lift(j+1),.01), rib);
      }
    }
    const w = .045/DOME.radius;
    for (let j = closed ? 2 : 0; j < rows; j += 2) for (let i = 0; i < AROUND; i++) {
      if (display?.camera!=null && j>0 && j<6) continue;
      const a = tau*i/AROUND, b = tau*(i+1)/AROUND, at = j ? lift(j) : DOME_FOOT+w;
      quad(domePoint(a,at-w,.01), domePoint(b,at-w,.01), domePoint(b,at+w,.01), domePoint(a,at+w,.01), rib);
    }
    // The closing edge, bright while it travels.
    if (!closed) for (let i = 0; i < AROUND; i++) {
      const a = tau*i/AROUND, b = tau*(i+1)/AROUND, e = .16/DOME.radius;
      quad(domePoint(a,top-e,.02), domePoint(b,top-e,.02), domePoint(b,top,.02), domePoint(a,top,.02), mint);
    }
    // Where the ball nears the glass, the glass lights under it.
    if (touch) {
      const far = Math.hypot(ball.x, ball.y-DOME.y, ball.z) || 1;
      const n = [ball.x/far, (ball.y-DOME.y)/far, ball.z/far];
      const side = Math.abs(n[1]) < .9 ? [0,1,0] : [1,0,0];
      const u = unit(cross(n,side)), v = cross(n,u), r = .5+1.5*touch, R = DOME.radius-.03;
      const rim = k => { const a = tau*k/20; return [0,1,2].map(c => R*n[c] + r*(Math.cos(a)*u[c]+Math.sin(a)*v[c]) + (c===1 ? DOME.y : 0)); };
      const mid = [R*n[0], DOME.y+R*n[1], R*n[2]];
      for (let k = 0; k < 20; k++) tri(mid, rim(k), rim(k+1), [0xffffff,mint,mint]);
    }
  });
  const ribs = rows*AROUND*36, edgeAt = mesh.length - (touch ? 20*18 : 0), ribsEnd = edgeAt - (closed ? 0 : AROUND*36);
  sheer(mesh, 0, ribs, 2);
  sheer(mesh, ribs, ribsEnd, 4);
  sheer(mesh, ribsEnd, edgeAt, 7);
  sheer(mesh, edgeAt, mesh.length, 2+Math.round(4*touch));
  if (closed && !touch) { whole = mesh; wholeKey=key; }
  return mesh;
}
// The sea crosses the cap on the same plane as the wash crossing the
// court. Intersect that plane with the sphere to get the curved leading
// edge. Behind it, water follows meridians downhill. Neither needs a
// second copy of the pictures or a change to the ball's collision plane.
const frontStart=arrival(DOME.radius), frontEnd=arrival(-DOME.radius);
const angleSpan=Math.PI/2-DOME_FOOT;
const beads=Array.from({length:216},(_,i)=>{
  const turn=i*2.399963, lift=DOME_FOOT+angleSpan*(.14+.82*((i*.75487766)%1));
  const [x,,z]=domePoint(turn,lift);
  return {turn,lift,x,z,delay:(i*.52849%1)*2.6,life:2.5+6.8*(i*.38157%1),size:.018+.048*(i*.18346%1)};
});
export function wetDome(game, wash, eye) {
  if (!wash || game.dome<=.004 || wash.age<frontStart || wash.age>frontEnd+12) return;
  const {age,angle}=wash, nx=Math.sin(angle), nz=Math.cos(angle);
  const top=DOME_FOOT+game.dome*angleSpan;
  const outside=outsideDome(eye), skin=outside ? -.04 : .085;
  const levels=[];
  const mesh=model(({quad})=>{
    const band=(a,b,c,d,ink,k)=>{
      quad(a,b,c,d,ink);
      levels.push(k);
    };
    // Thin ribbons of foam moving from the weather side to the lee.
    if (age<frontEnd+1.5 && !game.still) {
      const r=DOME.radius-skin, limit=DOME.y+DOME.radius*Math.sin(top);
      const at=(u,lag)=>{
        const t=(age-lag-frontStart)/(frontEnd-frontStart);
        const along=r*(1-2*clamp(t));
        const radius=Math.sqrt(Math.max(0,r*r-along*along));
        const low=Math.asin(Math.min(1,(DOME.y-DOME.lip)/Math.max(.001,radius)));
        const a=-low+u*(Math.PI+2*low);
        const side=radius*Math.cos(a);
        return [nx*along+nz*side,DOME.y+radius*Math.sin(a),nz*along-nx*side];
      };
      const edge=(i,j)=>{
        const u=i/80, wave=.05*Math.sin(44*u+age*4)+.028*Math.sin(99*u-age*7);
        return at(u,[.11,.15,.39,.96,1.22][j]+wave*(1+j*.42));
      };
      let left=[0,1,2,3,4].map(j=>edge(0,j));
      for (let i=1;i<=80;i++) {
        const right=left.map((_,j)=>edge(i,j));
        for (let j=0;j<4;j++) {
          const a=left[j],b=right[j],c=right[j+1],d=left[j+1];
          if (Math.max(a[1],b[1],c[1],d[1])>limit+.01) continue;
          if (j===3 && i%4) continue;
          band(a,b,c,d,[0xf0ffff,0x70edff,0x1596d7,0xafffff][j],[6,4,2,2][j]);
        }
        left=right;
      }
    }
    // Water beads cling briefly, accelerate down the glass and narrow
    // as they drain. Each starts behind its own point of impact.
    for (const bead of beads) {
      const {turn,lift,x,z,delay,life,size}=bead;
      const t=(age-arrival(nx*x+nz*z)-delay)/life;
      if (t<=0 || t>=1) continue;
      const s=game.still ? .48 : t;
      const a=lift-(lift-DOME_FOOT)*s*s;
      if (a>=top) continue;
      const w=size*(1-.6*s)/Math.max(.7,DOME.radius*Math.cos(a));
      const tail=Math.min(top,lift+.012,a+.03+.15*s), cap=Math.min(top,a+.015);
      const p=(u,v)=>domePoint(turn+w*u,v,skin+(outside ? -.02 : .02));
      const k=2+Math.round(2*smooth(t*9)*smooth((1-t)*5));
      band(p(-1,a),p(1,a),p(.2,tail),p(-.2,tail),0x7cddef,2);
      band(p(-1.5,a),p(0,Math.max(DOME_FOOT,a-.01)),p(1.5,a),p(0,cap),0xe0ffff,k);
    }
  });
  for (let i=0;i<levels.length;i++) sheer(mesh,i*36,(i+1)*36,levels[i]);
  return mesh.length ? mesh : undefined;
}

const cross = (a,b) => [a[1]*b[2]-a[2]*b[1], a[2]*b[0]-a[0]*b[2], a[0]*b[1]-a[1]*b[0]];
const unit = a => { const l = Math.hypot(...a) || 1; return a.map(n => n/l); };

// A party streamer crossing the near plane can fill the entire screen.
function coverage(camera,x,y,z) {
  if (!camera) return 1;
  const {eye,forward:f} = camera;
  const depth = (x-eye.x)*f[0] + (y-eye.y)*f[1] + (z-eye.z)*f[2];
  return clamp((depth-.45)/1.85);
}

// Two independent axes of rotation for each paper, with gravity in deck
// space. A closed-form path keeps the same burst on a late or slow frame.
function confetti(quad, age, camera) {
  for (let i=0; i<152; i++) {
    const t = age - (i%4)*.065;
    if (t<0) continue;
    const a = i*2.399963, spin = a+t*(6+i%9), tilt = 1.8*a+t*(4+i%7);
    const x = SERVE.x+.3+(1.5+i%11*.53)*t;
    const y = SERVE.y+(3.9+i%13*.49)*t-4.9*t*t;
    const z = SERVE.z+Math.sin(a)*(1.4+i%5*.99)*t;
    if (y<0) continue;
    const w = (.074+.014*(i%5))*clamp(y*2)*coverage(camera,x,y,z);
    if (!w) continue;
    const dx = w*Math.cos(spin), dz = w*Math.sin(spin);
    const at = (u,v) => [x+u*dx-v*dz*Math.cos(tilt), y+v*w*Math.sin(tilt), z+u*dz+v*dx*Math.cos(tilt)];
    quad(at(-1,-.48),at(1,-.48),at(1,.48),at(-1,.48),party[i%party.length]);
  }
}

function sparks(tri, origin, t, color, camera) {
  const size = 1-t;
  for (let i=0; i<18; i++) {
    const a = i*2.399963, b = (i%7-3)*.38;
    const r = .27+(.7+i%4*.22)*(1-size*size);
    const at = (d,w) => [origin.x+d*Math.cos(a)*Math.cos(b)-w*Math.sin(a),
      origin.y+d*Math.sin(b)+t*(.35-t*.5),origin.z+d*Math.sin(a)*Math.cos(b)+w*Math.cos(a)];
    const w = size*coverage(camera,...at(r,0));
    if (w) tri(at(r+.32*w,0),at(r,.064*w),at(r,-.064*w),[0xffffff,color,color]);
  }
}

export function burstMesh(game, players, camera) {
  if (game.still) return;
  const partyTime = game.scored && game.end < 2.4;
  const kicker = game.strike >= 0 && game.strike < .42 && game.ball.contacts.kick;
  const target = game.bop >= 0 && game.bop < .5 && players[game.ball.contacts.bop.target];
  if (!partyTime && !kicker && !target?.alive) return;
  return model(({quad,tri}) => {
    if (partyTime) confetti(quad, game.end, camera);
    if (kicker) sparks(tri,kicker,game.strike/.42,mint,camera);
    if (target?.alive) sparks(tri,target,game.bop/.5,pink,camera);
  });
}

// Project through the same curved lens as the ball. Behind the eye, point
// toward the shorter turn, with a stable choice for exactly half a turn.
export function bearing(camera, target, W, H) {
  const {x,y,z} = target, eye = camera.eye;
  const p = camera.project(x,y,z);
  if (p) return {x:W*(1+p.x)/2, y:H*(1-p.y)/2, depth:p.depth};
  const along = v => (x-eye.x)*v[0]+(y-eye.y)*v[1]+(z-eye.z)*v[2];
  const right = along(camera.right), behind = Math.max(.01,-along(camera.forward));
  const turn = (right < -.001 ? -1 : 1)*(Math.abs(right)+behind);
  return {x:W/2+turn, y:H/2-along(camera.up), depth:0};
}

// Arrows point inward at the subject, outward at the edge. Keep small
// gestures attached to the world. Only edge arrows may slide past labels.
export function matchPointers(game, camera, players, seat, W, H, hud, pack, avoid) {
  const {unit:u,safeX,safeY} = hud;
  const dark = 0x100b29;
  const spots = [];
  const mesh = model(({tri,quad}) => {
    function arrow(kind,x,y,dx,dy,ink,scale=1,obstacles=avoid) {
      const r = Math.ceil(6*scale*u), size = 2*r;
      x = Math.round(x); y = Math.round(y);
      const box = {id:(game.scheme || 'raxball')+'-'+kind,x:x-r,y:y-r,w:size,h:size};
      if (box.x<safeX || box.y<safeY || x+r>W-safeX || y+r>H-safeY ||
          !pack.clear(box,{avoid:obstacles,spacing:u})) return false;
      avoid.push(box);
      spots.push(box);
      const point = (a,b,z) => [W/2-x-(a*dx-b*dy)*scale*u,H/2-y-(a*dy+b*dx)*scale*u,z];
      const wedge = (tip,back,w,notch,color,z) => {
        const nose = point(tip,0,z), tail = point(notch,0,z);
        tri(nose,point(back,w,z),tail,color);
        tri(nose,tail,point(back,-w,z),color);
      };
      wedge(4.5,-3.8,4.5,-1.8,dark,.000002);
      wedge(3,-2.45,3.3,-.45,ink,0);
      return true;
    }
    function edge(kind,p,color,scale) {
      const dx = p.x-W/2, dy = p.y-H/2, length = Math.hypot(dx,dy);
      const pad = Math.ceil(6*scale*u)+u;
      const a = W/2-safeX-pad, b = H/2-safeY-pad;
      if (!length || a<0 || b<0) return;
      const side = Math.abs(dx)*b >= Math.abs(dy)*a;
      const k = side ? a/Math.abs(dx) : b/Math.abs(dy);
      const x = W/2+k*dx, y = H/2+k*dy;
      for (let i=0;i<=2*Math.ceil((side?H:W)/(6*u));i++) {
        const slide = (i%2 ? -1 : 1)*Math.ceil(i/2)*6*u;
        const cx = side?x:x+slide, cy = side?y+slide:y;
        if (!arrow(kind+'-edge',cx,cy,dx/length,dy/length,color,scale)) continue;
        // At one's feet the ball and impact can both be below the camera.
        // Repeat the flash in the direction the ball left the picture.
        if (kind === 'ball' && game.kick > .2) {
          const clearance = pad + Math.ceil(6*game.kick*u) + (2+9*(1-game.kick))*u;
          const gap = clearance * length / Math.max(Math.abs(dx),Math.abs(dy));
          arrow('kick',cx-dx/length*gap,cy-dy/length*gap,dx/length,dy/length,mint,game.kick);
        }
        return;
      }
    }
    const inside = p => p.depth>0 && p.x>=safeX && p.x<W-safeX && p.y>=safeY && p.y<H-safeY;
    const radius = (p,r) => r*camera.sy*H/(2*Math.max(.1,p.depth));
    // The other bowl games use this same projection, edge clamp and
    // collision check. A pair of tips flanks the most urgent target.
    if (game.targets) {
      for (const [i,to] of game.targets.entries()) {
        const p = bearing(camera,to,W,H);
        const pad = game.scheme==='campfire';
        const primary = i===0, ink = pad ? mint : to.pickup ? gold : primary ? 0xff6188 : 0xffafb9;
        const mark = pad ? 'pad' : to.pickup ? 'gun' : 'target';
        if (!inside(p)) {
          if (primary) edge(mark,p,ink,1.3);
          continue;
        }
        const extent = Math.min(Math.min(W,H)*.28,radius(p,to.r));
        const gap = extent+(primary ? 8 : 6)*u;
        const tip = (dx,dy,d=gap) => arrow(mark,p.x-d*dx,p.y-d*dy,dx,dy,ink,primary ? 1.08 : .8);
        if (primary) {
          const left=tip(1,0),right=tip(-1,0);
          if (left || right) continue;
          // On small screens the sung word can cover both sides of
          // a distant pad. Keep pointing in at it from just outside.
          if (pad) {
            for (let d=gap+4*u;d<=gap+20*u;d+=4*u)
              if (tip(-1,0,d) || tip(1,0,d)) break;
            if (spots.length) continue;
          }
          if (!tip(0,1) && !tip(0,-1) && pad) edge(mark,p,ink,1.3);
        } else tip(0,1);
      }
      return;
    }
    const rivals = [];
    if (game.play || game.phase==='countdown') players.forEach((player,i) => {
      if (i===seat || !raxballRival(player)) return;
      const p = bearing(camera,player,W,H);
      const foot = inside(p) && bearing(camera,{...player,y:player.y-eyeHeightOf(player)},W,H);
      rivals.push({p,foot,holder:game.ball?.panels.lastTouch===i});
    });
    if (game.ball) {
      const p = bearing(camera,game.ball,W,H);
      const ink = game.kick>.6 ? 0xffffff : mint;
      const track = () => edge('ball',p,ink,1.34+.24*game.kick);
      if (inside(p)) {
        const r = radius(p,BALL.r)+(8+4*game.kick)*u;
        // Leave room for the kicking leg. If surrounded, try above or
        // below the ball before letting a chevron overlap a player.
        const clear = [...avoid];
        for (const {p,foot} of rivals) if (foot && foot.depth>0) {
          const width = radius(p,.31);
          clear.push({x:Math.min(p.x,foot.x)-width,y:p.y-width,
            w:2*width+Math.abs(p.x-foot.x),h:foot.y-p.y+width});
        }
        const mark = (dx,dy,space=clear) => arrow('ball',p.x-r*dx,p.y-r*dy,dx,dy,ink,1.16,space);
        const left = mark(1,0), right = mark(-1,0);
        if (!left && !right && !mark(0,-1) && !mark(0,1) &&
            !mark(1,0,avoid) && !mark(-1,0,avoid)) track();
        const d = radius(p,BALL.r)+u;
        avoid.push({x:p.x-d,y:p.y-d,w:d*2,h:d*2});
      } else track();
    }
    if (game.play || game.phase==='countdown') {
      const p = bearing(camera,SERVE,W,H);
      if (inside(p)) {
        const y = p.y-radius(p,1.13)-6*u;
        if (arrow('goal',p.x,y,0,1,gold,1.18)) arrow('goal',p.x,y-13*u,0,1,gold,.78);
        const gap = radius(p,1.12)+7*u;
        for (const d of [-1,1]) arrow('goal',p.x+d*gap,p.y,-d,0,gold,.95);
      } else edge('goal',p,gold,1);
      // Silhouettes already identify every rival in view. Track only the
      // last kicker off-screen, so a busy court doesn't fill up the rim.
      for (const {p,foot,holder} of rivals) {
        if (!inside(p)) {
          if (holder) edge('rival',p,pink,.89);
          continue;
        }
        const tip = p.y-radius(p,.32)-6*u;
        if (!arrow('rival',p.x,tip,0,1,pink,holder ? .91 : .72)) {
          if (inside(foot)) arrow('rival',foot.x,foot.y+8*u+radius(foot,.06),0,-1,pink,holder ? .95 : .82);
        }
      }
    }
    // Two sprays at the edges are visible even facing away from the goal.
    if (game.scored && !game.still && game.end<2.4) {
      for (let i=0;i<116;i++) {
        const t=game.end-(i%7)*.045;
        if (t<=0) continue;
        const a=i*2.399963, w=(1+i%3*.34)*u;
        const x=(.025+t*(.05+.16*(1+Math.sin(a))*.5))*W + Math.sin(a+t*8)*4*u;
        const y=H*(1.04-(1.35+.95*(.5+.5*Math.cos(a*2)))*t+1.08*t*t);
        const cx=i%2 ? x : W-x, dx=Math.cos(a+t*5)*w, dy=Math.sin(a+t*5)*w;
        const point=(s,v)=>[W/2-cx+s*dx-v*dy,H/2-y+s*dy+v*dx,0];
        if (y<0 || y>H || !pack.clear({x:cx-2*w,y:y-2*w,w:4*w,h:4*w},{avoid,spacing:u})) continue;
        quad(point(-1.5,-.6),point(1.5,-.6),point(1.5,.6),point(-1.5,.6),party[i%party.length]);
      }
    }
  });
  return {mesh,spots};
}
