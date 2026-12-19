import { airAt } from './air.mjs';
import { WALK } from './bowl-walk.mjs';
import { CHIME, BELL_GRIP, PAD, chimeMounts, padMounts, padUnder } from './bell-grip.mjs';
import { fromDeck } from './bowl-ship.mjs';
import {rowboatGeometry} from './ride-geometry.mjs';
import { model, tint } from './paint.mjs';
import { POOL, deck, seaStairs, scaffold, windowFrame, mooredBoats } from './basement.mjs';
import { PLANET } from './planet.mjs';

export function poolFloor({ box }) {
  for (const b of [deck, ...seaStairs])
    box((b.xMin+b.xMax)/2,(b.yMin+b.yMax)/2,(b.zMin+b.zMax)/2,b.xMax-b.xMin,b.yMax-b.yMin,b.zMax-b.zMin,b.ink);
  for (const b of scaffold) {
    box((b.xMin+b.xMax)/2,b.yMax-0.06,(b.zMin+b.zMax)/2,b.xMax-b.xMin,0.12,b.zMax-b.zMin,0xbd9164,0xa97b53,0xe1ba86);
    for (const x of [b.xMin+0.1,b.xMax-0.1])
      box(x,b.yMax/2,b.zMin+0.1,0.11,b.yMax,0.11,0x48646a);
  }
  for (const b of windowFrame)
    box((b.xMin+b.xMax)/2,(b.yMin+b.yMax)/2,(b.zMin+b.zMax)/2,b.xMax-b.xMin,b.yMax-b.yMin,b.zMax-b.zMin,b.ink);
}

export function poolView() {
  // An altitude on the planet. The tessellation stays on a world-aligned
  // grid as the eye moves, and extends past the antipode in every direction.
  const tile = 4, repeat = tile * 4;
  const extent = Math.ceil(Math.PI * PLANET / repeat) * repeat + repeat;
  const water = model(({quad}) => {
    for (let x = -extent; x < extent; x += tile) for (let z = -extent; z < extent; z += tile) {
      const phase = 2 * Math.PI / repeat;
      const wave = Math.sin(x * phase + Math.sin(z * phase));
      const color = tint(0x248b99, 0.91 + 0.06 * wave);
      quad([x,0,z],[x,0,z+tile],[x+tile,0,z+tile],[x+tile,0,z],color);
    }
  });
  const glints = model(({quad}) => {
    for (let i = -8; i <= 8; i++) for (let j = -8; j <= 8; j++) {
      // Repeat on the same 16 m grid as the water; crossing a tile preserves the pattern.
      const x = i * 4 + Math.cos(j * Math.PI / 2);
      const z = j * 4 + Math.sin(i * Math.PI / 2);
      quad([x,0,z],[x+0.2,0,z+0.09],[x+1.1,0,z+0.05],[x+0.8,0,z],0x64b5b9);
    }
  });
  const boat = model(rowboatGeometry);
  return function drawSea(draw, eye, plaza, riders, now, drawMoored) {
    const x = Math.round((eye.x-plaza.dx)/repeat)*repeat + plaza.dx;
    const z = Math.round((eye.z-plaza.dz)/repeat)*repeat + plaza.dz;
    const level = plaza.dy + POOL.level;
    draw(water,x,level,z);
    draw(glints,x+0.15*Math.sin(now/950),level+0.025,z);
    const rowboat = p => draw(boat,plaza.dx+p.x,level+0.035,plaza.dz+p.z,(p.yaw || 0)*Math.PI/180);
    for (const berth of mooredBoats(riders)) {
      if(drawMoored) drawMoored(berth,()=>rowboat(berth)); else rowboat(berth);
    }
    for (const p of riders) if (p?.alive && p.boat) rowboat(p);
  };
}

const { arm, rise, lip } = CHIME, contact = Math.asin((.14-.043)/lip);
const colors = [0x26e4d2,0xff6c88,0x9ea0ff,0xff913d,0x92ed69];
const hz = 60;

// The heavy cup and the long paper sail swing about the same pin. Only
// contact with the inner rim transfers momentum and makes a sound.
export function windChimes() {
  const bells = chimeMounts();
  let tick;
  // 🎐 `held`: bell → how far its cord is drawn by a hand (bell-grip.mjs), -1 to 1. A held clapper goes where the hand takes it and no longer with the wind; it still meets the cup, and the cup still rings.
  return function step(seconds, weather, course, place, ring, held = null) {
    const now = Math.floor(seconds*hz);
    const reset = tick == null || now < tick || now-tick > hz;
    if (reset) {
      // Settle into the current wind silently after a join or a suspended tab.
      tick = now-hz;
      for (const b of bells) Object.assign(b,{cup:0,sail:0,v:0,w:0,last:-Infinity});
    }
    while (tick < now) {
      const t = ++tick/hz;
      for (const b of bells) {
        const air = fromDeck(course,airAt(weather,b.x+(place?.x||0),b.y,b.z+(place?.z||0),t));
        // Project the apparent wind onto the hinge. Even in still air the
        // bowl's passage through the water puts a breeze over the rail.
        const cross = (air.x-course.forward[0]*course.speed)*b.dx +
          (air.z-course.forward[2]*course.speed)*b.dz;
        const wind = Math.tanh(cross/1.65);
        const lean = Math.atan2(course.up[0]*b.dx+course.up[2]*b.dz,course.up[1]);
        const phase = b.step*2.4;
        const flutter = (.5+.28*Math.sin(.63*t+phase+Math.sin(.21*t))+.22*Math.sin(1.13*t-phase)) *
          Math.sin((3.9+.10*b.step)*t+phase+.68*Math.sin(.57*t-phase));
        b.v += (1.5*wind - 40*Math.sin(b.cup+lean)/b.size - 2.2*b.v)/hz;
        const hand = held?.get(b.step), pull = hand?.pull;
        if (pull != null) b.w += (420*(pull*BELL_GRIP.swing-b.sail) - 28*b.w)/hz;
        else b.w += ((1.65+2.1*flutter)*wind - 18.2*Math.sin(b.sail+lean)/b.size - 1.1*b.w)/hz;
        b.cup += b.v/hz;
        b.sail += b.w/hz;
        const gap = b.sail-b.cup;
        if (Math.abs(gap) < contact) continue;
        const side = Math.sign(gap), speed = (b.w-b.v)*side;
        b.sail = b.cup+side*contact;
        if (speed <= 0) continue;
        const impulse = side*speed*1.4/1.18; // restitution .4, inertia ratio .18
        b.w -= impulse;
        b.v += .18*impulse;
        if (speed > .13 && t-b.last > (pull != null ? .09 : 1)) {
          b.last = t;
          // A slow frame still advances the pendulums. Drop stale notes.
          if (!reset && now-tick <= hz/4) { b.rang = t; b.oct = hand?.oct || 0; } // 🎹 (the struck key is shown over it: drawChimes)
          if (!reset && ring && now-tick <= hz/4) {
            const offset = Math.sin(b.sail)*lip*b.size;
            ring({x:b.x+b.dx*offset, y:b.y-Math.cos(b.sail)*lip*b.size, z:b.z+b.dz*offset},
              b.step+5*(hand?.oct || 0), Math.min(1,speed/(hand ? 2.4 : 1.25)), !!hand);
          }
        }
      }
    }
    return bells;
  };
}

// All moving parts use the pin as the origin. Keep the metalwork and the
// two moving meshes separate so swinging a bell only changes two transforms.
let bracket, cups, sails, pianos;
function makeChimes() {
  bracket = model(({box})=>{
    const iron = 0x35475b, shade = 0x18293d, edge = 0x738ba0;
    box(-arm,.045-rise,0,.11,.09,.11,0xc28546,0x92542a,0xffde85);
    box(-arm,(.09-rise)/2,0,.055,rise-.09,.055,iron,shade,edge);
    box(-arm/2,.03,0,arm+.08,.06,.069,iron,shade,edge);
    box(-arm,.087,0,.08,.054,.08,0xe9ab52,0xba733c,0xffebad);
    box(0,-.023,0,.056,.046,.056,0xffcb5c,0xaa6530,0xffec98);
  });
  cups = colors.map(color=>model(({quad,box})=>{
    box(0,-.074,0,.018,.056,.018,0x593142,0x2f263a);
    // From the crown over the shoulder, across the rolled lip, then back
    // up inside the hollow bell. Each strip takes the colour of its end.
    const profile = [[0,.102],[.057,.102,0xffefad],[.061,.146,0xc27a32],
      [.112,.183,0xffe599],[.135,.25,0xffc34d],[.136,.282,color],
      [.141,.345,0xe59a3a],[.166,.376,0xffdf7b],[.166,lip,0xffb649],
      [.14,lip,0x975332],[.116,.24,0x5d3432],[0,.16,0x3c2938]];
    const point = (i,[r,h])=>[Math.sin(i*Math.PI/6)*r,-h,Math.cos(i*Math.PI/6)*r];
    const light = [1,.9,.66,.81,1,.76,.62,.76,.93,1,.7,.79];
    for (let i=0;i<12;i++) for (let j=1;j<profile.length;j++) {
      const a=profile[j-1], b=profile[j];
      quad(point(i,a),point(i+1,a),point(i+1,b),point(i,b),tint(b[2],light[i]));
    }
  }));
  sails = colors.map(color=>model(({box,tri,quad})=>{
    box(0,-.39,0,.009,.37,.009,0x462332,0x261e32);
    // A brass clapper, and a cut paper strip to catch the breeze below it.
    const corners = [[.043,-lip,0],[0,-lip,.043],[-.043,-lip,0],[0,-lip,-.043]];
    for (let i=0;i<4;i++) {
      const a=corners[i], b=corners[(i+1)%4];
      tri(a,b,[0,.053-lip,0],i%2 ? 0xffdf7c : 0xdf8436);
      tri(b,a,[0,-.053-lip,0],i%2 ? 0xb7562b : 0xffb547);
    }
    box(0,-.73,0,.12,.31,.009,color,tint(color,.6),0xffffe3);
    for (const z of [-.005,.005]) {
      quad([0,-.646,z],[.042,-.72,z],[0,-.794,z],[-.042,-.72,z],0xfff7c7);
      quad([-.06,-.84,z],[.06,-.84,z],[.06,-.858,z],[-.06,-.858,z],0x533556);
    }
  }));
}

// 🎹 The piano in the floor (bell-grip.mjs padMounts): whose feet are on which key. A note begins as a foot comes on to a key (`ring`) and is let go as it leaves (`release`): it is held for as long as the foot is there. A body first seen standing on one is not sounded, and one that lands on it from the air is louder.
export function musicPads() {
  const pads = padMounts(), on = new Map(), air = new Map();
  return function step(seconds, bodies, ring, release) {
    for (const [id,k] of on) if (!bodies.has(id)) { if (k >= 0) release?.(id); on.delete(id); air.delete(id); }
    for (const p of pads) p.held = 0;
    for (const [id,p] of bodies) {
      const k = padUnder(p), was = on.get(id);
      if (was !== undefined && k !== was) {
        if (was >= 0) release?.(id);
        if (k >= 0) {
          pads[k].lit = seconds;
          ring?.({x:pads[k].x,y:pads[k].y,z:pads[k].z}, pads[k].step, air.get(id) ? 1 : .55, k, id);
        }
      }
      if (k >= 0 && was !== undefined) pads[k].held++;
      on.set(id,k);
      air.set(id,p.onGround === false);
    }
    return pads;
  };
}
// One key is its whole slice of the walkway, from the bowl's lip to the rail, as it is under a foot (2026-12-19, @jeffrey: "make the pads / more graphics show the full hit area"): laid at yaw 0 (turned to its place when drawn) or at its own place. A band across it near the lip says its note: the Cs in gold.
const IVORY = 0xf3ead6, SEAM = .03;
function keyQuads(quad, yaw, y, ink, band) {
  const half = PAD.turn/2, r0 = WALK.inner+.05, r1 = WALK.railAt-.14;
  const at = (a,r,h=y)=>[Math.sin(yaw+a)*r,h,Math.cos(yaw+a)*r];
  // (A key a metre and more wide is a chord of the ring if it is one piece: three, so its ends keep to the circle.)
  for (let i=0;i<3;i++) {
    const a0 = -half+SEAM/r0+(i/3)*(2*half-2*SEAM/r0), a1 = -half+SEAM/r0+((i+1)/3)*(2*half-2*SEAM/r0);
    quad(at(a0,r1),at(a1,r1),at(a1,r0),at(a0,r0),ink);
    quad(at(a0,r0+.3,y+.002),at(a1,r0+.3,y+.002),at(a1,r0+.16,y+.002),at(a0,r0+.16,y+.002),band);
  }
}
let keyboard, litKeys;
function drawPads(draw, pads, seconds) {
  keyboard ||= model(({quad})=>{
    for (const p of pads) keyQuads(quad,p.yaw,p.y,tint(IVORY,p.k%2 ? .93 : 1),(p.step+21)%12 ? 0xb9ad96 : 0xe9ab52);
  });
  litKeys ||= colors.map(color=>model(({quad})=>keyQuads(quad,0,0,tint(color,1.15),tint(color,.6))));
  draw(keyboard,0,0,0,0,0,1,0,false);
  for (const p of pads) if (p.held || seconds-p.lit < .32) draw(litKeys[p.step%5],0,p.y+.006,0,p.yaw,0,1,0,false);
}

// 🎹 A small keyboard over a bell as it is struck, the key of its note lit in the bell's own colour (2026-12-19, @jeffrey: "when hitting the bell can it show a small music piano icon showing what note is being struck … like little piano notes"). It faces whoever looks, rises a little and is gone in a second.
const NOTE_SECONDS = 1.1, WHITE = 'CDEFGAB', BLACK = [0,1,3,4,5];
function makePianos() {
  pianos = colors.map((color,step)=>model(({box})=>{
    const lit = WHITE.indexOf(CHIME.notes[step]), w = .034;
    box(0,0,-.012,7*w+.02,.118,.012,0x241c33,0x17122a,0x3a3050);
    for (let k=0;k<7;k++)
      box((k-3)*w,k===lit ? -.006 : 0,0,w-.005,.1,.014,k===lit ? color : 0xfff6e2,k===lit ? tint(color,.7) : 0xd9cdb8,0xffffff);
    for (const k of BLACK) box((k-2.5)*w,.02,.01,.019,.06,.012,0x1b1530,0x0d0a1c,0x3f3660);
  }));
}
export function drawChimes(draw, bells, reducedMotion, eye = null, seconds = 0) {
  if (!bells) return;
  if (!bracket) makeChimes();
  if (!pianos) makePianos();
  if (bells.pads) drawPads(draw, bells.pads, seconds);
  for (const b of bells) {
    const age = seconds-b.rang;
    if (eye && age >= 0 && age < NOTE_SECONDS) {
      const k = age/NOTE_SECONDS, size = Math.min(1,age/.07)*(1-k*k*k)*1.5;
      draw(pianos[b.step],b.x,b.y+.3+.16*k+.14*(b.oct || 0),b.z,Math.atan2(eye.x-b.x,eye.z-b.z),0,size,0,false);
    }
    draw(bracket,b.x,b.y,b.z,b.yaw);
    draw(cups[b.step],b.x,b.y,b.z,b.swing,0,b.size,reducedMotion ? 0 : b.cup,false);
    draw(sails[b.step],b.x,b.y,b.z,b.swing,0,b.size,reducedMotion ? 0 : b.sail,false);
  }
}
