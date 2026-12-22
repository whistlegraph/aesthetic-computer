import { TRAMP_BED } from './tramp-bowl.mjs';
import { TRAMP_SIDE } from './videotramp.mjs';
import { letterFor } from './tramp-alphabet.mjs';
import { animalSprite } from './tramp-animals.mjs';
import { letterFace } from './trampoline-combo.mjs';
import { keyOf } from './texture-keys.mjs';

// A press stamps a star, a sliding foot draws, and a launch sends a ring
// into the spiral. All hands share the ink. Only the step between groups
// of events advances the feedback, regardless of how many feet landed.
// Keep a launch point for six more frames (250 ms up close). A remote
// foot can arrive that much later than a locally predicted takeoff.
export const TRAMP_INK = `(once (def hit 0) (def px 0) (def py 0) (def join 0))
(tap (now hit 1))
(draw (now hit 2))
(lift (now px penx) (now py peny) (now hit 3))
(if (= hit 0)
  (now join (max 0 (- join 1)))
  (zoom 1.0625)
  (ink 0 0 0 18)
  (box 0 0 w h))
(if (> hit 0)
  (if (< hit 3)
    (if join
      (ink 40 249 246) (line px py penx peny)
      (ink 255 240 119) (line px (+ py 1) penx (+ peny 1)))
    (now join 1) (now px penx) (now py peny))
  (ink 255 248 255)
  (circle px py 5 0)
  (ink (+ 36 (* 1.7 px)) (- 250 (* 1.4 py)) 255)
  (circle px py 7 "outline:2")
  (ink 255 (+ 50 (* 1.55 py)) (- 240 (* 1.5 px)))
  (circle px py 12 0)
  (if (= hit 1)
    (line (- px 15) py (+ px 15) py)
    (line px (- py 15) px (+ py 15)))
  (if (= hit 3)
    (now join 7)
    (ink 255 240 119)
    (repeat 8 i
      (circle (+ px (* 16 (cos (* i 0.7854)))) (+ py (* 16 (sin (* i 0.7854)))) 2)))
  (ink 255 250 164)
  (circle px py 3))
(now hit 0)`;

const side = TRAMP_SIDE;
const diameter = (TRAMP_BED.half-TRAMP_BED.springs)*2;
const cell = d => Math.max(0,Math.min(side-1,Math.floor((.5+d/diameter)*side)));
export const matPoint = p => [cell(p.x-TRAMP_BED.x),cell(p.z-TRAMP_BED.z)];

// Each seat is a finger. Sample the local rider at the same predicted
// position as the body we draw. Another rider can paint without taking
// over the local rider's letter. Spectators follow the lowest active seat.
export function readTramp(players,me,seat) {
  const hands = new Map();
  let focus;
  for (let id=0;id<Math.max(players.length,seat+1);id++) {
    const p = id===seat ? me : players[id], beat = p?.trampolineBeat;
    if (!p?.alive || beat?.letters==null) continue;
    if (!focus || id===seat) focus = p;
    if (beat.phase==='ready' || beat.phase==='compress') {
      const [x,y] = matPoint(p);
      hands.set(id,{x,y,life:p.life});
    }
  }
  const beat = focus?.trampolineBeat;
  return {hands,focus,beat,lesson:letterFor(beat?.letters || 1)};
}

// The screen exposes one pen to a KidLisp expression. Run that expression
// for *each* changed pen before reading back the single combined picture.
export function touchInk(screen) {
  let held = new Map(), tail = 0, resting = 0;
  screen.step(); // install the tap, draw and lift handlers before first contact
  return hands => {
    if (tail>0) { screen.step(); tail--; }
    for (const [id,{x,y,life}] of held) {
      if (hands.has(id) && hands.get(id).life===life) continue;
      // Bring the departing pen forward before KidLisp restores the next.
      screen.point('draw',x,y,id);
      screen.point('lift',x,y,id);
      screen.step();
      tail=25;
    }
    // Let rings from a stationary foot separate. When one hand moves,
    // paint the others with it so the line still joins all the riders.
    const moved = hands.size!==held.size || [...hands].some(([id,p])=>{
      const old=held.get(id);
      return !old || old.x!==p.x || old.y!==p.y || old.life!==p.life;
    });
    if (moved || ++resting>=4) {
      resting=0;
      for (const [id,{x,y,life}] of hands) {
        const continued = held.has(id) && held.get(id).life===life;
        screen.point(continued ? 'draw' : 'touch',x,y,id);
        screen.step();
        tail=25;
      }
    }
    held=hands;
    return tail>0 ? screen.pixels : null;
  };
}

async function load() {
  const {kidlispWall} = await import('./kidlisp-wall.mjs');
  return kidlispWall(null,{source:TRAMP_INK,width:side,height:side,logical:side});
}

function picture(pixels, {lesson,beat,focus,hands}, trail, still) {
  pixels.fill(0);
  if (trail && !still) for (let i=0;i<trail.length;i+=4) {
    const r=trail[i],g=trail[i+1],b=trail[i+2];
    if (Math.max(r,g,b)<46) continue;
    pixels[i]=r; pixels[i+1]=g; pixels[i+2]=b; pixels[i+3]=255;
  }
  function box(x,y,w,h,rgb) {
    for (let row=Math.max(y,0);row<Math.min(y+h,side);row++) {
      let i=(side*row+Math.max(0,x))*4;
      for (let c=Math.max(0,x);c<Math.min(side,x+w);c++,i+=4) {
        pixels[i]=rgb>>16; pixels[i+1]=(rgb>>8)&255; pixels[i+2]=rgb&255; pixels[i+3]=255;
      }
    }
  }
  const p = still ? 0 : beat?.progress || 0;
  const press = beat?.phase==='compress' ? Math.round(p*p*6) : 0;
  const hop = beat?.phase==='rise' || beat?.phase==='fall' ? Math.sin(p*Math.PI) : 0;
  const {bits,ramp} = letterFace(lesson.letter);
  // Outline, low edge, then face. A clear strip down the middle leaves
  // room for a rider and the centre of the ripple under their feet.
  const y = r => 84-Math.round((9-r)*(45-press)/9);
  for (const pass of [0,1,2]) for (let r=0;r<9;r++) for (let c=0;c<7;c++) {
    if (!(bits[r] & (64>>c))) continue;
    const x=21+c*5, top=y(r), h=y(r+1)-top;
    if (!pass) box(x-2,top-2,9,h+7,0x160d37);
    else if (pass===1) box(x,top+3,5,h,0x542492);
    else box(x,top,5,h,ramp[Math.floor((r+1)/2)]);
  }
  const sprite = animalSprite(lesson.animal);
  const [tx,ty] = focus && !still ? matPoint(focus) : [64,64];
  sprite.draw(box,89+Math.round((tx-64)*.10),
    80+Math.round((ty-64)*.11-hop*9),2,tx>90,press);
  for (const {x,y} of hands.values()) {
    box(x-3,y-3,7,7,0x160d37);
    box(x-2,y-2,5,5,0xffce41);
    box(x-1,y-1,3,3,0xffffff);
  }
}

export function createTrampInk(textures,open=load) {
  const name='tramp-ink', key=keyOf('fn:'+name+':'+side);
  let state=readTramp([],null,-1), still=false, ready, brush, last, echo, idle, full;
  const paint=(pixels,w,h)=>{
    const {hands,focus,lesson}=state;
    if (!ready) ready=open().then(screen=>{brush=touchInk(screen);}).catch(()=>{});
    if (!focus && idle) return false;
    const trail=brush?.(hands);
    echo=!!trail;
    idle=!focus && !echo;
    last=lesson;
    if (w===side && h===side) picture(pixels,state,trail,still);
    else {
      // The texture bench can override the fixed grid for all screens.
      full ??= new Uint8ClampedArray(side*side*4);
      picture(full,state,trail,still);
      const from=new Uint32Array(full.buffer), to=new Uint32Array(pixels.buffer,pixels.byteOffset,w*h);
      for (let y=0;y<h;y++) for (let x=0;x<w;x++) {
        to[y*w+x]=from[Math.floor(y*side/h)*side+Math.floor(x*side/w)];
      }
    }
  };
  paint.hz=distance=>distance>55 ? 8 : 24;
  textures.register(name,paint);
  return {
    update(players,me,seat,reduced) {
      state=readTramp(players,me,seat);
      still=reduced;
    },
    resolve(distance) {
      textures.hint(key,distance);
      return textures.resolve(key)<0 ? null : key;
    },
    status() {
      return {letter:last?.letter,animal:last?.animal,live:!!brush,echo,
        hands:[...state.hands].map(([id,{x,y}])=>({id,x,y}))};
    },
  };
}
