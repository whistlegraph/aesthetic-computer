// The north wall and spiral are in the ship's coordinates.
// The room sends the press, expiry, footholds and first summit landing.
import { CFG, HZ, SCHEME_CELEBRATION, carryPad, eyeHeightOf, fireHopAt, fireHopTicks, overLedge } from './world.mjs';
import { BOWL_COURT } from './skate-bowl.mjs';
import { FIRE_NORTH, seaPoint, voyage, bowlLevel, bowlSurface, tide, WASH_END } from './bowl-ship.mjs';
import { BOWL_TRAMPOLINE } from './trampoline.mjs';
import { fireOutline, padOutline, padPoint, padRide, padTop } from './obby-shapes.mjs';
import { addLoad, gripLoad, landingKick, loadSpring, padLoad, springPose } from './obby-spring.mjs';
import { carryGrip } from './obby-grip.mjs';
import { bankButton, atButton } from './bank-stone.mjs';
import { obbyScore } from './stone-glyphs.mjs';
import { BPM } from './object-language.mjs';

// Half a radian to the right of north leaves the silvered tiles intact.
const bearing = -.5;
export const OBBY_BUTTON = bankButton(bearing);
export const FIRE_BUTTON = bankButton(-2.62);
export const obbyButton = song => song==='fire' ? FIRE_BUTTON : OBBY_BUTTON;
export const atObby = (p,song) => atButton(p, obbyButton(song));

const perTurn = 12, rise = 1.36;
// The panel finishes its own cycle after the last pad has gone. Both
// the socket and the loose item use the same room tick, even on rejoin.
export const WING_POP_TICKS = Math.round(1.9*HZ);
const spitAt = Math.round(.52*HZ);
export function wingDrop(age) {
  const open=ease(clamp(Math.min(age/(.4*HZ),(WING_POP_TICKS-age)/(.53*HZ))));
  const flight=clamp((age-spitAt)/(WING_POP_TICKS-spitAt));
  return {open,flight,spit:age===spitAt};
}

// Picking up a prize is a deliberate action, including after dropping it.
// The drawing floats above the item's foot on both land and water.
export function wingPrize(items,p) {
  if (!p?.alive || p.wings!=null || p.frozen || p.skyEntry || p.seaTicks) return;
  const feet=p.swimming ? p.y : p.y-eyeHeightOf(p);
  let best, reach=1.85;
  for (const it of items) {
    if (it.loot!=='obby' || it.wearer!==-1 || it.popAt!=null || it.away || it.awayUntil ||
        Math.abs(feet-it.y)>1.35) continue;
    const d=Math.hypot(it.x-p.x,it.z-p.z);
    if (d<reach) {best=it;reach=d;}
  }
  return best;
}
export function torchPrize(items,p) {
  if (!p?.alive || p.frozen || p.skyEntry || p.seaTicks) return;
  const feet=p.swimming ? p.y : p.y-eyeHeightOf(p);
  for (const it of items)
    if (it.loot==='fire' && it.holder<0 && !it.away && !it.awayUntil &&
        Math.abs(feet-it.y)<1.35 && Math.hypot(it.x-p.x,it.z-p.z)<1.85) return it;
}
export const MELODY = obbyScore().melody;
export const padHz = (n,song) => 440*2**((obbyScore(song).melody[n-1]-69)/12);

// Keep the first flower entirely above the flat court, even at full sway.
// The next few jumps spiral out as they clear the bank.
const outerTrack = 9.2;
const spiral = (melody,start=bearing,outlineFor=padOutline) => melody.map((_,i) => {
  const angle = start - .32 - i*2*Math.PI/perTurn;
  const nx = Math.sin(angle), nz = Math.cos(angle);
  const track = Math.min(outerTrack,7.9+.33*i);
  const x = track*nx, z = track*nz;
  const y = (i+1)*rise, summit = i === melody.length-1;
  const climb = i/(melody.length-1), heat = Math.min(1, Math.max(0,(i-5)/10));
  const radius = summit ? 2.25 : 2.11-.42*climb;
  const sway = summit ? 0 : .06+.85*climb**1.65;
  const speed = 2*Math.PI/((6-3.4*climb)*HZ);
  const outline = outlineFor(i,radius,angle-Math.PI/2-Math.PI/perTurn,summit);
  return {x,y,z,n:i+1,angle,nx,nz,track,radius,heat,sway,speed,summit,outline};
});

export const STONES = spiral(MELODY);
const fireStones = spiral(obbyScore('fire').melody,FIRE_BUTTON.bearing,fireOutline);
export const stonesFor = run => run?.song==='fire' ? fireStones : STONES;

// The resting speaker hangs 55 cm below the ink. Lift the bottom five
// steps with the pool and taper back to the fixed upper spiral. The
// anchor is a room tick so prediction, replay and sound see one tide.
export const obbyWater = (run,tick) => run.floodAt == null ? 0 : bowlLevel((tick-run.floodAt)/HZ);
const floatingSteps=5;
const liftAt = level => Math.max(0,level+.59-rise);
const restHeight = (stone,lift) => stone.y+lift*Math.max(0,1-(stone.n-1)/floatingSteps);
// The cone enters first. By the time the water covers the drawing the
// singer and the metal rim are both sounding through the pool.
export const speakerDepth = at => at.water ? clamp((at.water-at.y+.5)/.6) : 0;

// Five ordinary steps clear the bank. The rest travel with the sea.
// Sample once per room tick (including the previous tick for collision).
const launch=fireStones[4], returnTime=10*HZ;
const targets=new Map();
function seaPad(stone,run,tick) {
  const seconds=(run.seaAt ?? Date.UTC(2026,11,13)/1000)+tick/HZ;
  let end=targets.get(seconds);
  if (!end) {
    end=seaPoint(voyage(seconds),0,FIRE_NORTH-6,6);
    if (targets.size>=6) targets.delete(targets.keys().next().value);
    targets.set(seconds,end);
  }
  const t=(stone.n-launch.n)/(fireStones.length-launch.n);
  const dx=end.x-launch.x, dz=end.z-launch.z;
  const wave=14*Math.sin(t*4*Math.PI)/Math.hypot(dx,dz);
  let x=launch.x+dx*t+dz*wave, z=launch.z+dz*t-dx*wave;
  let y=launch.y+(end.y-launch.y)*t+10*Math.sin(t*Math.PI);
  if (stone.summit && run.summitAt!=null) {
    const u=clamp((tick-run.summitAt-HZ)/(returnTime-HZ)), fly=ease(u);
    x+=fly*(6*Math.sin(FIRE_BUTTON.bearing)-x);
    z+=fly*(6*Math.cos(FIRE_BUTTON.bearing)-z);
    y+=fly*(3.5-y)+38*Math.sin(u*Math.PI);
  }
  // Face along the tangent of the outbound path, including the last
  // panel while it flies home. Keep its drawing readable on a turning ship.
  const bend=Math.atan2(56*Math.PI*Math.cos(t*4*Math.PI),Math.hypot(dx,dz));
  return {x,y,z,restY:y,shift:0,yaw:Math.atan2(dx,dz)+bend};
}

// The server, prediction, sound and drawing all use the same room clock.
export function stoneAt(stone,run,tick) {
  const shift = stone.sway*Math.sin((tick-run.startedAt)*stone.speed+stone.n*1.81);
  const water=stone.n<=floatingSteps ? obbyWater(run,tick) : 0;
  const lift=liftAt(water), y=restHeight(stone,lift);
  const at=run.song==='fire' && stone.n>launch.n ? seaPad(stone,run,tick) : {x:stone.x+stone.nx*shift,y,z:stone.z+stone.nz*shift,shift};
  if (lift) at.restY=y;
  if (stone.n===1 && water) at.water=Math.max(0,bowlSurface((tick-run.floodAt)/HZ,at.x,at.z));
  const anchor=run.springs?.[stone.n];
  if (!anchor) return at;
  const pose=springPose(anchor,tick,HZ,stone.radius);
  if (at.yaw) {
    // The spring slopes are measured in deck axes. The renderer turns
    // the pad after tilting, so solve pitch and roll in its local axes.
    const c=Math.cos(at.yaw), s=Math.sin(at.yaw);
    pose.pitch=Math.atan(-pose.sx*s-pose.sz*c);
    pose.roll=Math.atan((pose.sx*c-pose.sz*s)*Math.cos(pose.pitch));
  }
  // The floating flower has extra travel. Water pushes back as the
  // petals go under, even with a whole crowd on the same edge.
  if (stone.n===1 && lift && pose.dip>0)
    pose.dip+=Math.min(lift,.58)*Math.tanh(17*pose.dip);
  return {...at,...pose,y:at.y-pose.dip};
}

export function stoneBox(stone,run,tick) {
  const at=stoneAt(stone,run,tick), {x,y,z,shift}=at;
  const {nx,nz,radius:r,n,outline} = stone;
  const box={platform:true,obby:n,shift,nx,nz,x,z,outline,xMin:x-r,xMax:x+r,zMin:z-r,zMax:z+r,yMin:y-.42,yMax:y};
  if (run.song==='fire') {
    box.fire=run.startedAt;
    box.moving=n>launch.n;
    if (box.moving) box.yaw=at.yaw;
    box.ferry=stone.summit && run.summitAt!=null;
  }
  if (at.dip==null && at.restY==null) return box;
  const {sx=0,sz=0,roll=0,pitch=0}=at;
  const prior=stoneAt(stone,run,tick-1);
  return {...box,spring:true,restY:at.restY ?? stone.y,sx,sz,roll,pitch,
    outline:at.yaw || roll || pitch ? outline.map(([u,v])=>padPoint(at,u,v)) : outline,
    prior:{spring:true,x:prior.x,z:prior.z,yMax:prior.y,sx:prior.sx ?? 0,sz:prior.sz ?? 0}};
}

// Offshore the deck can move metres in one frame. Interpolating the
// player's deck coordinates independently from the stone makes even a
// still foot bounce. Reproject its local contact on the rendered sea.
export function fireRiderAt(p,run,tick,alpha=1) {
  if (!p?.alive || run?.song!=='fire') return;
  const hop=p.fireHop;
  const box=n=>stoneBox(fireStones[n-1],run,tick);
  if (hop?.start===run.startedAt && hop.n>=launch.n && hop.n<fireStones.length) {
    const to=box(hop.n+1);
    return fireHopAt(p,box(hop.n),to,hop,(hop.age-1+clamp(alpha))/fireHopTicks(to));
  }
  const n=p.obbyGrip?.n || p.obbyRide?.[0];
  if (!(n>launch.n && n<=fireStones.length)) return;
  if (p.obbyGrip) return carryGrip(p,box(n),CFG.eyeHeight);
  if (p.onGround) return carryPad(p,box(n));
}

const press = 9, travel = 24, retreat = 6;
// Only the automatic rise plays triplets on AC's epoch grid. Keep a
// recorded room without a grid stamp on its original eleven-tick steps.
export const RISE_MS = 60000/BPM/3;
const stagger = run => run.riseAt == null ? 11 : Math.round(HZ*RISE_MS/1000);
const first = run => run.startedAt+press+travel+(run.delay || 0);
export const riseTick = (run,i) => first(run)+i*stagger(run);
export const OBBY_IDLE_SECONDS = 30;
// 'until' is the end of the animation. Give climbers the full idle
// interval before the first stone moves or loses its collision surface.
const fold = run => press+travel+(stonesFor(run).length-1)*retreat;
const lifetime = run => OBBY_IDLE_SECONDS*HZ+fold(run);
const clamp = t => Math.max(0,Math.min(1,t));
const ease = t => t*t*(3-2*t);

// The room's deadline also drives a spectator's or late arrival's clock.
// Keep it quiet during a normal jump between stones. Zero means folding.
export function obbyResetSeconds(run,tick) {
  if (!run || run.summitAt!=null || run.hanging || tick>=run.until || run.steps.some(([, ,at])=>at!=null)) return null;
  const left = run.until-fold(run)-tick;
  if (run.steps.length && left>(OBBY_IDLE_SECONDS-1)*HZ) return null;
  return Math.min(OBBY_IDLE_SECONDS, Math.max(0, Math.ceil(left/HZ)));
}

export function buttonDepth(run, tick) {
  if (!run) return 0;
  return ease(clamp(Math.min(tick-run.startedAt,run.until-tick)/press));
}

// Time runs back down the spiral after a win or an idle timeout.
function phase(run, tick) {
  return Math.min((tick-first(run))/stagger(run),
    (run.until-tick-press-travel)/retreat);
}
export function stoneRise(run, tick, i) {
  const t = Math.min(tick-riseTick(run,i),stoneFoldAt(run,i)-tick)+travel;
  return ease(clamp(t/travel));
}
// A pad can split only once it stops supporting a climber.
export function stoneFoldAt(run,i) {
  return run.until-press-travel-i*retreat;
}
export function spikeRise(run,tick) {
  if (run.song==='fire') return 0;
  const dry=1-ease(clamp(obbyWater(run,tick)/.55));
  return dry*(run.summitAt==null ? stoneRise(run,tick,0) : ease(clamp(1-(tick-run.summitAt)/travel)));
}
export function settledStones(run, tick) {
  return run ? Math.max(0, Math.min(stonesFor(run).length, 1+Math.floor(phase(run,tick)))) : 0;
}

// All visitors and all commands in a tick share one set of moving walls.
const cache = new WeakMap();
export function obbyWalls(walls, run, tick) {
  const count = settledStones(run,tick);
  if (!count) return walls;
  let entry = cache.get(walls);
  if (entry?.count !== count || entry.tick !== tick || entry.song !== run.song || entry.start !== run.startedAt || entry.springs!==run.springs || entry.floodAt!==run.floodAt || entry.seaAt!==run.seaAt || entry.summitAt!==run.summitAt) {
    entry = {count,tick,seaAt:run.seaAt,summitAt:run.summitAt,song:run.song,start:run.startedAt,springs:run.springs,floodAt:run.floodAt,walls:[...walls,...stonesFor(run).slice(0,count).map(s=>stoneBox(s,run,tick))]};
    cache.set(walls,entry);
  }
  return entry.walls;
}

function foothold(p, count, run, tick) {
  const feet = p.y-eyeHeightOf(p), lift=liftAt(obbyWater(run,tick));
  if (run.song==='fire' && !p.obbyRide) {
    for (let i=0;i<count;i++) {
      const pad=stoneBox(fireStones[i],run,tick);
      if (overLedge(pad,p) && Math.abs(feet-padTop(pad,p))<=.03) return i+1;
    }
    return 0;
  }
  // A fully loaded flower can dip farther than half a step. Use the
  // collision surface when known, and check the actual plane either way.
  const n = p.obbyRide?.[0] || (lift && feet<(floatingSteps+1)*rise
    ? Math.max(1,1+Math.round((feet-rise-lift)/(rise-lift/floatingSteps))) : Math.round(feet/rise));
  if (n < 1 || n > count) return 0;
  const pad=stoneBox(stonesFor(run)[n-1],run,tick);
  return overLedge(pad,p) && Math.abs(feet-padTop(pad,p))<=.03 ? n : 0;
}

// Both sides read the speed before collision cancels vertical motion.
// A vault still has weight. A fast fall excites more of the metal.
export function padImpact(before) {
  return Math.round(100*clamp(-(before?.vy || 0)/14))/100;
}

// Distance along the ray from the moving centre to the actual edge. A
// star's notch and its long point should be equally soft at their ends.
export function padStrength(stone,centre,p) {
  const dx=p.x-centre.x, dz=p.z-centre.z;
  const c=Math.cos(centre.yaw || 0), s=Math.sin(centre.yaw || 0);
  const x=dx*c-dz*s, z=dz*c+dx*s;
  let [ax,az]=stone.outline.at(-1);
  for (const [bx,bz] of stone.outline) {
    const a=ax*z-az*x, b=x*bz-z*bx;
    if (a>=-1e-8 && b>=-1e-8) {
      const t=clamp((a+b)/(ax*bz-az*bx));
      return Math.round(100-72*t*t*(3-2*t))/100;
    }
    ax=bx; az=bz;
  }
  return .28;
}

// Ten staggered rows on the pool bottom. Leave the mat and the approach
// to the switch open. Teeth rise together while the first stone unfolds.
export const POOL_SPIKES = Array.from({length:10},(_,row)=>{
  const inner = BOWL_TRAMPOLINE.half+.46, outer = BOWL_COURT-.28;
  const radius = inner+(outer-inner)*row/9, count = Math.ceil(2*Math.PI*radius/.86);
  const tips = [];
  for (let j=0;j<count;j++) {
    const a=(j+.5*(row%2))*Math.PI*2/count;
    const x=radius*Math.sin(a), z=radius*Math.cos(a);
    if (radius>8 && Math.cos(a-bearing)>.991) continue;
    tips.push({x,z,h:.52+.22*Math.sin(j*12.3+row*7.9)**2,r:.245});
  }
  return tips;
}).flat();

// Only a fall from the course arms the teeth. Visitors, fresh spawns and
// a climber caught by a lower stone can watch the lights from below.
export function spikeHit(before,p,run,tick,visit) {
  if (!run || run.summitAt!=null || !p.alive || before.skyEntry || p.skyEntry || p.obbyRide || p.obbyGrip || p.swimming || p.boat ||
      (!before.obbyRide && !run.steps.has(visit)) || spikeRise(run,tick)<1) return null;
  const feet=p.y-eyeHeightOf(p), from=before.y-eyeHeightOf(before);
  if (feet>=from || feet>.75 || Math.hypot(p.x,p.z)>BOWL_COURT) return null;
  for (const {x,z,h,r} of POOL_SPIKES) {
    if (feet>h || Math.abs(x-p.x)>CFG.playerRadius+r || Math.abs(z-p.z)>CFG.playerRadius+r) continue;
    const reach = CFG.playerRadius+r*(1-clamp(feet/h));
    if ((x-p.x)**2+(z-p.z)**2<=reach*reach) return {x,y:h,z};
  }
  return null;
}

// One bit per stroke of the score. Include the feet in this frame for
// local prediction and for checkpoints saved before the wall kept a score.
export function visitedPads(run) {
  let marks=run.visited || 0;
  for (const [,n] of run.steps) if (stonesFor(run)[n-1]) marks|=1<<(n-1);
  return marks;
}

// Each visit keeps its own set of landings through falls and retries.
// Fold in current steps for predicted contacts and older checkpoints.
export function climberPads(run) {
  const scores=new Map(run.scores);
  for (const [seat,n] of run.steps) {
    if (stonesFor(run)[n-1]) scores.set(seat,(scores.get(seat) || 0) | (1<<(n-1)));
  }
  return scores;
}

// A visit owns its foothold and score. The wall belongs to the round.
export class Obby {
  static restore(run, seats, pausedMs = 0) {
    const game = new Obby(run.startedAt,undefined,run.song);
    game.until = run.until;
    game.visited = visitedPads(run);
    game.springs = run.springs;
    game.floodAt = run.floodAt;
    game.seaAt = run.seaAt;
    // The stones stay on the frozen simulation tick. Move their remaining
    // notes to the nearest AC triplet after accounting for the pause.
    if (Number.isFinite(run.riseAt)) {
      game.delay = run.delay;
      game.riseAt = Math.round(Math.round((run.riseAt + pausedMs) / RISE_MS) * RISE_MS);
    }
    game.summitAt = run.summitAt;
    game.winner = seats[run.winner];
    for (const [i,marks] of climberPads(run))
      if (seats[i]) game.scores.set(seats[i],marks);
    for (const [i,n,landed,strength=1,flight] of run.steps)
      if (seats[i]) game.steps.set(seats[i], {n, landed:landed ?? flight?.[0], strength, air:landed == null});
    return game;
  }
  constructor(tick,epoch,song) {
    this.song=song==='fire' ? 'fire' : 'imab';
    this.startedAt = tick;
    this.until = tick+lifetime(this);
    this.steps = new WeakMap();
    this.scores = new WeakMap();
    this.visited = 0;
    if (Number.isFinite(epoch)) {
      this.followPool(tick,tide(epoch/1000),epoch/1000);
      const earliest=epoch+1000*(press+travel)/HZ;
      this.riseAt=Math.round(Math.ceil(earliest/RISE_MS)*RISE_MS);
      this.delay=Math.round((this.riseAt-earliest)*HZ/1000);
    }
  }
  followPool(tick,wash,seconds) {
    if (this.song==='fire' && Number.isFinite(seconds)) this.seaAt=seconds-tick/HZ;
    this.floodAt=wash && wash.age<WASH_END ? tick-wash.age*HZ : undefined;
  }
  // Observe the actual movement steps, including a touch and another
  // jump in the same server tick. Only the room can award the summit.
  contact(s,p,tick,before,count=settledStones(this,tick)) {
    const stones=stonesFor(this), prior=this.steps.get(s);
    const playing=p?.alive && !p.skyEntry && !p.swimming;
    if (!playing || !p.onGround) {
      if (prior && !prior.air) this.changedAt=tick;
      if (!playing) this.steps.delete(s);
      else if (prior) prior.air=true;
      return false;
    }
    const n=foothold(p,count,this,tick);
    if (!n) {
      if (prior && !prior.air) this.changedAt=tick;
      this.steps.delete(s);
      return false;
    }
    if (prior?.n===n && !prior.air) return true;
    if (n===stones.length && this.summitAt==null) {
      this.summitAt=tick;
      this.winner=s;
      this.until=tick+(this.song==='fire' ? returnTime+HZ : SCHEME_CELEBRATION)+fold(this);
    }
    const stone=stones[n-1], centre=stoneAt(stone,this,tick), strength=padStrength(stone,centre,p);
    this.steps.set(s,{n,landed:tick,strength});
    const bit=1<<(n-1);
    this.visited|=bit;
    this.scores.set(s,(this.scores.get(s) || 0) | bit);
    this.changedAt=tick;
    if (this.hitTick!==tick) { this.hitTick=tick; this.hits=[]; this.kicks={}; }
    const impact=padImpact(before);
    this.hits.push([s,n,strength,impact]);
    this.kicks[n]=addLoad(this.kicks[n],landingKick(padLoad(stone,centre,p),impact));
    return true;
  }
  step({seats,tick}) {
    if (this.hitTick!==tick) this.hits=this.kicks=null;
    const stones=stonesFor(this), count=settledStones(this,tick);
    const loads={};
    let occupied=false;
    for (const s of seats) {
      if (!s) continue;
      let p = s.player;
      if (p?.alive && !p.skyEntry && !p.swimming && !p.onGround) {
        // Drift with the stone even between packets. Hanging keeps the
        // course open without sounding a note or claiming a new landing.
        const grip=p.obbyGrip;
        if (grip && grip.n<=count) {
          const stone=stones[grip.n-1], pad=stoneBox(stone,this,tick);
          s.player=p=carryGrip(p,pad,CFG.eyeHeight);
          loads[grip.n]=addLoad(loads[grip.n],gripLoad(stone,grip,pad.yaw));
          occupied=true;
        }
      }
      // A quiet connection can have no movement commands for several ticks.
      const riding = p?.onGround && p.obbyRide?.[0];
      if (riding && riding<=count) s.player = p = carryPad(p,stoneBox(stones[riding-1],this,tick));
      if (this.contact(s,p,tick,null,count)) {
        occupied=true;
        const n=this.steps.get(s).n, stone=stones[n-1];
        // A restored or newly placed player can be standing on a stone
        // before their first movement command supplies a ride transform.
        if (riding!==n) s.player={...p,obbyRide:padRide(stoneBox(stone,this,tick),p)};
        loads[n]=addLoad(loads[n],padLoad(stone,stoneAt(stone,this,tick),p));
      }
    }
    // Integrate once for the whole room, after all movement commands.
    // Never mutate the anchors held by an earlier snapshot or replay.
    let springs;
    for (let n=1;n<=count;n++) {
      const anchor=loadSpring(this.springs?.[n],tick,HZ,loads[n],this.kicks?.[n]);
      if (anchor) (springs ??= {})[n]=anchor;
    }
    this.kicks=null;
    this.springs=springs;
    // Once someone wins, even a second landing or grip can't reopen the course.
    if (occupied && this.summitAt==null) this.until=tick+lifetime(this);
  }
  snapshot(seats) {
    const steps = [], scores = [];
    // A first contact can be a grip from the side, before any foot lands.
    let hanging=false;
    seats.forEach((s,i) => {
      if (s?.player?.alive && s.player.obbyGrip) hanging=true;
      const marks=this.scores.get(s);
      if (marks) scores.push([i,marks]);
      const step = this.steps.get(s);
      if (!step) return;
      const row=[i,step.n,step.air ? null : step.landed];
      // Centre hits keep the original three-field row. Latch the pressure
      // at touchdown so sliding across the stone never changes a note.
      if (!step.air && step.strength<1) row.push(step.strength);
      if (this.song==='fire' && step.air && s.player?.fireHop?.n===step.n)
        row.push(step.strength,flightNote(step.landed,s.player.fireHop));
      steps.push(row);
    });
    return {startedAt:this.startedAt, until:this.until, steps, summitAt:this.summitAt,
      ...(this.song==='fire' && {song:this.song,seaAt:this.seaAt}),
      ...(this.visited && {visited:this.visited}),
      ...(scores.length && {scores}),
      ...(this.floodAt!=null && {floodAt:this.floodAt}),
      ...(this.springs && {springs:this.springs}),
      ...(this.riseAt!=null && {riseAt:this.riseAt,delay:this.delay}),
      ...(this.hits && {hits:this.hits.map(([s,...hit])=>[seats.indexOf(s),...hit])}),
      ...(this.winner && {winner:seats.indexOf(this.winner)}), ...(hanging && {hanging})};
  }
}

export function obbyStep(run, seat) {
  return run?.steps.find(([i]) => i === seat)?.[1] || 0;
}

// Only a guided jump carries the vowel. Keep the physical contact null
// in flight so pressure, scoring and the next attack still use the foot.
export const flightNote = (landed,{age,x,z,side})=>[landed,age,x,z,side];
export function soundingRun(run) {
  if (run?.song!=='fire' || !run.steps?.some(row=>row[4])) return run;
  return {...run,steps:run.steps.map(row=>row[4] ? [row[0],row[1],row[4][0],row[3],row[4]] : row)};
}

export function voiceAt(stone,run,tick) {
  if (run.song==='fire' && run.steps && !stone.summit) {
    // A stationary singer on the same pad keeps the shared source there.
    let flight;
    for (const [,n,at,,note] of run.steps) if (n===stone.n) {
      if (!note && at!=null) return stoneAt(stone,run,tick);
      if (note) flight=note;
    }
    if (flight) {
      const [,age,x,z,side]=flight;
      const from=stoneBox(stone,run,tick), to=stoneBox(fireStones[stone.n],run,tick);
      const place=fireHopAt({},from,to,{x,z,side},age/fireHopTicks(to));
      place.y-=.5;
      return place;
    }
  }
  return stoneAt(stone,run,tick);
}

// Multiple feet on a key make one sustained voice. Keep progress in the
// air without holding down the last key. The wall also needs each pad's
// set of players, one bit per seat, even when their landing ticks match.
export function heldPads(run,players) {
  const down = new Map();
  players?.fill(0);
  for (const [seat,n,at] of run.steps) {
    if (!stonesFor(run)[n-1] || at==null) continue;
    if (players) players[n-1]|=1<<seat;
    if (at > (down.get(n) ?? -1)) down.set(n,at);
  }
  return down;
}

// Share one sustained voice between feet. A second soft landing shouldn't
// silence a louder key that's still held down.
export function padVolume(run,n,landing) {
  let level=0;
  for (const [,step,at,strength=1] of run.steps)
    if (step===n && at!=null && (landing==null || at===landing)) level=Math.max(level,strength);
  return level;
}
