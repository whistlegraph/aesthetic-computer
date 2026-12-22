// The second draw starts the duel clock. A lone Rox can already fire.
// A saber has no loose or thrown state. It is on its hook or in one hand.
import { boardCenter, boardReach } from './stone-board.mjs';
import { bankButton, atButton } from './bank-stone.mjs';
import { direction, eyeHeightOf, HZ, SCHEME_LEAD, SCHEME_CELEBRATION, SCHEME_IDLE } from './world.mjs';

// The dye faucet moves each wave. Halfway between the east and southeast
// ports gives this stone the same clearance in either wave.
export const RACK = bankButton(5*Math.PI/8);
export const ROCKET_BUTTON = bankButton(-21*Math.PI/32);
export const ROCKET_SPEED = 28; // metres per second, shared with the exhaust trail
export const ROCKET_CLIP = 5, ROCKET_SECONDS = .8;
export const launchers = ['rocket-fight-0','rocket-fight-1'];
export const isLauncher = id => launchers.includes(id);
// Firing the last round returns the ammo count to five immediately,
// but the new clip needs a second beat before it can fire.
export const rocketCooldown = it => ROCKET_SECONDS*(isLauncher(it.id) && it.ammo===ROCKET_CLIP ? 2 : 1);
// Both players draw from the same opening. A later draw never replays it.
export function rocketDoorTick(items) {
  let first;
  for (const it of items || []) if (isLauncher(it.id) && it.issuedAt!=null &&
      (first==null || it.issuedAt<first)) first=it.issuedAt;
  return first;
}
export function rackApproach(seat, kind='saber') {
  const stone = kind==='rocket' ? ROCKET_BUTTON : RACK;
  const side = (seat%2 ? -1 : 1) * (kind==='rocket' ? 1.35 : .85);
  // The walk can stop .35 m short. Leave that much room inside the
  // 3.2 m reach even on the wider approach to the rocket door.
  const depth = kind==='rocket' ? 2.35 : 2.7;
  const nx = Math.sin(stone.bearing), nz = Math.cos(stone.bearing);
  return {x:stone.x-depth*nx+side*nz, z:stone.z-depth*nz-side*nx};
}
export const SABERS = [
  { id:'saber-rose', kind:'saber', color:0xff619b },
  { id:'saber-ice', kind:'saber', color:0x53eaff },
];
const freeToDraw = p => !!p?.alive && !p.bike && !p.boat && !p.monowheel && !p.balloon && !p.limp && !p.obbyGrip;
export const canDrawAtBoard = p => freeToDraw(p) && boardReach(p);
export function atRack(p, stone=RACK) {
  if (!freeToDraw(p)) return false;
  if (boardReach(p)) return true;
  // The height of the pool changes through a wave. A swimmer at the
  // surface can still reach a hilt from inside the bowl.
  if (p.swimming) return !p.seaTicks && !p.frozen && !p.skyEntry &&
    Math.hypot(p.x-stone.x,p.z-stone.z)<3.2 && Math.abs(p.y-stone.y)<1.95;
  return atButton(p,stone);
}
export const saberFor = (duel,seat) => Number.isInteger(seat) && duel && duel.kind!=='rocket' ? SABERS[duel.holders.indexOf(seat)] : undefined;
export function rival(duel,seat) {
  const i = Number.isInteger(seat) && duel ? duel.holders.indexOf(seat) : -1;
  return i < 0 ? null : duel.holders[1-i];
}
export function duelCount(duel,tick) {
  return duel?.startedAt == null ? null : Math.max(0,Math.ceil((duel.startedAt+SCHEME_LEAD-tick)/HZ));
}

export function duelState(duel,tick,players,seat) {
  const count = duelCount(duel,tick);
  const rockets = duel.kind === 'rocket';
  return {
    ...(rockets && {kind:'rocket'}),
    phase:duel.result ? 'won' : count == null ? (rockets ? 'solo' : 'waiting') : count ? 'countdown' : 'fight',
    count, opponent:rival(duel,seat),
    fighters:duel.holders.flatMap((id,i) => id == null ? [] :
      [{seat:id, health:players[id]?.health, ...(rockets ? {launcher:launchers[i]} :
        {blade:SABERS[i].id, move:duel.moves?.[i]?.name})}]),
    ...(duel.result && {winner:duel.result.winner}),
  };
}

// Timings in simulation ticks. Each swing samples contact once, after both
// players have moved. A foil held across the body can turn a blow aside.
export const MOVES = {
  slash:  { contact:6,  ticks:24, reach:2.05, arc:65, height:1.23, damage:24, push:5, lift:.45 },
  thrust: { contact:10, ticks:34, reach:2.65, arc:31, height:1.23, damage:32, push:9, lift:.37 },
  air:    { contact:8,  ticks:36, reach:2.25, arc:72, height:1.95, damage:38, push:8, lift:1.1 },
  parry:  { guard:12, ticks:28, arc:80 },
  recoil: { ticks:20 },
  hurt:   { ticks:10 },
};

export const saberMove = (p,c) => !p.onGround && !p.swimming ? 'air' : c.buttons & 2 ? 'parry' : c.fwd > .45 ? 'thrust' : 'slash';
export const saberPress = (p,c) => p.alive && !p.frozen && !p.limp && !p.seaTicks && !p.obbyGrip &&
  c.use && !c.drop && !c.repeatUse && !c.stageScheme;
export const saberCenter = p => ({x:p.x, y:p.y-eyeHeightOf(p)*.28, z:p.z});
export const saberRange = move => move.reach + .22;
export const saberEvent = e => e.type==='saberMove' || e.type==='saberClash' ||
  (e.type==='hit' && SABERS.some(blade=>blade.id===e.item));

export function saberFacing(p, dx, dz, arc) {
  const f = direction(p.yaw);
  return f.x*dx + f.z*dz >= Math.cos(arc*Math.PI/180)*Math.hypot(dx,dz);
}

function clearPath(match,from,dx,dy,dz,range) {
  return range < .01 || match.firstSurface(from,{x:dx/range,y:dy/range,z:dz/range},range) >= range-.02;
}

export function saberContact(match,p,q,move) {
  const dx = q.x-p.x, dz = q.z-p.z;
  const from = saberCenter(p);
  const dy = saberCenter(q).y-from.y;
  const d = Math.hypot(dx,dz), range = Math.hypot(d,dy);
  if (d > move.reach || range > saberRange(move) || Math.abs(dy) > move.height ||
      !saberFacing(p,dx,dz,move.arc)) return false;
  return clearPath(match,from,dx,dy,dz,range);
}

// The rival is displayed on a delayed movement clock. Keep at most 150 ms
// of server poses per fighter. Never roll back a body, a guard or a wall.
export const SABER_LAG_TICKS = Math.round(.15*HZ);
// The defender's side of the same trip. A fighter sees the rival's blade
// one way late and answers one way late, so a guard raised before the blade
// arrives on their screen reaches the room up to a round trip after the
// contact tick. The room holds a touch that long, no longer than 100 ms,
// before it lands. A guard or a strike of the defender's own that arrives in
// that time binds the blades. A fighter with no measured trip gets no hold.
export const GUARD_LAG_TICKS = Math.round(.1*HZ);
export function guardLag(match,seat) {
  const link = match.seats[seat]?.link;
  const trip = (link?.rtt || 0) + (link?.jitter || 0);
  return trip > 0 ? Math.min(GUARD_LAG_TICKS, Math.ceil(trip*HZ/1000)) : 0;
}
const TRAIL_SIZE = SABER_LAG_TICKS+1;
const closePose = (a,b) => Math.hypot(a.x-b.x,a.y-b.y,a.z-b.z)<=1.25;

export class Duel {
  constructor(onLaunchers) {
    this.onLaunchers = onLaunchers;
    this.reset();
  }

  reset(result = null) {
    const returnGuns = this.kind==='rocket' && this.holders.some(id=>id!=null);
    if (!result) this.kind = 'saber';
    this.holders = [null,null];
    this.moves = [null,null];
    this.trail = [[],[]];
    this.contactSteps = [null,null];
    this.held = null;
    this.startedAt = this.lastAction = null;
    this.result = result;
    if (returnGuns) this.onLaunchers([]);
  }

  // Solo rockets use the same isolated court as a pair. A lone saber
  // still waits for its opponent before it can strike.
  fighting(seat) {
    return seat != null && (this.kind==='rocket' || this.startedAt!=null) && this.holders.includes(seat);
  }

  take(match,seat,kind='saber') {
    if (!Number.isInteger(seat) || seat<0) return false;
    const s = match.seats[seat], p = s?.player;
    const stone = boardReach(p) ? boardCenter : kind==='rocket' ? ROCKET_BUTTON : RACK;
    if (!match.slab?.ship || match.stageScheme !== 'practice' || !match.canPlay(kind) || this.startedAt != null ||
        !['playing','waiting'].includes(match.phase) || !atRack(p,stone) || s.grab || match.held(seat)) return false;
    // Prefer the nearer hilt. The second player can reach the remaining
    // blade from either side. Seat zero is a player, never an empty hook.
    const side = (p.x-stone.x)*Math.cos(stone.bearing)-(p.z-stone.z)*Math.sin(stone.bearing);
    const near = side >= 0 ? 0 : 1;
    const i = this.holders[near] == null ? near : 1-near;
    this.result = null;
    this.kind = kind;
    this.holders[i] = seat;
    this.lastAction = match.tick;
    match.flowerWaiting.delete(s);
    delete p.punchL;
    delete p.punchR;
    delete p.kickTick;
    delete p.kickSide;
    if (kind==='rocket') {
      this.onLaunchers(this.holders);
      match.emit('pickup',{seat,item:launchers[i]});
    } else match.emit('saberDraw', {seat, blade:i});
    if (this.holders[1-i] != null) {
      this.startedAt = match.tick;
      for (const id of this.holders) match.seats[id].player.health = 100;
      if (kind==='rocket') match.rocketStart(this.holders);
    }
    return true;
  }

  leave(seat) {
    if (this.holders.includes(seat) || this.result?.winner===seat || this.result?.loser===seat) this.reset();
  }

  death(match,seat) {
    if (!this.holders.includes(seat)) return;
    const winner = rival(this,seat);
    if (winner == null) return this.reset();
    this.reset({winner, loser:seat, endedAt:match.tick});
    match.emit('duelWon', {seat:winner, loser:seat});
  }

  use(match,p,c) {
    const i = this.holders.indexOf(p.seat);
    if (i < 0 || !p.alive) return;
    if (this.startedAt == null && c.drop) return this.reset();
    if (!this.fighting(p.seat) || duelCount(this,match.tick) || !saberPress(p,c) || this.moves[i] ||
        (match.phase!=='playing' && match.phase!=='waiting')) return;
    if (this.kind==='rocket') {
      const gun = match.items.get(launchers[i]);
      if (gun?.holder!==p.seat || c.punch || match.tick<gun.ready || !gun.ammo) return;
      match.fireGun(p,gun,c);
      this.lastAction = match.tick;
      return;
    }
    this.lastAction = match.tick;
    const name = saberMove(p,c);
    this.moves[i] = {name, at:match.tick, seq:c.seq};
    this.contactSteps[i] = c.saberStep == null || !MOVES[name].contact ? null : c.saberStep + MOVES[name].contact;
    match.emit('saberMove', {seat:p.seat, name, seq:c.seq, at:{x:p.x,y:p.y,z:p.z}});
  }

  contact(match,i,p,q,spec) {
    if (saberContact(match,p,q,spec)) return true;
    const step = this.contactSteps[i];
    if (step == null || step >= match.seats[q.seat].moves) return false;
    // The server measures the trip. Allow the two buffered steps shown
    // during a duel, and cap both the age and distance of a correction.
    const link = match.seats[p.seat].link;
    const trip = (link?.rtt || 0) + (link?.jitter || 0);
    const limit = Math.min(SABER_LAG_TICKS, 2 + Math.ceil(trip*HZ/1000));
    const trail = this.trail[1-i];
    let seen=trail[match.tick%TRAIL_SIZE];
    for (let age=1; age<=limit; age++) {
      const pose = trail[(match.tick-age)%TRAIL_SIZE];
      if (!pose || pose.tick!==match.tick-age || pose.life!==q.life) break;
      if (pose.step<step) {
        // Several inputs can land in a single room tick. Match the view's
        // interpolation between their two reported positions.
        if (!closePose(pose,seen)) return false;
        const t=(step-pose.step)/(seen.step-pose.step);
        seen={...seen,x:pose.x+t*(seen.x-pose.x),y:pose.y+t*(seen.y-pose.y),z:pose.z+t*(seen.z-pose.z)};
        break;
      }
      seen = pose;
      if (pose.step===step) break;
    }
    if (!closePose(q,seen) || !saberContact(match,p,seen,spec)) return false;
    const from=saberCenter(p), dx=q.x-p.x, dy=saberCenter(q).y-from.y, dz=q.z-p.z;
    return clearPath(match,from,dx,dy,dz,Math.hypot(dx,dy,dz));
  }

  step(match) {
    const {tick,seats} = match;
    if (this.result && tick-this.result.endedAt >= SCHEME_CELEBRATION) this.reset();
    for (const seat of this.holders) {
      if (seat != null && !seats[seat]?.player.alive) return this.death(match,seat);
    }
    if (this.lastAction != null && tick - this.lastAction >= SCHEME_IDLE) return this.reset();
    if (this.startedAt == null || this.kind==='rocket') return;
    for (let i=0;i<2;i++) {
      const {player:p,moves:step} = seats[this.holders[i]];
      const pose = this.trail[i][tick%TRAIL_SIZE] ??= {};
      Object.assign(pose,{tick,step,life:p.life,x:p.x,y:p.y,z:p.z,crouchT:p.crouchT,proneT:p.proneT});
    }
    if (!this.moves.some(Boolean) && !this.held) return;
    const players = this.holders.map(id=>seats[id].player);
    const hits = this.moves.map((move,i) => {
      if (!move) return false;
      const spec = MOVES[move.name], age = tick-move.at;
      if (age >= spec.ticks-1) this.moves[i] = null;
      return age===spec.contact && this.contact(match,i,players[i],players[1-i],spec);
    });
    const facing = (i) => saberFacing(players[1-i],players[i].x-players[1-i].x,players[i].z-players[1-i].z,MOVES.parry.arc);
    if (this.held) {
      // A touch is waiting out the defender's trip. A guard that reached
      // the room since, or the defender's own strike, turns it aside.
      const {i,at,until,name} = this.held, j = 1-i, other = this.moves[j];
      const parry = other?.name==='parry' && other.at > at && facing(i);
      if (parry || hits[j]) return this.bind(match,i,parry);
      if (tick < until) return;
      return this.land(match,i,name);
    }
    if (!hits[0] && !hits[1]) return;
    const i = hits[0] ? 0 : 1, j = 1-i;
    const other = this.moves[j], lag = guardLag(match,players[j].seat);
    // The guard was raised a trip before the room heard of it, so it also
    // comes down that much sooner. On the defender's screen it lasts the
    // same twelve ticks at any ping.
    const parry = other?.name==='parry' && tick-other.at < MOVES.parry.guard-lag && facing(i);
    // Equal-time strikes bind instead of awarding the lower seat a hit.
    if (parry || hits[j]) return this.bind(match,i,parry);
    if (lag) { this.held = {i,at:tick,until:tick+lag,name:this.moves[i].name}; return; }
    this.land(match,i,this.moves[i].name);
  }

  bind(match,i,parry) {
    const {tick} = match, j = 1-i;
    const p = match.seats[this.holders[i]].player, q = match.seats[this.holders[j]].player;
    this.held = null;
    this.moves[i] = {name:'recoil',at:tick};
    this.moves[j] = parry ? null : {name:'recoil',at:tick};
    match.emit('saberClash', {seat:parry ? q.seat : null,
      at:{x:(p.x+q.x)/2,y:(p.y+q.y)/2-.36,z:(p.z+q.z)/2}});
  }

  land(match,i,name) {
    const j = 1-i, move = MOVES[name];
    const p = match.seats[this.holders[i]].player, q = match.seats[this.holders[j]].player;
    this.held = null;
    const dx = q.x-p.x, dz = q.z-p.z, d = Math.hypot(dx,dz);
    const dir = d > .01 ? {x:dx/d,z:dz/d} : direction(p.yaw);
    dir.y = move.lift;
    // Each touch sends a wounded rival farther up the bank.
    const push = move.push * (1 + (100-q.health)/100);
    this.moves[j] = {name:'hurt',at:match.tick};
    match.hit(q,p.seat,move.damage,dir,push,SABERS[i].id);
  }

  snapshot() {
    if (!this.result && this.holders[0]==null && this.holders[1]==null) return null;
    return {holders:this.holders.slice(), startedAt:this.startedAt,
      ...(this.kind==='rocket' && {kind:'rocket'}),
      ...(this.moves.some(Boolean) && {moves:this.moves.slice()}),
      ...(this.result && {result:this.result})};
  }
}
