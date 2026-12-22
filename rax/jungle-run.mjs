// 🌴 One shared trail. Gold and the chest belong to each runner. A cat
// brought down by one clears the way for anyone running alongside them.
import { HZ, DT, eyeHeightOf, rayBox, along, clamp } from './world.mjs';
import { ROUND_SPEED } from './hitboxes.mjs';
import { JUNGLE, JUNGLE_CHEST, JUNGLE_COINS, JUNGLE_DENS, catBox, hasCoin, jungleComplete, jungleGun, trailY } from './jungle.mjs';

const round = n => Math.round(n*100)/100;
const nextCat = (den, id) => ({...den, id:'cat-'+id, y:trailY(den.z)+.9, yaw:180, vx:0, vz:0, phase:0});
const stow = gun => {
  if (gun) Object.assign(gun, {holder:-1, awayUntil:Infinity, y:-50, grab:null});
};
const clear = (walls, a, b) => {
  const delta = {x:b.x-a.x, y:b.y-a.y, z:b.z-a.z};
  return !walls.some(w => rayBox(a, delta, w, 1) <= 1);
};

export class JungleRun {
  constructor(clip, award) {
    this.clip = clip;
    this.award = award;
    this.serial = 0;
    this.resetCats();
  }
  resetCats() {
    this.cats = JUNGLE_DENS.map(den => nextCat(den, ++this.serial));
  }
  get cleared() {
    return this.cats.reduce((n,cat)=>n+Number(!cat),0);
  }

  // A seat can arrive before the object list, or the other way round.
  // Re-sending the list must never refill a gun or restart a run.
  equip(match) {
    // Joining an active party shares its hunt. Once the last unfinished
    // runner leaves, the next party gets all seven cats, even with a TV
    // watching or a winner still standing by the chest.
    if (!match.seats.some(s=>s?.run && !s.run.opened && !s.run.bitten) &&
        this.cats.some(cat=>!cat || cat.ready)) this.resetCats();
    match.seats.forEach((s, seat) => {
      const gun = match.items.get(jungleGun(seat));
      if (!s || s.run?.opened || s.run?.bitten) return stow(gun);
      s.run ??= {taken:Array(Math.ceil(JUNGLE_COINS.length/32)).fill(0), gold:0, opened:0};
      if (!gun || s.loan === gun) return;
      s.loan = gun;
      Object.assign(gun, match.hand(s.player), {holder:seat, ammo:this.clip, awayUntil:0,
        thrownBy:-1, spent:false, cool:{}, ready:0, vx:0, vy:0, vz:0, spin:0});
    });
  }

  // Check each command, including late batches. Each bit represents one
  // fixed coin, so doubling back can recover a miss but never score twice.
  collect(match, s) {
    const {player:p, run} = s;
    if (!p.alive || run.opened) return;
    const feet=p.y-eyeHeightOf(p);
    const i = Math.round((p.z-JUNGLE_COINS[0].z)/JUNGLE.spacing);
    for (let k = Math.max(0,i-1); k <= i+1 && k < JUNGLE_COINS.length; k++) {
      const coin = JUNGLE_COINS[k];
      if (hasCoin(run,k) || feet<coin.y-1.4 || feet>coin.y+1.04 ||
          Math.hypot(p.x-coin.x,p.z-coin.z) > JUNGLE.reach) continue;
      run.taken[k>>>5] |= 1 << (k&31);
      run.gold++;
      const gun = match.held(p.seat);
      if (gun?.scatter && gun.ammo < this.clip) gun.ammo++;
      match.emit('jungle-coin', {seat:p.seat, coin:k, gold:run.gold});
    }
  }

  // Jungle shot is short range. It stops in cover, never ricochets into
  // the runner and cannot hit another player or a camera.
  pellet(match, b) {
    if ((match.tick-b.born)*ROUND_SPEED*DT >= JUNGLE.shot) { b.dead = true; return; }
    const dir = {x:b.vx/ROUND_SPEED, y:b.vy/ROUND_SPEED, z:b.vz/ROUND_SPEED};
    let at = ROUND_SPEED*DT, hit = -1;
    for (let i=0; i<this.cats.length; i++) {
      const cat = this.cats[i];
      if (!cat) continue;
      const t = rayBox(b,dir,catBox(cat),at);
      if (t < at) { hit=i; at=t; }
    }
    for (const wall of match.walls) if (rayBox(b,dir,wall,at) <= at) { b.dead=true; return; }
    Object.assign(b,along(b,dir,at));
    if (hit < 0) return;
    b.dead = true;
    const cat = this.cats[hit];
    this.cats[hit] = null;
    const s = match.seats[b.owner];
    if (s) s.kills = (s.kills || 0)+1;
    match.emit('jungle-hit',{seat:b.owner, kind:cat.kind, at:{x:cat.x,y:cat.y,z:cat.z}, dir});
  }

  step(match) {
    const runners = match.seats.filter(s => s?.player.alive && !s.run.opened);
    for (let i=0; i<this.cats.length; i++) {
      const den=JUNGLE_DENS[i], cat=this.cats[i];
      // Living cats return to their dens. Cleared stretches stay safe
      // so the party can backtrack for missed coins.
      if (!cat) continue;
      if (!runners.some(s=>Math.abs(s.player.z-den.z)<27)) {
        if (cat.ready) this.cats[i]=nextCat(den,++this.serial);
        continue;
      }
      let target, distance = cat.phase ? 26 : 18;
      for (const s of runners) {
        const p = s.player, d = Math.hypot(p.x-cat.x,p.z-cat.z);
        if (p.alive && p.z > -61 && d<distance) { target=s; distance=d; }
      }
      if (!target) {
        // Land a missed pounce. Give the next runner a growl before charging.
        if (cat.phase) Object.assign(cat, {phase:0, y:trailY(cat.z)+.9, vx:0, vz:0});
        continue;
      }
      const p=target.player;
      if (!cat.phase) {
        cat.phase=1;
        cat.ready=match.tick+Math.round(HZ*.32);
        match.emit('jungle-roar', {kind:cat.kind, at:{x:cat.x,y:cat.y,z:cat.z}});
      }
      cat.yaw=Math.atan2(p.x-cat.x,p.z-cat.z)*180/Math.PI;
      if (match.tick < cat.ready) continue;
      cat.phase = distance < 5.6 ? 3 : 2;
      const pace = cat.phase === 3 ? 10.5 : cat.kind==='panther' ? 8 : 6;
      const stride = Math.min(pace*DT, distance);
      const dx = (p.x-cat.x)/(distance||1), dz = (p.z-cat.z)/(distance||1);
      // The centre is clear all the way to the ruin. Slide round the
      // scattered rocks toward it if the direct step is obstructed.
      const canStand = (x,z) => !match.walls.some(w => w.jungle && !w.stair &&
        x>w.xMin-.42 && x<w.xMax+.42 && z>w.zMin-.42 && z<w.zMax+.42);
      const x=cat.x+dx*stride, z=cat.z+dz*stride;
      let nx=x, nz=z;
      if (!canStand(x,z)) {
        if (canStand(cat.x,z) && Math.abs(dz)>.15) nx=cat.x;
        else {
          const centre=cat.x-clamp(cat.x,-stride,stride);
          nx=canStand(centre,cat.z) ? centre : cat.x;
          nz=cat.z;
        }
      }
      cat.vx=(nx-cat.x)*HZ;
      cat.vz=(nz-cat.z)*HZ;
      cat.x=nx; cat.z=nz;
      const leap=clamp((5.6-distance)/4.4,0,1);
      cat.y=trailY(cat.z)+.9+.48*Math.sin(Math.PI*leap);
      if (Math.hypot(p.x-nx,p.z-nz)>JUNGLE.bite || p.y-eyeHeightOf(p)>cat.y+.48 ||
          !clear(match.walls,cat,p)) continue;
      // One bite is final. Skip the ordinary fall, shop and local respawn.
      match.damage(p.seat,p.health,-1);
      delete p.midlife;
      p.respawnAt = Number.MAX_SAFE_INTEGER;
      stow(target.loan);
      target.run.bitten = cat.kind;
      target.run.returnAt = match.tick+Math.round(.32*HZ);
      match.emit('jungle-bite',{seat:p.seat, kind:cat.kind});
    }
    const cleared=this.cleared;
    for (const s of runners) {
      const {player:p, run}=s;
      if (!p.alive) continue;
      // Once the final pickup is gone, a missed last shot must not
      // leave a living runner with no way to finish the hunt.
      if (run.gold===JUNGLE_COINS.length && cleared<JUNGLE_DENS.length &&
          s.loan?.holder===p.seat && s.loan.ammo===0 && match.tick>=s.loan.ready+2*HZ)
        s.loan.ammo=1;
      if (!jungleComplete(run.gold,cleared) || p.y-eyeHeightOf(p)>2 ||
          Math.hypot(p.x-JUNGLE_CHEST.x,p.z-JUNGLE_CHEST.z)>JUNGLE_CHEST.reach) continue;
      run.opened = match.tick;
      stow(s.loan);
      s.medallion = true;
      this.award?.(p.seat,run.gold);
      match.emit('jungle-chest',{seat:p.seat, gold:run.gold});
    }
  }

  snapshot(seats) {
    // Use Rax's actor rows so sights, interpolation and controller lock
    // follow a moving cat, independently of the Flying Heads game.
    const cleared=this.cleared;
    return {
      runners: seats.map(s=>s && {...s.run,taken:s.run.taken.slice(),
        cleared:s.run.opened ? JUNGLE_DENS.length : cleared}),
      cats: this.cats.filter(Boolean).map(c=>[c.id,round(c.x),round(c.y),round(c.z),Math.round(c.yaw),c.kind,c.phase]),
    };
  }
}
