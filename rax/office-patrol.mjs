// This encounter belongs to the occupied storey, independent of the roof above it.
import { CFG, HZ, TOWER_OFFICE, bodyBox, inTowerOffice, rayBox } from './world.mjs';

const stations = [[-4, 4], [5, 3], [-2, -4]];
const step = 2.25 / HZ, reach = .93;

export class OfficePatrol {
  constructor() {
    this.run = 0;
    this.reset();
  }
  reset() {
    this.phase = null;
    this.soldiers = [];
    this.participants = [];
  }
  occupy(players, tick, emit) {
    if (!players.length) {
      if (this.phase) this.reset();
      return;
    }
    this.participants = players.map(p => p.seat);
    if (this.phase) return;
    this.phase = 'active';
    this.run++;
    this.soldiers = stations.map(([x,z], i) => {
      const soldier = {id:this.run+'-'+(i+1), soldier:true, x, y:TOWER_OFFICE.floor+CFG.eyeHeight,
        z, yaw:180, hp:3, max:3, ready:tick+HZ+i*12};
      soldier.box = bodyBox(soldier);
      return soldier;
    });
    emit('officeStart', {run:this.run});
  }
  step(players, tick, cover, strike) {
    if (this.phase !== 'active') return;
    for (const soldier of this.soldiers) {
      let nearest = Infinity, target;
      for (const p of players) {
        const distance = Math.hypot(p.x-soldier.x, p.z-soldier.z);
        if (p.alive && distance < nearest) { target = p; nearest = distance; }
      }
      if (!target) break;
      const dx = (target.x-soldier.x)/(nearest || 1), dz = (target.z-soldier.z)/(nearest || 1);
      soldier.yaw = Math.atan2(dx,dz)*180/Math.PI;
      const from = {x:soldier.x, y:soldier.y-.65, z:soldier.z};
      if (nearest <= reach && Math.abs(target.y-soldier.y) < 1.25) {
        if (tick < soldier.ready || cover.some(b => rayBox(from,{x:dx,y:0,z:dz},b,nearest) < nearest)) continue;
        soldier.ready = tick + HZ;
        strike(soldier, target, {x:dx,y:0,z:dz});
        continue;
      }
      // Slide alongside furniture if the direct step would enter its footprint.
      const open = (x,z) => inTowerOffice({x,y:soldier.y,z}) &&
        !cover.some(b => b.yMax > TOWER_OFFICE.floor+.15 && b.yMin < soldier.y+.12 &&
          x > b.xMin-.25 && x < b.xMax+.25 && z > b.zMin-.25 && z < b.zMax+.25) &&
        !this.soldiers.some(other => other !== soldier && Math.hypot(other.x-x,other.z-z) < .55);
      const x = soldier.x+dx*step, z = soldier.z+dz*step;
      if (open(x,z)) { soldier.x = x; soldier.z = z; }
      else if (Math.abs(dx) > .01 && open(x,soldier.z)) soldier.x = x;
      else if (Math.abs(dz) > .01 && open(soldier.x,z)) soldier.z = z;
      else {
        // Face-on to a desk, follow its edge to the next open aisle.
        for (const side of [1,-1]) {
          const sx = soldier.x + side * dz * step, sz = soldier.z - side * dx * step;
          if (open(sx,sz)) { soldier.x = sx; soldier.z = sz; break; }
        }
      }
      soldier.box = bodyBox(soldier);
    }
  }
  hit(soldier, round, dir, emit) {
    if (soldier.hp <= 0 || this.phase !== 'active') return false;
    soldier.hp--;
    const {id, hp, max} = soldier;
    const at = {x:round.x,y:round.y,z:round.z};
    emit(hp ? 'soldierHit' : 'soldierDown', {soldier:id, attacker:round.owner, at, dir, hp, max});
    if (hp) return false;
    this.soldiers = this.soldiers.filter(s => s !== soldier);
    if (!this.soldiers.length) {
      this.phase = 'cleared';
      emit('officeClear', {run:this.run});
    }
    return true;
  }
  snapshot() {
    return {run:this.run, phase:this.phase, participants:[...this.participants],
      soldiers:this.soldiers.map(({id,x,y,z,yaw,hp,max}) => ({id,x,y,z,yaw,hp,max}))};
  }
}
