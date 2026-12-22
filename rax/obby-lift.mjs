// Only old room saves have a sea clock. Bring anyone standing on a
// retired lift back to the same verse on the fixed course after a restart.
import { eyeHeightOf } from './world.mjs';
import { settledStones, stonesFor } from './obby.mjs';

export function restoreLiftRiders(run,seats,tick) {
  if (run.song!=='fire' || run.seaAt==null) return;
  const stones=stonesFor(run), count=settledStones(run,tick);
  for (const seat of seats) {
    const p=seat?.player;
    if (!p) continue;
    delete p.fireLift;
    const n=p.obbyRide?.[0] ?? p.obbyGrip?.n;
    if (!p.alive || !stones[n-1]) continue;
    delete p.obbyGrip;
    delete p.obbyRide;
    if (n>count) continue;
    const {x,y,z}=stones[n-1];
    Object.assign(p,{x,y:y+eyeHeightOf(p),z,vx:0,vy:0,vz:0,onGround:true,obbyRide:[n,0]});
  }
}
