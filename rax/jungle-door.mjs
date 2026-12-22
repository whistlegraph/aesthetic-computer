// The palm also marks the landing for finishing a run or being bitten.
import { STAGE_HALF } from './world.mjs';
import { bowlHeight } from './skate-bowl.mjs';
import { bankButton, atDoorStone } from './bank-stone.mjs';

export const JUNGLE_STONE = bankButton(-Math.PI / 3);
export const atJungleStone = p => atDoorStone(p,JUNGLE_STONE);
export function popOut(site=JUNGLE_STONE) {
  const r = Math.hypot(site.x,site.z)-3;
  const x = Math.sin(site.bearing)*r, z = Math.cos(site.bearing)*r;
  return {x,z,y:bowlHeight(x,z,STAGE_HALF),yaw:site.bearing*180/Math.PI+180};
}
