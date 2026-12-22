// A game stone replaces one of the bowl's cells. Rebuild just that cell
// here so the control, its socket and the authoritative reach all agree.
import { STAGE_HALF, eyeHeightOf } from './world.mjs';
import { bowlHeight, BOWL_COURT } from './skate-bowl.mjs';
import { flagstones } from './flagstones.mjs';

// Close pairs need both seeds present when cutting their shared edge.
const seed = (a, spacing=1.72) => ({u:13.16*Math.sin(a), v:13.16*Math.cos(a), spacing});
export function bankButton(bearing, neighbours=[], spacing) {
  let stone;
  const socket = {...seed(bearing,spacing), capture([x,y,z], edge) {
    stone = {x,y,z,edge};
  }};
  flagstones(STAGE_HALF, (x,z) => bowlHeight(x,z,STAGE_HALF),
    {court:BOWL_COURT, socket:[socket,...neighbours.map(a=>seed(a))], onlyCell:socket});
  return Object.freeze({...stone, bearing, u:socket.u, v:socket.v, spacing:socket.spacing});
}

export function atButton(p, button) {
  return !!p?.alive && !p.skyEntry && !p.seaTicks && !p.frozen &&
    Math.hypot(p.x-button.x, p.z-button.z) < 3.2 &&
    Math.abs(p.y-eyeHeightOf(p)-bowlHeight(p.x,p.z,STAGE_HALF)) < 1;
}

// Both doors can be reached from the bank or from the surface of a full pool.
// A swimmer's feet can be several metres above the floor under the stone.
export function atDoorStone(p, stone) {
  if (!p?.alive || p.skyEntry || p.seaTicks || p.frozen) return false;
  const feet = p.y - eyeHeightOf(p);
  return Math.hypot(p.x-stone.x, p.z-stone.z) < 3.4 && feet > -.5 && feet < stone.y + 2.5;
}

// Test horizontal aim within 70 degrees. Directly over the stone there is
// no reliable bearing, so the player can press it from either side.
export function facesStone(player, stone, aim) {
  const dx = stone.x - player.x, dz = stone.z - player.z;
  const distance = Math.hypot(dx,dz);
  if (distance < .6) return true;
  if (!aim) return false;
  return dx*aim.x + dz*aim.z > .34 * distance * Math.hypot(aim.x,aim.z);
}

// The active stone stays available for joining the same game.
export const stoneEnabled = (active, stone) => !active || active === stone;

// South, facing the flower across the court.
export const FLOWER_BUTTON = bankButton(Math.PI);
export const atFlower = p => atButton(p, FLOWER_BUTTON);

// Northeast, between the mirror and the radio.
export const HEADS_BUTTON = bankButton(Math.PI / 4);
export const atHeads = p => atButton(p, HEADS_BUTTON);
