// The five travel keys share the top row in both bowl modes. Travel leaves
// the court and every other visitor in their current game.
import { FOUNDRY, SILT } from './partitions.mjs';
import { BLACKOUT } from './battlefields.mjs';
import { boardKeys, boardReach } from './stone-board.mjs';

function entrance(part,zombies) {
  const id=part===BLACKOUT ? part.key : part.name+(zombies ? '-zombies' : '');
  const label=part===BLACKOUT ? 'Blackout Zombies' : (part===FOUNDRY ? 'Foundry' : 'Silt')+(zombies ? ' Zombies' : ' PvP');
  return Object.freeze({id,site:boardKeys[id],part,label,zombies,near:boardReach,to:zombies ? id : part.key});
}
export const fieldDoors=Object.freeze([
  entrance(FOUNDRY,true), entrance(FOUNDRY,false),
  entrance(SILT,true), entrance(SILT,false), entrance(BLACKOUT,true),
]);
export const fieldDoor=id=>fieldDoors.find(d=>d.id===id);
