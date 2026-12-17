import { CFG, STAGE } from '../world.mjs';
import { SEA_PERIOD } from '../bowl-ship.mjs';
import { WALK } from '../bowl-walk.mjs';
import { bowlHeight } from '../skate-bowl.mjs';

// Spectators cannot steer up to a stone. Place a real test player on the
// dry bowl facing the panel, then use the ordinary focus and dock controls.
export async function faceStone(app, page, panel) {
  await page.waitForFunction(() => window.raxDebug?.().seat >= 0 && raxDebug().orbitMix === 0);
  const seat = await page.evaluate(() => raxDebug().seat);
  const match = app.rooms.get(STAGE).match;
  match.now = () => Date.UTC(2026,11,13)+(SEA_PERIOD+95)*1000;
  match.washAshore(0,match.now()/1000);
  const distance = 2.3, yaw = panel.yaw, angle = yaw*Math.PI/180;
  const x = panel.x-distance*Math.sin(angle), z = panel.z-distance*Math.cos(angle);
  const y = bowlHeight(x,z,WALK.inner)+CFG.eyeHeight;
  const pitch = Math.atan2(panel.y-y,distance)*180/Math.PI;
  const player = match.seats[seat].player;
  Object.assign(player,{x,y,z,yaw,pitch,vx:0,vy:0,vz:0,onGround:true,life:player.life+1});
  await page.waitForFunction(x => Math.abs(raxDebug().player?.x-x)<.2,x);
  await page.evaluate(at => raxLook(at),{yaw,pitch});
}
