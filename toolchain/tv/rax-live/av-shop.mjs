// Local camera QA only. Start the clock when video reaches the relay.
// Hold still during warmup, then drive through the two in-game portals.
import { tables } from "../../../rax/midlife.mjs";

export const shopRoute = ["bowl", "fall", "hall", "exit", "bowl", "sink", "hall", "pull", "bowl"];

export function shopTour(match) {
  const visitor = match.seats.find(s => s?.player);
  if (!visitor) throw Error("Missing shop test player");
  const stops = [...new Set(tables.map(table => table.z - 2))];
  let enterAt = 1600, trip = 0, inside = false, stopAt = 0, row = 0;
  return (command, now) => {
    const player = visitor.player;
    Object.assign(command, {yaw:0, pitch:0, fwd:0, right:0, buttons:0});
    if (trip < 2 && now >= enterAt && player.alive) {
      enterAt = Infinity;
      row = 0;
      if (++trip === 1) match.damage(player.seat, 1000, -1);
      else Object.assign(player, {x:0, z:-21, y:8, vx:0, vy:0, vz:0, onGround:false, skyEntry:false, pitch:0});
    }
    const walk = player.midlife;
    if (!walk) {
      if (inside) { inside = false; enterAt = now + 3000; }
      return;
    }
    inside = true;
    command.fwd = 1;
    if (walk.phase !== "hall") return;
    // Look at both sides of each aisle stop before leaving the shop.
    if (row < stops.length && walk.z > stops[row]) {
      row++;
      stopAt = now + 2400;
    }
    if (now < stopAt) {
      const t = (stopAt - now) / 2400;
      command.fwd = 0;
      command.yaw = -49 * Math.sin(t * 2 * Math.PI);
      command.pitch = -5 * Math.sin(t * Math.PI);
    }
  };
}
