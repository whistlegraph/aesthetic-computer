// Railrax, 26.12.30
// A ride on a rail through a fairground shooting gallery, played with one
// button. Each room is a game: a cart carries the camera through it (rax's
// renderer and taprax's film camera, `lib/taprax.mjs`), a toy gun in the
// bun's paws is drawn along the bottom of the screen (`lib/railrax.mjs`), and
// the rail does the aiming. The rooms go by one after another on one tune,
// and a tally closes each lap.

import { arrived, failed, open, ready } from "../lib/taprax.mjs?v=1e31edfd877c";

const games = "8-cans 8-zap 8-bloom 8-wheel 8-blast";
const patience = 8; // Seconds to wait for the renderer before going on without it.
let began, gone;

export function boot() {
  open();
  began = Date.now();
  gone = false;
}

// The renderer is a download and a GPU to wake: the first room waits for it here.
export function sim({ jump }) {
  if (gone || !(ready() || failed() || Date.now() - began > patience * 1000)) return;
  gone = true;
  arrived(); // It is in before any game began.
  jump(`prompt~merryo:wins:tune-railrax ${games} 10-tally~!autorun`);
}

export function paint({ wipe, ink, screen }) {
  wipe(20, 12, 30);
  const dots = ".".repeat(1 + (Math.floor((Date.now() - began) / 300) % 3));
  ink(255, 207, 82).write("railrax" + dots, { center: "xy", size: 2 });
  ink(190, 150, 190).write("one button, on a rail", { center: "x", y: screen.height / 2 + 16 });
}

export const nohud = true;

export function meta() {
  return { title: "Railrax", desc: "A ride through a shooting gallery: five one-button rooms on one tune, a toy gun in each.", genre: "game" };
}
