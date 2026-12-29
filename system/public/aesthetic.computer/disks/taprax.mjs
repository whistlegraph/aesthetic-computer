// Taprax, 26.12.28
// One-button games in depth. Each is drawn by rax's renderer (`lib/taprax.mjs`)
// and seen through a film camera that moves, with a lens that has to be
// focused: near things and far things are not sharp together. The games
// go by one after another on one tune, as the sets of `1buts` do, and a
// tally closes each lap.

import { arrived, failed, open, ready } from "../lib/taprax.mjs?v=3ec7338555bf";

const games = "8-focus 8-stack 8-tunnel 8-aim 8-align";
const patience = 8; // Seconds to wait for the renderer before going on without it.
let began, gone;

export function boot() {
  open();
  began = Date.now();
  gone = false;
}

// The renderer is a download and a GPU to wake: the first game waits for it here.
export function sim({ jump }) {
  if (gone || !(ready() || failed() || Date.now() - began > patience * 1000)) return;
  gone = true;
  arrived(); // It is in before any game began.
  jump(`prompt~merryo:wins:tune-taprax ${games} 10-tally~!autorun`);
}

export function paint({ wipe, ink, screen }) {
  wipe(10, 9, 24);
  const dots = ".".repeat(1 + (Math.floor((Date.now() - began) / 300) % 3));
  ink(255, 247, 194).write("taprax" + dots, { center: "xy", size: 2 });
  ink(150, 140, 190).write("one button, in depth", { center: "x", y: screen.height / 2 + 16 });
}

export const nohud = true;

export function meta() {
  return { title: "Taprax", desc: "One-button games in depth, one after another on one tune.", genre: "game" };
}
