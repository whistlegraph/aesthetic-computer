// Tally, 26.12.28
// The count of a judged merry run: what was won, what was lost.

import { down } from "../lib/onebut.mjs";

let shown; // A press still landing from the last game is not an answer.

function boot() {
  shown = performance.now();
}

function paint({ wipe, ink, screen, system }) {
  const { width: w, height: h } = screen, run = system.merry?.judged ? system.merry : null;
  wipe(16, 16, 28);
  if (!run) {
    ink(255, 255, 255).write("nothing to count", { center: "xy" });
    ink(160, 160, 190).write("press for 1buts", { center: "x", y: h - 20 });
    return;
  }
  ink(120, 235, 150).write(`${run.won} won`, { center: "x", y: Math.round(h / 2) - 26, size: 2 });
  ink(240, 110, 100).write(`${run.lost} lost`, { center: "x", y: Math.round(h / 2) - 2, size: 2 });
  // The latest results, oldest first, as many as one row holds.
  const cell = 8, row = run.outcomes.slice(-Math.floor((w - 16) / cell));
  const x = Math.round((w - row.length * cell) / 2);
  row.forEach(({ won }, i) => ink(won ? [120, 235, 150] : [240, 110, 100]).box(x + i * cell, Math.round(h / 2) + 26, cell - 2, cell - 2));
  ink(160, 160, 190).write("press to go on", { center: "x", y: h - 20 });
}

function act({ event: e, system, jump }) {
  if (!down(e) || performance.now() - shown < 500) return;
  if (system.merry?.judged) system.merry.report();
  else jump("1buts");
}

function meta() {
  return { title: "Tally", desc: "The count of a judged merry run." };
}

export { boot, paint, act, meta };
