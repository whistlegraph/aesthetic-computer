// Dont, 26.12.28
// One button. Leave it alone until the clock runs out.

import { press, end, frame, left, over, played, round, settle } from "../lib/onebut.mjs";

const dares = ["press me", "go on", "just once", "nobody is looking", "you want to"];
let r;

function start({ system }) {
  r = round(system, 4);
}

function boot($) {
  start($);
}

function paint($) {
  const { wipe, ink, screen } = $;
  const cx = screen.width / 2, cy = screen.height / 2, t = played(r);
  const size = Math.min(cx, cy) * (0.5 + 0.05 * Math.sin(t * 9));
  wipe(20, 20, 24);
  ink(120, 20, 30).circle(cx, cy + 4, size, true);
  ink(235, 50, 60).circle(cx, cy, size, true);
  ink(255, 235, 235).write(dares[Math.floor(t / 1.2) % dares.length], { center: "xy" });
  frame($, r, "don't");
}

function act($) {
  const { event: e, sound } = $;
  if (!press(r, e)) return;
  if (over(r)) return start($);
  end(r, false, sound);
}

function sim({ sound }) {
  if (left(r) === 0) end(r, true, sound);
  settle(r);
}

function meta() {
  return { title: "Dont", desc: "One button. Leave it alone until the clock runs out." };
}

export { boot, paint, act, sim, meta };
