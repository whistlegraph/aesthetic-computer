// Ringer, 26.12.28
// One button. A ring closes in: press as it lands on the band.

import { press, end, frame, left, over, played, round, settle } from "../lib/onebut.mjs";

const slack = 0.07; // How far off the band a press may be, as a share of the reach.
let r, band;

function start({ system }) {
  r = round(system);
  band = 0.3 + Math.random() * 0.45;
}

// The ring's size, 1 down to 0, over and over.
const ring = () => 1 - ((played(r) * (0.55 + r.level * 0.1)) % 1);

function boot($) {
  start($);
}

function paint($) {
  const { wipe, ink, screen } = $;
  const cx = screen.width / 2, cy = screen.height / 2, reach = Math.min(cx, cy) * 0.8;
  wipe(24, 20, 48);
  ink(255, 205, 80).circle(cx, cy, reach * (band + slack), true);
  ink(24, 20, 48).circle(cx, cy, reach * (band - slack), true);
  const size = Math.max(1, reach * ring());
  ink(255, 255, 255).circle(cx, cy, size).circle(cx, cy, Math.max(1, size - 1));
  frame($, r, "ring it");
}

function act($) {
  const { event: e, sound } = $;
  if (!press(r, e)) return;
  if (over(r)) return start($);
  end(r, Math.abs(ring() - band) < slack, sound);
}

function sim({ sound }) {
  if (left(r) === 0) end(r, false, sound);
  settle(r);
}

function meta() {
  return { title: "Ringer", desc: "One button. Press as the ring lands on the band." };
}

export { boot, paint, act, sim, meta };
