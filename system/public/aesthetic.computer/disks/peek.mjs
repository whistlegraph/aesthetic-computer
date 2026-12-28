// Peek, 26.12.28
// One button. Press when the eye opens, not before.

import { press, end, frame, over, played, round, settle } from "../lib/onebut.mjs";

let r, opens, chance, rang; // When it opens (s), how long it stays worth a press, and whether it has sounded.

function start({ system }) {
  r = round(system);
  chance = 0.6 / (1 + r.level * 0.15);
  opens = 1 + Math.random() * Math.max(0.2, r.length - 1.4 - chance);
  rang = false;
}

const open = () => played(r) >= opens;

function boot($) {
  start($);
}

function paint($) {
  const { wipe, ink, screen } = $;
  const cx = screen.width / 2, cy = screen.height / 2, wide = Math.min(cx * 0.8, cy * 1.2);
  wipe(34, 26, 20);
  if (open()) {
    ink(250, 245, 235).oval(cx, cy, wide, wide * 0.55, true);
    ink(70, 140, 200).circle(cx, cy, wide * 0.38, true);
    ink(10, 10, 14).circle(cx, cy, wide * 0.18, true);
  } else {
    ink(250, 245, 235).line(cx - wide, cy, cx + wide, cy);
    for (let i = -2; i <= 2; i++) ink(250, 245, 235).line(cx + i * wide * 0.4, cy, cx + i * wide * 0.46, cy + wide * 0.16);
  }
  frame($, r, "wait for it");
}

function act($) {
  const { event: e, sound } = $;
  if (!press(r, e)) return;
  if (over(r)) return start($);
  end(r, open() && played(r) < opens + chance, sound);
}

function sim({ sound }) {
  if (!r.result && open() && !rang) {
    rang = true;
    sound.synth({ type: "triangle", tone: 880, duration: 0.05, attack: 0, decay: 0.4, volume: 0.3 });
  }
  if (played(r) > opens + chance) end(r, false, sound);
  settle(r);
}

function meta() {
  return { title: "Peek", desc: "One button. Press when the eye opens, not before." };
}

export { boot, paint, act, sim, meta };
