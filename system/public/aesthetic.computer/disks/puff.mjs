// Puff, 26.12.28
// One button. Press again and again until the balloon pops.

import { press, end, frame, left, over, round, settle, step } from "../lib/onebut.mjs";

let r, air, popped;

function start({ system }) {
  r = round(system);
  air = 0.14;
  popped = false;
}

function boot($) {
  start($);
}

function paint($) {
  const { wipe, ink, screen } = $;
  const cx = screen.width / 2, cy = screen.height / 2, full = Math.min(cx, cy) * 0.78;
  wipe(40, 22, 40);
  if (popped) {
    // What is left of it, flying out from where it burst.
    const out = Math.min(1, (performance.now() - r.at) / 300);
    for (let i = 0; i < 12; i++) {
      const a = (i / 12) * Math.PI * 2;
      ink(255, 110, 150).line(cx + Math.cos(a) * full * out * 0.6, cy + Math.sin(a) * full * out * 0.6,
        cx + Math.cos(a) * full * out, cy + Math.sin(a) * full * out);
    }
  } else {
    const size = Math.max(3, full * air);
    ink(200, 200, 215).line(cx, cy + size, cx, Math.min(screen.height - 26, cy + size + full * 0.5));
    ink(255, 110, 150).circle(cx, cy, size, true);
    ink(255, 200, 215).circle(cx - size * 0.35, cy - size * 0.35, Math.max(1, size * 0.14), true);
  }
  frame($, r, "pump it");
}

function act($) {
  const { event: e, sound } = $;
  if (!press(r, e)) return;
  if (over(r)) return start($);
  if (r.result) return;
  air += 0.08 / (1 + r.level * 0.2);
  sound.synth({ type: "sine", tone: 260 + air * 520, duration: 0.06, attack: 0.01, decay: 0.5, volume: 0.25 });
  if (air < 1) return;
  popped = true;
  sound.synth({ type: "noise-white", tone: 900, duration: 0.12, attack: 0, decay: 0.3, volume: 0.4 });
  end(r, true, sound);
}

function sim({ sound }) {
  const dt = step(r);
  if (!r.result) air = Math.max(0.1, air - dt * 0.07); // It leaks.
  if (left(r) === 0) end(r, false, sound);
  settle(r);
}

function meta() {
  return { title: "Puff", desc: "One button. Press again and again until the balloon pops." };
}

export { boot, paint, act, sim, meta };
