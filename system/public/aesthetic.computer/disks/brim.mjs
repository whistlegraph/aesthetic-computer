// Brim, 26.12.28
// One button. Hold to pour, let go between the lines.

import { press, up, end, frame, left, over, round, settle, step } from "../lib/onebut.mjs";

const gap = 0.13; // The height between the lines, as a share of the glass.
let r, fill, line, pouring, voice;

function start({ system }) {
  r = round(system);
  fill = 0;
  pouring = false;
  line = 0.45 + Math.random() * 0.35;
}

function hush() {
  voice?.kill(0.05);
  voice = undefined;
}

function boot($) {
  start($);
}

function paint($) {
  const { wipe, ink, screen } = $;
  const { width: w, height: h } = screen;
  const gw = Math.round(Math.min(w * 0.4, h * 0.3)), gh = Math.round(h * 0.5);
  const x = Math.round((w - gw) / 2), y = Math.round((h - gh) / 2) + 4;
  const rise = (share) => y + gh - Math.round(gh * share);
  wipe(18, 30, 44);
  if (pouring) ink(120, 200, 255).box(Math.round(w / 2) - 1, 0, 3, rise(fill));
  ink(120, 200, 255).box(x, rise(fill), gw, y + gh - rise(fill));
  ink(255, 230, 90, 70).box(x, rise(line + gap), gw, rise(line) - rise(line + gap));
  ink(255, 230, 90).line(x - 4, rise(line), x + gw + 4, rise(line));
  ink(255, 230, 90).line(x - 4, rise(line + gap), x + gw + 4, rise(line + gap));
  ink(235, 240, 255).line(x - 1, y, x - 1, y + gh).line(x + gw, y, x + gw, y + gh).line(x - 1, y + gh, x + gw, y + gh);
  frame($, r, "hold to pour");
}

function act($) {
  const { event: e, sound } = $;
  if (over(r) && press(r, e)) return start($);
  if (r.result) return;
  if (press(r, e) && !pouring && fill === 0) {
    pouring = true;
    voice = sound.synth({ type: "sine", tone: 220, duration: "🔁", volume: 0.22 });
  } else if (up(e) && pouring) {
    pouring = false;
    hush();
    end(r, fill >= line && fill <= line + gap, sound);
  }
}

function sim({ sound }) {
  const dt = step(r);
  if (pouring) {
    fill = Math.min(1, fill + dt * (0.4 + r.level * 0.08));
    voice?.update({ tone: 220 + fill * 440, duration: 0.05 });
  }
  if (!r.result && (fill === 1 || left(r) === 0)) {
    pouring = false;
    hush();
    end(r, false, sound);
  }
  settle(r);
}

function leave() {
  hush();
}

function meta() {
  return { title: "Brim", desc: "One button. Hold to pour, let go between the lines." };
}

export { boot, paint, act, sim, leave, meta };
