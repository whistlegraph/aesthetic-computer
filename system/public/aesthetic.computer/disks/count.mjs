// Count, 26.12.28
// One button. The moon base charger holds a few empty batteries: press once
// for each of them and then stop. One press too many blows the fuse.

import { after, again, end, leave, press, round, since, tick } from "../lib/onebut.mjs?v=91e0b3a3a976";
import { frame, glint, gold, pink, plum, rose, shower, stage, white } from "../lib/onebut-art.mjs?v=8b628457a053";
import { backdrop, base, battery, mascot, steel, visor } from "../lib/onebut-space.mjs?v=e1d396a227cf";

const { abs, floor, random, round: whole, sin, PI } = Math;
const notes = ["a4", "c5", "d5", "e5", "g5"];
const wait = 1.5; // Beats of hands off before a full charger counts.
let r, need, got, full, last;

function start($) {
  r = round($, 10, { set: "space", call: "count", hud: ["yellow", "skyblue"] });
  const asked = +$.params?.[0]; // `count 4` asks for four.
  need = asked >= 3 && asked <= 5 ? asked : 3 + floor(random() * (r.beats < 8 ? 1 : 3)); // A short slot keeps it to three.
  got = 0;
  full = last = -9;
}

function boot($) {
  start($);
}

function paint($) {
  const st = stage($), { r: p, floor: f, W } = st, b = r.beat;
  const won = r.result === "win", lost = r.result === "lose", blown = lost && got > need;
  backdrop(st, b, { top: [30, 18, 66], bottom: [156, 80, 160], world: [W - 14, f - 50, 6, [150, 214, 250], [190, 246, 180], false] });
  base(p, 5, f, b, won);
  // The charger: a bench with a socket and a lamp for each battery.
  const pitch = 10, mid = whole((42 + W - 3) / 2), x0 = mid - whole(((need - 1) * pitch) / 2), wide = (need - 1) * pitch + 14;
  for (let x = 18; x < x0 - 7; x += 2) p(plum, x, f - 1 - (x % 4 ? 0 : 1), 2); // The cable to the base.
  p(plum, x0 - 8, f - 8, wide + 2, 9);
  p(steel, x0 - 7, f - 7, wide, 7);
  p(white, x0 - 7, f - 7, wide);
  p([150, 162, 214], x0 - 7, f - 2, wide, 2);
  for (let i = 0; i < need; i++) {
    const x = x0 + i * pitch, on = i < got, hop = on && i === got - 1 && b - last < 0.2 ? 1 : 0;
    const pulse = !r.result && got === need && floor(b * 4) % 2 ? 1 : 0;
    battery(p, x, f - 8 - hop - (won ? whole(abs(sin((after(r) + i * 0.15) * PI)) * 2) : pulse), blown ? 2 : on ? 1 : 0);
    p(plum, x - 2, f - 6, 4, 4);
    p(blown ? rose : on ? gold : visor, x - 1, f - 5, 2, 2);
    if (blown) glint(p, x + (i % 2 ? 3 : -3), f - 24 - (floor(b * 4 + i) % 3), 1, i % 2 ? gold : pink);
  }
  // Bolt bobs to the tune and ducks into each press.
  const push = b - last < 0.2, bob = r.result || push ? 0 : floor(b) % 2;
  mascot(p, 28, f + 1 - (won ? whole(abs(sin(after(r) * PI)) * 5) : 0), {
    look: won ? "joy" : blown ? "dizzy" : lost ? "wow" : push ? "joy" : "open",
    squash: push ? 1 : won ? 0 : -bob, arms: won || push ? 1 : 0, blink: push, lamp: blown ? rose : gold,
  });
  shower(st, mid, f - 22, after(r), won);
  frame(st, r, got === need ? "now stop!" : got ? `${need - got} more` : `charge all ${need}`);
}

function act($) {
  const { event: e, sound } = $;
  if (!press(r, e)) return;
  last = since(r);
  if (got++ >= need) {
    sound.synth({ type: "square", tone: "a3", slide: "e3", duration: 0.3, volume: 0.2 });
    sound.synth({ type: "noise-white", tone: 2400, duration: 0.2, volume: 0.12 });
    return end(r, false, sound);
  }
  sound.synth({ type: "square", tone: notes[got - 1], duration: 0.12, attack: 0.002, decay: 0.6, volume: 0.18 });
  sound.synth({ type: "sine", tone: notes[got - 1], duration: 0.25, attack: 0.002, decay: 0.8, volume: 0.3 });
  if (got === need) full = last;
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r)) return start($);
  if (r.result) return;
  const late = r.beat >= r.beats;
  if (got === need && (late || r.beat >= full + wait)) {
    sound.synth({ type: "harp", tone: "a6", duration: 0.3, volume: 0.4 });
    end(r, true, sound);
  } else if (late) end(r, false, sound);
}

function meta() {
  return { title: "Count", desc: "One button. Press once for each battery, then stop.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
