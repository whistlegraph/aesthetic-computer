// Cans, 26.12.30
// One button, and a cork gun. The cart rolls along its rail past a shelf of
// tin cans, and the gun looks straight out of its side: press as each can
// goes through the sights. Five cans and six corks. Knock four off.

import { again, end, leave, press, round, since, tick } from "../lib/onebut.mjs?v=945d0065b90a";
import { stage } from "../lib/onebut-art.mjs?v=1a32be989e43";
import { arrived, dusk, failed, open, prism, ready, shape, shot } from "../lib/taprax.mjs?v=1e31edfd877c";
import { ammo, bulbs, gun, middle, rock, sights, words } from "../lib/railrax.mjs?v=54149a3fc10e";

const { abs, floor, max, min, random, round: whole, sin, PI } = Math;
const speed = 1.6; // Metres the cart rolls in a beat.
const shelf = 4, high = 1.2; // How far off to the side the shelf runs, and how high its top is.
const flight = 0.14; // Beats a cork is in the air.
// The beats the cans go through the sights on: a rhythm to tap.
const rhythms = [[2, 3, 4, 5, 6], [2, 3, 3.5, 5, 6], [2, 2.5, 4, 5, 5.5], [2, 3, 4, 4.5, 5.5]];
const rings = ["a#4", "c5", "d5", "f5", "g5"]; // A can, a note: up the tune's scale.
let r, cans, corks, shots, made;

function start($) {
  r = round($, 10, { set: "railrax", call: "cans" });
  open();
  cans = rhythms[floor(random() * rhythms.length)].map((on) => ({ on, hit: null }));
  corks = cans.length + 1;
  shots = []; // Each cork fired: the beat it left on, and the can it is going to hit.
  console.log(`🥁 cans on: ${cans.map((can) => can.on.toFixed(2)).join(" ")}`); // The layout, for anything that plays along.
}

const need = () => min(cans.length, 4 + (r.level > 1)); // Cans to knock off.
const slack = () => max(0.22, 0.32 - r.level * 0.02); // Beats off that still hit one.
const down = () => cans.filter((can) => can.hit !== null).length;

function build() {
  made = {
    room: shape((b) => {
      for (let i = -22; i <= 22; i++) {
        b.box(i, 4.5, shelf + 0.9, 1, 9.8, 0.1, i % 2 ? 0xe5484d : 0xfff7c2); // The tent's wall, in stripes.
        b.box(i, -0.05, 2.5, 0.96, 0.1, 8, i % 2 ? 0x3a2b52 : 0x43325e);
      }
      b.box(0, high - 0.06, shelf, 45, 0.12, 0.55, 0x8a5a44, 0x6b4a3f, 0xa8765c);
      for (let i = -22; i <= 22; i += 4) b.box(i, (high - 0.12) / 2, shelf, 0.14, high - 0.12, 0.45, 0x6b4a3f);
      bulbs(b, 88, (i) => [i / 2 - 21.75, 1.98 + (i % 2) * 0.05, 1.1], 0.07); // A string of lamps overhead, so near that each is a soft disc.
    }),
    can: [0xe5484d, 0x12a594, 0xffc53d].map((label) => shape((b) => {
      prism(b, [0, 0, 0], 0.2, 0.5, 10, 0xb5b2bc, { top: 0xd9d9e0 });
      prism(b, [0, 0, 0], 0.207, 0.26, 10, label);
    })),
    cork: shape(({ box }) => box(0, 0, 0, 0.09, 0.09, 0.14, 0xf5a623, 0xc98016, 0xffd27a)),
    sky: shape((b) => dusk(b, 0x6e2a4d, 0x0b0a1e)),
  };
}

function boot($) {
  start($);
}

function paint($) {
  $.wipe(20, 12, 30);
  if (ready() && !made) build();
  const b = r.beat, lost = r.result === "lose", x = speed * b, { y, roll } = rock(b);
  const eye = [x, high + 0.55 + y, 0], at = [x, high + 0.25, shelf];
  // The camera looks square out of the side of the cart: the sights are the middle of the picture, and the cans come to them.
  const st = made && shot($, { eye, at, mm: 28, stop: 1.8, blur: 5, roll: roll + (lost ? 0.07 : 0), cut: true }, (p) => {
    p.draw(made.sky, x, 0, 0);
    p.draw(made.room, whole(x / 8) * 8, 0, 0);
    cans.forEach((can, i) => {
      const t = can.hit === null ? 0 : max(0, b - can.hit - flight); // Beats since the cork got to it.
      if (t < 2) p.draw(made.can[i % 3], can.on * speed, high + 0.25 + t * 2.6 - t * t * 3.2, shelf + min(t, 0.5) * 0.9, 0, -t * 7);
    });
    for (const s of shots) {
      const far = (b - s.at) / flight;
      if (far < (s.can ? 1 : 1.25)) p.draw(made.cork, x, eye[1] - 0.4 + (at[1] - eye[1] + 0.4) * far + sin(min(1, far) * PI) * 0.12, 0.5 + far * (shelf - 0.5), 0, 0, 1, b * 9);
    }
  }, { sky: [0.07, 0.04, 0.1] });
  const on = st || stage($), last = shots.at(-1), kick = last ? max(0, 1 - (b - last.at) * 4) : 0;
  sights(on, middle($.screen));
  gun(on, "cork", { kick, loaded: corks > 0 && kick < 0.4 });
  ammo(on, corks);
  words(on, r, failed() ? "no 3d here" : b < 0 ? "knock the cans" : down() ? `${max(0, need() - down())} more` : "tap as they pass");
}

function act($) {
  const { event: e, sound } = $;
  if (!press(r, e) || !corks) return;
  const b = since(r);
  if (shots.length && b - shots.at(-1).at < 0.2) return; // The next cork is still going in.
  corks--;
  // The can nearest the sights, if it is near enough.
  const can = cans.filter((one) => one.hit === null && abs(b - one.on) <= slack()).sort((one, other) => abs(b - one.on) - abs(b - other.on))[0];
  shots.push({ at: b, can });
  console.log(`🥁 cork on ${b.toFixed(2)}: ${can ? "hit" : "miss"}`);
  sound.synth({ type: "sine", tone: 220, slide: 660, duration: 0.07, attack: 0.002, decay: 0.6, volume: 0.3 }); // Pop.
  sound.synth({ type: "noise-white", tone: 900, duration: 0.05, attack: 0.002, decay: 0.5, volume: 0.16 });
  if (!can) return;
  can.hit = b;
  sound.synth({ type: "harp", tone: rings[min(rings.length, down()) - 1], duration: 0.3, volume: 0.42 });
  sound.synth({ type: "square", tone: 1900, slide: 1300, duration: 0.05, attack: 0.002, decay: 0.5, volume: 0.1 }); // Tin.
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r) || arrived()) return start($);
  if (r.result) return;
  const b = r.beat, gone = cans.filter((can) => can.hit === null && b > can.on + slack()).length;
  if (down() >= need()) return end(r, true, sound);
  // Too many have gone by, or the corks have, or the time has.
  if (cans.length - gone < need() || (!corks && b - shots.at(-1).at > flight) || b >= r.beats) end(r, false, sound);
}

function meta() {
  return { title: "Cans", desc: "One button. Fire the cork gun as each tin can rolls through the sights.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
