// Bloom, 26.12.30
// One button, and a water pistol. The cart swings round a bend past a pot
// with a seedling in it, so the pot slides through the sights and out again.
// Hold to squirt while it is in them, and let go while it is not: the tank
// on the gun holds only so much. Water it enough and it flowers.

import { after, again, crossed, end, leave as quiet, press, round, tick, up } from "../lib/onebut.mjs?v=71d1f3299af4";
import { glint, stage, white } from "../lib/onebut-art.mjs?v=16c7405c05a4";
import { arrived, dusk, failed, open, orb, prism, ready, shape, shot, tiles } from "../lib/taprax.mjs?v=b37e5eb50bfc";
import { ease, gun, middle, rails, rock, sights, stream, words } from "../lib/railrax.mjs?v=ef1fae1951f2";

const { abs, asin, ceil, cos, floor, max, min, random, round: whole, sin, PI } = Math;
const far = 6, lip = 0.8; // Metres off the pot stands, and how high its rim is.
const swing = 2.6, turn = 4; // Metres the sights swing to each side of it, and the beats there and back.
const near = 0.5; // Metres off the pot's middle that still waters it.
const need = 2; // Beats of water that flower it.
const grown = 1.5; // Metres its stem gets to.
const steps = ["a#4", "c5", "d5", "f5", "g5", "a#5", "c6", "d6"]; // A note each quarter beat of water that lands.
let r, way, tank, wet, pulling, hiss, made;

function start($) {
  r = round($, 11, { set: "railrax", call: "bloom" });
  open();
  way = random() < 0.5 ? -1 : 1; // The side the swing starts to.
  tank = room(); // Beats of water left.
  wet = 0; // Beats of water that have landed in the pot.
  hush();
  // The layout, for anything that plays along.
  console.log(`🥁 pot in the sights on: 1.00 3.00 5.00 7.00 9.00 within ${((asin((near / swing) ** (1 / 3)) * turn) / (2 * PI)).toFixed(2)}`);
}

function hush() {
  pulling = false;
  hiss?.kill(0.06);
  hiss = null;
}

const room = () => max(2.5, 3.2 - r.level * 0.2); // Beats of water a full tank holds.
// How far to the side of the pot the sights are on beat `b`: they dwell on it, then swing wide.
const off = (b) => way * swing * sin((2 * PI * (b - 1)) / turn) ** 3;
const aimed = (b) => abs(off(b)) <= near; // Is the pot in the sights?

function build() {
  made = {
    ground: shape((b) => {
      tiles(b, 9, 1.4, 0x2c6e49, 0x357a52);
      for (let x = -12; x <= 12; x += 0.5) b.box(x, 0.5, far + 3.2, 0.34, 1 + (x % 1 ? 0.1 : 0), 0.06, 0xfff7c2, 0xd9c98a, 0xffffff); // A fence behind.
      b.box(0, 0.6, far + 3.25, 25, 0.1, 0.05, 0xd9c98a);
      for (const [x, z, k] of [[-3.2, 1.6, 1], [3.4, 2.2, 1.2], [-5.5, 0.4, 0.9], [5.6, -0.2, 1.1], [-1.9, 2.6, 0.7], [2.2, 2.9, 0.8]])
        orb(b, [x, 0.4 * k, far + z], 0.6 * k, 0x2f8f5b, { other: 0x3aa76d, tall: 0.8 });
      rails(b, -4, 3);
    }),
    pot: shape((b) => {
      prism(b, [0, lip / 2, 0], 0.36, lip, 10, 0xc2603c, { top: 0x4a2f24, taper: 1.4 });
      prism(b, [0, lip - 0.06, 0], 0.54, 0.12, 10, 0xd97a52, { top: 0x4a2f24 });
    }),
    stem: shape((b) => prism(b, [0, 0.1, 0], 0.05, 0.2, 6, 0x30a46c)),
    leaf: shape(({ box }) => box(0.2, 0, 0, 0.34, 0.04, 0.16, 0x46a758, 0x30a46c, 0x6fcf87)),
    bud: shape((b) => orb(b, [0, 0, 0], 0.13, 0x46a758, { other: 0x6fcf87, tall: 1.3 })),
    bloom: shape((b) => {
      for (let i = 0; i < 6; i++) orb(b, [sin((i / 6) * 2 * PI) * 0.3, cos((i / 6) * 2 * PI) * 0.3, 0], 0.2, i % 2 ? 0xff8fa3 : 0xff5c8a, { bands: 4, sides: 8, shade: 0.2 });
      orb(b, [0, 0, -0.08], 0.2, 0xffc53d, { bands: 4, sides: 8, shade: 0.2 });
    }),
    drop: shape(({ box }) => box(0, 0, 0, 0.07, 0.07, 0.07, 0x7ce2fe)),
    sky: shape((b) => dusk(b, 0x2a6e6a, 0x07141c)),
  };
}

function boot($) {
  start($);
}

function paint($) {
  $.wipe(8, 22, 24);
  if (ready() && !made) build();
  const b = r.beat, won = r.result === "win", lost = r.result === "lose", t = after(r), { y, roll } = rock(b);
  const side = r.result ? 0 : off(b), high = grown * min(1, wet / need), wetting = pulling && tank > 0;
  // The camera swings with the cart and looks at the pot's rim when it comes round to it; a win brings it in on the flower.
  const want = won
    ? { eye: [0.6, 1.7, far - 3.6], at: [0, lip + grown, far], mm: 40, stop: 1.6, blur: 4, rate: 3 }
    : { eye: [side * 0.12, 1.5 + y, 0.12 * b], at: [side, lip + 0.1, far], mm: 28, stop: 2, blur: 5, roll: roll + (lost ? 0.07 : 0), cut: !r.result };
  const st = made && shot($, want, (p) => {
    p.draw(made.sky);
    p.draw(made.ground);
    p.draw(made.pot, 0, 0, far);
    for (let i = 0; i < ceil(high / 0.2); i++) p.draw(made.stem, 0, lip + i * 0.2, far, i);
    for (const [at, turned] of [[0.5, 0], [0.9, PI]]) if (high > at) p.draw(made.leaf, 0, lip + at, far, turned);
    if (won) p.draw(made.bloom, 0, lip + high + 0.1, far - 0.06, 0, 0, ease(t * 1.5) * 1.5, t * 0.6);
    else p.draw(made.bud, 0, lip + high + 0.08, far, 0, 0, 0.7 + wet / need);
    // Water that lands in the pot jumps off its rim.
    if (wetting && aimed(b) && !r.result) for (let i = 0; i < 6; i++) {
      const k = (b * 3 + i / 6) % 1;
      p.draw(made.drop, sin(i * 2.4) * 0.5 * k, lip + 0.1 + k * 0.6 - k * k * 0.5, far - 0.3 + cos(i * 1.7) * 0.3 * k);
    }
  }, { sky: [0.03, 0.09, 0.1] });
  const on = st || stage($), mid = middle($.screen);
  if (!won) sights(on, mid);
  const tip = gun(on, "water", { tank: tank / room(), kick: wetting ? 0.2 : 0 });
  if (wetting && !r.result) {
    stream(on, tip, mid, b);
    if (aimed(b)) glint(on.r, whole(mid[0] / on.s), whole(mid[1] / on.s), 1 + (floor(b * 8) % 2), white);
  }
  words(on, r, failed() ? "no 3d here" : b < 0 ? "water the flower" : aimed(b) && !pulling && tank > 0 ? "hold!" : !aimed(b) && wetting ? "let go" : "");
}

function act($) {
  const { event: e, sound } = $;
  if (press(r, e) && !pulling && tank > 0) {
    pulling = true;
    hiss = sound.synth({ type: "noise-white", tone: 2600, duration: "🔁", attack: 0.03, volume: 0.09 });
  } else if (up(e) && pulling) hush();
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r) || arrived()) return start($);
  if (r.result) return;
  const b = r.beat, passed = b < 0 ? 0 : min(0.2, max(0, b - r.was)), rung = floor(wet * 4);
  if (pulling && tank > 0) {
    tank -= passed;
    if (aimed(b)) wet += passed;
    if (tank <= 0) hush();
  }
  if (floor(wet * 4) > rung) sound.synth({ type: "harp", tone: steps[min(steps.length - 1, rung)], duration: 0.25, volume: 0.3 });
  if (crossed(r, floor(b)) && b >= 0) console.log(`🥁 bloom wet ${wet.toFixed(2)} tank ${tank.toFixed(2)} off ${off(b).toFixed(2)}`); // A reading a beat.
  if (wet >= need || tank <= 0 || b >= r.beats) {
    hush();
    end(r, wet >= need, sound);
  }
}

function leave() {
  hush();
  quiet();
}

function meta() {
  return { title: "Bloom", desc: "One button. Hold the water pistol on the flowerpot as it swings through the sights, and let go as it leaves.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
