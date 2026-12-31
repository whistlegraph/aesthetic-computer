// Blast, 26.12.30
// One button, as fast as it will go. The cart rolls out toward an arch of
// balloons and the party blaster turns to each in turn: every press pops
// one. Pop the whole arch before the cart gets there.

import { again, end, leave, press, round, since, tick } from "../lib/onebut.mjs?v=71d1f3299af4";
import { stage } from "../lib/onebut-art.mjs?v=16c7405c05a4";
import { arrived, dusk, failed, open, orb, ready, shape, shot, tiles } from "../lib/taprax.mjs?v=b37e5eb50bfc";
import { burst, gun, middle, rails, rock, sight, sights, words } from "../lib/railrax.mjs?v=ef1fae1951f2";

const { cos, max, min, sin, PI } = Math;
const arch = 11; // Metres off the arch stands.
const until = 8; // The beat the cart gets to it on.
const inks = [0xe5484d, 0xffc53d, 0x3e63dd, 0x30a46c, 0xff8fa3, 0x8e4ec6];
// A balloon, a note: up the tune's scale as far as it goes.
const scale = ["a#3", "c4", "d4", "f4", "g4", "a#4", "c5", "d5", "f5", "g5", "a#5", "c6", "d6", "f6", "g6", "a#6"];
let r, balloons, popped, aim, made;

function start($) {
  r = round($, 9, { set: "railrax", call: "blast" });
  open();
  const count = min(scale.length, 10 + 2 * r.level); // Each lap ties more on.
  // They hang in an arch over the rail, and go from one end of it to the other.
  balloons = Array.from({ length: count }, (_, i) => {
    const a = (PI * (i + 0.5)) / count;
    return { spot: [-cos(a) * 2.5, 0.9 + sin(a) * 2.3, arch], at: null };
  });
  popped = 0;
  aim = null; // Where on the screen the sights are.
  console.log(`🥁 balloons: ${count} to pop by ${close().toFixed(2)}`); // The layout, for anything that plays along.
}

const close = () => min(until, r.beats); // The beat it is over on.

function build() {
  made = {
    balloon: inks.map((ink) => shape((b) => {
      orb(b, [0, 0, 0], 0.42, ink, { tall: 1.2, sides: 10 });
      b.box(0, -0.9, 0, 0.02, 0.9, 0.02, 0xfff7c2);
    })),
    bit: inks.map((ink) => shape(({ box }) => box(0, 0, 0, 0.13, 0.13, 0.03, ink))),
    ground: shape((b) => {
      tiles(b, 12, 1.6, 0x24503f, 0x2c5f4a);
      rails(b, -4, 22);
      for (const x of [-3.1, 3.1]) b.box(x, 1.2, arch, 0.22, 2.4, 0.22, 0xfff7c2, 0xd9c98a, 0xffffff); // The posts the arch is tied to.
    }),
    sky: shape((b) => dusk(b, 0x7a3b8f, 0x15103a)),
  };
}

function boot($) {
  start($);
}

function paint($) {
  $.wipe(24, 14, 40);
  if (ready() && !made) build();
  const b = r.beat, lost = r.result === "lose", { y, roll } = rock(b), next = balloons[popped];
  let mark = null;
  const st = made && shot($, { eye: [0, 1.6 + y, 0.55 * b], at: [0, 2.1, arch], mm: 28, stop: 2, blur: 5, roll: roll + (lost ? 0.07 : 0), cut: true }, (p) => {
    p.draw(made.sky);
    p.draw(made.ground);
    balloons.forEach((one, i) => {
      const [x, high, z] = one.spot;
      if (one.at === null) p.draw(made.balloon[i % inks.length], x, high + sin(b * PI + i) * 0.06, z, i);
      else burst(p, made.bit, one.spot, b - one.at, 10, 1.3);
    });
    if (next) mark = sight(p, next.spot, $.screen);
  }, { sky: [0.09, 0.05, 0.16] });
  const on = st || stage($), goal = mark || middle($.screen);
  aim = aim ? aim.map((v, i) => v + (goal[i] - v) * 0.5) : goal; // The sights jump on to the next one.
  const last = balloons[popped - 1], kick = last ? max(0, 1 - (b - last.at) * 6) : 0;
  if (next) sights(on, aim);
  gun(on, "party", { aim, kick });
  const behind = b > 4.5 && balloons.length - popped > balloons.length / 2;
  words(on, r, failed() ? "no 3d here" : b < 0 ? "pop them all" : behind ? "faster!" : "tap tap tap");
}

function act($) {
  const { event: e, sound } = $;
  if (!press(r, e) || popped >= balloons.length) return;
  balloons[popped].at = since(r);
  sound.synth({ type: "noise-white", tone: 2400, duration: 0.07, attack: 0.002, decay: 0.7, volume: 0.2 });
  sound.synth({ type: "harp", tone: scale[min(scale.length - 1, popped)], duration: 0.22, volume: 0.36 });
  popped++;
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r) || arrived()) return start($);
  if (r.result) return;
  if (popped >= balloons.length) return end(r, true, sound);
  if (r.beat >= close()) end(r, false, sound);
}

function meta() {
  return { title: "Blast", desc: "One button, fast. Every press pops a balloon: clear the arch before the cart rolls under it.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
