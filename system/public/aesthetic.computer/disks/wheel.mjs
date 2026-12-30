// Wheel, 26.12.30
// One button, and a dart gun. The cart rolls up to a wheel that turns by
// itself, three gold stars pinned round its rim. The gun is fixed on the top
// of the rim: press as a star comes over the top. One that is missed comes
// round again, four beats on. Five darts for the three stars.

import { again, end, leave, press, round, since, tick } from "../lib/onebut.mjs?v=945d0065b90a";
import { stage } from "../lib/onebut-art.mjs?v=1a32be989e43";
import { arrived, dusk, failed, open, prism, ready, shape, shot, star, tiles } from "../lib/taprax.mjs?v=1e31edfd877c";
import { ammo, bulbs, burst, disc, gun, middle, rails, rock, sights, words } from "../lib/railrax.mjs?v=54149a3fc10e";

const { cos, floor, max, min, random, sin, PI } = Math;
const hub = [0, 2.2, 12], rim = 1.45, size = 1.9; // The wheel's middle, how far out the stars are pinned, and its radius.
const top = [hub[0], hub[1] + rim, hub[2]]; // Where the gun points: the top of the ring of stars.
const turn = 4; // Beats to a turn.
const flight = 0.12; // Beats a dart is in the air.
const first = 2; // The beat the first star comes over the top on.
const layouts = [[0, 3, 5], [0, 2, 5], [0, 3, 6], [0, 2, 4], [0, 1, 4]]; // Where the stars are pinned, in eighths of a turn: half a beat each.
const rings = ["d5", "f5", "a#5"]; // A star, a note.
let r, stars, darts, shots, made;

function start($) {
  r = round($, 11, { set: "railrax", call: "wheel" });
  open();
  stars = layouts[floor(random() * layouts.length)].map((slot) => ({ on: first + (slot * turn) / 8, hit: null }));
  darts = max(3, 5 - floor(r.level / 2));
  shots = []; // Each dart: the beat it left on, and the star it is going to hit.
  console.log(`🥁 stars at the top on: ${stars.map((one) => one.on.toFixed(2)).join(" ")} and every ${turn} after`); // The layout, for anything that plays along.
}

const slack = () => max(0.2, 0.3 - r.level * 0.02); // Beats off that still hit a star.
const spin = (beats) => (beats * 2 * PI) / turn; // How far round the wheel goes in that many beats.
// Beats between `b` and the nearest time the star is at the top.
const away = (one, b) => {
  const d = (((b - one.on) % turn) + turn) % turn;
  return min(d, turn - d);
};
const left = () => stars.filter((one) => one.hit === null).length;

function dart({ box }, [x, y, z]) {
  box(x, y, z, 0.05, 0.05, 0.46, 0xe5484d);
  box(x, y, z + 0.24, 0.15, 0.15, 0.04, 0xff8fa3);
  for (const [w, h] of [[0.2, 0.03], [0.03, 0.2]]) box(x, y, z - 0.2, w, h, 0.1, 0xfff7c2);
}

function build() {
  made = {
    wheel: shape((b) => {
      disc(b, [0, 0, 0], size, 0xe5484d, 32, 0xfff7c2);
      disc(b, [0, 0, -0.03], 0.3, 0xffc53d, 12);
      bulbs(b, 16, (i) => [sin((i / 16) * 2 * PI) * size, cos((i / 16) * 2 * PI) * size, -0.04], 0.13);
    }),
    // What stands still: its legs, and the clicker over the top of it.
    stand: shape((b) => {
      for (const x of [-1, 1]) b.box(x * 0.9, -hub[1] / 2, 0.3, 0.2, hub[1], 0.2, 0x4a3f6b, 0x3b3258, 0x5a4d80);
      b.box(0, -0.2, 0.3, 2, 0.2, 0.2, 0x4a3f6b);
      prism(b, [0, size + 0.3, -0.05], 0.008, 0.36, 4, 0xffc53d, { taper: 20, turn: PI / 4 }); // It points down at the rim.
    }),
    pin: shape((b) => star(b, [0, rim, -0.12], 0.3, 0.08, 0xffc53d)),
    bolt: shape((b) => dart(b, [0, 0, 0])),
    stuck: shape((b) => dart(b, [0, rim, -0.27])),
    bit: [0xffc53d, 0xfff7c2, 0xff8fa3].map((color) => shape((b) => star(b, [0, 0, 0], 0.1, 0.03, color))),
    ground: shape((b) => {
      tiles(b, 10, 1.6, 0x3a2b52, 0x43325e);
      rails(b, -4, 11);
      bulbs(b, 14, (i) => [(i - 6.5) * 0.9, 5.3 - ((i - 6.5) / 6.5) ** 2 * 0.9, hub[2] - 1.5]); // A string of lamps hung over it.
    }),
    sky: shape((b) => dusk(b, 0x5b2a6e, 0x0b0a1e)),
  };
}

function boot($) {
  start($);
}

function paint($) {
  $.wipe(16, 10, 30);
  if (ready() && !made) build();
  const b = r.beat, lost = r.result === "lose", { y, roll } = rock(b);
  const eye = [0, 1.6 + y, 0.5 * b];
  // The cart rolls in on the wheel, the gun held on the top of its rim: that is the middle of the picture.
  const st = made && shot($, { eye, at: top, mm: 40, stop: 1.8, blur: 5, roll: roll + (lost ? 0.07 : 0), cut: true }, (p) => {
    p.draw(made.sky);
    p.draw(made.ground);
    p.draw(made.stand, ...hub);
    p.draw(made.wheel, ...hub, 0, 0, 1, spin(b));
    for (const one of stars) {
      if (one.hit === null || b < one.hit + flight) p.draw(made.pin, ...hub, 0, 0, 1, spin(b - one.on));
      else burst(p, made.bit, top, b - one.hit - flight, 12, 1.2);
    }
    for (const s of shots) {
      const far = (b - s.at) / flight;
      // In the air, then stuck in the wheel where it landed and going round with it.
      if (far < 1) p.draw(made.bolt, 0, eye[1] - 0.4 + (top[1] - eye[1] + 0.4) * far, eye[2] + 0.6 + (hub[2] - 0.3 - eye[2] - 0.6) * far);
      else p.draw(made.stuck, ...hub, 0, 0, 1, spin(b - s.at - flight));
    }
  }, { sky: [0.06, 0.04, 0.11] });
  const on = st || stage($), last = shots.at(-1), kick = last ? max(0, 1 - (b - last.at) * 4) : 0;
  sights(on, middle($.screen));
  gun(on, "dart", { kick, loaded: darts > 0 && kick < 0.4 });
  ammo(on, darts, [226, 84, 128]);
  words(on, r, failed() ? "no 3d here" : b < 0 ? "hit the stars" : left() < stars.length ? `${left()} more` : "tap at the top");
}

function act($) {
  const { event: e, sound } = $;
  if (!press(r, e) || !darts) return;
  const b = since(r);
  if (shots.length && b - shots.at(-1).at < 0.2) return; // The next dart is still going in.
  darts--;
  // The star nearest the top, if it is near enough.
  const one = stars.filter((it) => it.hit === null && away(it, b) <= slack()).sort((it, other) => away(it, b) - away(other, b))[0];
  shots.push({ at: b, star: one });
  console.log(`🥁 dart on ${b.toFixed(2)}: ${one ? "hit" : "miss"}`);
  sound.synth({ type: "noise-white", tone: 1400, duration: 0.07, attack: 0.002, decay: 0.6, volume: 0.2 }); // Thwip.
  sound.synth({ type: "sine", tone: 700, slide: 240, duration: 0.09, attack: 0.002, decay: 0.6, volume: 0.2 });
  if (!one) return sound.synth({ type: "square", tone: 180, duration: 0.05, attack: 0.002, decay: 0.5, volume: 0.12 }); // Thock: into the board.
  one.hit = b;
  sound.synth({ type: "harp", tone: rings[min(rings.length, stars.length - left()) - 1], duration: 0.35, volume: 0.42 });
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r) || arrived()) return start($);
  if (r.result) return;
  const b = r.beat;
  // The clicker ticks as each eighth of the wheel goes under it, twice a beat.
  if (b > 0 && floor(b * 2) > floor(r.was * 2)) sound.synth({ type: "square", tone: 2400, duration: 0.02, attack: 0.001, decay: 0.4, volume: 0.05 });
  if (!left()) return end(r, true, sound);
  if ((!darts && b - shots.at(-1).at > flight) || b >= r.beats) end(r, false, sound);
}

function meta() {
  return { title: "Wheel", desc: "One button. Fire a dart as each gold star on the turning wheel comes over the top.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
