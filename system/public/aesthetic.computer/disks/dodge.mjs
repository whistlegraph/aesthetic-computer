// Dodge, 26.12.28
// One button, and a memory. Bolt's radar calls three space rocks, left or
// right, a beat apart, each with its own note. Then the track goes dark and
// they come down it: press to change lane, and dodge them from memory.

import { after, again, crossed, cue, end, leave, press, round, since, tick } from "../lib/onebut.mjs?v=6b958c1bf03e";
import { frame, glint, gold, pink, shower, stage, white } from "../lib/onebut-art.mjs?v=0c3806a49cd8";
import { asteroid, backdrop, glow, rocket } from "../lib/onebut-space.mjs?v=cd44f5fdf780";

const { floor, max, min, random, round: whole, sin, PI } = Math;
const gap = 13; // A lane's middle, in units from the middle of the track.
const side = () => (random() < 0.5 ? -1 : 1);
let r, lane, rocks, moved, hit, passed;

function start($) {
  r = round($, 11, { set: "space", call: "dodge", hud: ["silver", "orangered"] });
  lane = side();
  // Called on beats 1, 2 and 3, once the announcer is done; down the track
  // from beat 5.5. The first comes down the rocket's own lane, so staying put
  // is never the answer.
  rocks = [5.5, 7, 8.5].filter((at, i) => !i || at + 1 < r.beats).map((at, i) => ({ at, lane: !i ? lane : side() }));
  moved = hit = passed = -9;
  console.log(`🥁 rocks: ${rocks.map((rock) => (rock.lane < 0 ? "left" : "right")).join(" ")}`); // The layout, for anything that plays along.
}

// Beats a rock takes down the track, and the last of them it is out of the dark for.
const lead = () => max(2.2, 3 - r.level * 0.2);
const dark = 4.2, sight = 0.3; // The beat the radar goes out on.
const called = (i) => 1 + i; // The beat the radar calls rock `i` on.

function boot($) {
  start($);
}

function paint($) {
  const st = stage($), { r: p, cx, H, W } = st;
  const won = r.result === "win", lost = r.result === "lose", b = lost ? hit : r.beat;
  const y = H - 20, speed = (y + 4) / lead(), far = max(0, r.beat) * 14;
  backdrop(st, r.beat, { top: [16, 12, 48], bottom: [92, 54, 152], land: false, drift: far, world: [W - 12, 24 + whole(far * 0.05), 7, [150, 214, 250], [190, 246, 180]] });
  // The radar: a pair of cells for each rock, lit as it is called, hidden
  // once the track is dark, and shown again as the rock goes by.
  rocks.forEach((rock, i) => {
    const rx = cx + (i - (rocks.length - 1) / 2) * 16, ry = 38, since = r.beat - called(i), seen = r.beat < dark || r.beat > rock.at || r.result;
    p([20, 16, 56], rx - 7, ry - 1, 14, 8);
    for (const d of [-1, 1]) {
      const here = since >= 0 && seen && rock.lane === d, flash = here && since < 0.5 && floor(r.beat * 8) % 2;
      p(here ? (flash ? white : pink) : [70, 62, 140], rx + d * 3 - 2, ry, 5, 6);
    }
    // As it is called its whole lane lights, with the ghost of the rock at the top of it.
    if (since < 0 || since >= 0.8 || r.result) return;
    p([255, 132, 164, 70 - since * 60], cx + rock.lane * gap - gap, 0, gap * 2, H);
    asteroid(p, cx + rock.lane * gap, 56 + whole(since * 10), 7, 0);
  });
  for (const d of [-2, 0, 2]) for (let j = -8 + (whole(far) % 8); j < H; j += 8)
    p(d ? [150, 138, 220] : [104, 92, 180], cx + d * gap, j, 1, 4);
  for (const rock of rocks) {
    const ry = y - 13 - (rock.at - b) * speed;
    if (ry < -10 || ry > H + 10 || (rock.at - b > sight && !r.result)) continue; // In the dark until the last moment.
    const bump = lost && rock.at < hit && hit - rock.at < 1 ? min(14, after(r) * 20) : 0; // The one that hit bounces off.
    asteroid(p, cx + rock.lane * (gap + bump), ry, 7, floor(b * 2) % 2);
  }
  // The rocket slides to its lane in a quarter of a beat.
  const t = min(1, (b - moved) / 0.25), x = cx + lane * gap * (2 * t - 1);
  const fly = won ? whole(after(r) ** 2 * 12) : 0, shake = lost ? whole(sin(after(r) * PI * 4) * max(0, 2 - after(r))) : 0;
  rocket(p, x + shake, y - fly + (lost ? whole(min(6, after(r) * 3)) : 0), {
    look: won ? "joy" : lost ? "dizzy" : "open", fire: lost ? 0 : won ? 6 : 3 + (b - floor(b) < 0.25 ? 1 : 0), beat: r.beat,
  });
  if (r.beat - passed < 0.4) glint(p, x - lane * gap * 2, y - 8, 1, glow);
  if (lost) for (let i = 0; i < 4; i++)
    glint(p, x + whole(sin(i * 1.7 + r.beat * 3) * 9), y - 24 + (i % 2) * 3, floor(r.beat * 4 + i) % 2, i % 2 ? gold : white);
  shower(st, x, y - 16 - fly, after(r), won);
  const call = rocks[floor(r.beat) - 1]; // The rock the radar is calling on this beat.
  frame(st, r, r.beat < 1 ? "remember the rocks" : call ? (call.lane < 0 ? "left" : "right") : r.beat < dark ? "ready..." : "dodge from memory");
}

function act($) {
  const { event: e, sound } = $;
  if (!press(r, e)) return;
  lane = -lane;
  moved = since(r);
  sound.synth({ type: "square", tone: lane < 0 ? "c5" : "e5", duration: 0.08, attack: 0.002, decay: 0.6, volume: 0.16 });
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r)) return start($);
  if (r.result) return;
  // The radar calls each rock: a low note for the left lane, a high one for the right.
  rocks.forEach((rock, i) => cue(r, sound, called(i), { type: "square", tone: rock.lane < 0 ? "e5" : "a5", duration: 0.14, attack: 0.002, decay: 0.6, volume: 0.2 }));
  for (const rock of rocks) {
    // One tick into each rock, the same for either lane, and a moment of grace as it goes by.
    cue(r, sound, rock.at - 1, { type: "sine", tone: "g5", duration: 0.08, volume: 0.2 });
    if (!crossed(r, rock.at + 0.12)) continue;
    if (rock.lane !== lane) {
      passed = r.beat;
      sound.synth({ type: "sine", tone: "a5", slide: "e5", duration: 0.14, volume: 0.24 });
      continue;
    }
    hit = r.beat;
    sound.synth({ type: "square", tone: "a3", slide: "e3", duration: 0.25, volume: 0.22 });
    sound.synth({ type: "noise-white", tone: 900, duration: 0.2, volume: 0.14 });
    return end(r, false, sound);
  }
  if (r.beat >= rocks.at(-1).at + 1) {
    sound.synth({ type: "harp", tone: "a6", duration: 0.3, volume: 0.4 });
    end(r, true, sound);
  }
}

function meta() {
  return { title: "Dodge", desc: "One button. Remember where the rocks will fall, then change lane in the dark.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
