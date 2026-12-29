// Dodge, 26.12.28
// One button. Bolt's rocket climbs a track of two lanes and three space
// rocks come down it, one at a time: press to change lane.

import { after, again, crossed, cue, end, leave, press, round, since, tick } from "../lib/onebut.mjs?v=a813115958ec";
import { frame, glint, gold, pink, shower, stage, white } from "../lib/onebut-art.mjs?v=45e25cb45323";
import { asteroid, backdrop, glow, rocket } from "../lib/onebut-space.mjs?v=e00b20152e51";

const { floor, max, min, random, round: whole, sin, PI } = Math;
const gap = 13; // A lane's middle, in units from the middle of the track.
const side = () => (random() < 0.5 ? -1 : 1);
let r, lane, rocks, moved, hit, passed;

function start($) {
  r = round($, 10, { set: "space", call: "dodge" });
  lane = side();
  // A rock every other beat. The first comes down the rocket's own lane and
  // on the first lap the others come down the far one; after that, either.
  rocks = [3, 5, 7].filter((at, i) => !i || at + 1 < r.beats).map((at, i) => ({ at, lane: !i ? lane : r.level ? side() : -lane }));
  moved = hit = passed = -9;
}

// Beats a rock is in sight before it gets to the rocket.
const lead = () => max(2.2, 3 - r.level * 0.2);

function boot($) {
  start($);
}

function paint($) {
  const st = stage($), { r: p, cx, H, W } = st;
  const won = r.result === "win", lost = r.result === "lose", b = lost ? hit : r.beat;
  const y = H - 20, speed = (y + 4) / lead(), far = max(0, r.beat) * 14;
  backdrop(st, r.beat, { top: [16, 12, 48], bottom: [92, 54, 152], land: false, drift: far, world: [W - 12, 24 + whole(far * 0.05), 7, [150, 214, 250], [190, 246, 180]] });
  // The track: the lane with the next rock in it glows a warning.
  const next = rocks.find((rock) => rock.at > b - 0.2);
  if (next && !r.result && next.at - b < lead()) p([255, 132, 164, floor(b * 2) % 2 ? 50 : 30], cx + next.lane * gap - gap, 0, gap * 2, H);
  for (const d of [-2, 0, 2]) for (let j = -8 + (whole(far) % 8); j < H; j += 8)
    p(d ? [150, 138, 220] : [104, 92, 180], cx + d * gap, j, 1, 4);
  for (const rock of rocks) {
    const ry = y - 13 - (rock.at - b) * speed;
    if (ry < -10 || ry > H + 10) continue;
    const bump = lost && rock.at < hit && hit - rock.at < 1 ? min(14, after(r) * 20) : 0; // The one that hit bounces off.
    asteroid(p, cx + rock.lane * (gap + bump), ry, 7, floor(b * 2) % 2);
    if (rock.at - b > 1) glint(p, cx + rock.lane * gap, ry + 12, floor(b * 4) % 2, pink);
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
  frame(st, r, r.beat < 0 ? "dodge the rocks" : "tap to change lane");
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
  for (const rock of rocks) {
    // A tick-tock into each rock, and a moment of grace as it goes by.
    cue(r, sound, rock.at - 2, { type: "sine", tone: "e5", duration: 0.08, volume: 0.22 });
    cue(r, sound, rock.at - 1, { type: "sine", tone: "g5", duration: 0.08, volume: 0.22 });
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
  return { title: "Dodge", desc: "One button. Change lane to keep the rocket clear of the rocks.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
