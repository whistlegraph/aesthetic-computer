// Tally, 26.12.28
// The count of a judged merry run: a heart for each game won, a hollow one
// for each lost. It moves on by itself, or at a press. `tally:sea` hands on
// to that set of `1buts` once it has been read.

import { down, leave, round, since, tick } from "../lib/onebut.mjs?v=217f50bff15e";
import { bun, candy, dusk, gold, heart, hills, hollow, land, pixel, plum, rose, sky, stage, stars, white } from "../lib/onebut-art.mjs?v=66909d8aa8de";
import * as sea from "../lib/onebut-sea.mjs?v=d82a23868b07";
import * as space from "../lib/onebut-space.mjs?v=a8c81fd704c8";
import * as spooky from "../lib/onebut-spooky.mjs?v=2a7831abc104";

const { abs, floor, min, round: whole, sin, PI } = Math;
const places = { sea, space, spooky }; // The meadow's own is drawn here.
let r, next, gone, place;

function boot($) {
  const tune = $.system.merry?.tune;
  r = round($, 8, { set: typeof tune === "string" ? tune : "meadow", call: "tally" });
  place = places[r.set];
  next = $.colon[0];
  gone = false;
}

// On to the next set: this run is over, and the launcher starts another.
function hand({ system, jump }) {
  if (gone) return;
  gone = true;
  system.stopMerryPipeline?.({ reason: "next set", jumpAfter: false });
  jump(`1buts~${next}~on`);
}

function paint($) {
  const st = stage($), { r: p, cx, floor: f, W, s, ink } = st, b = r.beat;
  const run = $.system.merry?.judged ? $.system.merry : null;
  if (place) place.backdrop(st, b);
  else {
    sky(st, [96, 78, 196], [255, 168, 184]);
    stars(st, b, 10);
    hills(st, [150, 120, 214], 12);
    land(st, [214, 170, 236], [150, 112, 200], 0, false);
  }
  // Bunting.
  for (let i = 0; i * 8 < W; i++) {
    const y = 13 + whole(sin((i * 8 / W) * PI) * 5);
    p([rose, gold, white, dusk][i % 4], i * 8 + 1, y, 5, 2);
    p([rose, gold, white, dusk][i % 4], i * 8 + 2, y + 2, 3, 2);
    p(plum, i * 8, y - 1, 8);
  }
  const happy = !run || run.won >= run.lost;
  const hop = f - whole(abs(sin(b * PI)) * (happy ? 4 : 0)), look = happy ? "joy" : "open";
  if (place) place.mascot(p, cx, hop, { look, arms: happy ? 1 : 0, wave: b });
  else bun(p, cx, hop, { look });
  // This lap's games, or as many as one row holds.
  const row = run ? run.outcomes.slice(-min(run.pipeline.length - 1, floor((W - 8) / 7))) : [];
  const x = cx - floor((row.length * 7) / 2);
  row.forEach(({ won }, i) => pixel(p, heart, won ? candy : hollow, x + i * 7, f - 42 - (won && floor(b * 2) % row.length === i ? 1 : 0)));
  const say = !run ? "press for 1buts" : `${run.won} won`, y = (f + 6) * s;
  ink(plum).write(say, { center: "x", y: y + 1, size: 2 });
  ink(white).write(say, { center: "x", y, size: 2 });
  if (next) ink(255, 255, 255, 170).write(`next: ${next}`, { center: "x", y: y + 22 });
}

function act($) {
  const { event: e, system, jump } = $;
  if (!down(e) || since(r) < 1) return;
  if (next) hand($);
  else if (system.merry?.judged) system.merry.report();
  else jump("1buts");
}

function sim($) {
  tick(r);
  if (next && r.beat >= r.beats) hand($);
}

function meta() {
  return { title: "Tally", desc: "The count of a judged merry run." };
}

export { boot, paint, act, sim, leave, meta };
