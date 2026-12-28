// Tally, 26.12.28
// The count of a judged merry run: a heart for each game won, a hollow one
// for each lost. It moves on by itself, or at a press.

import { down, leave, round, since, tick } from "../lib/onebut.mjs?v=b96b63831586";
import { bun, candy, dusk, gold, heart, hills, hollow, land, pixel, plum, rose, sky, stage, stars, white } from "../lib/onebut-art.mjs?v=69dd485f8e08";

const { abs, floor, min, round: whole, sin, PI } = Math;
let r;

function boot($) {
  r = round($, 8);
}

function paint($) {
  const st = stage($), { r: p, cx, floor: f, W, s, ink } = st, b = r.beat;
  const run = $.system.merry?.judged ? $.system.merry : null;
  sky(st, [96, 78, 196], [255, 168, 184]);
  stars(st, b, 10);
  hills(st, [150, 120, 214], 12);
  land(st, [214, 170, 236], [150, 112, 200], 0, false);
  // Bunting.
  for (let i = 0; i * 8 < W; i++) {
    const y = 13 + whole(sin((i * 8 / W) * PI) * 5);
    p([rose, gold, white, dusk][i % 4], i * 8 + 1, y, 5, 2);
    p([rose, gold, white, dusk][i % 4], i * 8 + 2, y + 2, 3, 2);
    p(plum, i * 8, y - 1, 8);
  }
  const happy = !run || run.won >= run.lost;
  bun(p, cx, f - whole(abs(sin(b * PI)) * (happy ? 4 : 0)), { look: happy ? "joy" : "open" });
  // This lap's games, or as many as one row holds.
  const row = run ? run.outcomes.slice(-min(run.pipeline.length - 1, floor((W - 8) / 7))) : [];
  const x = cx - floor((row.length * 7) / 2);
  row.forEach(({ won }, i) => pixel(p, heart, won ? candy : hollow, x + i * 7, f - 42 - (won && floor(b * 2) % row.length === i ? 1 : 0)));
  const say = !run ? "press for 1buts" : `${run.won} won`, y = (f + 6) * s;
  ink(plum).write(say, { center: "x", y: y + 1, size: 2 });
  ink(white).write(say, { center: "x", y, size: 2 });
}

function act({ event: e, system, jump }) {
  if (!down(e) || since(r) < -0.3) return;
  if (system.merry?.judged) system.merry.report();
  else jump("1buts");
}

function sim() {
  tick(r);
}

function meta() {
  return { title: "Tally", desc: "The count of a judged merry run." };
}

export { boot, paint, act, sim, leave, meta };
