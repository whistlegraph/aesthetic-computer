import { test } from "node:test";
import assert from "node:assert/strict";
import { readFile } from "node:fs/promises";
import {
  SUN,
  MOON,
  MIRROR,
  advance,
  address,
  bite,
  bloomX,
  dateOf,
  decode,
  duration,
  finished,
  fresh,
  hz,
  mirrored,
  reachable,
  record,
  recovery,
  travel,
  validDay,
  validDemo,
  watch,
} from "../system/public/aesthetic.computer/lib/flower-eater/meadow.mjs";

const day = "2026-12-27";
test("the original 29-bite AC performance still plays with the v1 rules", async () => {
  const demo = JSON.parse(
    await readFile(new URL("2026-12-27.flowerdemo", import.meta.url), "utf8"),
  );
  const g = watch(demo);
  until(g, duration);
  assert.equal(
    address(demo),
    "flower-eater~2026-12-27~v1-0-38-3o-32-30-3u-2w-30-32-2g-3o-32-2g-32-2e-2g-2o-2m-2o-2q-3i-2e-8o-32-2e-86-2o-3o-62",
  );
  assert.equal(g.marks.map((m) => m.kind).join(""), "01011210010100110100100101101");
  assert.deepEqual([g.steps, g.mood, g.night], [170716, -26, 30]);
});

function until(g, tick) {
  while (g.tick < tick && !finished(g)) advance(g);
}
function approach(g, flower, x = 80) {
  while (!finished(g) && bloomX(g, flower) > x) advance(g);
  assert.equal(reachable(g), flower);
}

test("the first press eats, a closed mouth ignores presses, an empty bite stumbles", () => {
  const g = fresh(day);
  for (let n = 0; n < 100; n++) advance(g);
  assert.equal(g.tick, 0);
  assert.equal(bite(g).kind, SUN);
  until(g, recovery - 1);
  assert.equal(bite(g), undefined);
  assert.deepEqual(g.taps, [0]);
  advance(g);
  assert.deepEqual(bite(g), { miss: true });
  const here = travel(g);
  advance(g);
  assert.ok(travel(g) - here < 2);
  assert.equal(g.marks.length, 1);
});

test("the same swaying center reaches her fingertips and lips", () => {
  const g = fresh(day);
  bite(g);
  const f = g.flowers[1];
  while (bloomX(g, f) > 145) {
    assert.equal(reachable(g), undefined);
    advance(g);
  }
  let count = 0;
  while (bloomX(g, f) >= 22) {
    assert.equal(reachable(g), f);
    count++;
    advance(g);
  }
  assert.ok(count > 30 && count < 50);
  assert.equal(reachable(g), undefined);
  assert.deepEqual(bite(g), { miss: true });
});

test("Moon casts night on foot contact and Sun only restores day one second after eating", () => {
  const g = fresh(day);
  bite(g);
  const moon = g.flowers[1];
  while (moon.x - travel(g) > 166) {
    assert.equal(g.dark, false);
    advance(g);
  }
  assert.equal(g.dark, true);
  assert.equal(moon.picked, undefined);
  const sun = g.flowers.find((f) => f.kind === SUN && f.id > moon.id);
  approach(g, sun);
  const mark = bite(g);
  assert.equal(mark.kind, SUN);
  assert.equal(mark.previous, SUN);
  assert.equal(g.night, 30);
  until(g, mark.tick + hz - 1);
  assert.equal(g.dark, true);
  assert.equal(g.regrowth, null);
  advance(g);
  assert.equal(g.dark, false);
  assert.equal(g.night, 29);
  assert.equal(g.regrowth.tick, mark.tick + hz);
  assert.equal(g.regrowth.at, travel(g));
  assert.equal(reachable(g), undefined);
});

test("the one Mirror reverses mood and reflects the world after the catch", () => {
  const g = fresh(day);
  bite(g);
  const mirror = g.flowers.find((f) => f.kind === MIRROR);
  approach(g, mirror);
  const mood = g.mood;
  const mark = bite(g);
  assert.equal(g.mood, -mood);
  assert.equal(mark.kind, MIRROR);
  assert.equal(mark.previous, SUN);
  assert.ok(mark.reverse);
  until(g, mark.tick + 12);
  assert.equal(mirrored(g), false);
  advance(g);
  assert.equal(mirrored(g), true);
  until(g, mark.tick + 13 + 8 * hz - 1);
  assert.equal(mirrored(g), true);
  advance(g);
  assert.equal(mirrored(g), false);
});

test("every 2026 meadow and rhythm round-trips through its AC address", () => {
  for (let d = 0; d < 365; d++) {
    const date = dateOf(new Date(Date.UTC(2026, 0, 1 + d)));
    const g = fresh(date);
    assert.equal(g.flowers[0].kind, SUN);
    assert.equal(g.flowers[1].kind, MOON);
    assert.equal(g.flowers.filter((f) => f.kind === MIRROR).length, 1);
    bite(g);
    const events = [];
    while (!finished(g)) {
      advance(g);
      const flower = reachable(g);
      if ((flower && bloomX(g, flower) < 35 + (d % 100)) || (g.tick + d) % 727 === 0) {
        const event = bite(g);
        if (event) events.push(event);
      }
    }
    assert.equal(g.tick, 3600);
    assert.ok(g.marks.length >= 24);
    const demo = record(g);
    const [name, dateWord, taps] = address(demo).split("~");
    assert.equal(name, "flower-eater");
    const parsed = decode(dateWord, taps);
    assert.deepEqual(parsed, demo);
    const copy = watch(parsed);
    const heard = [];
    while (!finished(copy)) {
      assert.equal(bite(copy), undefined);
      const event = advance(copy);
      if (event) heard.push(event);
    }
    assert.deepEqual(heard, events);
    assert.deepEqual({ ...copy, replay: null }, g);
    advance(g);
    assert.equal(bite(g), undefined);
    assert.deepEqual(record(g), demo);
  }
});

test("malformed or unsupported replay addresses never become performances", () => {
  for (const value of ["2026-02-29", "2026-00-01", "1", "2026-12-27T00:00:00Z", null])
    assert.equal(validDay(value), false);
  assert.equal(validDay("2024-02-29"), true);
  for (const word of [
    "v2-0",
    "v1-0-n",
    "v1-1",
    "v1-0-0",
    "v1-0-2s0",
    "v1-0-zzz",
    "v1-0-" + "o-".repeat(500),
    "v1-0--x",
    undefined,
  ])
    assert.equal(decode(day, word), undefined);
  assert.equal(decode("2026-02-29", "v1-0"), undefined);
  const demo = decode(day, "v1-0");
  assert.ok(validDemo(demo));
  for (const taps of [[0, 24.1], [0, 24, 24], [0, , 48], [0, NaN], [], [0, duration], [0, "100"]])
    assert.equal(validDemo({ ...demo, taps }), false);
  assert.throws(() => watch({ ...demo, build: 0 }));
  const longest = {
    ...demo,
    taps: Array.from({ length: duration / recovery }, (_, i) => i * recovery),
  };
  assert.deepEqual(decode(day, address(longest).split("~")[2]), longest);
});
