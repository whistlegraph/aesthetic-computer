// node --test kidlisp/gpu/wgsl.test.mjs
import test from "node:test";
import assert from "node:assert/strict";
import { compile, read, WOBBLE } from "./wgsl.mjs";

const near = (a, b) => assert.ok(Math.abs(a - b) < 1e-12, `${a} ≠ ${b}`);

test("read: words, numbers, nesting, comments", () => {
  assert.deepEqual(read("(later f a ; note\n (+ a -1.5))"), [["later", "f", "a", ["+", "a", -1.5]]]);
});

test("js: arithmetic as the evaluator has it", () => {
  const { fns } = compile(`
    (later sum a b (+ a b 1))
    (later neg a (- a))
    (later less a b (- a b 2))
    (later over a b (/ a b))
    (later rest a b (% a b))
    (later root a (sqrt a))`);
  assert.equal(fns.sum(2, 3), 6);
  assert.equal(fns.neg(4), -4);
  assert.equal(fns.less(10, 3), 5);
  assert.equal(fns.over(6, 4), 1.5);
  assert.equal(fns.over(6, 0), 6); // a divisor of zero is passed over
  assert.equal(fns.rest(7, 3), 1);
  assert.equal(fns.rest(7, 0), 0);
  assert.equal(fns.root(-4), 0);
  assert.equal(fns.root(9), 3);
});

test("js: if, tests as numbers, def, calls", () => {
  const { fns } = compile(`
    (later pick a (if (> a 0) (* a 2) else (- a)))
    (later flag a b (+ (< a b) (= a b)))
    (later hyp a b (def aa (* a a)) (def bb (* b b)) (sqrt (+ aa bb)))
    (later twice a (pick (pick a)))
    (later truthy a (if a 1 else 0))`);
  assert.equal(fns.pick(3), 6);
  assert.equal(fns.pick(-3), 3);
  assert.equal(fns.flag(1, 2), 1);
  assert.equal(fns.flag(2, 2), 1);
  assert.equal(fns.flag(3, 2), 0);
  assert.equal(fns.hyp(3, 4), 5);
  assert.equal(fns.twice(-2), 4);
  assert.equal(fns.truthy(0), 0);
  assert.equal(fns.truthy(-2), 1);
});

test("js: the math words", () => {
  const { fns } = compile(`
    (later m a b (+ (min a b 5) (max a b) (abs a) (floor b) (clamp a 0 1) (pow a 2) (sign b)))
    (later trig a (+ (sin a) (cos a) (atan2 a 2)))`);
  near(fns.m(-1.5, 2.7), -1.5 + 2.7 + 1.5 + 2 + 0 + 2.25 + 1);
  near(fns.trig(0.4), Math.sin(0.4) + Math.cos(0.4) + Math.atan2(0.4, 2));
});

test("wgsl: the text", () => {
  const { wgsl } = compile(`
    (later pick-one a b
      (def half (/ a 2))
      (if (> half b) (sin half) else (% b 3)))`);
  assert.equal(wgsl, `fn kl_div(a: f32, b: f32) -> f32 { return select(a, a / b, b != 0.0); }
fn kl_mod(a: f32, b: f32) -> f32 { return select(0.0, a % b, b != 0.0); }
fn pick_one(a: f32, b: f32) -> f32 {
  let half = kl_div(a, 2.0);
  return select(kl_mod(b, 3.0), sin(half), (half > b));
}`);
});

test("wgsl: tests as numbers, numbers as tests, many values", () => {
  const { wgsl } = compile(`
    (later f a b (+ (< a b) (min a b 1) (if a 2 else 0.5)))`);
  assert.ok(wgsl.endsWith(`fn f(a: f32, b: f32) -> f32 {
  return (select(0.0, 1.0, (a < b)) + min(min(a, b), 1.0) + select(0.5, 2.0, (a != 0.0)));
}`), wgsl);
});

test("what is outside the subset is refused, by name", () => {
  assert.throws(() => compile(`(later f a (wipe a))`), /`wipe` is not in the subset/);
  assert.throws(() => compile(`(later f a (+ a b))`), /"b" is not a name here/);
  assert.throws(() => compile(`(later f a (f a))`), /`f` is not in the subset, or is used before it is made/);
  assert.throws(() => compile(`(later f a (if (> a 0) 1))`), /write `if` as/);
  assert.throws(() => compile(`(def x 1)`), /only `later` forms/);
});

test("the wobble: both texts made, and a corner at rest below the waist stays put", () => {
  const { fns, wgsl, params } = compile(WOBBLE);
  assert.deepEqual(params["wobble_x"], ["x", "y", "z", "t", "amount", "speed"]);
  assert.match(wgsl, /fn wobble_x\(x: f32, y: f32, z: f32, t: f32, amount: f32, speed: f32\) -> f32/);
  assert.equal(fns["wobble_x"](0.3, -1, 0.2, 5, 0.1, 2), 0.3); // (the swell is nothing at the feet)
  assert.equal(fns["wobble_y"](0.3, -0.5, 0.2, 5, 0.1, 2), -0.5);
  near(fns["wobble_x"](0, 1, 0.5, 1, 0.1, 2), 0.1 * Math.sin(0.5 * 3.1 + 2));
});
