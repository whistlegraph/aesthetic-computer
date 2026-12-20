import { test } from "node:test";
import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import { mkdirSync, mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { fileURLToPath } from "node:url";
import { numericOperationNames } from "../system/public/aesthetic.computer/lib/kidlisp-ops.mjs";
import { compare, examples, prepare } from "../kidlisp/rattle/check.mjs";
import { compileRattle, parseExpression } from "../kidlisp/rattle/compile.mjs";
import { encodeRequest } from "../kidlisp/rattle/native.mjs";
import { prepareRay } from "../kidlisp/rattle/ray.mjs";

const compile = text => compileRattle([parseExpression(text)]);

test("the KidLisp tree and numeric plan express the same left-to-right division", () => {
  const { source, rows } = compile("(/ 10 0 2)");
  assert.deepEqual(rows, [[10, 0, 2]]);
  assert.ok(source.includes("ensures { result ≡ (specs.over (specs.over x0 x1) x2) }"));
  assert.ok(source.includes("let v0: Number = math::over(x0, x1);"));
  assert.ok(source.includes("let v1: Number = math::over(v0, x2);"));
  assert.equal(compile("(/ -1 2 -0)").source, source);
  assert.deepEqual(compile("(/ -1 2 -0)").rows, [[-1, 2, -0]]);
  assert.equal(prepare(["(/ 10 0 2)"]).expected[0], 5);
});

test("explicit names reuse slots and numeric literals follow the bindings", () => {
  const { source, rows } = compileRattle([["-", ["*", "ray-x", "ray-x"], 2]], { bindings: ["ray-x"] });
  assert.deepEqual(rows, [[2]]);
  assert.ok(!source.includes("ray-x"));
  assert.ok(source.includes("(specs.minus (specs.times (specs.times specs.one x0) x0) x1)"));
  assert.equal(source.match(/read_number\(\)\?/g).length, 2);
  assert.throws(() => compileRattle([1], { bindings: ["v);"] }), /explicit names/);
});

test("every numeric-v1 operation and alias has code and a total contract", () => {
  const all = numericOperationNames();
  const { source } = compileRattle(all.map(name => [name, 3, 5]));
  assert.equal(source.match(/#\[total\]/g).length, all.length);
  assert.equal(source.match(/ensures \{ result ≡/g).length, all.length);
  assert.equal(compile("(mul 3 4)").source, compile("(* 3 4)").source);
  assert.equal(compile("(mod 3 4)").source, compile("(% 3 4)").source);
  assert.deepEqual(prepare(["(-)", "(*)", "(/)", "(+)", "(% 1)", "(round -0.5)", "(/ -0 0)"]).expected,
    [0, 1, 0, 0, 0, -0, -0]);
});

test("the compiler rejects malformed, effectful, unbound and oversized inputs", t => {
  for (const text of ["(clock)", "(wipe 1)", "(fetch 1)", "(random 1)", "(+ x 1)", '("oops" 0)']) {
    assert.throws(() => compile(text), error => error.code === "UNSUPPORTED_PLAN");
  }
  for (const text of ["", "1 2", "(+ 1) (wipe 3)"]) assert.throws(() => compile(text), /one KidLisp/);
  // The interactive parser logs and repairs partially typed expressions.
  t.mock.method(console, "warn", () => {});
  t.mock.method(console, "error", () => {});
  assert.throws(() => compile("(+ 1 2"), /clos/);
  assert.throws(() => compile("(".repeat(17) + "1" + ")".repeat(17)), e => e.code === "PARSE_DEPTH");
  assert.throws(() => compile("1".repeat(4097)), /4096/);
  assert.throws(() => compileRattle([]), /1 to 32/);
  assert.throws(() => compileRattle(Array(33).fill(0)), /1 to 32/);
  assert.throws(() => compileRattle([["+", ...Array(33).fill(1)]]), /32 inputs/);
  assert.throws(() => compileRattle([["+", ...Array(64).fill(1)]]), /budget/);
});

test("little-endian requests retain signed zero, subnormals, infinities and NaN", () => {
  const values = [-0, Number.MIN_VALUE, Infinity, -Infinity, NaN];
  const packet = encodeRequest(31, values);
  assert.equal(packet[0], 31);
  assert.equal(packet.length, 41);
  for (const [i, value] of values.entries()) assert.equal(packet.readDoubleLE(1 + 8 * i), value);
  assert.throws(() => encodeRequest(32, []), /Invalid row/);
  assert.throws(() => encodeRequest(1, Array(33).fill(1)), /Invalid row/);
  assert.throws(() => encodeRequest(1, ["1"]), /binary64/);
  assert.throws(() => compare({ requests: [packet], expected: [-0] }, [0]), /expected -0, got 0/);
  assert.throws(() => compare({ requests: [packet], expected: [NaN] }, []), /number/);
});

test("interpreter, numeric plan and Wasm agree on the inputs for the Rattle sweep", () => {
  const batch = prepare(examples, true);
  assert.equal(batch.requests.length, 12288);
  assert.equal(batch.expected.length, batch.requests.length);
  assert.equal(new Set(batch.requests.map(row => row[0])).size, examples.length);
  assert.ok(batch.expected.some(Number.isNaN));
  assert.ok(batch.expected.some(value => Object.is(value, -0)));
});

test("ray/sphere replay checks answers, input order and pixels", () => {
  const batch = prepareRay({ width: 16, height: 9, frame: 12 });
  const frame = batch.replay(batch.expected);
  assert.equal(batch.requests.length, frame.intersections);
  assert.equal(frame.rgba.length, 16 * 9 * 4);
  assert.equal(batch.requests[0].length, 1 + 7 * 8);
  const wrong = batch.expected.slice();
  wrong[0] += 1;
  assert.throws(() => batch.replay(wrong), /Expression 0/);
  batch.requests[0][1] ^= 1;
  assert.throws(() => batch.replay(batch.expected), /Ray inputs diverged/);
});

test("an old or mismatched verdict cannot turn a failed build into an answer", t => {
  const root = mkdtempSync(join(tmpdir(), "kidlisp-build-"));
  t.after(() => rmSync(root, { force: true, recursive: true }));
  mkdirSync(join(root, "build"));
  writeFileSync(join(root, "build/rattle"), "");
  // No Rattle installation is needed for this deliberately failing build double.
  writeFileSync(join(root, "bazel"), `#!/usr/bin/env node
const fs = require("node:fs");
const target = process.argv.at(-1).slice(2).split(":")[0];
fs.mkdirSync("bazel-bin/" + target, { recursive: true });
const path = "bazel-bin/" + target + "/kidlisp";
fs.writeFileSync(path, "stale");
fs.writeFileSync(path + ".verdict", process.env.FAIL ? "stale" : "different");
if (process.env.FAIL) { console.error("build failure"); process.exit(1); }
`, { mode: 0o700 });
  const cli = fileURLToPath(new URL("../kidlisp/rattle/run.mjs", import.meta.url));
  for (const fail of ["1", ""]) {
    const result = spawnSync(process.execPath, [cli, "(/ 10 0 2)"], {
      cwd: root, encoding: "utf8",
      env: { ...process.env, PATH: root + ":" + process.env.PATH, RATTLE_ROOT: root, FAIL: fail },
    });
    assert.equal(result.status, 1);
    assert.equal(result.stdout, "");
    assert.match(result.stderr, fail ? /build failure/ : /differs from the checked verdict/);
  }
});
