import { test } from "node:test";
import assert from "node:assert/strict";
import { covered, median, summarize, timing } from "./runtime-summary.mjs";

test("an executed child inside a cold branch counts once", () => {
  const r = (startOffset, endOffset, count) => ({
    startOffset,
    endOffset,
    count,
  });
  assert.deepEqual(
    covered([
      { ranges: [r(6, 10, 12), r(7, 8, 0)] },
      { ranges: [r(0, 20, 1), r(3, 14, 0), r(16, 19, 0)] },
      { ranges: [r(19, 20, 1)] },
    ]),
    { used: 9, length: 20 },
  );
  assert.deepEqual(covered([]), { used: 0, length: 0 });
});

test("medians include zeros and skip missing observations", () => {
  assert.equal(median([4, null, 0, undefined]), 2);
  assert.equal(median([]), null);
});

const example = {
  mode: "timing",
  name: "prompt",
  revision: "aaa",
  state: "cold",
  ready: 100,
  visible: true,
  focus: true,
  errors: [],
  main: { TaskDuration: 1 },
  long: [
    [30, 70],
    [100, 100],
  ],
  sockets: { inBytes: 1700 },
  rows: [
    { url: "aesthetic.computer/rax/client.mjs", wire: 100, js: true, end: 100 },
    {
      url: "aesthetic.computer/lib/disk.worker.test.mjs",
      wire: 3000,
      js: true,
      end: 110,
      thread: "sw",
    },
    {
      url: "aesthetic.computer/lib/disk.worker.test.mjs",
      wire: 0,
      js: true,
      end: 112,
      cache: "sw",
    },
    { url: "aesthetic.computer/*", wire: 55, end: 90 },
  ],
};

test("wire bytes separate cached responses, WebSockets and the ready boundary", () => {
  const r = timing(example);
  assert.equal(r.wire, 3155);
  assert.equal(r.js, 3100);
  assert.equal(r.before, 155);
  assert.equal(r.workerTransfers, 1);
  assert.equal(r.beforeRax, 100);
  assert.equal(r.block, 70);
});

test("group by revision and temperature, disclosing invalid visits", () => {
  const r = summarize([
    example,
    { ...example, ready: 102 },
    { ...example, ready: null },
    { ...example, focus: false },
    { ...example, revision: "bbb" },
    { ...example, state: "return" },
  ]);
  assert.equal(r.length, 3);
  assert.equal(r[0].n, 4);
  assert.equal(r[0].excluded, 2);
  assert.equal(r[0].medians.ready, 101);
});

test("separate live and local captures, renderers and build hashes", () => {
  const rax = { ...example, name: "rax", rax: { backend: "webgpu" }, build: "a" };
  const rows = summarize([
    rax,
    { ...rax, local: true },
    { ...rax, rax: { backend: "webgl2" } },
    { ...rax, build: "b" },
  ]);
  assert.equal(rows.length, 4);
  assert.equal(rows[1].local, true);
  assert.equal(rows[2].backend, "webgl2");
  assert.equal(rows[3].build, "b");
});

test("CPU shares use all non-idle samples, even when only top frames are retained", () => {
  const sample = {
    ...example,
    mode: "cpu",
    profiles: [
      {
        name: "main",
        samples: 120,
        idle: 20,
        hot: [{ file: "a", fn: "draw", line: 2, samples: 38 }],
      },
    ],
  };
  const [cpu] = summarize([sample, sample])[0].profiles;
  assert.equal(cpu.active, 200);
  assert.equal(cpu.hot[0].share, 38);
  assert.equal(cpu.hot[0].samples, 76);
});
