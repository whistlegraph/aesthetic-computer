// Run against an unlocked, stationary window. Output contains timing and
// counts only. The old file transport writes its usual destination sidecars.
import assert from "node:assert/strict";
import { randomUUID } from "node:crypto";
import { captureFrame } from "../bin/frame.mjs";

const machine = process.argv[2];
if (!machine) throw new Error("Usage: node slab/benchmarks/frame-live.mjs <machine>");
const options = {session:randomUUID(), memory:true, quietOverlay:true, noOCR:true, noVisual:true};
const {env:first} = await captureFrame(machine, options);
assert.equal(first.capture_scope, "window", "An unlocked, focused window is required");
assert.ok(first.nativeCapabilities?.includes("live-rate-v1"), "Upgrade the capture host");
const observationId = first.observation.id;
let cursor;

async function read({fps, liveLink = true, ack = cursor, stop = false, waitMs = 0} = {}) {
  const start = performance.now();
  const {env, jpg} = await captureFrame(machine, {...options, liveLink,
    live:{observationId, requestID:randomUUID(), cursor:ack, waitMs, fps, stop}});
  const ms = performance.now() - start;
  if (stop) return assert.equal(env.status, "stopped");
  if (fps) assert.equal(env.fps, fps);
  if (env.status === "no-new-sample") assert.equal(env.cursor, ack);
  else if (env.status !== "baseline") assert.equal(env.baseCursor, ack);
  const image = env.status === "changed" || env.status === "baseline";
  assert.equal(!!jpg?.length, image);
  assert.ok(env.cursor);
  cursor = env.cursor;
  return {ms, status:env.status, bytes:jpg?.length || 0, sequence:env.sequence, skipped:env.skippedSamples};
}

function report(rows) {
  const values = rows.map(row => row.ms).sort((a, b) => a - b);
  const count = values.length;
  return {count, medianMs:+((values[count / 2 - 1] + values[count / 2]) / 2).toFixed(1),
    p95Ms:+values[Math.ceil(count * .95) - 1].toFixed(1),
    meanBytes:Math.round(rows.reduce((sum, r) => sum + r.bytes, 0) / count),
    images:rows.filter(r => r.bytes).length, samples:rows.filter(r => r.sequence).length,
    skipped:rows.reduce((sum, r) => sum + (r.skipped || 0), 0)};
}

const result = {};
try {
  const cold = await read({fps:60});
  assert.equal(cold.status, "baseline");
  result.firstLiveMs = Math.round(cold.ms);
  assert.equal((await read({ack:randomUUID() + ":1"})).status, "baseline");
  assert.equal((await read({fps:12})).status, "baseline");
  assert.equal((await read({fps:60})).status, "baseline");
  if (machine !== "local") {
    const previous = [], relay = [];
    await read({liveLink:false, ack:null});
    for (let i = 0; i < 20; i++) {
      for (const liveLink of i % 2 ? [true, false] : [false, true]) {
        // No cursor forces a complete JPEG on both transports.
        const row = await read({liveLink, ack:null});
        assert.equal(row.status, "baseline");
        (liveLink ? relay : previous).push(row);
      }
    }
    result.previousFull = report(previous);
    result.relayFull = report(relay);
  }
  const rows = [];
  for (let i = 0; i < 60; i++) rows.push(await read({waitMs:12}));
  result.incremental = report(rows);
} finally {
  await read({stop:true});
}
console.log(JSON.stringify(result, null, 2));
