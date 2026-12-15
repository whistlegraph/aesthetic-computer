import test from "node:test";
import assert from "node:assert/strict";
import { mkdtempSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { inputStopReason, assertInputAllowed } from "../lib/input-stop.mjs";

test("a fresh Esc-twice stop refuses local input and expires after its window", () => {
  const path = join(mkdtempSync(join(tmpdir(), "stop-")), "input-stop.json");
  assert.equal(inputStopReason({ path }), null, "no file, no stop");
  writeFileSync(path, JSON.stringify({ at: 1000, windowMs: 20000 }));
  assert.match(inputStopReason({ path, now: 6000 }), /Esc twice\) 5 s ago; no action sent/);
  assert.equal(inputStopReason({ path, now: 21000 }), null, "expired");
  assert.equal(inputStopReason({ path, now: 500 }), null, "a future stamp is not trusted");
  assert.throws(() => assertInputAllowed({ local: true }, { path, now: 2000 }), /no action sent/);
  assert.doesNotThrow(() => assertInputAllowed({ ssh: "elsewhere" }, { path, now: 2000 }), "remote Macs enforce their own stop");
  writeFileSync(path, "not json");
  assert.equal(inputStopReason({ path, now: 2000 }), null);
});
