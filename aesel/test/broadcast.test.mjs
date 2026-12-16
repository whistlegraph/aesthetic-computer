import assert from "node:assert/strict";
import { mkdtempSync, rmSync, statSync, symlinkSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import test from "node:test";
import { liveChannel } from "../src/broadcast.mjs";

test("LIVE requires a fresh local marker with just a channel name", (t) => {
  const dir = mkdtempSync(join(tmpdir(), "aesel-broadcast-"));
  t.after(() => rmSync(dir, { recursive: true, force: true }));
  const marker = join(dir, "tiktok-live");
  assert.equal(liveChannel(marker), "");
  writeFileSync(marker, "studio_1.tv\n");
  const at = statSync(marker).mtimeMs;
  assert.equal(liveChannel(marker, at + 16000), "studio_1.tv");
  assert.equal(liveChannel(marker, at + 45001), "");
  assert.equal(liveChannel(marker, at - 60000), "");
  symlinkSync(marker, join(dir, "link"));
  assert.equal(liveChannel(join(dir, "link")), "");
  for (const bad of ["", "me/live", "me?key=abc", "a".repeat(40), "first\nsecond"]) {
    writeFileSync(marker, bad);
    assert.equal(liveChannel(marker), "");
  }
});
