import test from "node:test";
import assert from "node:assert/strict";
import { sackPalette } from "../system/public/aesthetic.computer/disks/sack.mjs";
import { himmelTheme } from "../system/public/aesthetic.computer/disks/common/laklok-tema.mjs";
import { contrast } from "../system/public/aesthetic.computer/lib/sky-paper.mjs";

test("Sack follows Copenhagen's sky and its text and controls stay readable throughout the day", () => {
  const grounds = new Set();
  for (const cloud of [0, 1]) {
    for (let minute = 0; minute < 1440; minute += 5) {
      const now = Date.UTC(2026, 11, 7, 0, minute);
      const room = himmelTheme({ at: now, cloud, rise: 0.35, set: 0.65 }, now);
      const p = sackPalette(room);
      assert.deepEqual(p.ground, room.bg);
      grounds.add(p.ground.join(","));
      for (const key of ["text", "muted", "play", "download", "share", "upload", "danger", "focus"]) {
        assert.ok(contrast(p[key], p.bg) >= 4.5, key + " at minute " + minute);
      }
    }
  }
  assert.ok(grounds.size > 24, "the sky changes between day and night");
});
