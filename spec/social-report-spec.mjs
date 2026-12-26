import assert from "node:assert/strict";
import { mkdtemp } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import test from "node:test";
import { kept, tiktokPost } from "../toolchain/analytics/social-report.mjs";

test("a young answer is not read again; a failed refresh keeps the old one", async () => {
  const dir = await mkdtemp(join(tmpdir(), "social-"));
  let reads = 0;
  const read = async () => ({ n: ++reads });
  assert.equal((await kept("a", 60_000, read, dir)).n, 1);
  assert.equal((await kept("a", 60_000, read, dir)).n, 1);
  const stale = await kept("a", 0, async () => { throw new Error("blocked"); }, dir);
  assert.equal(stale.n, 1);
  assert.equal(stale.refreshFailed, "blocked");
  await assert.rejects(kept("b", 0, async () => { throw new Error("blocked"); }, dir), /blocked/);
});

test("a yt-dlp row becomes a post", () => {
  const post = tiktokPost("whistlegraph", { id: "7", timestamp: 0, title: "a\nb", view_count: 3 });
  assert.deepEqual(post, { id: "7", at: "1970-01-01T00:00:00.000Z", title: "a", views: 3, likes: null, comments: null, shares: null, url: "https://www.tiktok.com/@whistlegraph/video/7" });
});
