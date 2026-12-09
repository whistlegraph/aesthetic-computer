import test from "node:test";
import assert from "node:assert/strict";
import { mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { publishAnonymously } from "../src/publish.mjs";

// Without an account a piece goes out the way the web prompt sends an
// anonymous one: /api/store-piece, answered with a short code.
test("a piece posted with no account goes to store-piece and comes back as a short code", async () => {
  const dir = mkdtempSync(join(tmpdir(), "aesel-anon-"));
  try {
    writeFileSync(join(dir, "bounce.mjs"), "export function paint({ wipe }) { wipe(0); }\n");
    let asked;
    const fetch = async (url, init) => { asked = { url, init }; return { ok: true, status: 201, json: async () => ({ code: "abc12", url: "https://aesthetic.computer/abc12" }) }; };
    const result = await publishAnonymously({ file: "bounce.mjs", cwd: dir, fetch, site: "https://aesthetic.computer" });
    assert.equal(asked.url, "https://aesthetic.computer/api/store-piece");
    assert.equal(asked.init.method, "POST");
    assert.ok(!("Authorization" in asked.init.headers), "no account, no token");
    assert.deepEqual(JSON.parse(asked.init.body), { source: "export function paint({ wipe }) { wipe(0); }\n", name: "bounce" });
    assert.deepEqual({ code: result.code, url: result.url, reused: result.reused }, { code: "abc12", url: "https://aesthetic.computer/abc12", reused: false });

    writeFileSync(join(dir, "notes.mjs"), "console.log('not a piece')\n");
    await assert.rejects(publishAnonymously({ file: "notes.mjs", cwd: dir, fetch }), /does not export a piece/);
    const refused = async () => ({ ok: false, status: 400, json: async () => ({ error: "Invalid piece" }) });
    await assert.rejects(publishAnonymously({ file: "bounce.mjs", cwd: dir, fetch: refused }), /Invalid piece/);
  } finally { rmSync(dir, { recursive: true, force: true }); }
});
