import { test } from "node:test";
import assert from "node:assert/strict";
import { checkEdge } from "./runtime-edge.mjs";

const ac = "https://aesthetic.computer";
const revision = "a".repeat(40);
const worker = "disk.worker.0123456789ab.mjs";
function read(commit, path) {
  assert.equal(commit, revision);
  return path.endsWith(".json") ? JSON.stringify({ filename: worker }) : path;
}
function fixture({ stale = false, move = false, site = ac } = {}) {
  let navigations = 0;
  return async (url, { headers }) => {
    if (url === site + "/") {
      const changed = ++navigations === 2 && move;
      return new Response("", {
        headers: { "x-ac-commit": changed ? "b".repeat(40) : revision },
      });
    }
    const { origin, pathname, search } = new URL(url);
    assert.equal(search, "");
    assert.notEqual(pathname, "/");
    if (headers.origin) assert.equal(headers.origin, origin);
    const file = (origin === site ? "system/public" : "rax") + pathname;
    if (stale && headers.origin && file.endsWith("bios.mjs"))
      return new Response("old");
    return new Response(read(revision, file));
  };
}

test("the clock check uses its own shell and checks room modules without connecting to chat", async () => {
  const site = "https://laklok.com";
  const result = await checkEdge(fixture({ site }), read, { laklok: true });
  assert(result.ok);
  assert(result.files.every(file => new URL(file.url).origin === site));
  for (const name of [worker, "disks/chat.mjs", "disks/laklok.mjs"]) {
    assert.equal(result.files.filter(file => file.url.endsWith("/" + name)).length, 2);
  }
});

test("plain and module requests use the worker in the deployed manifest", async () => {
  const result = await checkEdge(fixture(), read);
  assert(result.ok);
  const rows = result.files.filter((f) => f.url.endsWith("/" + worker));
  assert.deepEqual(
    rows.map((f) => f.withOrigin),
    [false, true],
  );
});

test("a stale module preload fails even when the plain URL matches", async () => {
  const result = await checkEdge(fixture({ stale: true }), read);
  assert(!result.ok);
  const stale = result.files.filter((f) => !f.matches);
  assert.equal(stale.length, 1);
  assert.equal(stale[0].url, ac + "/aesthetic.computer/bios.mjs");
  assert(stale[0].withOrigin);
});

test("a deploy during measurement invalidates the sample", async () => {
  const result = await checkEdge(fixture({ move: true }), read);
  assert(result.files.every((f) => f.matches));
  assert(!result.ok);
});
