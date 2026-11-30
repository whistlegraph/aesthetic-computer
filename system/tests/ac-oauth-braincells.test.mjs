import test from "node:test";
import assert from "node:assert/strict";
import { braincellsFor } from "../netlify/functions/ac-oauth.mjs";

test("link page shows the account's braincells", async () => {
  assert.equal(await braincellsFor("auth0|a", async (sub) => (sub === "auth0|a" ? 1240000 : 0)), 1240000);
  assert.equal(await braincellsFor("auth0|a", async () => 0), 0);
});

test("a failed, odd or slow balance read is left out, never blocks linking", async () => {
  assert.equal(await braincellsFor("auth0|a", async () => { throw Error("db down"); }), null);
  assert.equal(await braincellsFor("auth0|a", async () => NaN), null);
  assert.equal(await braincellsFor("auth0|a", async () => -5), null);
  const started = Date.now();
  assert.equal(await braincellsFor("auth0|a", () => new Promise(() => {})), null);
  assert.ok(Date.now() - started < 3500);
});
