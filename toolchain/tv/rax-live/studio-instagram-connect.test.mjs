import test from "node:test";
import assert from "node:assert/strict";
import { pageGrant, withGrant } from "./studio-instagram-connect.mjs";

const page = "https://rax.ac/live-connect", code = "A".repeat(40), secret = "0".repeat(32);
const user = "U".repeat(60), long = "L".repeat(60), token = "P".repeat(60);
test("a code becomes Whistlegraph's Page token only through both exchanges", async () => {
  const calls = [];
  const call = async (path, params) => {
    calls.push([path, params]);
    if (params.code) return { access_token:user };
    if (params.fb_exchange_token === user) return { access_token:long };
    if (params.access_token === long) return { access_token:token, instagram_business_account:{ id:"17841401520603015", username:"whistlegraph" } };
  };
  assert.deepEqual(await pageGrant({ code, page }, secret, call), { token, user:"17841401520603015" });
  assert.deepEqual(calls.map(c => c[0]), ["oauth/access_token", "oauth/access_token", "1289868754211907"]);
  assert.equal(calls[0][1].redirect_uri, page);
  for (const bad of [{ code, page:"https://example.com/live-connect" }, { code:"short", page }, { code:code + "&x=1", page }])
    await assert.rejects(pageGrant(bad, secret, call), { reason:"invalid-request" });
  const other = async (path, params) => params.access_token === long
    ? { access_token:token, instagram_business_account:{ id:"17841401520603015", username:"someone" } } : call(path, params);
  await assert.rejects(pageGrant({ code, page }, secret, other), { reason:"wrong-account" });
});

test("only the two Live API lines of the vault file change", () => {
  const env = "WHISTLEGRAPH_IG_USER_ID=1\nWHISTLEGRAPH_IG_TOKEN=abc\nWHISTLEGRAPH_IG_LIVE_PAGE_TOKEN=old\nWHISTLEGRAPH_SPACES_KEY=k\n";
  assert.equal(withGrant(env, { token, user:"17841401520603015" }),
    "WHISTLEGRAPH_IG_USER_ID=1\nWHISTLEGRAPH_IG_TOKEN=abc\nWHISTLEGRAPH_SPACES_KEY=k\n" +
    "WHISTLEGRAPH_IG_LIVE_PAGE_TOKEN=" + token + "\nWHISTLEGRAPH_IG_LIVE_USER_ID=17841401520603015\n");
});
