// node --experimental-test-module-mocks --test system/tests/handle-filter.test.mjs
import assert from "node:assert/strict";
import { mock, test } from "node:test";
import { SIGNUP_HEADER, signupSecret } from "../backend/signup-handle.mjs";

// No network, DB, or account writes. Exercise the actual handlers, including
// the signup form's create-only path and its public error wording.
const unexpected = () => assert.fail("blocked name should not reach account services");
let moderator;
mock.module("../backend/database.mjs", { exports: {
  connect: async () => ({ db: { collection: moderator?.collection || unexpected }, disconnect() {} }),
} });
mock.module("../backend/authorization.mjs", { exports: {
  authorize: async () => moderator?.user || unexpected(),
  userIDFromHandleOrEmail: unexpected, userEmailFromID: unexpected, verifiedSubsForEmail: unexpected,
  findSisterSub: async (_sub, opts) => opts.prefixed ? "sotce-sister" : unexpected(),
  handleFor: unexpected, hasAdmin: async () => moderator?.allowed,
} });
mock.module("../backend/account-deletion.mjs", { exports: { handleQuarantined: unexpected } });
mock.module("../backend/at.mjs", { exports: { updateAtprotoHandle: unexpected } });
mock.module("../backend/logger.mjs", { exports: {
  link() {}, log: async (...args) => moderator.logs.push(args),
} });
mock.module("../backend/kv.mjs", { exports: {
  connect() {}, disconnect() {}, del: (...args) => moderator.deleted.push(args),
} });
mock.module("../backend/cache.mjs", { exports: { invalidate: (pattern) => moderator.invalidated.push(pattern) } });
const { handler: claim } = await import("../netlify/functions/handle.mjs");
const { handler: hold } = await import("../netlify/functions/handle-hold.mjs");

const attempt = "11111111-1111-4111-8111-111111111111";
const blocked = ["PhAg0T", "@PH4GG07", "p.h_a.g0t", "www.ph4g07", "www.fuck.com", "N1gg3r"];

test("a blocked handle cannot be marked free or reserved", async () => {
  for (const handle of blocked) {
    const get = await hold({ httpMethod: "GET", queryStringParameters: { handle } });
    const post = await hold({ httpMethod: "POST", body: JSON.stringify({ handle, attempt }) });
    assert.equal(get.statusCode, 200);
    assert.equal(post.statusCode, 409);
    for (const res of [get, post]) {
      assert.deepEqual(JSON.parse(res.body), { status: "invalid", reason: "naughty" }, handle);
    }
  }
});

test("direct claims, renames and the hosted signup form agree", async (t) => {
  const saved = process.env.AUTH0_M2M_SECRET;
  process.env.AUTH0_M2M_SECRET = "local-fixture";
  t.after(() => {
    if (saved === undefined) delete process.env.AUTH0_M2M_SECRET;
    else process.env.AUTH0_M2M_SECRET = saved;
  });
  for (const handle of blocked) {
    const body = JSON.stringify({ handle, sub: "auth0|fixture", hold: attempt });
    const direct = await claim({ httpMethod: "POST", headers: {}, body });
    assert.equal(direct.statusCode, 400);
    assert.equal(JSON.parse(direct.body).message, "naughty");
    const signup = await claim({ httpMethod: "POST", headers: { [SIGNUP_HEADER]: signupSecret() }, body });
    assert.equal(signup.statusCode, 200);
    assert.deepEqual(JSON.parse(signup.body), { ok: "no", message: "Try a different name." });
  }
  const malformed = await claim({ httpMethod: "POST", headers: {}, body: '{"handle":["name"]}' });
  assert.equal(malformed.statusCode, 400);
  assert.equal(JSON.parse(malformed.body).message, "invalid");
});

test("only an admin can strip the exact current name, including an otherwise blocked name", async (t) => {
  const account = { _id: "owner", handle: "iris" };
  moderator = {
    user: { sub: "operator", email_verified: true }, allowed: false, deleted: [], logs: [], invalidated: [],
    collection(name) {
      assert.equal(name, "@handles");
      return {
        createIndex() {},
        findOneAndDelete: async (q) => {
          assert.deepEqual(q, { handle: "Ph4g07" });
          return q.handle === account.handle ? account : null;
        },
      };
    },
  };
  t.after(() => { moderator = undefined; });
  const strip = () => claim({
    httpMethod: "POST", headers: {}, body: JSON.stringify({ action: "strip", handle: "@Ph4g07" }),
  });
  assert.equal(JSON.parse((await strip()).body).message, "unauthorized");
  moderator.allowed = true;
  assert.equal((await strip()).statusCode, 404);
  assert.deepEqual(moderator.deleted, []);
  account.handle = "Ph4g07";
  assert.equal((await strip()).statusCode, 200);
  assert.deepEqual(moderator.deleted, [
    ["@handles", "Ph4g07"], ["userIDs", "owner"], ["userIDs", "sotce-sister"],
  ]);
  assert.deepEqual(moderator.invalidated, ["give:chat:*"]);
  assert.equal(moderator.logs[0][1].action, "handle:strip");
  assert.doesNotMatch(JSON.stringify(moderator.logs), /ph4g07/i);
});
