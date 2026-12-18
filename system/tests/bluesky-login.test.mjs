import test from "node:test";
import assert from "node:assert/strict";
import action from "../backend/auth0-forms/ask-handle.js";
import { signupClaim, signupSecret } from "../backend/signup-handle.mjs";
import { createSignupStatusHandler } from "../backend/signup-status.mjs";
import { isBlueskySubject, providerSub } from "../backend/bluesky/subjects.mjs";
import { actionSecret, clientSecret, FLOW_MS, PROOF_MS, random } from "../backend/bluesky/storage.mjs";

import { BASE } from "../backend/bluesky/identity.mjs";
import { fixture, root, profile, did, primary, outer, csrf, read, location, bearer } from "./bluesky-login-fixture.mjs";

test("signup proves a DID, confirms creation, and issues one opaque, single-use profile to Auth0", async t => {
  const f = await fixture(t), b = f.browser();
  const screen = await b.choose();
  assert.match(screen.body, /@butterfly.bsky.social/);
  assert.match(screen.body, /I have an AC account/);
  assert.match(screen.body, /<img src="https:\/\/cdn.bsky.app/);
  assert.equal(f.state.typed, profile.handle);
  assert.equal(await f.store.links.findOne({ did }), null);
  const result = await b.submit(screen, "create", { did: "fake", subject: primary, handle: "victim" });
  assert.equal(result.statusCode, 303);
  assert.ok(result.headers.Location.startsWith(outer.redirect_uri + "?"));
  assert.equal(location(result).searchParams.get("state"), b.outerState);
  assert.doesNotMatch(result.headers.Location, /did:|butterfly|auth0/);
  const link = await f.store.links.findOne({ did });
  assert.ok(isBlueskySubject(link.sub));
  assert.equal(link.sub, providerSub(link._id));
  assert.deepEqual(Object.keys(link).sort(), ["_id", "avatar", "createdAt", "did", "displayName", "handle", "sub"]);
  assert.equal((await b.exchange(result, { client_secret: "bad" })).statusCode, 401);
  const grants = await Promise.all([b.exchange(result), b.exchange(result)]);
  assert.deepEqual(grants.map(g => g.statusCode).sort(), [200, 400]);
  const token = read(grants.find(g => g.statusCode === 200)).access_token;
  const user = await f.send("userinfo", "GET", bearer(token));
  assert.deepEqual(read(user), { user_id: link._id, nickname: profile.handle, name: "Butterfly", picture: profile.avatar });
  assert.equal((await f.send("userinfo", "GET", bearer(token))).statusCode, 401);
  assert.deepEqual(read(await f.bind(link.sub, link._id)), { subject: link.sub, handle: null, suggestion: "butterfly" });
  f.state.available = false;
  assert.equal(read(await f.bind(link.sub, link._id)).suggestion, "");
});

test("an existing account must freshly sign in, see both names, and confirm before linking", async t => {
  const f = await fixture(t), b = f.browser();
  const confirm = await b.reauth(await b.choose());
  assert.match(confirm.body, /Connect to @pal/);
  assert.match(confirm.body, /@butterfly.bsky.social/);
  assert.equal(await f.store.links.findOne({ did }), null);
  const connected = await b.submit(confirm, "link", { sub: "auth0|stranger" });
  assert.equal(connected.statusCode, 303);
  const link = await f.store.links.findOne({ did });
  assert.equal(link.sub, primary);
  const access = read(await b.exchange(connected)).access_token;
  assert.deepEqual(read(await f.send("userinfo", "GET", bearer(access))), { user_id: link._id });
  assert.deepEqual(f.state.checked, [primary, primary]);
  assert.equal((await f.bind("auth0|stranger", link._id)).statusCode, 400);
  assert.deepEqual(read(await f.bind(providerSub(link._id), "bluesky|" + link._id)), { subject: primary, handle: "pal", suggestion: "" });
  assert.equal(f.state.binds.length, 1);
  f.state.profile.handle = "other.example";
  const returning = await b.visit(await b.start());
  assert.ok(location(returning).searchParams.get("code"));
  const renamed = await f.store.links.findOne({ did });
  assert.equal(renamed._id, link._id);
  assert.equal(renamed.handle, "other.example");
  assert.equal(renamed.sub, primary);
  const manage = await b.reauth(await b.visit("manage"));
  assert.match(manage.body, /Disconnect Bluesky/);
  const done = await b.submit(manage, "disconnect");
  assert.match(done.body, /Bluesky disconnected/);
  assert.equal(f.state.disconnects[0]._id, link._id);
  assert.equal(await f.store.links.findOne({ did }), null);
  assert.equal((await b.exchange(returning)).statusCode, 400);
  assert.equal((await f.bind(primary, link._id)).statusCode, 400);
});

test("management can connect without an outer login and refuses a second DID", async t => {
  const f = await fixture(t), b = f.browser();
  const start = await b.reauth(await b.visit("manage"));
  assert.match(start.body, /Connect Bluesky to @pal/);
  await b.submit(start, "start");
  await b.visit("callback?code=valid&state=" + (await b.pending()).pending.key);
  assert.match((await b.submit(await b.visit("review"), "link")).body, /Bluesky connected/);
  assert.equal((await f.store.links.findOne({ sub: primary })).did, did);
  f.state.profile.did = "did:plc:zyxwvutsrqponmlkjihgfedc";
  const other = f.browser();
  const account = await other.submit(await other.choose(), "existing");
  const result = await other.visit("account-callback?code=valid&state=" + location(account).searchParams.get("state"));
  assert.equal(result.statusCode, 409);
  assert.equal((await f.store.links.findOne({ sub: primary })).did, did);
});

test("one DID cannot be claimed by concurrent accounts", async t => {
  const f = await fixture(t), a = f.browser(), b = f.browser();
  const first = await a.reauth(await a.choose()), second = await b.choose();
  const results = await Promise.all([a.submit(first, "link"), b.submit(second, "create")]);
  assert.deepEqual(results.map(r => r.statusCode).sort(), [303, 409]);
  assert.equal((await f.store.links.find({ did }).toArray()).length, 1);
});

test("origin, state, browser, cancellation and replay checks precede the code exchange", async t => {
  const f = await fixture(t), a = f.browser(), b = f.browser();
  const page = await a.begin();
  assert.match(page.headers["Set-Cookie"], /^__Host-.*Secure; HttpOnly; SameSite=Lax/);
  assert.equal(page.headers["Referrer-Policy"], "strict-origin");
  assert.match(page.headers["Content-Security-Policy"], /frame-ancestors 'none'/);
  assert.equal((await a.visit("continue", { choice: "start", csrf: csrf(page) }, { origin: "https://example.com" })).statusCode, 403);
  assert.equal((await a.submit(page, "start", { csrf: "bad" })).statusCode, 403);
  const cancel = await a.submit(page, "cancel");
  assert.equal(location(cancel).searchParams.get("error"), "access_denied");
  assert.equal(location(cancel).searchParams.get("state"), a.outerState);
  const cb = await a.start();
  assert.equal((await b.visit(cb)).statusCode, 400);
  assert.equal((await a.visit(cb + "wrong")).statusCode, 400);
  assert.equal((await a.visit(cb + "&state=bogus")).statusCode, 400);
  assert.equal(f.state.callbacks, 0);
  const oldCookie = a.cookie();
  assert.equal((await a.visit(cb)).statusCode, 303);
  assert.equal((await f.send(cb, "GET", { cookie: oldCookie })).statusCode, 400);
  assert.equal(f.state.callbacks, 1);
  const failure = await b.visit((await b.start()).replace("valid", "private-code"));
  assert.equal(failure.statusCode, 400);
  assert.doesNotMatch(failure.body, /private-code|sensitive callback|private-pkce/);
  assert.equal(await f.store.links.findOne({ did }), null);
});

test("failed or expired AC reauthentication, account switches and deletion cannot add a login", async t => {
  for (const change of ["blocked", "locked", "name", "expired", "deleting"]) {
    const f = await fixture(t), b = f.browser();
    const page = await b.reauth(await b.choose());
    if (change === "name") f.state.handle = "another";
    else if (change === "expired") f.state.now += PROOF_MS;
    else if (change === "deleting") await f.db.collection("account-deletions").insertOne({ _id: primary });
    else f.state[change] = true;
    assert.equal((await b.submit(page, "link")).statusCode, 400, change);
    assert.equal(await f.store.links.findOne({ did }), null);
  }
});

test("the only permitted OAuth client uses exact callbacks and S256, including on the token exchange", async t => {
  const f = await fixture(t), b = f.browser();
  for (const extra of [{ client_id: "other" }, { redirect_uri: outer.redirect_uri + "?next=evil" }, { code_challenge_method: "plain" },
      { code_challenge: "tiny" }, { state: "" }, { scope: "email" }, { response_type: "token" }]) {
    const result = await b.begin(extra);
    assert.equal(result.statusCode, 400);
    assert.equal(result.headers.Location, undefined);
  }
  assert.equal((await f.send("manage", "GET", { host: "evil.example" })).statusCode, 400);
  const grant = await b.submit(await b.choose(), "create");
  assert.equal((await b.exchange(grant, { code_verifier: random() })).statusCode, 400);
  assert.equal((await b.exchange(grant)).statusCode, 400);
  const next = await b.visit(await b.start());
  assert.equal((await b.exchange(next, { redirect_uri: "https://example.com" })).statusCode, 400);
  const oneMore = await b.visit(await b.start());
  f.state.now += 61_000;
  assert.equal((await b.exchange(oneMore)).statusCode, 400);
  assert.equal((await f.send("binding", "POST", {}, "{}")).statusCode, 403);
  assert.notEqual(clientSecret(root), actionSecret(root));
});

test("encrypted state does not store a browser token, PKCE verifier or profile in plaintext", async t => {
  const f = await fixture(t), b = f.browser();
  const callback = await b.start();
  const collection = f.db.collection("bluesky-login-state");
  const row = await collection.findOne({});
  assert.doesNotMatch(JSON.stringify(row), /private-pkce|butterfly|client_id/);
  assert.ok(!JSON.stringify(row).includes(b.cookie().split("=")[1]));
  await collection.updateOne({ _id: row._id }, { $set: { data: "broken" } });
  assert.equal((await b.visit(callback)).statusCode, 400);
  const retry = await b.start();
  f.state.now += FLOW_MS;
  assert.equal((await b.visit(retry)).statusCode, 400);
  assert.equal(f.state.callbacks, 0);
});

test("a verified Bluesky subject can claim an AC handle without manufacturing a verified email", async t => {
  const env = { AUTH0_M2M_SECRET: root };
  const sub = providerSub("a".repeat(32));
  assert.deepEqual(signupClaim({ "x-ac-signup": signupSecret(env) }, {
    sub, email: "forged@example.invalid", email_verified: "false",
  }, env), { sub, unverified: false });
  const handler = createSignupStatusHandler({
    authorize: async () => ({ sub }), handleFor: async () => "butterfly",
    userEmailFromID: assert.fail, resendVerificationEmail: assert.fail,
  });
  assert.deepEqual(read(await handler({ httpMethod: "GET" })), { verified: true, handle: "butterfly" });
  assert.equal((await handler({ httpMethod: "POST", body: '{"action":"resend"}' })).statusCode, 400);
  for (const invalid of ["auth0|bluesky|x", "oauth2|bluesky|", sub + "2", "sotce-" + sub]) assert.equal(isBlueskySubject(invalid), false);
});

test("the hosted Action fills the handle, preserves an existing primary and denies a failed binding", async t => {
  const f = await fixture(t), b = f.browser();
  await b.submit(await b.choose(), "create");
  const link = await f.store.links.findOne({ did });
  const event = { user: { user_id: link.sub, identities: [{ provider: "oauth2", connection: "bluesky", user_id: link._id }] },
    connection: { name: "bluesky" }, secrets: { BLUESKY_SECRET: actionSecret(root), FORM_ID: "form" } };
  const result = [];
  t.mock.method(globalThis, "fetch", async (url, init) => {
    assert.equal(url, BASE + "/binding");
    const res = await f.send("binding", "POST", init.headers, init.body);
    return new Response(res.body, { status: res.statusCode });
  });
  const api = { prompt: { render: (...args) => result.push(args) }, authentication: { setPrimaryUser: sub => result.push(sub) },
    idToken: { setCustomClaim: () => {} }, access: { deny: () => result.push("denied") } };
  await action.onExecutePostLogin(event, api);
  assert.deepEqual(result.pop(), ["form", { fields: { handle: "butterfly" }, vars: { email_status: "none" } }]);
  await f.store.links.updateOne({ _id: link._id }, { $set: { sub: primary } });
  await action.onExecutePostLogin(event, api);
  assert.equal(result.pop(), primary);
  f.state.locked = true;
  await action.onExecutePostLogin(event, api);
  assert.equal(result.pop(), "denied");
  f.state.locked = false;
  event.secrets.BLUESKY_SECRET = "wrong";
  await action.onExecutePostLogin(event, api);
  assert.equal(result.pop(), "denied");
});
