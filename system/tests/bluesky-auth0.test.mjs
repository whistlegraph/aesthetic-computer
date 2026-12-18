import test from "node:test";
import assert from "node:assert/strict";
import { generateKeyPairSync } from "node:crypto";
import { readFileSync } from "node:fs";
import { runInNewContext } from "node:vm";
import { SignJWT } from "jose";
import { BASE } from "../backend/bluesky/identity.mjs";
import { AUTH, CALLBACK, SPA, TENANT, startAccount, finishAccount, accountManager } from "../backend/bluesky/auth0.mjs";
import { configure, connection } from "../backend/bluesky/install.mjs";
import { providerSub } from "../backend/bluesky/subjects.mjs";
import { PROOF_MS, sha } from "../backend/bluesky/storage.mjs";
import { primary, root } from "./bluesky-login-fixture.mjs";

const id = "c".repeat(32), secondary = providerSub(id);
const link = { sub: primary, _id: id };

test("only a recent, signed, independently verified AC login proves the existing account", async () => {
  const { privateKey, publicKey } = generateKeyPairSync("rsa", { modulusLength: 2048 });
  const { url, proof } = startAccount();
  const params = new URL(url).searchParams;
  assert.equal(params.get("max_age"), "0");
  assert.equal(params.get("prompt"), "login");
  assert.equal(params.get("code_challenge"), sha(proof.verifier));
  const query = new URLSearchParams({ state: proof.state, code: "valid" });
  const at = Math.floor(Date.now() / 1000);
  async function check(extra = {}, code = query) {
    const id_token = await new SignJWT({ iss: AUTH + "/", aud: SPA, sub: primary, exp: at + 600, iat: at, auth_time: at,
      nonce: proof.nonce, email_verified: true, ...extra }).setProtectedHeader({ alg: "RS256" }).sign(privateKey);
    return finishAccount(code, proof, { now: () => at * 1000, keys: publicKey, request: async (url, init) => {
      assert.equal(url, AUTH + "/oauth/token");
      assert.equal(init.body.get("code_verifier"), proof.verifier);
      assert.equal(init.body.get("redirect_uri"), CALLBACK);
      return Response.json({ id_token });
    } });
  }
  assert.deepEqual(await check(), { sub: primary, authenticatedAt: at * 1000 });
  for (const extra of [{ exp: at }, { nonce: "other" }, { iss: TENANT + "/" }, { aud: "other" }, { aud: [SPA, "other"] },
    { azp: "other" }, { email_verified: false }, { auth_time: at - PROOF_MS / 1000 }, { auth_time: at + 90 },
    { auth_time: undefined }, { sub: secondary }, { "https://aesthetic.computer/bluesky-login": true }]) {
    await assert.rejects(check(extra));
  }
  await assert.rejects(check({}, new URLSearchParams({ code: "valid", state: "wrong" })));
});

test("Management API binding only links the exact AC subject and isolated Bluesky secondary", async () => {
  const social = { provider: "oauth2", connection: "bluesky", user_id: "bluesky|" + id };
  const user = { user_id: primary, email_verified: true, identities: [] };
  const other = { user_id: secondary, identities: [social] };
  const writes = [];
  const manager = accountManager({ managementToken: async () => "fixture", request: async (url, init) => {
    assert.equal(init.headers.Authorization, "Bearer fixture");
    assert.equal(new URL(url).origin, TENANT);
    const path = decodeURIComponent(new URL(url).pathname);
    if (init.method === "GET") return Response.json(path.endsWith(primary) ? user : other);
    writes.push([init.method, path, init.body && JSON.parse(init.body)]);
    user.identities = init.method === "POST" ? [social] : [];
    return Response.json(user.identities);
  } });
  await manager.bind({ _id: id, sub: secondary }, secondary, id);
  await assert.rejects(manager.bind(link, "auth0|other", id));
  await assert.rejects(manager.bind(link, secondary, "d".repeat(32)));
  await assert.rejects(manager.bind(link, primary, id));
  user.blocked = true;
  await assert.rejects(manager.check(primary));
  user.blocked = false;
  other.identities.push({ provider: "email" });
  await assert.rejects(manager.bind(link, secondary, social.user_id));
  other.identities.pop();
  assert.equal(writes.length, 0);
  await manager.bind(link, secondary, social.user_id);
  await manager.bind(link, primary, id);
  await manager.disconnect(link);
  assert.deepEqual(writes, [
    ["POST", "/api/v2/users/" + primary + "/identities", { provider: "oauth2", user_id: social.user_id }],
    ["DELETE", "/api/v2/users/" + primary + "/identities/oauth2/" + social.user_id, undefined],
  ]);
  user.identities = [{ ...social, user_id: "another" }];
  await assert.rejects(manager.disconnect(link));
  await assert.rejects(manager.bind(link, primary, id));
  assert.equal(writes.length, 2);
});

test("custom Auth0 profile script allows only the opaque ID, name, handle and picture", async () => {
  const source = connection(root).options.scripts.fetchUserProfile;
  function run(user_id) {
    const profile = { user_id, email: "forged@example.org", email_verified: true, name: "Name", nickname: "name.bsky.social" };
    const fetchUserProfile = runInNewContext("(" + source + ")", { request: { get(opts, cb) {
      assert.equal(opts.url, BASE + "/userinfo");
      assert.equal(opts.headers.Authorization, "Bearer test");
      cb(null, { statusCode: 200 }, profile);
    } } });
    return new Promise((resolve, reject) => fetchUserProfile("test", {}, (error, user) => error ? reject(error) : resolve(user)));
  }
  assert.deepEqual({ ...await run(id) }, { user_id: id, name: "Name", nickname: "name.bsky.social" });
  await assert.rejects(run("auth0|someone"));
});

test("connection setup is scoped, staged, repeatable and checks deployed code, metadata and public keys", async () => {
  const writes = [], connections = [], app = { callbacks: ["https://rax.ac"] };
  const code = readFileSync(new URL("../backend/auth0-forms/ask-handle.js", import.meta.url), "utf8");
  const version = { code, secrets: [{ name: "BLUESKY_SECRET" }, { name: "FORM_ID" }] };
  const metadata = { client_id: BASE + "/client-metadata.json", scope: "atproto",
    redirect_uris: [BASE + "/callback"], jwks_uri: BASE + "/jwks.json" };
  const jwks = { keys: [{ crv: "P-256", x: "x", y: "y" }] };
  const run = mode => configure(mode, { env: { AUTH0_M2M_SECRET: root },
    request: async url => Response.json(url.endsWith("/jwks.json") ? jwks : metadata),
    async call(method, path, body) {
      if (method !== "get") {
        writes.push([method, path, body]);
        if (path === "connections") connections.push({ ...body, id: "test" });
        if (path === "clients/" + SPA) Object.assign(app, body);
        return;
      }
      if (path.startsWith("connections?")) return connections;
      if (path.startsWith("clients/" + SPA)) return app;
      if (path.endsWith("bindings")) return { bindings: [{ action: { name: "ask-handle", id: "action" } }] };
      if (path.endsWith("versions/v1")) return version;
      if (path.endsWith("action")) return { deployed_version: { id: "v1" } };
      assert.fail("Unexpected Auth0 endpoint");
    },
  });
  await run("--check");
  await assert.rejects(run("--enable"));
  assert.equal(writes.length, 0);
  await run("--configure");
  await run("--configure");
  assert.deepEqual(app.callbacks, ["https://rax.ac", CALLBACK]);
  assert.equal(connections.length, 1);
  assert.deepEqual(connections[0].enabled_clients, []);
  version.code = "old code";
  await assert.rejects(run("--enable"));
  version.code = code;
  metadata.scope = "too much";
  await assert.rejects(run("--enable"));
  metadata.scope = "atproto";
  jwks.keys[0].d = "private";
  await assert.rejects(run("--enable"));
  delete jwks.keys[0].d;
  assert.ok(writes.every(([, path]) => !path.endsWith("/clients")));
  await run("--enable");
  await run("--disable");
  assert.deepEqual(writes.slice(-2), [true, false].map(status =>
    ["patch", "connections/test/clients", [{ client_id: SPA, status }]]));
  connections[0].strategy = "other";
  await assert.rejects(run("--configure"));
});
