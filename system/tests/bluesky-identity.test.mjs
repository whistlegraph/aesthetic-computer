import test from "node:test";
import assert from "node:assert/strict";
import { generateKeyPairSync, randomUUID } from "node:crypto";
import { BASE, allowedURL, createIdentity, guardedFetch, normalizeHandle, publicProfile, suggestedHandle } from "../backend/bluesky/identity.mjs";
import { sha } from "../backend/bluesky/storage.mjs";
import { did, profile } from "./bluesky-login-fixture.mjs";

const privateKey = generateKeyPairSync("ec", { namedCurve: "P-256" }).privateKey
  .export({ type: "pkcs8", format: "der" }).toString("base64");
const pds = "https://example.us-west.host.bsky.network";
const issuer = "https://bsky.social";

// Run the real AT client through discovery, PAR and callback across two
// processes' worth of state. Every HTTP response comes from this fixture.
async function provider(options = {}) {
  const calls = [];
  const request = async (input, init) => {
    const r = new Request(input, init);
    const { origin, pathname, searchParams } = new URL(r.url);
    const body = new URLSearchParams(await r.text());
    calls.push({ origin, pathname, searchParams, body, dpop: r.headers.get("DPoP") });
    if (!allowedURL(r.url)) throw Error("Unsupported host");
    if (pathname.endsWith("resolveHandle")) return Response.json({ did: options.resolved || did });
    if (origin === "https://plc.directory") {
      const id = decodeURIComponent(pathname.slice(1));
      return Response.json({ id, alsoKnownAs: ["at://" + (options.handle || profile.handle)],
        service: [{ id: "#atproto_pds", type: "AtprotoPersonalDataServer", serviceEndpoint: pds }] });
    }
    if (pathname.endsWith("oauth-protected-resource")) return origin === pds
      ? Response.json({ resource: pds, authorization_servers: [issuer] }) : new Response(null, { status: 404 });
    if (pathname.endsWith("oauth-authorization-server")) return Response.json({
      issuer, authorization_endpoint: issuer + "/oauth/authorize", token_endpoint: issuer + "/oauth/token",
      revocation_endpoint: issuer + "/oauth/revoke", pushed_authorization_request_endpoint: issuer + "/oauth/par",
      request_uri_parameter_supported: true, require_pushed_authorization_requests: true,
      authorization_response_iss_parameter_supported: true, grant_types_supported: ["authorization_code", "refresh_token"],
      code_challenge_methods_supported: ["S256"], response_types_supported: ["code"], response_modes_supported: ["query"],
      subject_types_supported: ["public"], token_endpoint_auth_methods_supported: ["none", "private_key_jwt"],
      token_endpoint_auth_signing_alg_values_supported: ["ES256"], dpop_signing_alg_values_supported: ["ES256"],
      client_id_metadata_document_supported: true, scopes_supported: ["atproto"],
    });
    if (pathname === "/oauth/par") return Response.json({
      request_uri: "urn:ietf:params:oauth:request_uri:sample", expires_in: 90,
    }, { status: 201 });
    if (pathname === "/oauth/token") return Response.json({
      access_token: "mock-access", token_type: "DPoP", expires_in: 300, scope: "atproto", sub: options.subject || did,
    });
    if (pathname === "/oauth/revoke") return new Response(null, { status: 200 });
    if (pathname.endsWith("getProfile")) return Response.json({ ...profile, email: "other@example.test", email_verified: true });
    throw Error("Unexpected endpoint " + pathname);
  };
  const client = await createIdentity(privateKey, request);
  async function finish(start, overrides) {
    const params = new URLSearchParams({ state: start.pending.key, code: "approved", iss: issuer, ...overrides });
    return (await createIdentity(privateKey, request)).finish(params, JSON.parse(JSON.stringify(start.pending)), "app-state");
  }
  return { client, calls, finish };
}

test("AT OAuth uses identity scope, PKCE, DPoP and a public signing key, then discards the session", async () => {
  const { client, calls, finish } = await provider();
  const md = client.clientMetadata;
  assert.equal(md.scope, "atproto");
  assert.deepEqual(md.redirect_uris, [BASE + "/callback"]);
  assert.equal(md.token_endpoint_auth_method, "private_key_jwt");
  assert.equal(md.jwks_uri, BASE + "/jwks.json");
  assert.ok(client.jwks.keys[0].x && !client.jwks.keys[0].d);
  const start = await client.start(profile.handle, "app-state");
  assert.equal(start.pending.did, did);
  assert.equal(new URL(start.url).origin, issuer);
  const par = calls.find(c => c.pathname === "/oauth/par");
  assert.equal(par.body.get("scope"), "atproto");
  assert.equal(par.body.get("state"), start.pending.key);
  assert.equal(par.body.get("code_challenge_method"), "S256");
  assert.ok(par.dpop && par.body.get("client_assertion"));
  assert.deepEqual(await finish(start), profile);
  const token = calls.find(c => c.pathname === "/oauth/token");
  assert.ok(token.dpop && token.body.get("client_assertion"));
  assert.equal(sha(token.body.get("code_verifier")), par.body.get("code_challenge"));
  assert.ok(calls.some(c => c.pathname === "/oauth/revoke"));
});

test("blank input asks Bluesky to choose the account and a custom domain resolves to its verified DID", async () => {
  for (const handle of [null, "example.org"]) {
    const { client, finish } = await provider({ handle });
    const start = await client.start(handle, "app-state");
    assert.equal((await finish(start)).handle, handle || profile.handle);
  }
});

test("AT proof refuses issuer, state, DID and handle substitution", async () => {
  const f = await provider();
  const start = await f.client.start(profile.handle, "app-state");
  await assert.rejects(f.finish(start, { iss: "https://other.example" }));
  await assert.rejects(f.finish(start, { state: "unexpected" }));
  const other = await provider({ subject: "did:plc:bcdefghijklmnopqrstuvwxy" });
  await assert.rejects(other.finish(await other.client.start(profile.handle, "app-state")));
  const badDomain = await provider({ handle: "example.org" });
  await assert.rejects(badDomain.client.start(profile.handle, "app-state"));
});

test("handles stay separate from AC suggestions, URLs and arbitrary servers", () => {
  assert.equal(normalizeHandle("  @ButterFly.BSKY.SOCIAL "), profile.handle);
  for (const input of [null, "", "handle.invalid", "no-domain", ".dot", "a..b", "-a.test", "https://example.org",
    "example.org/path", "127.0.0.1", "@@a.b", "foo.bar:80", "a".repeat(64) + ".test"]) assert.equal(normalizeHandle(input), null);
  assert.equal(suggestedHandle("a-b.example.org"), "a_b");
  assert.equal(suggestedHandle("art.example.org"), "");
  assert.equal(suggestedHandle("abcdefghijklmnopqrstuv.bsky.social"), "abcdefghijklmnop");
  for (const url of ["https://127.0.0.1", "https://example.org", "https://bsky.social:123", "https://bsky.social.evil.test",
    "http://bsky.social", "https://a:b@bsky.social", "https://evilhost.bsky.network"]) assert.equal(allowedURL(url), false);
});

test("only the verified DID's public name and matching CDN avatar can cross into AC", async () => {
  const base = { did, handle: profile.handle };
  const get = body => publicProfile(did, profile.handle, async () => Response.json(body));
  assert.deepEqual(await get({ ...profile, did: "did:plc:other" }), base);
  assert.deepEqual(await get({ ...profile, avatar: "https://evil.test/img", displayName: " \nA\u202eB " }),
    { ...base, displayName: "AB" });
  assert.deepEqual(await publicProfile(did, profile.handle, async () => { throw Error(); }), base);
});

test("discovery refuses unknown hosts, redirects and oversized chunked responses", async t => {
  let calls = 0;
  t.mock.method(globalThis, "fetch", async (request, init) => {
    calls++;
    assert.equal(init.redirect, "error");
    return new Response(new Uint8Array(512 * 1024 + 1));
  });
  await assert.rejects(guardedFetch("https://profile.example.org"), /Unsupported/);
  assert.equal(calls, 0);
  const response = await guardedFetch(issuer);
  await assert.rejects(response.arrayBuffer(), /too large/);
});

test("the Lith handler is off by default and refuses other hosts before any database connection", async t => {
  const { handler } = await import("../netlify/functions/bluesky-login.mjs");
  const env = { ...process.env };
  t.after(() => { process.env = env; });
  delete process.env.AC_BLUESKY_LOGIN;
  const request = path => handler({ path: "/api/bluesky-login/" + path, httpMethod: "GET", headers: { host: "aesthetic.computer" } });
  assert.equal(JSON.parse((await request("status")).body).enabled, false);
  assert.equal((await request("authorize")).statusCode, 404);
  assert.match((await request("manage")).body, /Return to AC/);
  process.env.AC_BLUESKY_LOGIN = "1";
  assert.equal((await handler({ path: "/api/bluesky-login/manage", httpMethod: "GET", headers: { host: "other.example" } })).statusCode, 404);
  delete process.env.AC_BLUESKY_PRIVATE_KEY;
  assert.equal((await request("status")).statusCode, 503);
});

test("staged production handler publishes only public keys and indexes temporary and durable data separately",
  { skip: !process.env.AC_BLUESKY_TEST_PORT }, async t => {
    const port = process.env.AC_BLUESKY_TEST_PORT;
    assert.match(port, /^\d{1,5}$/);
    const env = { ...process.env };
    Object.assign(process.env, { AC_BLUESKY_LOGIN: "preview", AC_BLUESKY_PRIVATE_KEY: privateKey,
      MONGODB_CONNECTION_STRING: "mongodb://127.0.0.1:" + port, MONGODB_NAME: "bluesky_preview_" + randomUUID().replaceAll("-", ""),
      AUTH0_M2M_SECRET: "fixture" });
    const { handler } = await import("../netlify/functions/bluesky-login.mjs");
    const { connect, closePool } = await import("../backend/database.mjs");
    const { db } = await connect();
    t.after(async () => {
      try { await db.dropDatabase(); } finally { await closePool(); process.env = env; }
    });
    const get = async path => {
      const response = await handler({ path: "/api/bluesky-login/" + path, httpMethod: "GET", headers: { host: "aesthetic.computer" } });
      assert.equal(response.statusCode, 200);
      return JSON.parse(response.body);
    };
    assert.equal((await get("status")).enabled, false);
    assert.equal((await get("client-metadata.json")).scope, "atproto");
    const { keys } = await get("jwks.json");
    assert.ok(keys[0].x && !keys[0].d);
    process.env.AC_BLUESKY_LOGIN = "1";
    assert.equal((await get("status")).enabled, true);
    const indexes = await db.collection("bluesky-logins").indexes();
    for (const field of ["sub", "did"]) assert.ok(indexes.some(i => i.key[field] === 1 && i.unique));
    assert.ok((await db.collection("bluesky-login-state").indexes()).some(i => i.key.expiresAt && i.expireAfterSeconds === 0));
  });
