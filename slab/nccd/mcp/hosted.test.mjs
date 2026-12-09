// node --test slab/nccd/mcp/hosted.test.mjs
// The hosted server end to end, against a fake Forgejo and a fake wiki.
import { test } from "node:test";
import assert from "node:assert/strict";
import { createServer } from "node:http";
import { createHash, randomBytes } from "node:crypto";
import { mkdtempSync, readFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { start } from "./hosted.mjs";

const s256 = v => createHash("sha256").update(v).digest("base64url");
const listen = handler => new Promise(r => { const s = createServer(handler); s.listen(0, "127.0.0.1", () => r(s)); });
const port = s => s.address().port;
const form = async req => { let t = ""; for await (const c of req) t += c; return Object.fromEntries(new URLSearchParams(t)); };
const send = (res, status, body) => res.writeHead(status, { "content-type": "application/json" }).end(body === undefined ? "" : JSON.stringify(body));

// Upstream fakes: each checks the PKCE verifier against the challenge it was sent.
const seen = { forgeRefresh: 0, starred: null, challenges: {} };
const forge = await listen(async (req, res) => {
  const u = new URL(req.url, "http://x"), auth = req.headers.authorization || "";
  if (req.method === "POST" && u.pathname === "/login/oauth/access_token") {
    const b = await form(req);
    if (b.client_id !== "fid" || b.client_secret !== "fsecret") return send(res, 401, { error: "invalid_client" });
    if (b.grant_type === "authorization_code")
      return b.code === "forge-code" && s256(b.code_verifier) === seen.challenges.forge
        ? send(res, 200, { access_token: "F1", refresh_token: "FR1", expires_in: 30 }) : send(res, 400, { error: "invalid_grant" });
    if (b.grant_type === "refresh_token" && b.refresh_token === "FR1") { seen.forgeRefresh++; return send(res, 200, { access_token: "F2", refresh_token: "FR2", expires_in: 3600 }); }
    return send(res, 400, { error: "invalid_grant" });
  }
  if (!/^Bearer F[12]$/.test(auth)) return send(res, 401, { message: "no" });
  if (u.pathname === "/api/v1/user") return send(res, 200, { login: "jeffrey" });
  if (u.pathname === "/api/v1/repos/search") return send(res, 200, { data: [{ full_name: "jeffrey/nccd", html_url: "https://git/jeffrey/nccd", updated_at: new Date().toISOString(), description: "NCCd" }] });
  if (u.pathname === "/api/v1/repos/jeffrey/nccd/commits") return send(res, 200, [{ commit: { message: "a commit\nbody", committer: { date: "2026-12-08T00:00:00Z" } }, html_url: "https://git/c/1" }]);
  if (u.pathname === "/api/v1/user/starred/jeffrey/nccd") { seen.starred = req.method; return res.writeHead(204).end(); }
  send(res, 404, {});
});
const wiki = await listen(async (req, res) => {
  const u = new URL(req.url, "http://x");
  if (u.pathname === "/oauth/register") return send(res, 201, { client_id: "wid", client_secret: "wsecret" });
  if (u.pathname === "/oauth/token") {
    const b = await form(req);
    return b.client_id === "wid" && b.client_secret === "wsecret" && b.code === "wiki-code" && s256(b.code_verifier) === seen.challenges.wiki
      ? send(res, 200, { access_token: "W1", refresh_token: "WR1", expires_in: 3600 }) : send(res, 400, { error: "invalid_grant" });
  }
  if (u.pathname === "/api/documents.search" && req.headers.authorization === "Bearer W1")
    return send(res, 200, { data: [{ context: "a <b>hit</b>", document: { title: "Activity log", url: "/doc/activity-log-x", updatedAt: "2026-12-08" } }] });
  send(res, 404, {});
});

const free = await listen(() => {}); const P = port(free); free.close();
const URL_ = `http://127.0.0.1:${P}`;
const data = mkdtempSync(join(tmpdir(), "nccd-mcp-"));
const conf = { url: URL_, forge: `http://127.0.0.1:${port(forge)}`, wiki: `http://127.0.0.1:${port(wiki)}`,
  forgeId: "fid", forgeSecret: "fsecret", secret: "test-secret", data, port: P };
let server = await start(conf);

const hit = (path, opts = {}) => fetch(URL_ + path, { redirect: "manual", ...opts });
const post = (path, body, headers = {}) => hit(path, { method: "POST", body: typeof body === "string" ? body : JSON.stringify(body),
  headers: { "content-type": typeof body === "string" ? "application/x-www-form-urlencoded" : "application/json", ...headers } });
const rpc = (tok, method, params, id = 1) => post("/mcp", { jsonrpc: "2.0", id, method, params }, { authorization: "Bearer " + tok }).then(r => r.json());
const toolText = r => JSON.parse(r.result.content[0].text);
const REDIRECT = "http://127.0.0.1:9/callback";

// Register a client and walk one sign-in to the consent page.
async function begin() {
  const reg = await (await post("/register", { client_name: "Test <Client>", redirect_uris: [REDIRECT] })).json();
  const verifier = randomBytes(32).toString("base64url");
  const q = new URLSearchParams({ response_type: "code", client_id: reg.client_id, redirect_uri: REDIRECT, state: "st",
    code_challenge: s256(verifier), code_challenge_method: "S256", resource: URL_ + "/mcp" });
  const consent = await hit("/authorize?" + q);
  const html = await consent.text();
  const cookie = consent.headers.get("set-cookie").split(";")[0];
  return { reg, verifier, html, cookie, id: html.match(/name="id" value="([^"]+)"/)[1] };
}

test("metadata and the 401 that starts discovery", async () => {
  const pr = await (await hit("/.well-known/oauth-protected-resource")).json();
  assert.equal(pr.resource, URL_ + "/mcp");
  assert.deepEqual(pr.authorization_servers, [URL_]);
  const as = await (await hit("/.well-known/oauth-authorization-server")).json();
  assert.equal(as.registration_endpoint, URL_ + "/register");
  assert.deepEqual(as.code_challenge_methods_supported, ["S256"]);
  const r = await post("/mcp", { jsonrpc: "2.0", id: 1, method: "tools/list" });
  assert.equal(r.status, 401);
  assert.match(r.headers.get("www-authenticate"), /resource_metadata="http:\/\/127\.0\.0\.1:\d+\/\.well-known\/oauth-protected-resource"/);
  assert.equal((await hit("/health")).status, 200);
});

test("registration refuses unsafe return addresses", async () => {
  for (const u of ["javascript:alert(1)", "http://example.com/cb", "data:text/html,x", "https://x/cb#frag"])
    assert.equal((await post("/register", { redirect_uris: [u] })).status, 400, u);
  assert.equal((await post("/register", { redirect_uris: ["cursor://anysphere.cursor/cb"] })).status, 201);
});

test("a full sign-in, the tools, refresh and a restart", async () => {
  const { reg, verifier, html, cookie, id } = await begin();
  assert.match(html, /Test &#60;Client&#62;/, "the client name is escaped on the consent page");
  assert.match(html, /returns to <b>127\.0\.0\.1:9<\/b>/);

  // Approval needs the cookie from this browser.
  assert.equal((await post("/authorize", `id=${id}&choice=allow`)).status, 400);
  const toForge = await post("/authorize", `id=${id}&choice=allow`, { cookie });
  assert.equal(toForge.status, 302);
  const fq = new URL(toForge.headers.get("location")).searchParams;
  assert.equal(fq.get("client_id"), "fid");
  seen.challenges.forge = fq.get("code_challenge");

  const toWiki = await hit(`/callback/forge?code=forge-code&state=${fq.get("state")}`, { headers: { cookie } });
  const wq = new URL(toWiki.headers.get("location")).searchParams;
  assert.equal(wq.get("client_id"), "wid", "the server registered itself with the wiki");
  seen.challenges.wiki = wq.get("code_challenge");

  const done = await hit(`/callback/wiki?code=wiki-code&state=${wq.get("state")}`, { headers: { cookie } });
  const back = new URL(done.headers.get("location"));
  assert.equal(back.origin + back.pathname, REDIRECT);
  assert.equal(back.searchParams.get("state"), "st");
  const code = back.searchParams.get("code");

  const exchange = verifier_ => post("/token", new URLSearchParams({ grant_type: "authorization_code", code, redirect_uri: REDIRECT,
    client_id: reg.client_id, code_verifier: verifier_ }).toString());
  const tok = await (await exchange(verifier)).json();
  assert.ok(tok.access_token && tok.refresh_token);
  assert.equal((await exchange(verifier)).status, 400, "a code works once");

  const init = await rpc(tok.access_token, "initialize", { protocolVersion: "2025-06-18", capabilities: {}, clientInfo: { name: "t", version: "0" } });
  assert.equal(init.result.protocolVersion, "2025-06-18");
  const names = (await rpc(tok.access_token, "tools/list")).result.tools.map(t => t.name);
  assert.deepEqual(names, ["status", "new", "wiki_search", "forge_repos", "forge_issues", "forge_readme", "forge_set_star"]);

  // The forge token was issued for 30 s, inside the refresh minute: the first call refreshes it, once.
  const [status, status2] = await Promise.all([rpc(tok.access_token, "tools/call", { name: "status", arguments: {} }),
    rpc(tok.access_token, "tools/call", { name: "status", arguments: {} }, 2)]);
  assert.equal(toolText(status).forgejo, "jeffrey");
  assert.equal(toolText(status2).wiki, "signed in");
  assert.equal(seen.forgeRefresh, 1);

  const brief = toolText(await rpc(tok.access_token, "tools/call", { name: "new", arguments: { hours: 24 } }));
  assert.equal(brief.forgejo[0].latestCommit.subject, "a commit");
  const hits = toolText(await rpc(tok.access_token, "tools/call", { name: "wiki_search", arguments: { query: "log" } }));
  assert.equal(hits[0].context, "a hit");
  assert.ok(hits[0].url.endsWith("/doc/activity-log-x"));
  assert.deepEqual(toolText(await rpc(tok.access_token, "tools/call", { name: "forge_set_star", arguments: { repo: "jeffrey/nccd", starred: true } })),
    { repo: "jeffrey/nccd", starred: true });
  assert.equal(seen.starred, "PUT");
  assert.ok((await rpc(tok.access_token, "tools/call", { name: "forge_readme", arguments: { repo: "../etc" } })).result.isError);

  const notice = await post("/mcp", { jsonrpc: "2.0", method: "notifications/initialized" }, { authorization: "Bearer " + tok.access_token });
  assert.equal(notice.status, 202);

  // Refresh rotates: the old refresh token stops working.
  const refresh = rt => post("/token", new URLSearchParams({ grant_type: "refresh_token", refresh_token: rt, client_id: reg.client_id }).toString());
  const tok2 = await (await refresh(tok.refresh_token)).json();
  assert.ok(tok2.access_token);
  assert.equal((await refresh(tok.refresh_token)).status, 400);

  // The store is encrypted, and survives a restart.
  const raw = JSON.parse(readFileSync(join(data, "store.json"), "utf8"));
  assert.deepEqual(Object.keys(raw), ["iv", "tag", "data"]);
  const bytes = Buffer.from(raw.data, "base64").toString("latin1");
  assert.ok(!bytes.includes("jeffrey") && !bytes.includes("FR2") && !bytes.includes("sessions"), "nothing in the clear");
  server.closeAllConnections();
  await new Promise(r => server.close(r));
  server = await start(conf);
  await new Promise(r => setTimeout(r, 100)); // let fetch notice its pooled socket died with the old server
  assert.equal(toolText(await rpc(tok2.access_token, "tools/call", { name: "status", arguments: {} })).forgejo, "jeffrey");
});

test("cancel and a wrong verifier", async () => {
  const a = await begin();
  const denied = await post("/authorize", `id=${a.id}&choice=deny`, { cookie: a.cookie });
  assert.equal(new URL(denied.headers.get("location")).searchParams.get("error"), "access_denied");

  const b = await begin();
  const toForge = await post("/authorize", `id=${b.id}&choice=allow`, { cookie: b.cookie });
  const fq = new URL(toForge.headers.get("location")).searchParams;
  seen.challenges.forge = fq.get("code_challenge");
  assert.equal((await hit(`/callback/forge?code=forge-code&state=${fq.get("state")}`)).status, 400, "a callback without the cookie is refused");
  const toWiki = await hit(`/callback/forge?code=forge-code&state=${fq.get("state")}`, { headers: { cookie: b.cookie } });
  const wq = new URL(toWiki.headers.get("location")).searchParams;
  // Refusing the wiki still finishes with the forge alone.
  const done = await hit(`/callback/wiki?error=access_denied&state=${wq.get("state")}`, { headers: { cookie: b.cookie } });
  const code = new URL(done.headers.get("location")).searchParams.get("code");
  const wrong = await post("/token", new URLSearchParams({ grant_type: "authorization_code", code, redirect_uri: REDIRECT,
    client_id: b.reg.client_id, code_verifier: "x".repeat(43) }).toString());
  assert.equal(wrong.status, 400);
});

test.after(() => { server.close(); forge.close(); wiki.close(); });
