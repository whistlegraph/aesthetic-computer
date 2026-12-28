import test from "node:test";
import assert from "node:assert/strict";
import { once } from "node:events";
import { Access, inviteSeconds, sessionSeconds } from "./access.mjs";
import { previewPage } from "./bar.mjs";
import { gateway, admin } from "./gateway.mjs";
import { invitationDraft } from "./email.mjs";

const host = "staging.example.org",
  name = "example.org",
  origin = "https://" + host;
const token = (pass) => new URL(pass.link).hash.slice(1);

test("the private draft names the right host and carries one intact link, with no preset recipient", (t) => {
  const now = Date.UTC(2026, 0, 3, 16, 28, 10);
  const db = new Access(":memory:", host, () => Math.floor(now / 1000));
  t.after(() => db.close());
  const pass = db.issue();
  const result = invitationDraft(host, name, pass, now);
  assert.deepEqual(Object.keys(result), ["from_account", "subject", "body"]);
  assert.equal(result.subject, "example.org · private preview");
  assert.equal(result.body.split(pass.link).length, 2);
  assert.match(result.body, /january 4 at 11:28 am et/);
  assert.equal(db.status()[0].status, "unused");
  assert.throws(() => invitationDraft("staging.other.org", name, pass, now));
  assert.throws(() => invitationDraft(host, name, { ...pass, link: pass.link + "?track" }, now));
  assert.throws(() => invitationDraft(host, name, pass, pass.expires * 1000));
});

test("a pass belongs to its preview and can be claimed only once", (t) => {
  let now = 1000;
  const db = new Access(":memory:", host, () => now);
  t.after(() => db.close());
  const pass = db.issue("/assets/#artwork");
  assert.equal(pass.expires, now + inviteSeconds);
  assert.equal(db.status()[0].status, "unused");
  assert.equal(db.session(token(pass)), null);
  assert.equal(db.claim(""), null);
  assert.equal(db.claim(["abc"]), null);
  const row = db.db.prepare("SELECT * FROM passes").get();
  assert.ok(!JSON.stringify(row).includes(token(pass)));
  const ok = db.claim(token(pass));
  assert.equal(db.claim(token(pass)), null);
  assert.equal(db.session(ok.secret), "/assets/#artwork");
  assert.equal(db.status()[0].status, "active");
  assert.ok(!JSON.stringify(db.db.prepare("SELECT * FROM passes").get()).includes(ok.secret));
  assert.equal(db.revoke(pass.id), true);
  assert.equal(db.session(ok.secret), null);
  const unused = db.issue();
  assert.equal(db.revoke(unused.id), true);
  assert.equal(db.claim(token(unused)), null);
  const fresh = db.claim(token(db.issue()));
  const next = db.issue();
  now += inviteSeconds;
  assert.equal(db.claim(token(next)), null);
  assert.equal(db.session(fresh.secret), "/");
  now += sessionSeconds - inviteSeconds;
  assert.equal(db.session(fresh.secret), null);
  assert.equal(db.status().length, 0);
});

test("only same-host destinations and valid preview names are accepted", (t) => {
  const access = new Access(":memory:", host);
  t.after(() => access.close());
  for (const value of [
    "//elsewhere.test",
    "https://elsewhere.test",
    "/../file",
    "/_preview/open",
    "/a?token=private",
    "/foo/./../bar",
  ]) {
    assert.throws(() => access.issue(value));
  }
  const html = "<html><head></head><body><main>Artwork</main></body></html>";
  assert.throws(() => previewPage(html, "invalid host"));
  const decorated = previewPage(html, name);
  assert.match(decorated, /You are previewing <b>example\.org<\/b>/);
  assert.ok(decorated.indexOf("ac-preview") < decorated.indexOf("<main>"));
  assert.doesNotMatch(decorated, /controls.js/);
  assert.match(previewPage(html, name, { invites: true }), /controls.js/);
  assert.throws(() => previewPage(decorated, name));
});

async function listen(t, server) {
  server.listen(0, "127.0.0.1");
  await once(server, "listening");
  t.after(() => {
    server.closeAllConnections();
    server.close();
  });
  return server.address().port;
}

import { request } from "node:http";
function call(port, path, { method = "GET", cookie = "", data, source = origin, hostname = host } = {}) {
  return new Promise((resolve, reject) => {
    const req = request(
      {
        hostname: "127.0.0.1",
        port,
        path,
        method,
        headers: {
          Host: hostname,
          Origin: source,
          Cookie: cookie,
          "Content-Type": "application/json",
        },
      },
      (res) => {
        let body = "";
        res.setEncoding("utf8");
        res.on("data", (text) => (body += text));
        res.on("end", () => resolve({ status: res.statusCode, headers: res.headers, body }));
      },
    );
    req.on("error", reject);
    req.end(data === undefined ? "" : JSON.stringify(data));
  });
}
test("viewing an invitation never spends it, only one exchange wins, logout ends access", async (t) => {
  const db = new Access(":memory:", host);
  t.after(() => db.close());
  const port = await listen(t, gateway(db, name));
  const invite = db.issue("/play");
  const data = { token: token(invite) },
    post = { data, method: "POST" };
  for (const method of ["GET", "HEAD", "GET"]) {
    const result = await call(port, "/_preview/open", { method });
    assert.equal(result.status, 200);
    assert.match(result.headers["cache-control"], /no-store/);
    assert.ok(!result.body.includes(data.token));
    assert.equal(result.headers["set-cookie"], undefined);
  }
  assert.equal(
    (await call(port, "/_preview/redeem", { ...post, source: "https://another.example.org" })).status,
    403,
  );
  assert.equal(
    (await call(port, "/_preview/redeem", { ...post, hostname: "another.example.org" })).status,
    421,
  );
  assert.equal((await call(port, "/check")).status, 401);
  assert.equal((await call(port, "/_preview/admin", post)).status, 404);
  assert.equal(db.status()[0].status, "unused");
  const results = await Promise.all(Array.from({ length: 4 }, () => call(port, "/_preview/redeem", post)));
  assert.deepEqual(results.map((r) => r.status).sort(), [200, 403, 403, 403]);
  const accepted = results.find((r) => r.status === 200);
  const set = accepted.headers["set-cookie"][0];
  const cookie = set.split(";")[0];
  assert.match(set, /^__Host-ac-preview=.+; Secure; HttpOnly; SameSite=Lax; Path=\/; Max-Age=604800$/);
  assert.deepEqual(JSON.parse(accepted.body), { destination: "/play" });
  assert.equal((await call(port, "/check", { cookie })).status, 204);
  assert.equal((await call(port, "/check", { cookie: cookie + "; " + cookie })).status, 401);
  assert.equal((await call(port, "/_preview/logout", { ...post, cookie })).status, 204);
  assert.equal((await call(port, "/check", { cookie })).status, 401);
  assert.equal(db.status().length, 0);
});

test("the operator interface is separate from the public listener", async (t) => {
  const db = new Access(":memory:", host);
  t.after(() => db.close());
  const port = await listen(t, admin(db)),
    web = await listen(t, gateway(db, name));
  const owner = (action, opts = {}) => ({
    hostname: "owner.local",
    method: "POST",
    data: { action, origin, ...opts },
  });
  assert.equal((await call(web, "/", owner("issue"))).status, 421);
  assert.equal((await call(port, "/", owner("issue", { origin: "https://other.example.org" }))).status, 421);
  const pass = JSON.parse((await call(port, "/", owner("issue"))).body);
  assert.equal(new URL(pass.link).origin, origin);
  const listed = await call(port, "/", owner("status"));
  assert.ok(!listed.body.includes(token(pass)));
  assert.equal(JSON.parse(listed.body)[0].id, pass.id);
  const removed = await call(port, "/", owner("revoke", { id: pass.id }));
  assert.equal(JSON.parse(removed.body).revoked, true);
  assert.equal(db.claim(token(pass)), null);
});
