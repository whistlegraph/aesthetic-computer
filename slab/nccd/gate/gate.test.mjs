// gate.test.mjs — node --test slab/nccd/gate/gate.test.mjs
import { test } from "node:test";
import assert from "node:assert/strict";
import { createServer } from "node:http";
import { mkdtempSync, readFileSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { Gate, Kept, clubEnvelope, handler, isClubGroup, mentionObjects, seal, unseal } from "./gate.mjs";
import { randomBytes } from "node:crypto";

const ME = { uuid: "me-uuid", number: "+15550000000" };
const CLUB = { id: "club=", name: "NELA Computer Club Chat", isMember: true, members: [{ uuid: "ada" }, { uuid: "me-uuid" }], groupInviteLink: "https://signal.group/#secret" };
const OTHER = { id: "family=", name: "Family", isMember: true, members: [{ uuid: "mom" }] };
const LEFT = { id: "old=", name: "Computer club (old)", isMember: false };

function fakeSignal() {
  const calls = [];
  return {
    calls,
    async call(method, params) {
      calls.push({ method, params });
      if (method === "listGroups") return [CLUB, OTHER, LEFT];
      if (method === "listContacts") return [{ uuid: "ada", name: "Ada" }, { uuid: "mom", name: "Mom" }];
      if (method === "send") return { timestamp: 1700000000500, results: [] };
      throw new Error("unknown");
    },
  };
}

function okFetch(sub) {
  let n = 0;
  const f = async () => {
    n++;
    return { ok: true, status: 200, json: async () => ({ sub }) };
  };
  f.count = () => n;
  return f;
}

async function makeGate({ sub = "auth0|jeffrey", now = () => 1700000000000 } = {}) {
  const signal = fakeSignal();
  const kept = new Kept({ keepMs: 14 * 86_400_000, now });
  const gate = new Gate({ conf: { allow: ["auth0|jeffrey"], match: ["computer club"] }, signal, me: ME, buffer: kept, fetch: okFetch(sub), now });
  await gate.refreshGroups();
  return { gate, signal, kept };
}

const groupMsg = (gid, ts, extra = {}) => ({
  method: "receive",
  params: { envelope: { sourceUuid: "ada", sourceName: "Ada", timestamp: ts, typingMessage: undefined, dataMessage: { timestamp: ts, message: "hi", groupInfo: { groupId: gid }, ...extra } } },
});

test("only member groups whose names match are the club's", () => {
  assert.equal(isClubGroup(CLUB, ["computer club"]), true);
  assert.equal(isClubGroup(OTHER, ["computer club"]), false);
  assert.equal(isClubGroup(LEFT, ["computer club"]), false);
  assert.equal(isClubGroup(OTHER, ["computer club"], ["family="]), true);
});

test("1:1 messages, other groups and typing never pass", async () => {
  const { gate, kept } = await makeGate();
  assert.equal(gate.heard({ method: "receive", params: { envelope: { sourceUuid: "mom", dataMessage: { timestamp: 1, message: "dm" } } } }), null);
  assert.equal(gate.heard(groupMsg("family=", 2)), null);
  assert.equal(gate.heard({ method: "receive", params: { envelope: { typingMessage: { groupId: "club=" } } } }), null);
  assert.equal(kept.entries.length, 0);
  assert.ok(gate.heard(groupMsg("club=", 3)));
  assert.equal(kept.entries.length, 1);
});

test("a club envelope keeps only what NCCd reads", () => {
  const env = { sourceUuid: "ada", timestamp: 5, dataMessage: { groupInfo: { groupId: "club=" } }, receiptMessage: { x: 1 }, sourceNumber: "+1" };
  const out = clubEnvelope(env, new Map([["club=", CLUB]]));
  assert.deepEqual(Object.keys(out).sort(), ["dataMessage", "sourceNumber", "sourceUuid", "timestamp"]);
});

test("listGroups shows only the club's groups, without their invite links", async () => {
  const { gate } = await makeGate();
  const r = await gate.rpc({ id: "1", method: "listGroups" });
  assert.deepEqual(r.result.map((g) => g.id), ["club="]);
  assert.equal(r.result[0].groupInviteLink, undefined);
});

test("listContacts shows only the club's members", async () => {
  const { gate } = await makeGate();
  const r = await gate.rpc({ id: "1", method: "listContacts" });
  assert.deepEqual(r.result.map((c) => c.uuid), ["ada"]);
});

test("send goes only to a club group, with only its words and mentions", async () => {
  const { gate, signal, kept } = await makeGate();
  const no = await gate.rpc({ id: "1", method: "send", params: { groupId: "family=", message: "x" } });
  assert.match(no.error.message, /not one of the club's/);
  const no2 = await gate.rpc({ id: "2", method: "send", params: { recipient: ["+1555"], message: "x" } });
  assert.ok(no2.error);
  const ok = await gate.rpc({ id: "3", method: "send", params: { groupId: "club=", message: "hello @Ada", mention: ["6:4:ada"], attachments: ["/etc/passwd"], recipient: ["+1"] } });
  assert.equal(ok.result.timestamp, 1700000000500);
  const sent = signal.calls.filter((c) => c.method === "send");
  assert.equal(sent.length, 1);
  assert.deepEqual(sent[0].params, { groupId: "club=", message: "hello @Ada", mention: ["6:4:ada"] });
  // the other windows get the account's own message from the buffer
  const back = JSON.parse(kept.entries.at(-1).line).params.envelope;
  assert.equal(back.sourceUuid, "me-uuid");
  assert.deepEqual(back.syncMessage.sentMessage.mentions, [{ start: 6, length: 4, uuid: "ada" }]);
});

test("unlink and unknown methods are refused", async () => {
  const { gate } = await makeGate();
  assert.ok((await gate.rpc({ id: "1", method: "unlink" })).error);
  assert.ok((await gate.rpc({ id: "2", method: "updateAccount" })).error);
  assert.ok((await gate.rpc({ id: "3", method: "listIdentities" })).error);
});

test("disappearing messages leave the buffer when they disappear", async () => {
  let t = 1700000000000;
  const { gate, kept } = await makeGate({ now: () => t });
  gate.heard(groupMsg("club=", t, { expiresInSeconds: 60 }));
  gate.heard(groupMsg("club=", t + 1));
  assert.equal(kept.after(0).length, 2);
  t += 61_000;
  assert.equal(kept.after(0).length, 1);
  kept.prune();
  assert.equal(kept.entries.length, 1);
});

test("a message deleted for everyone leaves the buffer", async () => {
  const { gate, kept } = await makeGate();
  gate.heard(groupMsg("club=", 100));
  gate.heard(groupMsg("club=", 101, { message: undefined, remoteDelete: { timestamp: 100 } }));
  const left = kept.entries.map((e) => JSON.parse(e.line).params.envelope.dataMessage);
  assert.equal(left.length, 1);
  assert.equal(left[0].remoteDelete.timestamp, 100);
});

test("the buffer on disk is sealed and comes back", () => {
  const dir = mkdtempSync(join(tmpdir(), "gate-"));
  try {
    const a = new Kept({ dir, keepMs: 86_400_000 });
    a.add({ method: "receive", params: { envelope: { sourceUuid: "ada", timestamp: Date.now(), dataMessage: { timestamp: Date.now(), message: "secret words", groupInfo: { groupId: "club=" }, attachments: [{ id: "pic.jpg" }] } } } });
    assert.doesNotMatch(readFileSync(join(dir, "buffer.jsonl"), "utf8"), /secret words/);
    const b = new Kept({ dir, keepMs: 86_400_000 });
    assert.equal(b.entries.length, 1);
    assert.equal(b.seq, 1);
    assert.ok(b.files.has("pic.jpg"));
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
  const key = randomBytes(32);
  assert.equal(unseal(key, seal(key, "x")), "x");
  assert.equal(unseal(randomBytes(32), seal(key, "x")), null);
});

test("a waiting window wakes when a club message comes", async () => {
  const { gate } = await makeGate();
  const waiting = gate.events(0, 5000);
  setTimeout(() => gate.heard(groupMsg("club=", 7)), 20);
  const out = await waiting;
  assert.equal(out.events.length, 1);
  assert.equal(out.seq, 1);
  const none = await gate.events(1, 30);
  assert.deepEqual(none, { seq: 1, events: [] });
});

test("mentions", () => {
  assert.deepEqual(mentionObjects(["0:3:a-b", "bad", "1:x:c"]), [{ start: 0, length: 3, uuid: "a-b" }]);
});

test("HTTP: no token, the wrong person, and the right one", async () => {
  for (const [sub, header, status] of [
    ["auth0|jeffrey", undefined, 401],
    ["auth0|someone", "Bearer t1", 401],
    ["auth0|jeffrey", "Bearer t2", 200],
  ]) {
    const { gate } = await makeGate({ sub });
    const server = createServer(handler(gate, { attachments: tmpdir() }));
    await new Promise((r) => server.listen(0, "127.0.0.1", r));
    const { port } = server.address();
    const r = await fetch(`http://127.0.0.1:${port}/hello`, { headers: header ? { authorization: header } : {} });
    assert.equal(r.status, status);
    if (status === 200) {
      assert.deepEqual(await r.json(), { uuid: "me-uuid", number: "+15550000000", version: "nccd-gate 1", nela: false });
      assert.equal((await fetch(`http://127.0.0.1:${port}/nela`, { headers: { authorization: header } })).status, 404);
      const f = await fetch(`http://127.0.0.1:${port}/attachment/..%2Fetc%2Fpasswd`, { headers: { authorization: header } });
      assert.equal(f.status, 404);
      const g = await fetch(`http://127.0.0.1:${port}/attachment/not-a-club-file`, { headers: { authorization: header } });
      assert.equal(g.status, 404);
    }
    server.close();
  }
});

test("a login is asked of aesthetic.computer once, then kept", async () => {
  const { gate } = await makeGate();
  assert.equal(await gate.allowed("Bearer same"), true);
  assert.equal(await gate.allowed("Bearer same"), true);
  assert.equal(gate.fetch.count(), 1);
  assert.equal(await gate.allowed("Basic x"), false);
});

// ─── signal-cli.mjs: other tools' signal-cli calls, through the daemon ──────
import { contactLine, parse, sendParams } from "./signal-cli.mjs";

test("the stand-in signal-cli reads the calls dm makes, and nothing else", () => {
  assert.equal(parse(["listAccounts"]).command, "listAccounts");
  assert.deepEqual(parse(["-a", "+1555", "--output=json", "listGroups"]), { json: true, recipients: [], attachments: [], command: "listGroups" });
  const s = parse(["-a", "+1555", "send", "-m", "hi", "--group-id", "g=", "--attachment", "/tmp/a.png", "/tmp/b.pdf"]);
  assert.deepEqual(sendParams(s), { message: "hi", groupId: "g=", attachments: ["/tmp/a.png", "/tmp/b.pdf"] });
  assert.equal(sendParams(parse(["send", "-g", "g=", "--attachment", "x/y.png"])).attachments[0], join(process.cwd(), "x/y.png"));
  const d = parse(["-a", "+1555", "send", "-m", "yo", "--edit-timestamp", "1700000000000", "abcd-uuid"]);
  assert.deepEqual(sendParams(d), { message: "yo", editTimestamp: 1700000000000, recipient: ["abcd-uuid"] });
  for (const bad of [["updateAccount"], ["-a", "+1", "unregister"], ["-a", "+1", "send", "--note-to-self", "-m", "x"], ["removeDevice", "-d", "3"], []]) {
    assert.throws(() => parse(bad));
  }
  assert.throws(() => sendParams(parse(["send", "-m", "nobody"])));
});

test("a contact prints as signal-cli prints it", () => {
  const line = contactLine({ number: "+1555", uuid: "0000-aci", name: "Ada L", profile: { givenName: "Ada", familyName: "Lovelace" }, username: "ada.01" });
  assert.equal(line, "Number: +1555 ACI: 0000-aci Name: Ada L Profile name: Ada Lovelace Username: ada.01");
  assert.match(line, /ACI:\s*([0-9a-f-]+)/);
});

// ─── nela.mjs: the owner's club login ───────────────────────────────────────
import { Jar, Nela, answer, parseCookie, signIn } from "./nela.mjs";

// A club with a wiki (Outline), Authentik and a forge (Forgejo), as far as a login walks.
function fakeClub({ stages = ["ak-stage-identification"], password = "pw" } = {}) {
  const seen = [];
  let stage = 0;
  let signedIn = false;
  const res = (status, { location, cookies = [], json } = {}) => ({
    status,
    ok: status >= 200 && status < 300,
    headers: { get: (h) => (h === "location" ? location ?? null : null), getSetCookie: () => cookies },
    json: async () => json,
    arrayBuffer: async () => new ArrayBuffer(0),
  });
  const f = async (url, init = {}) => {
    const u = new URL(url);
    const cookie = init.headers?.cookie || "";
    seen.push(`${init.method || "GET"} ${u.hostname}${u.pathname}`);
    if (u.hostname === "wiki.club" && u.pathname === "/auth/oidc") return res(302, { location: "https://auth.club/application/o/authorize/?client_id=wiki", cookies: ["state=s; Path=/; HttpOnly"] });
    if (u.hostname === "git.club" && u.pathname === "/user/oauth2/authentik") return res(302, { location: "https://auth.club/application/o/authorize/?client_id=git", cookies: ["i_like_gitea=g1; Path=/; HttpOnly"] });
    if (u.hostname === "auth.club" && u.pathname === "/application/o/authorize/") {
      const back = u.searchParams.get("client_id") === "wiki" ? "https://wiki.club/auth/oidc.callback?code=c" : "https://git.club/user/oauth2/authentik/callback?code=c";
      if (cookie.includes("authentik_session=ok")) return res(302, { location: back });
      return res(302, { location: `/if/flow/default-authentication-flow/?next=${encodeURIComponent(u.pathname + u.search)}`, cookies: ["authentik_csrf=x; Path=/; Secure"] });
    }
    if (u.hostname === "auth.club" && u.pathname.startsWith("/api/v3/flows/executor/")) {
      if (init.method === "POST") {
        const body = JSON.parse(init.body);
        assert.equal(init.headers["x-authentik-csrf"], "x");
        if (body.component === "ak-stage-identification") assert.equal(body.uid_field, "jeffrey");
        if ("password" in body && body.password !== password) return res(200, { json: { component: "ak-stage-password", response_errors: { password: [{ string: "Invalid password" }] } } });
        stage++;
        return res(302, { location: u.pathname + u.search });
      }
      if (stage < stages.length) return res(200, { json: { component: stages[stage], password_fields: true } });
      signedIn = true;
      return res(200, { json: { component: "xak-flow-redirect", to: "/application/o/authorize/?client_id=wiki" }, cookies: [] });
    }
    if (u.hostname === "wiki.club" && u.pathname === "/auth/oidc.callback") return res(302, { location: "/home", cookies: ["accessToken=w1; Path=/; Expires=Wed, 01 Jan 2099 00:00:00 GMT; Secure", "state=; Path=/; Expires=Thu, 01 Jan 1970 00:00:00 GMT"] });
    if (u.hostname === "git.club" && u.pathname === "/user/oauth2/authentik/callback") return res(302, { location: "/" });
    if (u.pathname === "/home" || (u.hostname === "git.club" && u.pathname === "/")) return res(200);
    return res(404);
  };
  // Authentik's session cookie appears once the flow is through.
  const withSession = async (url, init) => {
    const r = await f(url, init);
    if (signedIn && new URL(url).hostname === "auth.club" && !r.headers.getSetCookie().length) {
      const cookies = ["authentik_session=ok; Path=/; Expires=Wed, 01 Jan 2099 00:00:00 GMT; Secure; HttpOnly"];
      return { ...r, headers: { ...r.headers, getSetCookie: () => cookies } };
    }
    return r;
  };
  withSession.seen = seen;
  return withSession;
}

const club = { wiki: "https://wiki.club", forge: "https://git.club" };

test("the gate signs the owner in to the wiki and the forge, and hands back only their cookies", async () => {
  const fetchImpl = fakeClub();
  const r = await signIn({ user: "jeffrey", password: "pw", fetchImpl, ...club });
  assert.deepEqual(r.hosts.sort(), ["auth.club", "git.club", "wiki.club"]);
  const names = r.cookies.map((c) => `${c.domain}:${c.name}`).sort();
  assert.ok(names.includes("wiki.club:accessToken"));
  assert.ok(names.includes("auth.club:authentik_session"));
  assert.ok(names.includes("git.club:i_like_gitea"));
  assert.ok(!names.includes("wiki.club:state"), "an expired cookie is dropped");
  assert.equal(fetchImpl.seen.filter((l) => l.startsWith("POST")).length, 1, "the password is given once: the forge rides Authentik's session");
});

test("a wrong password, or a stage the gate cannot answer, stops the login", async () => {
  await assert.rejects(signIn({ user: "jeffrey", password: "nope", fetchImpl: fakeClub(), ...club }), /Invalid password/);
  await assert.rejects(
    signIn({ user: "jeffrey", password: "pw", fetchImpl: fakeClub({ stages: ["ak-stage-identification", "ak-stage-authenticator-validate"] }), ...club }),
    /ak-stage-authenticator-validate/,
  );
  assert.equal(answer({ component: "ak-stage-captcha" }, { user: "u", password: "p" }), null);
});

test("the club login is kept, and renewed only when it is old or refused", async () => {
  let t = 1_000_000;
  let signs = 0;
  const nela = new Nela({ login: { user: "u", password: "p" }, now: () => t, signIn: async () => (signs++, { cookies: [{ name: "accessToken", expires: 4_000_000_000 }], hosts: ["wiki.club"] }) });
  await Promise.all([nela.session(), nela.session()]);
  assert.equal(signs, 1, "one sign-in at a time");
  await nela.session({ fresh: true });
  assert.equal(signs, 1, "a refusal within 10 minutes of signing in does not sign in again");
  t += 11 * 60_000;
  await nela.session({ fresh: true });
  assert.equal(signs, 2);
  t += 13 * 3600_000;
  await nela.session();
  assert.equal(signs, 3);
});

test("HTTP: /nela gives the club login only to the owner", async () => {
  const { gate } = await makeGate();
  const nela = { session: async () => ({ cookies: [{ name: "accessToken", value: "w1", domain: "wiki.club" }], hosts: ["wiki.club"] }) };
  const server = createServer(handler(gate, { attachments: tmpdir(), nela }));
  await new Promise((r) => server.listen(0, "127.0.0.1", r));
  const { port } = server.address();
  assert.equal((await fetch(`http://127.0.0.1:${port}/nela`)).status, 401);
  const r = await fetch(`http://127.0.0.1:${port}/nela`, { headers: { authorization: "Bearer t" } });
  assert.equal(r.status, 200);
  assert.equal((await r.json()).cookies[0].value, "w1");
  assert.equal((await (await fetch(`http://127.0.0.1:${port}/hello`, { headers: { authorization: "Bearer t" } })).json()).nela, true);
  server.close();
});

test("cookies parse as a browser reads them", () => {
  const c = parseCookie("authentik_session=abc; Domain=.club; Path=/; Max-Age=60; Secure; HttpOnly; SameSite=Lax", new URL("https://auth.club/x"));
  assert.equal(c.domain, "club");
  assert.equal(c.hostOnly, false);
  assert.equal(c.secure && c.httpOnly, true);
  const jar = new Jar();
  jar.take("https://auth.club/", { headers: { getSetCookie: () => ["a=1; Path=/", "b=2; Path=/api"] } });
  assert.equal(jar.header("https://auth.club/"), "a=1");
  assert.equal(jar.header("https://auth.club/api/v3"), "a=1; b=2");
  assert.equal(jar.header("https://other.club/"), "");
});
