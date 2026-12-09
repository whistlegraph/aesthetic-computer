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
      assert.deepEqual(await r.json(), { uuid: "me-uuid", number: "+15550000000", version: "nccd-gate 1" });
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
