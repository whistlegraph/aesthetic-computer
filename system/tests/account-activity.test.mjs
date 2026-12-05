import test from "node:test";
import assert from "node:assert/strict";
import { randomUUID } from "node:crypto";
import { createAccountActivityHandler } from "../backend/account-activity-handler.mjs";
import { startAccountActivity } from "../public/aesthetic.computer/lib/account-activity.mjs";
import { visitReferrer } from "../public/aesthetic.computer/lib/visit-model.mjs";
import { activityPiece, validateAccountActivity, SOTCE_ACTIONS } from "../public/aesthetic.computer/lib/account-activity-model.mjs";
import { laklokAction } from "../public/aesthetic.computer/lib/laklok-activity.mjs";

const snapshot = () => ({ version: 1, id: randomUUID(), session: randomUUID(), sequence: 1, piece: "notepat", action: "note_played", automated: false, referrerHost: "example.org" });
test("referral reporting keeps only public site names", () => {
  assert.equal(visitReferrer("https://www.example.org/private?q=secret#fragment"), "example.org");
  for (const ref of [null,"","file:///secret","https://user:password@example.org/path","http://127.0.0.1/a","http://host.local/a","http://[::1]/a"])
    assert.equal(visitReferrer(ref), null, ref);
  assert.equal(activityPiece("aesthetic.computer/disks/notepat"), "notepat");
  assert.equal(activityPiece("aesthetic.computer/disks/chat"), null);
  assert.equal(activityPiece("private-inline-source"), "published-or-code");
  assert.equal(validateAccountActivity({ ...snapshot(), piece: "mail" }, "https://aesthetic.computer"), null);
  assert.equal(validateAccountActivity(snapshot(), "https://false.work"), null);
});

test("account recording requires verified auth and cannot be attributed by client-supplied user or handle", async () => {
  const writes = [], indexes = [];
  let subject = null, tenant;
  const handler = createAccountActivityHandler({
    authorize: async (_headers, name) => { tenant = name; return subject; },
    connect: async () => ({ db: { collection: () => ({
      createIndex: async (keys, options) => indexes.push({ keys, options }),
      updateOne: async (...args) => writes.push(args),
    }) } }),
  });
  const body = { ...snapshot(), user: "forged-user", handle: "forged-handle", referrerHost: "https://example.org/secret?token=private" };
  const event = { httpMethod: "POST", headers: { origin: "https://aesthetic.computer", "user-agent": "Mozilla/5.0" }, body: JSON.stringify(body) };
  assert.equal((await handler(event)).statusCode, 401);
  assert.equal(writes.length, 0);
  subject = { sub: "verified-subject" };
  assert.equal((await handler(event)).statusCode, 204);
  assert.equal(tenant, "aesthetic");
  const row = writes[0][1].$setOnInsert;
  assert.equal(row.user, "verified-subject");
  assert.equal(row.referrerHost, "example.org");
  assert.equal(+row.expiresAt - +row.at, 35 * 86400000);
  assert.doesNotMatch(JSON.stringify(writes), /forged|secret|token=private/);
  await handler(event);
  assert.deepEqual(writes[0][0], writes[1][0], "retry ID is stable and insert-only");
  assert.ok(indexes.some(i => i.options?.expireAfterSeconds === 0));
  await handler({ ...event, headers: { ...event.headers, origin: "https://sotce.net" } });
  assert.equal(tenant, "sotce", "tenant derives from reviewed origin");
  const count = writes.length;
  await handler({ ...event, body: JSON.stringify({ ...body, automated: true }) });
  assert.equal(writes.length, count, "known automation does not enter authenticated activity");
  assert.equal((await handler({ ...event, httpMethod: "GET" })).statusCode, 405);
});

function browserFixture() {
  const sent = [];
  let tick, user = null, token = () => "token", disabled = false;
  const doc = { visibilityState: "visible", referrer: "https://example.org/path?secret=1" };
  const win = { navigator: {}, crypto: { randomUUID }, location: { hostname: "aesthetic.computer", pathname: "/notepat", search: "" },
    setInterval(fn) { tick = fn; return 1; }, clearInterval() {}, setTimeout, clearTimeout,
    get acVisitTrackingDisabled() { return disabled; },
    fetch: async (_url, options) => { sent.push(options); return { ok: true }; },
  };
  win.top = win;
  const api = startAccountActivity(win, doc, { getUser: () => user, getToken: () => token() });
  return { win, doc, api, sent, tick: () => tick(), user: value => { user = value; }, token: fn => { token = fn; }, disable: () => { disabled = true; } };
}
const settle = () => new Promise(resolve => setImmediate(resolve));
test("authenticated client records public piece changes and deduplicates actions without replaying anonymous use", async () => {
  const f = browserFixture();
  f.api.load("aesthetic.computer/disks/notepat"); f.api.ready();
  f.api.action("note_played"); await settle(); assert.equal(f.sent.length, 0);
  f.user({ sub: "one" }); f.tick(); await settle();
  f.api.action("note_played"); f.api.action("note_played"); await settle();
  assert.deepEqual(f.sent.map(x => JSON.parse(x.body).action), ["piece_opened", "note_played"]);
  const first = JSON.parse(f.sent[0].body);
  assert.equal(first.referrerHost, "example.org");
  assert.equal(f.sent[0].headers.Authorization, "Bearer token");
  f.api.load("aesthetic.computer/disks/nopaint"); f.api.ready(); await settle();
  assert.equal(JSON.parse(f.sent.at(-1).body).session, first.session);
  f.win.location.pathname = "/mail"; f.api.action("painting_saved"); f.tick(); await settle();
  assert.equal(f.sent.length, 3);
  f.win.location.pathname = "/notepat"; f.user({ sub: "two" }); f.tick(); await settle();
  assert.notEqual(JSON.parse(f.sent.at(-1).body).session, first.session);
  const count = f.sent.length; f.disable(); f.api.action("note_played"); await settle(); assert.equal(f.sent.length, count);
  f.api.stop();
});
test("logout or opt-out during token retrieval prevents late account attribution", async () => {
  for (const change of [f => f.user(null), f => f.disable()]) {
    const f = browserFixture(); let release;
    f.user({ sub: "one" }); f.token(() => new Promise(resolve => { release = resolve; }));
    f.api.load("aesthetic.computer/disks/notepat"); f.api.ready(); await settle();
    change(f); release("token"); await settle(); assert.equal(f.sent.length, 0); f.api.stop();
  }
});

test("Sotce action sequences stay in their tenant and private editors permit only the submitted-question milestone", async () => {
  for (const action of SOTCE_ACTIONS) {
    const body = { ...snapshot(), piece: "sotce", action };
    assert.equal(validateAccountActivity(body, "https://aesthetic.computer"), null);
    assert.equal(validateAccountActivity(body, "https://sotce.net").tenant, "sotce");
  }
  const f = browserFixture();
  f.win.location.hostname = "sotce.net"; f.win.location.pathname = "/1";
  f.user({ sub: "sotce-user" }); f.api.load("aesthetic.computer/disks/sotce"); f.api.ready(); await settle();
  f.api.action("sotce_page_viewed"); await settle();
  f.api.action("sotce_page_viewed"); await settle();
  assert.equal(f.sent.filter(x => JSON.parse(x.body).action === "sotce_page_viewed").length, 2);
  f.win.location.pathname = "/ask";
  const count = f.sent.length;
  f.tick(); f.api.action("canvas_interacted"); f.api.action("sotce_page_viewed"); await settle();
  assert.equal(f.sent.length, count);
  f.api.action("sotce_question_submitted"); await settle(); assert.equal(f.sent.length, count + 1);
  f.win.location.pathname = "/comment"; f.tick(); f.api.action("sotce_page_touched"); await settle();
  assert.equal(f.sent.length, count + 1);
  f.win.location.pathname = "/"; f.disable(); f.api.action("sotce_page_viewed"); await settle();
  assert.equal(f.sent.length, count + 1);
  f.api.stop();
});

test("laklok feature events preserve rapid repeated uses, reject other pieces and carry no content", async () => {
  const signals = [];
  laklokAction({ send: value => signals.push(value) }, "message_send_requested");
  laklokAction({ send: value => signals.push(value) }, "arbitrary-message-text");
  laklokAction({ send: value => signals.push(value) }, "settings_opened"); // retired: no longer sent
  assert.deepEqual(signals, [{ type: "account:action", content: { action: "laklok_message_send_requested" } }]);
  const body = { ...snapshot(), piece: "laklok", action: "laklok_message_send_requested", featureVersion: 1 };
  assert.equal(validateAccountActivity(body, "https://laklok.com").featureVersion, 1);
  assert.equal(validateAccountActivity({ ...body, piece: "notepat" }, "https://laklok.com"), null);
  assert.equal(validateAccountActivity({ ...body, featureVersion: undefined }, "https://laklok.com"), null);
  const f = browserFixture();
  f.user({ sub: "one" }); f.api.load("aesthetic.computer/disks/laklok"); f.api.ready(); await settle();
  f.api.action("laklok_message_send_requested"); f.api.action("laklok_message_send_requested"); f.api.action("laklok_message_send_requested"); await settle();
  const rows = f.sent.map(row => JSON.parse(row.body));
  assert.equal(rows.filter(row => row.action === "laklok_message_send_requested").length, 3);
  assert.deepEqual(rows.map(row => row.sequence), [1, 2, 3, 4]);
  assert.ok(rows.every(row => row.featureVersion === 1));
  f.api.load("aesthetic.computer/disks/notepat"); f.api.ready(); await settle();
  const count = f.sent.length;
  f.api.action("laklok_message_send_requested"); await settle(); assert.equal(f.sent.length, count);
  f.api.stop();
});

test("laklok reports one presence event per visible signed-in minute, never while hidden or on other pieces", async () => {
  const body = { ...snapshot(), piece: "laklok", action: "laklok_visible_minute", featureVersion: 1 };
  assert.equal(validateAccountActivity(body, "https://laklok.com").action, "laklok_visible_minute");
  assert.equal(validateAccountActivity({ ...body, piece: "notepat" }, "https://aesthetic.computer"), null);
  const f = browserFixture();
  const minutes = () => f.sent.filter(row => JSON.parse(row.body).action === "laklok_visible_minute").length;
  f.api.load("aesthetic.computer/disks/laklok"); f.api.ready();
  for (let i = 0; i < 30; i++) f.tick();
  await settle(); assert.equal(minutes(), 0, "anonymous time is not recorded");
  f.user({ sub: "one" });
  for (let i = 0; i < 29; i++) f.tick();
  await settle(); assert.equal(minutes(), 0);
  f.tick(); await settle(); assert.equal(minutes(), 1, "thirty 2s ticks make one minute");
  f.doc.visibilityState = "hidden";
  for (let i = 0; i < 60; i++) f.tick();
  f.doc.visibilityState = "visible";
  await settle(); assert.equal(minutes(), 1, "hidden tabs add nothing");
  for (let i = 0; i < 60; i++) f.tick();
  await settle(); assert.equal(minutes(), 3);
  f.api.load("aesthetic.computer/disks/notepat"); f.api.ready();
  for (let i = 0; i < 60; i++) f.tick();
  await settle(); assert.equal(minutes(), 3, "other pieces record no laklok minutes");
  f.api.stop();
});
