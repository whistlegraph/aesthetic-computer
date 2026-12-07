// dates: the slot engine, the Google client's requests and the API handler.
// node --test system/tests/dates.test.mjs
import { test } from "node:test";
import assert from "node:assert/strict";
import { CONFIG, instant, dateIn, slots, span, typeOf } from "../backend/dates.mjs";
import { calendar } from "../backend/gcal.mjs";
import { makeHandler, readBooking, eventFor, sourceOf, limiter } from "../netlify/functions/dates.mjs";

const TZ = "America/Los_Angeles";
const MON = Date.parse("2026-12-07T13:00:00-08:00"); // Mon Dec 7, 1 pm PT
// The one busy block on Dec 8–9 (mail@aesthetic.computer, read 2026-12-07).
const REAL_BUSY = [{ start: "2026-12-09T10:30:00-08:00", end: "2026-12-09T11:00:00-08:00" }];

const pt = (iso) => new Date(iso).toLocaleTimeString("en-GB", { timeZone: TZ, hour: "2-digit", minute: "2-digit" });
const on = (list, date) => list.filter((s) => dateIn(Date.parse(s), TZ) === date).map(pt);
const halfHours = (from, to) => {
  const out = [];
  for (let m = from * 60; m < to * 60; m += 30) out.push(`${String(m / 60 | 0).padStart(2, "0")}:${m % 60 ? "30" : "00"}`);
  return out;
};

test("wall-clock times land on the right instant across DST", () => {
  assert.equal(new Date(instant("2026-12-08", "10:00", TZ)).toISOString(), "2026-12-08T18:00:00.000Z");
  assert.equal(new Date(instant("2027-03-16", "10:00", TZ)).toISOString(), "2027-03-16T17:00:00.000Z");
  assert.equal(new Date(instant("2026-11-01", "10:00", TZ)).toISOString(), "2026-11-01T18:00:00.000Z");
  assert.equal(new Date(instant("2026-10-31", "10:00", TZ)).toISOString(), "2026-10-31T17:00:00.000Z");
  assert.equal(dateIn(Date.parse("2026-12-08T07:59:00Z"), TZ), "2026-12-07");
});

test("hi @jeffrey on Tue Dec 8 and Wed Dec 9 matches Calendly", () => {
  const list = slots({ type: typeOf("hi"), busy: REAL_BUSY, now: MON });
  assert.deepEqual(on(list, "2026-12-08"), halfHours(10, 17)); // 10:00 … 16:30, 14 slots
  assert.deepEqual(on(list, "2026-12-09"), halfHours(10, 17).filter((t) => t !== "10:30"));
  assert.deepEqual(on(list, "2026-12-10"), []); // Thursday is closed
  assert.deepEqual(on(list, "2026-12-15"), halfHours(10, 17));
});

test("an hour of remote help keeps whole hours clear of busy time", () => {
  const list = slots({ type: typeOf("help"), busy: REAL_BUSY, now: MON });
  assert.deepEqual(on(list, "2026-12-08"), halfHours(10, 16.5)); // 10:00 … 16:00
  assert.deepEqual(on(list, "2026-12-09"), halfHours(10, 16.5).filter((t) => t !== "10:00" && t !== "10:30"));
});

test("overrides close or open a date; notice and horizon trim the ends", () => {
  const config = { ...CONFIG, overrides: { "2026-12-08": [], "2026-12-10": [["13:00", "15:00"]] } };
  const list = slots({ type: typeOf("hi"), now: MON, config });
  assert.deepEqual(on(list, "2026-12-08"), []);
  assert.deepEqual(on(list, "2026-12-10"), ["13:00", "13:30", "14:00", "14:30"]);

  const tueMorning = Date.parse("2026-12-08T11:10:00-08:00"); // 4 h notice → 15:10
  assert.deepEqual(on(slots({ type: typeOf("hi"), now: tueMorning }), "2026-12-08"), ["15:30", "16:00", "16:30"]);

  const last = slots({ type: typeOf("hi"), now: MON }).at(-1);
  assert.ok(Date.parse(last) < span(MON).to);
  assert.ok(Date.parse(last) - MON < CONFIG.horizon * 86400000);
});

test("buffers widen the space a slot needs", () => {
  const type = { ...typeOf("hi"), before: 15 };
  const list = slots({ type, busy: REAL_BUSY, now: MON });
  assert.deepEqual(on(list, "2026-12-09").slice(0, 2), ["10:00", "11:30"]); // 11:00 needs 10:45 free
});

test("booking input is checked", () => {
  const ok = { start: "2026-12-08T18:00:00.000Z", name: "Ada", email: "ada@example.com", note: "hi <b>there</b>" };
  assert.deepEqual(readBooking(ok), { ...ok, note: "hi bthere/b" });
  assert.match(readBooking({ ...ok, name: "" }).error, /name/);
  assert.equal(readBooking({ ...ok, name: "a\nb" }).name, "a b"); // line breaks fold to spaces
  assert.match(readBooking({ ...ok, email: "ada@example" }).error, /email/);
  assert.match(readBooking({ ...ok, email: "a b@example.com" }).error, /email/);
  assert.match(readBooking({ ...ok, start: "soon" }).error, /time/);
  assert.match(readBooking({ ...ok, note: "x".repeat(1001) }).error, /1000/);
  assert.ok(readBooking({ ...ok, website: "http://spam" }).error);
  assert.match(readBooking({ ...ok, name: "Ada\u202eevil" }).error, /name/); // a bidi override
  assert.match(readBooking({ ...ok, name: "Ada \u0085" }).error, /name/); // a C1 control
  assert.equal(readBooking({ ...ok, name: "José  O’Neil-李 (AC)" }).name, "José O’Neil-李 (AC)");
});

test("the event asks Google for a Meet link and invites the guest", () => {
  const e = eventFor({ type: typeOf("hi"), start: "2026-12-08T18:00:00.000Z", name: "Ada", email: "ada@example.com", note: "", requestId: "r1" });
  assert.equal(e.summary, "hi @jeffrey · Ada");
  assert.equal(e.end.dateTime, "2026-12-08T18:30:00.000Z");
  assert.equal(e.start.timeZone, TZ);
  assert.deepEqual(e.attendees, [{ email: "ada@example.com", displayName: "Ada" }]);
  assert.deepEqual(e.conferenceData.createRequest, { requestId: "r1", conferenceSolutionKey: { type: "hangoutsMeet" } });
  assert.equal(e.extendedProperties.private.acDatesType, "hi");
  assert.match(e.extendedProperties.private.acDatesGuest, /^[0-9a-f]{32}$/);
});

// A stand-in for Google's API that records every request.
function fakeGoogle({ busyBlocks = REAL_BUSY, calendars = [{ id: "aestheti@group", summary: "AesthetiCal" }] } = {}) {
  const calls = [];
  const fetch = async (url, init = {}) => {
    const u = new URL(url);
    calls.push({ method: init.method || "GET", path: u.pathname, query: Object.fromEntries(u.searchParams), body: init.body });
    const json = (status, body) => new Response(body === null ? null : JSON.stringify(body), { status });
    if (u.hostname === "oauth2.googleapis.com") return json(200, { access_token: "at-1", expires_in: 3600 });
    if (u.pathname.endsWith("/calendars/primary") && (init.method || "GET") === "GET") return json(200, { id: "me@example.com" });
    if (u.pathname.endsWith("/calendarList")) return json(200, { items: calendars });
    if (u.pathname.endsWith("/freeBusy")) {
      const { items } = JSON.parse(init.body);
      return json(200, {
        calendars: Object.fromEntries(items.map(({ id }) => [id, {
          busy: id === "me@example.com" ? busyBlocks.map((b) => ({ ...b, summary: "Secret meeting", attendees: ["x@y.z"] })) : [],
        }])),
      });
    }
    if (u.pathname.endsWith("/events") && init.method === "POST") {
      return json(200, { id: "ev1", hangoutLink: "https://meet.google.com/abc-defg-hij", htmlLink: "https://calendar/private" });
    }
    if (u.pathname.endsWith("/events")) return json(200, { items: [] });
    if (init.method === "DELETE") return json(204, null);
    return json(404, { error: { message: "unknown" } });
  };
  return { calls, cal: calendar({ creds: { id: "cid", secret: "csecret", refresh: "rtoken" }, fetch }) };
}

const get = (path, ip = "1.1.1.1") => ({ httpMethod: "GET", path, headers: { host: "aesthetic.computer", "cf-connecting-ip": ip } });
const post = (path, body, ip = "1.1.1.1") => ({ httpMethod: "POST", path, headers: { host: "aesthetic.computer", "cf-connecting-ip": ip }, body: JSON.stringify(body) });

test("GET lists types, then open times with nothing private in them", async () => {
  const { cal, calls } = fakeGoogle();
  const handler = makeHandler({ cal, now: () => MON, env: {} });

  const types = JSON.parse((await handler(get("/api/dates"))).body);
  assert.deepEqual(types.types.map((t) => t.slug), ["hi", "help"]);

  const res = await handler(get("/api/dates/hi"));
  assert.equal(res.statusCode, 200);
  assert.equal(res.headers["Cache-Control"], "no-store");
  const body = JSON.parse(res.body);
  assert.deepEqual(Object.keys(body).sort(), ["slots", "type", "tz"]);
  assert.ok(body.slots.every((s) => /^\d{4}-\d\d-\d\dT\d\d:\d\d:00\.000Z$/.test(s)));
  assert.doesNotMatch(res.body, /Secret|x@y\.z|AesthetiCal|aestheti@group|me@example/);
  assert.deepEqual(on(body.slots, "2026-12-09").slice(0, 2), ["10:00", "11:00"]);

  const fb = calls.filter((c) => c.path.endsWith("/freeBusy")).map((c) => JSON.parse(c.body));
  assert.equal(fb.length, 3); // 61 padded days, asked 30 at a time
  assert.equal(fb[0].timeMin, new Date(span(MON).from).toISOString());
  assert.equal(fb.at(-1).timeMax, new Date(span(MON).to).toISOString());
  assert.deepEqual(fb[0].items, [{ id: "me@example.com" }, { id: "aestheti@group" }]);
  assert.equal(calls.filter((c) => c.path.endsWith("/calendarList")).length, 1);

  await handler(get("/api/dates/help")); // within a minute: served from the busy cache
  assert.equal(calls.filter((c) => c.path.endsWith("/freeBusy")).length, 3);

  assert.equal((await handler(get("/api/dates/nope"))).statusCode, 404);
  assert.equal((await handler(get("/api/dates/__proto__"))).statusCode, 404);
});

test("a missing busy calendar or missing credentials closes booking", async () => {
  const { cal } = fakeGoogle({ calendars: [] });
  const res = await makeHandler({ cal, now: () => MON, env: {} })(get("/api/dates/hi"));
  assert.equal(res.statusCode, 503);
  const none = makeHandler({ cal: calendar({ creds: null }), now: () => MON, env: {} });
  assert.equal((await none(get("/api/dates/hi"))).statusCode, 503);
  assert.equal((await none(post("/api/dates/hi", { start: "2026-12-08T18:00:00Z", name: "A", email: "a@b.co" }))).statusCode, 503);
});

test("POST books an open slot with Meet and an invite; a taken or odd slot is refused", async () => {
  const { cal, calls } = fakeGoogle();
  const handler = makeHandler({ cal, now: () => MON, env: {} });
  const guest = { name: "Ada", email: "ada@example.com", note: "about the raise" };

  const taken = await handler(post("/api/dates/hi", { ...guest, start: "2026-12-09T18:30:00.000Z" })); // Wed 10:30 PT
  assert.equal(taken.statusCode, 409);
  const odd = await handler(post("/api/dates/hi", { ...guest, start: "2026-12-08T18:10:00.000Z" }));
  assert.equal(odd.statusCode, 409);

  const res = await handler(post("/api/dates/hi", { ...guest, start: "2026-12-08T18:00:00Z" }));
  assert.equal(res.statusCode, 200);
  const body = JSON.parse(res.body);
  assert.deepEqual(body, { start: "2026-12-08T18:00:00.000Z", end: "2026-12-08T18:30:00.000Z", type: "hi", booked: true, meet: "https://meet.google.com/abc-defg-hij" });

  const insert = calls.find((c) => c.method === "POST" && c.path.endsWith("/calendars/primary/events"));
  assert.deepEqual(insert.query, { conferenceDataVersion: "1", sendUpdates: "all" });
  const sent = JSON.parse(insert.body);
  assert.equal(sent.attendees[0].email, "ada@example.com");
  assert.equal(sent.conferenceData.createRequest.conferenceSolutionKey.type, "hangoutsMeet");
  assert.match(sent.description, /about the raise/);
  const token = calls.find((c) => c.path === "/token");
  assert.match(token.body.toString(), /grant_type=refresh_token/);
});

test("dry run checks everything and creates nothing", async () => {
  const { cal, calls } = fakeGoogle();
  const handler = makeHandler({ cal, now: () => MON, env: { DATES_DRY_RUN: "1" } });
  const res = await handler(post("/api/dates/help", { name: "Ada", email: "ada@example.com", start: "2026-12-09T19:00:00.000Z" }));
  assert.equal(res.statusCode, 200);
  const body = JSON.parse(res.body);
  assert.equal(body.dry, true);
  assert.equal(body.booked, false);
  assert.equal(body.event.end.dateTime, "2026-12-09T20:00:00.000Z");
  assert.equal(calls.filter((c) => c.method === "POST" && c.path.endsWith("/events")).length, 0);
});

test("limits: per guest, per address, per day, and bad bodies", async () => {
  const { cal } = fakeGoogle();
  cal.upcoming = async () => [{ id: "a" }, { id: "b" }];
  const full = makeHandler({ cal, now: () => MON, env: {} });
  const r = await full(post("/api/dates/hi", { name: "Ada", email: "ada@example.com", start: "2026-12-08T18:00:00Z" }));
  assert.equal(r.statusCode, 429);

  const { cal: cal2 } = fakeGoogle();
  const handler = makeHandler({ cal: cal2, now: () => MON, env: {}, perDay: 1 });
  assert.equal((await handler(post("/api/dates/hi", { name: "A", email: "a@example.com", start: "2026-12-08T18:00:00Z" }, "2.2.2.2"))).statusCode, 200);
  assert.equal((await handler(post("/api/dates/hi", { name: "B", email: "b@example.com", start: "2026-12-08T19:00:00Z" }, "3.3.3.3"))).statusCode, 429);

  const statuses = [];
  for (let i = 0; i < 11; i++) statuses.push((await handler(post("/api/dates/hi", { name: "" }, "4.4.4.4"))).statusCode);
  assert.deepEqual(statuses, [...Array(10).fill(400), 429]);

  assert.equal((await handler({ ...post("/api/dates/hi", {}, "5.5.5.5"), body: "x".repeat(5000) })).statusCode, 413);
  assert.equal((await handler({ ...post("/api/dates/hi", {}, "6.6.6.6"), body: "{" })).statusCode, 400);
  assert.equal((await handler({ httpMethod: "DELETE", path: "/api/dates/hi", headers: {} })).statusCode, 405);
});

test("two bookings for one slot at once: only one lands", async () => {
  const { cal } = fakeGoogle();
  const booked = [];
  const create = cal.create;
  const free = cal.busy;
  cal.busy = async (...a) => [...(await free(...a)), ...booked];
  cal.create = async (id, ev) => { await new Promise((r) => setTimeout(r, 5)); booked.push({ start: ev.start.dateTime, end: ev.end.dateTime }); return create(id, ev); };
  const handler = makeHandler({ cal, now: () => MON, env: {} });
  const start = "2026-12-15T18:00:00.000Z";
  const [a, b] = await Promise.all([
    handler(post("/api/dates/hi", { name: "A", email: "a@example.com", start }, "7.7.7.7")),
    handler(post("/api/dates/help", { name: "B", email: "b@example.com", start }, "8.8.8.8")),
  ]);
  assert.deepEqual([a.statusCode, b.statusCode].sort(), [200, 409]);
});

test("only the apex trusts cf-connecting-ip; a full limiter forgets, it does not lock out", () => {
  assert.equal(sourceOf({ headers: { host: "aesthetic.computer", "cf-connecting-ip": "9.9.9.9", "x-forwarded-for": "172.70.1.1" } }), "9.9.9.9");
  assert.equal(sourceOf({ headers: { host: "lith.aesthetic.computer", "cf-connecting-ip": "6.6.6.6", "x-forwarded-for": "5.5.5.5" } }), "5.5.5.5");
  assert.equal(sourceOf({ headers: { host: "lith.aesthetic.computer", "cf-connecting-ip": "6.6.6.6" } }), "unknown");
  const once = limiter(1, 60000, 2);
  assert.deepEqual(["a", "a", "b", "c", "d"].map((k) => once(k, 0)), [true, false, true, true, true]);
  assert.equal(once("a", 0), true); // "a" was dropped to make room, so it starts over
});

test("a booking from another site's page is refused", async () => {
  const { cal } = fakeGoogle();
  const handler = makeHandler({ cal, now: () => MON, env: {} });
  const body = { name: "Ada", email: "ada@example.com", start: "2026-12-08T18:00:00Z" };
  const from = (origin) => { const e = post("/api/dates/hi", body); e.headers.origin = origin; return e; };
  assert.equal((await handler(from("https://evil.example"))).statusCode, 403);
  assert.equal((await handler(from("null"))).statusCode, 403);
  assert.equal((await handler(from("https://aesthetic.computer"))).statusCode, 200);
});

test("a new booking stays busy even before free/busy shows it; a failed create withholds the slot", async () => {
  const { cal } = fakeGoogle(); // its free/busy never learns of new events
  const handler = makeHandler({ cal, now: () => MON, env: {} });
  const has = async (iso) => JSON.parse((await handler(get("/api/dates/hi"))).body).slots.includes(iso);
  assert.equal(await has("2026-12-08T18:00:00.000Z"), true);
  assert.equal((await handler(post("/api/dates/help", { name: "A", email: "a@example.com", start: "2026-12-08T18:00:00Z" }))).statusCode, 200);
  assert.equal(await has("2026-12-08T18:00:00.000Z"), false);
  assert.equal(await has("2026-12-08T18:30:00.000Z"), false); // the hour covers 10:30 too
  assert.equal((await handler(post("/api/dates/hi", { name: "B", email: "b@example.com", start: "2026-12-08T18:30:00Z" }, "2.2.2.2"))).statusCode, 409);

  cal.create = async () => { throw Object.assign(new Error("timeout"), { status: 0 }); };
  const failed = await handler(post("/api/dates/hi", { name: "C", email: "c@example.com", start: "2026-12-08T20:00:00Z" }, "3.3.3.3"));
  assert.equal(failed.statusCode, 502);
  assert.match(JSON.parse(failed.body).error, /invite/);
  assert.equal(await has("2026-12-08T20:00:00.000Z"), false);
});
