// dates, 2026.12.07
// Book a time with @jeffrey: the API behind aesthetic.computer/dates.
//
//   GET  /api/dates          the meeting types
//   GET  /api/dates/<type>   open start times for a type (ISO, UTC)
//   POST /api/dates/<type>   { start, name, email, note } → an event on
//                            mail@aesthetic.computer with a Meet link and the
//                            guest invited; Google emails the guest the invite
//
// Busy time comes from Google free/busy, which carries no titles, guests or
// descriptions, so nothing private can reach a reply. Hours and types live in
// backend/dates-config.mjs. With DATES_DRY_RUN=1 a booking is checked all the
// way to the event it would create, and nothing is created.

import { createHash, randomBytes, randomUUID } from "node:crypto";
import { respond } from "../../backend/http.mjs";
import { CONFIG, publicTypes, slots, span, typeOf } from "../../backend/dates.mjs";
import { calendar } from "../../backend/gcal.mjs";

const NO_STORE = { "Cache-Control": "no-store" };
const MIN = 60 * 1000;
const BUSY_TTL = MIN; // page loads share one free/busy read a minute
const REMEMBER = 10 * MIN; // how long a new booking counts as busy here, before free/busy is sure to show it
const MAX_BODY = 4096;
const MAX_WAITING = 5; // bookings queued behind the one being made
const PER_GUEST = 2; // upcoming bookings one email may hold
const NAME = /^[\p{L}\p{M}\p{N} .,'’&()@/-]{1,80}$/u;
const EMAIL = /^[^\s@<>()",;:\\]{1,64}@[a-z0-9.-]{1,190}\.[a-z]{2,24}$/i;
const APEX = /^(www\.)?aesthetic\.computer$/;

// Ephemeral abuse limits keyed by a salted hash of the address; nothing here
// is stored. A full table drops its oldest row rather than refusing everyone.
export function limiter(limit, windowMs, size = 10000) {
  const salt = randomBytes(16), seen = new Map();
  return (source, now = Date.now()) => {
    const key = createHash("sha256").update(salt).update(String(source)).digest("hex");
    for (const [k, row] of seen) if (row.until <= now) seen.delete(k);
    if (!seen.has(key) && seen.size >= size) seen.delete(seen.keys().next().value);
    const row = seen.get(key) || { count: 0, until: now + windowMs };
    seen.set(key, row);
    return ++row.count <= limit;
  };
}

// Caddy lets only Cloudflare reach the apex, and Cloudflare writes
// cf-connecting-ip itself. Any other host (lith.aesthetic.computer) is
// reached directly, so there only the address Caddy saw can be trusted.
export function sourceOf(event) {
  const h = event.headers || {};
  const host = String(h.host || "").split(":")[0].toLowerCase();
  const seen = String(h["x-forwarded-for"] || "").split(",").pop().trim();
  return (APEX.test(host) && h["cf-connecting-ip"]) || seen || "unknown";
}

// A browser on another site may not book on its visitor's behalf.
function foreign(event) {
  const origin = event.headers?.origin;
  if (!origin) return false;
  try {
    return new URL(origin).host !== String(event.headers.host || "");
  } catch {
    return true;
  }
}

export const guestKey = (email) => createHash("sha256").update(email.toLowerCase()).digest("hex").slice(0, 32);

const clean = (s, max) => String(s ?? "").replace(/[<>]/g, "").replace(/[\x00-\x08\x0b-\x1f\x7f-\x9f‎‏‪-‮⁦-⁩]/g, "").trim().slice(0, max);

// Read and check a booking body; returns { error } or the fields.
export function readBooking(body) {
  if (!body || typeof body !== "object") return { error: "Send a JSON body." };
  if (body.website) return { error: "Could not book that time." }; // the hidden field a person never fills
  const name = typeof body.name === "string" ? body.name.trim().replace(/\s+/g, " ") : "";
  const email = typeof body.email === "string" ? body.email.trim() : "";
  if (!NAME.test(name)) return { error: "Enter your name: letters, numbers and simple punctuation, 80 characters at most." };
  if (email.length > 254 || !EMAIL.test(email)) return { error: "Enter a valid email address." };
  if (body.note !== undefined && typeof body.note !== "string") return { error: "The note must be text." };
  if ((body.note || "").length > 1000) return { error: "Keep the note under 1000 characters." };
  const start = Date.parse(body.start);
  if (typeof body.start !== "string" || Number.isNaN(start)) return { error: "Pick a time." };
  return { name, email, note: clean(body.note, 1000), start: new Date(start).toISOString() };
}

export function eventFor({ type, start, name, email, note, config = CONFIG, requestId = randomUUID() }) {
  const end = new Date(Date.parse(start) + type.minutes * 60000).toISOString();
  return {
    summary: `${type.title} · ${name}`,
    description: [note, `${name} <${email}> booked this at aesthetic.computer/dates~${type.slug}`]
      .filter(Boolean).join("\n\n"),
    start: { dateTime: start, timeZone: config.tz },
    end: { dateTime: end, timeZone: config.tz },
    attendees: [{ email, displayName: name }],
    conferenceData: { createRequest: { requestId, conferenceSolutionKey: { type: "hangoutsMeet" } } },
    extendedProperties: { private: { acDates: "1", acDatesType: type.slug, acDatesGuest: guestKey(email) } },
    guestsCanModify: false,
    reminders: { useDefault: true },
  };
}

const meetOf = (created) =>
  created?.hangoutLink || created?.conferenceData?.entryPoints?.find((e) => e.entryPointType === "video")?.uri || null;

export function makeHandler({
  config = CONFIG,
  cal = calendar(),
  now = () => Date.now(),
  env = process.env,
  looks = limiter(60, MIN),
  tries = limiter(10, 60 * MIN),
  perDay = 10, // bookings made across everyone in 24 hours
} = {}) {
  let cache = { until: 0, busy: null };
  let made = []; // { at, start, end } for each recent booking
  let waiting = 0;
  let line = Promise.resolve(); // bookings run one at a time, so two can't take one slot
  const serial = (fn) => {
    const run = line.then(fn, fn);
    line = run.catch(() => {});
    return run;
  };

  async function busy({ fresh = false } = {}) {
    const t = now();
    if (!fresh && cache.busy && cache.until > t) return cache.busy;
    const { from, to } = span(t, config);
    const ids = await cal.resolveIds(config.busy);
    const blocks = (await cal.busy(ids, from, to)).map(({ start, end }) => ({ start, end }));
    cache = { until: t + BUSY_TTL, busy: blocks };
    return blocks;
  }

  function unavailable(err) {
    console.error("📅 dates:", err?.code || "", err?.message || err);
    return respond(503, { error: "Booking is closed right now. Write to mail@aesthetic.computer." }, NO_STORE);
  }

  async function book(event, type) {
    if (foreign(event)) return respond(403, { error: "Book from aesthetic.computer/dates." }, NO_STORE);
    if (!tries(sourceOf(event))) return respond(429, { error: "Too many tries. Try again later." }, NO_STORE);
    if ((event.body || "").length > MAX_BODY) return respond(413, { error: "That is too much text." }, NO_STORE);
    let body;
    try { body = JSON.parse(event.body || "{}"); }
    catch { return respond(400, { error: "Send a JSON body." }, NO_STORE); }
    const fields = readBooking(body);
    if (fields.error) return respond(400, { error: fields.error }, NO_STORE);
    if (waiting >= MAX_WAITING) return respond(503, { error: "Booking is busy. Try again in a minute." }, NO_STORE);

    waiting++;
    return serial(async () => {
      waiting--;
      const t = now();
      made = made.filter((m) => m.at > t - 24 * 60 * MIN);
      if (made.length >= perDay) {
        return respond(429, { error: "Booking is full for today. Write to mail@aesthetic.computer." }, NO_STORE);
      }
      const recent = made.filter((m) => m.at > t - REMEMBER);
      const open = slots({ type, busy: [...(await busy({ fresh: true })), ...recent], now: t, config });
      if (!open.includes(fields.start)) {
        return respond(409, { error: "That time is no longer open. Pick another." }, NO_STORE);
      }
      const held = await cal.upcoming(config.book, "acDatesGuest", guestKey(fields.email), t);
      if (held.length >= PER_GUEST) {
        return respond(429, { error: "You already have times booked. Write to mail@aesthetic.computer for another." }, NO_STORE);
      }
      const draft = eventFor({ type, config, ...fields });
      const reply = { start: draft.start.dateTime, end: draft.end.dateTime, type: type.slug };
      if (env.DATES_DRY_RUN === "1") return respond(200, { ...reply, booked: false, dry: true, event: draft }, NO_STORE);
      let created;
      try {
        created = await cal.create(config.book, draft);
      } catch (err) {
        // A timeout can still have made the event, so do not offer the slot again yet.
        made.push({ at: t, start: reply.start, end: reply.end });
        console.error("📅 dates: create failed:", err?.status || "", err?.message || err);
        return respond(502, { error: "Could not finish the booking. Look for an invite in your email before you try again, or write to mail@aesthetic.computer." }, NO_STORE);
      }
      made.push({ at: t, start: reply.start, end: reply.end });
      cache.until = 0;
      console.log(`📅 dates: booked ${type.slug} at ${reply.start}`);
      return respond(200, { ...reply, booked: true, meet: meetOf(created) }, NO_STORE);
    });
  }

  return async function handler(event) {
    const method = event.httpMethod;
    if (method === "OPTIONS") return respond(204, "", { "Access-Control-Allow-Methods": "GET, POST, OPTIONS" });
    if (method !== "GET" && method !== "POST") return respond(405, { error: "Method not allowed." }, NO_STORE);

    const parts = String(event.path || "").split("/").filter(Boolean);
    const slug = parts[parts.indexOf("dates") + 1];
    if (method === "GET" && !slug) {
      return respond(200, { host: config.host, tz: config.tz, types: publicTypes(config) }, NO_STORE);
    }
    const type = typeOf(slug, config);
    if (!type) return respond(404, { error: "No such meeting type.", types: publicTypes(config) }, NO_STORE);

    try {
      if (method === "POST") return await book(event, type);
      if (!looks(sourceOf(event))) return respond(429, { error: "Too many requests. Try again in a minute." }, NO_STORE);
      if (!cal.ready) return unavailable({ code: "unconfigured", message: "no Google Calendar credentials" });
      const t = now();
      const recent = made.filter((m) => m.at > t - REMEMBER);
      const list = slots({ type, busy: [...(await busy()), ...recent], now: t, config });
      return respond(200, { type: { slug: type.slug, title: type.title, minutes: type.minutes }, tz: config.tz, slots: list }, NO_STORE);
    } catch (err) {
      return unavailable(err);
    }
  };
}

export const handler = makeHandler();
