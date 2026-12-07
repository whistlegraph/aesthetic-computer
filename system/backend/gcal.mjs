// gcal, 2026.12.07
// A small Google Calendar client for mail@aesthetic.computer: free/busy and
// booking, for aesthetic.computer/dates.
//
// It reuses the Desktop OAuth client and the calendar refresh token that
// toolchain/calendar/gcal-sync.mjs already mints (`gcal-sync.mjs auth`, full
// calendar scope). On lith they arrive as GCAL_CLIENT_ID, GCAL_CLIENT_SECRET
// and GCAL_REFRESH_TOKEN; on a machine with the vault they are read from the
// same files gcal-sync reads. No secret is ever logged or returned.

import { existsSync, readFileSync } from "node:fs";
import { dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";

const API = "https://www.googleapis.com/calendar/v3";
const TOKEN_URL = "https://oauth2.googleapis.com/token";
const REPO = resolve(dirname(fileURLToPath(import.meta.url)), "../..");
const DAY = 86400000;

const fail = (message, extra) => Object.assign(new Error(message), extra);

export function credentials(env = process.env) {
  if (env.GCAL_CLIENT_ID && env.GCAL_CLIENT_SECRET && env.GCAL_REFRESH_TOKEN) {
    return { id: env.GCAL_CLIENT_ID, secret: env.GCAL_CLIENT_SECRET, refresh: env.GCAL_REFRESH_TOKEN };
  }
  const clientPath = env.GCAL_CLIENT_JSON || resolve(REPO, "aesthetic-computer-vault/youtube/client.json");
  const tokenPath = env.GCAL_TOKEN_JSON || resolve(REPO, "aesthetic-computer-vault/calendar/google-token.json");
  if (!existsSync(clientPath) || !existsSync(tokenPath)) return null;
  try {
    const raw = JSON.parse(readFileSync(clientPath, "utf8"));
    const client = raw.installed || raw.web || raw;
    const { refresh_token } = JSON.parse(readFileSync(tokenPath, "utf8"));
    if (!client.client_id || !client.client_secret || !refresh_token) return null;
    return { id: client.client_id, secret: client.client_secret, refresh: refresh_token };
  } catch {
    return null;
  }
}

export function calendar({ creds = credentials(), fetch = globalThis.fetch } = {}) {
  let access = { token: null, until: 0 };
  const ids = new Map(); // calendar name → id, found once per process

  async function token() {
    if (!creds) throw fail("Google Calendar is not connected.", { code: "unconfigured" });
    if (access.token && access.until > Date.now()) return access.token;
    const res = await fetch(TOKEN_URL, {
      method: "POST",
      headers: { "Content-Type": "application/x-www-form-urlencoded" },
      body: new URLSearchParams({
        client_id: creds.id, client_secret: creds.secret,
        refresh_token: creds.refresh, grant_type: "refresh_token",
      }),
      signal: AbortSignal.timeout(15000),
    });
    const body = await res.json().catch(() => ({}));
    if (!res.ok || !body.access_token) {
      throw fail(`Google token refresh failed: ${body.error || res.status}`, { code: "auth" });
    }
    access = { token: body.access_token, until: Date.now() + ((body.expires_in || 3600) - 120) * 1000 };
    return access.token;
  }

  async function call(path, { method = "GET", body } = {}) {
    const res = await fetch(API + path, {
      method,
      headers: {
        Authorization: `Bearer ${await token()}`,
        ...(body ? { "Content-Type": "application/json" } : {}),
      },
      body: body ? JSON.stringify(body) : undefined,
      signal: AbortSignal.timeout(15000),
    });
    if (res.status === 204) return null;
    const data = await res.json().catch(() => null);
    if (!res.ok) throw fail(`Google Calendar ${res.status}: ${data?.error?.message || "request failed"}`, { status: res.status });
    return data;
  }

  // Ids (anything with an @) pass through; "primary" becomes the account's
  // own calendar id, so free/busy replies match what was asked; a name is
  // looked up in the calendar list. A name that is not there throws: a busy
  // calendar that cannot be read must not read as free.
  async function resolveIds(names) {
    if (names.includes("primary") && !ids.has("primary")) ids.set("primary", (await call("/calendars/primary")).id);
    const missing = names.filter((n) => !n.includes("@") && !ids.has(n));
    if (missing.length) {
      const list = await call("/users/me/calendarList?maxResults=250&minAccessRole=freeBusyReader");
      for (const item of list?.items || []) {
        for (const label of [item.summaryOverride, item.summary]) if (label && !ids.has(label)) ids.set(label, item.id);
      }
    }
    return names.map((n) => {
      if (n.includes("@")) return n;
      if (!ids.has(n)) throw fail(`No calendar named ${n}.`, { code: "calendar" });
      return ids.get(n);
    });
  }

  // Busy blocks across `calendarIds` in [from, to] (ms), as [{ start, end }].
  // Asked in 30-day pieces; an error on any calendar throws.
  async function busy(calendarIds, from, to) {
    const pieces = [];
    for (let a = from; a < to; a += 30 * DAY) pieces.push([a, Math.min(to, a + 30 * DAY)]);
    const replies = await Promise.all(pieces.map(([a, b]) => call("/freeBusy", {
      method: "POST",
      body: {
        timeMin: new Date(a).toISOString(),
        timeMax: new Date(b).toISOString(),
        items: calendarIds.map((id) => ({ id })),
      },
    })));
    const blocks = [];
    for (const reply of replies) {
      for (const id of calendarIds) {
        const cal = reply?.calendars?.[id];
        if (!cal || cal.errors?.length) {
          throw fail(`Free/busy unavailable for a calendar (${cal?.errors?.[0]?.reason || "missing"}).`, { code: "calendar" });
        }
        for (const { start, end } of cal.busy || []) blocks.push({ start, end });
      }
    }
    return blocks;
  }

  // Insert an event; Google adds the Meet link and emails the guests.
  const create = (calendarId, event) =>
    call(`/calendars/${encodeURIComponent(calendarId)}/events?conferenceDataVersion=1&sendUpdates=all`, {
      method: "POST", body: event,
    });

  // Remove an event without telling anyone (for tests and clean-up).
  const remove = (calendarId, eventId) =>
    call(`/calendars/${encodeURIComponent(calendarId)}/events/${encodeURIComponent(eventId)}?sendUpdates=none`, {
      method: "DELETE",
    });

  // Upcoming events carrying private extended property key=value.
  async function upcoming(calendarId, key, value, now = Date.now()) {
    const query = new URLSearchParams({
      privateExtendedProperty: `${key}=${value}`,
      timeMin: new Date(now).toISOString(),
      singleEvents: "true",
      maxResults: "20",
    });
    const data = await call(`/calendars/${encodeURIComponent(calendarId)}/events?${query}`);
    return (data?.items || []).filter((e) => e.status !== "cancelled");
  }

  return { ready: !!creds, resolveIds, busy, create, remove, upcoming };
}
