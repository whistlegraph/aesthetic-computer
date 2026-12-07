#!/usr/bin/env node
// dates-check.mjs — check aesthetic.computer/dates against the real calendars
// with the same credentials gcal-sync uses (run `gcal-sync.mjs auth` first).
//
//   node toolchain/calendar/dates-check.mjs slots [type] [YYYY-MM-DD ...]
//        read-only: free/busy → the open starts, per date, in jeffrey's zone
//   node toolchain/calendar/dates-check.mjs meet
//        makes a test event with a Meet link and no guests on the booking
//        calendar, prints whether the link came back, and deletes the event

import { CONFIG, dateIn, slots, span, typeOf } from "../../system/backend/dates.mjs";
import { calendar } from "../../system/backend/gcal.mjs";

const [command = "slots", ...args] = process.argv.slice(2);
const cal = calendar();
if (!cal.ready) {
  console.error("✗ No calendar credentials. Run: node toolchain/calendar/gcal-sync.mjs auth");
  process.exit(1);
}

const local = (iso) => new Date(iso).toLocaleTimeString("en-GB", { timeZone: CONFIG.tz, hour: "2-digit", minute: "2-digit" });

if (command === "slots") {
  const type = typeOf(args[0] || "hi");
  if (!type) throw new Error(`No type ${args[0]}; try: ${Object.keys(CONFIG.types).join(", ")}`);
  const now = Date.now();
  const { from, to } = span(now);
  const ids = await cal.resolveIds(CONFIG.busy);
  const busy = await cal.busy(ids, from, to);
  const list = slots({ type, busy, now });
  const dates = args.slice(1).length ? args.slice(1) : [...new Set(list.map((s) => dateIn(Date.parse(s), CONFIG.tz)))].slice(0, 6);
  console.log(`${type.title} · ${busy.length} busy blocks across ${ids.length} calendars`);
  for (const date of dates) {
    const times = list.filter((s) => dateIn(Date.parse(s), CONFIG.tz) === date).map(local);
    console.log(`${date}  ${times.length ? times.join(" ") : "(none)"}`);
  }
} else if (command === "meet") {
  const start = new Date(Date.now() + 7 * 86400000);
  start.setUTCHours(6, 0, 0, 0); // a quiet hour, a week out
  const created = await cal.create(CONFIG.book, {
    summary: "dates-check test (deleting now)",
    start: { dateTime: start.toISOString() },
    end: { dateTime: new Date(start.getTime() + 15 * 60000).toISOString() },
    conferenceData: { createRequest: { requestId: `dates-check-${Date.now()}`, conferenceSolutionKey: { type: "hangoutsMeet" } } },
    transparency: "transparent",
  });
  console.log(created.hangoutLink ? "✓ Meet link created" : `✗ no Meet link (${created.conferenceData?.createRequest?.status?.statusCode || "none"})`);
  await cal.remove(CONFIG.book, created.id);
  console.log("✓ test event deleted");
} else {
  console.log("usage: dates-check.mjs slots [type] [YYYY-MM-DD ...] | meet");
  process.exitCode = 2;
}
