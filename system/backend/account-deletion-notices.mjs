// Account deletion notices, 2026.12.09
// Short emails to the AC inbox, so an admin knows a deletion is under way and
// can check the person's data is gone: one when a deletion is asked for, one
// when its purge has run, and one if a purge is stuck. Each says only what an
// admin needs to act, never the person's content.
//
// The request names the @handle: the account still exists, and its person
// may write in to keep it. The purge report names only the deletion id, the
// first 16 hex digits of sha256(sub), which is also the tombstone's start and
// the `deleted:` stand-in on the ledgers kept for the books. The report is
// the record that outlives the account, so it names no one.

const day = (when) => new Date(when).toISOString().slice(0, 10);
const plural = (n, word) => `${n} ${word}${n === 1 ? "" : "s"}`;

export function requestNotice({ id, handle, requestedAt, purgeAfter, mailed }) {
  const who = handle ? `@${handle}` : "An account with no handle";
  return {
    subject: `Deletion requested: ${who}, purge on ${day(purgeAfter)}`,
    text:
      `${who} asked on ${day(requestedAt)} to delete their Aesthetic Computer account.\n` +
      `It is locked now and will be purged on ${day(purgeAfter)}.\n\n` +
      (mailed
        ? "The link that keeps the account went to its email.\n"
        : "No link to keep the account went out (no email on it, or the mail failed). If they want to keep it, they need us.\n") +
      `\nDeletion ${id}. A report with this id follows when the purge has run.\n`,
  };
}

// A step's detail as one line: "paintings 3 · moods 1".
function summary(detail) {
  if (!detail || typeof detail !== "object") return "done";
  const parts = Object.entries(detail).map(([key, value]) =>
    value && typeof value === "object" ? `${key} ${JSON.stringify(value)}` : `${key} ${value}`,
  );
  return parts.length ? parts.join(" · ") : "done";
}

export function purgeReport({ id, job, sweep, now }) {
  const { database, storage } = sweep;
  const remnants = [
    ...database.remnants.map((r) => ({ count: r.count, line: `${r.collection} · ${r.field} · ${plural(r.count, "record")} (_id ${r.ids.join(", ")})` })),
    ...storage.remnants.map((r) => ({ count: r.objects, line: `${r.bucket} bucket · ${r.place} · ${plural(r.objects, "object")}` })),
  ];
  const unchecked = [
    ...database.unchecked.map((u) => `${u.collection} · ${u.reason}`),
    ...storage.unchecked.map((u) => `${u.bucket} bucket · ${u.place} · ${u.reason}`),
  ];
  const left = remnants.reduce((n, r) => n + r.count, 0);
  const subject = remnants.length
    ? `⚠️ REMNANTS: deletion ${id} left ${left} behind in ${plural(remnants.length, "place")}`
    : unchecked.length
      ? `⚠️ Deletion ${id} purged, ${plural(unchecked.length, "place")} not checked`
      : `Deletion ${id} purged, nothing left`;

  const lines = [
    `Deletion ${id} finished on ${day(now)}. It was asked for on ${day(job.requestedAt)} and took ${plural(job.attempts || 1, "run")}.`,
    "",
    "What each step did:",
    ...Object.entries(job.steps || {})
      .filter(([name]) => name !== "verify")
      .map(([name, step]) => `  ${name}: ${summary(step.detail)}`),
    "",
    `Swept ${database.collections} collections, read whole up to ${sweep.deepLimit.toLocaleString("en-US")} records and by field above that, ` +
      `and ${plural(storage.places, "storage place")}, for the account's sub, email and handle.`,
  ];
  if (remnants.length) {
    lines.push("", "REMNANTS, still naming the account:", ...remnants.map((r) => `  ${r.line}`));
    lines.push(
      "Delete each one, then add its collection to the deletion map (system/backend/account-deletion.mjs),",
      "or list it as kept on purpose in system/backend/account-deletion-map.mjs.",
    );
  }
  if (unchecked.length) lines.push("", "Not checked:", ...unchecked.map((u) => `  ${u}`));
  if (database.allowed.length) {
    lines.push("", "Kept on purpose:", ...database.allowed.map((a) => `  ${a.collection} · ${a.field} · ${plural(a.count, "record")}`));
  }
  return { subject, text: `${lines.join("\n")}\n` };
}

export function stuckNotice({ id, step, attempts, error }) {
  return {
    subject: `⚠️ Deletion ${id} is stuck at ${step}`,
    text:
      `The purge for deletion ${id} has failed ${attempts} times at "${step}":\n  ${error}\n\n` +
      "It tries again every 12 hours. Until it finishes, the account's data is not gone.\n",
  };
}
