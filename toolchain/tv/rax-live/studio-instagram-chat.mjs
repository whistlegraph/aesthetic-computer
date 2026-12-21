// Incoming public Instagram comments only. Keep all cursors and duplicate
// checks in memory. An external username is always a guest label.
import { createHash } from "node:crypto";

const digest = (user, text) => createHash("sha256").update(user.toLowerCase() + "\n" +
  text.normalize("NFKC").trim().replace(/\s+/gu, " ")).digest("hex");

export function instagramComments(now = Date.now) {
  const since = now(), seen = new Map(), last = new Map();
  return function read(page) {
    const time = now(), rows = [];
    if (!["api","producer"].includes(page?.kind) || !Array.isArray(page.rows)) return rows;
    const previous = last.get(page.kind), first = !last.size;
    last.set(page.kind, time);
    // The first response may contain the whole chat history. A UI snapshot
    // has no timestamps, so also prime it again after a gap or a reconnect.
    const priming = first || (page.kind === "producer" && (previous === undefined || time - previous > 15000));
    for (const entry of page.rows.slice(0, 50)) {
      const user = entry?.username ?? entry?.from?.username;
      const text = entry?.text;
      if (typeof user !== "string" || !/^[A-Za-z0-9_.]{1,30}$/.test(user) ||
          typeof text !== "string" || !text.trim() || text.length > 2200 ||
          entry.hidden || entry.deleted || entry.parent_id || entry.is_reply) continue;
      let at = time;
      if (page.kind === "api") {
        if (typeof entry.id !== "string" || !/^\d{5,30}$/.test(entry.id) || typeof entry.timestamp !== "string") continue;
        at = Date.parse(entry.timestamp);
        if (!Number.isFinite(at) || at < since || at < time - 15000 || at > time + 5000) continue;
      }
      const key = digest(user, text);
      const duplicate = seen.get(key) > time;
      seen.delete(key);
      seen.set(key, time + 120000);
      if (seen.size > 1024) seen.delete(seen.keys().next().value);
      if (priming || duplicate) continue;
      rows.push({source:"instagram", user, text, at, id:key});
    }
    return rows.sort((a,b) => a.at - b.at);
  };
}
