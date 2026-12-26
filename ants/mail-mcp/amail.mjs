#!/usr/bin/env node
// amail, beside the mail — @jeffrey's aesthetic.computer letters, for server.mjs.
//
//   node amail.mjs box                 → the mailbox, as /api/mail gives it
//   node amail.mjs read <id> [<id>…]   → mark those letters read
//
// Like helper.py it runs on the mail host, whose ~/.ac-token stays signed in
// when a laptop's has lapsed. The token is refreshed by Aesel's ACSession,
// under the one lock every refresher on a machine shares, and never printed.
// The rest of this file is what server.mjs imports to fold letters into mu's
// rows; it touches no network.
import { homedir } from "node:os";
import { join } from "node:path";
import { pathToFileURL } from "node:url";

const PREFIX = "amail:";
export const amailId = (id) => {
  const bare = String(id).replace(/^<|>$/g, "");
  return bare.startsWith(PREFIX) ? bare.slice(PREFIX.length) : null;
};

// mu writes a date as Emacs does: [seconds >> 16, seconds & 0xffff, 0].
const muDate = (when) => {
  const s = Math.floor(Date.parse(when) / 1000) || 0;
  return [Math.floor(s / 65536), s % 65536, 0];
};
const seconds = (row) => (row[":date"]?.[0] ?? 0) * 65536 + (row[":date"]?.[1] ?? 0);
const person = (address) => [address?.startsWith("@") ? { ":name": address } : { ":email": address }];

// One letter as a row beside mu's. The text rides along: letters are short.
export function amailRow(letter, folder = "inbox") {
  return {
    ":message-id": PREFIX + letter.id,
    ":maildir": `/amail/${folder}`,
    ":date": muDate(letter.when),
    ":when": letter.when,
    ":from": person(folder === "sent" ? "@jeffrey" : letter.fromEmail || letter.from),
    ...(folder === "sent" ? { ":to": person(letter.toEmail || letter.to) } : {}),
    ":subject": letter.subject || "",
    ":flags": [folder === "sent" || letter.read ? "seen" : "unread"],
    ":text": letter.text || "",
  };
}

export const mergeRows = (rows, letters, count = Infinity) =>
  [...rows, ...letters].sort((a, b) => seconds(b) - seconds(a)).slice(0, count);

// The part of mu's query language that means something for a letter: words,
// and from: / to: / subject:. Anything else is a question about email alone.
export function matchAmail(query, rows) {
  const terms = query.match(/(?:\w+:)?"[^"]*"|\S+/g)?.filter((t) => !/^and$/i.test(t)) ?? [];
  const tests = [];
  for (const term of terms) {
    const [, field, value] = term.match(/^(?:(\w+):)?(.*)$/s);
    const want = value.replaceAll('"', "").replace(/\*$/, "").toLowerCase();
    if (/^(or|not|xor)$/i.test(term) || /[()]/.test(term) || !want) return [];
    if (field && !["from", "to", "subject"].includes(field)) return [];
    tests.push((row) => {
      const who = (key) => (row[key] ?? []).map((p) => p[":name"] || p[":email"]).join(" ");
      const parts = { from: who(":from"), to: who(":to"), subject: row[":subject"] };
      const hay = field ? parts[field] : [...Object.values(parts), row[":text"]].join("\n");
      return hay.toLowerCase().includes(want);
    });
  }
  return tests.length ? rows.filter((row) => tests.every((test) => test(row))) : [];
}

export function describeLetter(letter, folder = "inbox") {
  const files = (letter.attachments ?? []).map((f) => f.name).filter(Boolean);
  return [
    `From: ${folder === "sent" ? "@jeffrey" : letter.fromEmail || letter.from}`,
    `To: ${folder === "sent" ? letter.toEmail || letter.to : "@jeffrey"}`,
    `Subject: ${letter.subject || "(none)"}`,
    `Date: ${letter.when}`,
    ...(files.length ? [`Attachments: ${files.join(", ")}`] : []),
    `Amail: https://aesthetic.computer/amail#letter=${letter.id}`,
    "",
    letter.text || "",
  ].join("\n");
}

async function main([verb, ...ids]) {
  const source = process.env.AC_SESSION_MODULE ||
    join(homedir(), "aesthetic-computer/aesel/src/ac-session.mjs");
  const { ACSession, USER_AGENT } = await import(pathToFileURL(source));
  const token = await new ACSession().token();
  const ask = async (body) => {
    const response = await fetch("https://aesthetic.computer/api/mail", {
      method: body ? "POST" : "GET",
      headers: { Authorization: `Bearer ${token}`, "Content-Type": "application/json", "User-Agent": USER_AGENT },
      body: body && JSON.stringify(body),
      redirect: "error",
      signal: AbortSignal.timeout(15_000),
    });
    if (!response.ok) throw new Error(`amail answered HTTP ${response.status}`);
    return response.json();
  };
  if (verb === "box") return ask();
  if (verb === "read" && ids.length) {
    // Without an id the server marks the whole mailbox read, so each is checked.
    if (!ids.every((id) => /^[0-9a-f]{24}$/i.test(id))) throw new Error("not a letter id");
    for (const id of ids) await ask({ action: "read", id });
    return { read: ids };
  }
  throw new Error("usage: amail.mjs box | read <id>…");
}

if (process.argv[1] && import.meta.url === pathToFileURL(process.argv[1]).href) {
  main(process.argv.slice(2)).then(
    (out) => { process.stdout.write(JSON.stringify(out), () => process.exit(0)); },
    (err) => { console.error(err.message); process.exit(1); },
  );
}
