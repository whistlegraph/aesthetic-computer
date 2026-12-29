#!/usr/bin/env node
// Redact Prompt Log, 2026.12.29
// Put the rows already in `prompts` through the same `row` that new lines
// pass through in netlify/functions/prompt-log.mjs: typed email addresses,
// phone numbers, account ids, pasted keys and passwords leave the text.
// Prints counts only, never a line. Changes nothing without --apply.
//
//   cd system
//   node --env-file=../aesthetic-computer-vault/lith/.env scripts/redact-prompt-log-emails.mjs
//   ... scripts/redact-prompt-log-emails.mjs --apply             redact
//   ... scripts/redact-prompt-log-emails.mjs --commands          also count rows that
//       are a known command stored as an unresolved word; with --apply, fix them
//
// Needs MONGODB_CONNECTION_STRING and MONGODB_NAME.

import { connect } from "../backend/database.mjs";
import { row } from "../netlify/functions/prompt-log.mjs";

const apply = process.argv.includes("--apply");
const commands = process.argv.includes("--commands");
const marks = ["[email]", "[phone]", "[sub]", "[secret]"];
const counts = { scanned: 0, "email command": 0, private: 0, "other text": 0, reclassified: 0 };
for (const mark of marks) counts[mark] = 0;

const { db, disconnect } = await connect();
const prompts = db.collection("prompts");
const writes = [];

for await (const { _id, text, kind, resolved } of prompts.find({}, { projection: { text: 1, kind: 1, resolved: 1 } })) {
  counts.scanned++;
  const next = row({ text, kind, resolved });
  if (!next) { // an `aesel …` request: it should never have been stored
    counts.private++;
    writes.push({ deleteOne: { filter: { _id } } });
  } else if (next.text !== text) {
    const mark = marks.find((m) => next.text.includes(m) && !`${text}`.includes(m));
    counts[next.text === "email" ? "email command" : mark || "other text"]++; // other: trimmed or cut to length
    writes.push({ updateOne: { filter: { _id }, update: { $set: next } } });
  } else if (commands && (next.kind !== kind || next.resolved !== resolved)) {
    counts.reclassified++;
    writes.push({ updateOne: { filter: { _id }, update: { $set: { kind: next.kind, resolved: next.resolved } } } });
  }
}

if (apply) for (let i = 0; i < writes.length; i += 500) await prompts.bulkWrite(writes.slice(i, i + 500), { ordered: false });
await disconnect();

console.log(apply ? "Applied." : "Dry run. Pass --apply to change rows.");
console.table(counts);
process.exit(0);
