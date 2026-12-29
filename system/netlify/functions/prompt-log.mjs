// Prompt Log, 2026.09.03
// Record every prompt submission (anonymous) so the corpus of what people
// enter — including misses — is searchable and countable.
// POST: fire-and-forget from the prompt piece: { text, handled, sketched }
// GET (admin): ?q=substring&limit=N to search raw entries,
//              ?stats=1&since=ISO&limit=N for grouped top entries + totals.

import { existsSync } from "fs";
import { join, dirname } from "path";
import { fileURLToPath } from "url";
import { connect } from "../../backend/database.mjs";
import { authorize, hasAdmin } from "../../backend/authorization.mjs";
import { respond } from "../../backend/http.mjs";
import { commandDescriptions } from "../../public/aesthetic.computer/lib/prompt-commands.mjs";

const COLLECTION = "prompts";
const MAX_LENGTH = 256;

// Lines the prompt answers itself. No piece file exists for these, so the
// file lookup in `classify` cannot see them. The second list is what
// prompt.mjs routes and `commandDescriptions` leaves out.
const COMMANDS = new Set([
  ...Object.keys(commandDescriptions),
  ..."signup imnew hi bye email resize res source upload ul gutter nopan code-channel".split(" "),
]);

// In-memory per-source throttle (lith is a long-lived process). The source key
// exists only in this map for at most a minute and is never stored.
const RATE_LIMIT_PER_MIN = 30;
const rateBuckets = new Map();
function rateLimited(source) {
  const now = Date.now();
  const bucket = rateBuckets.get(source);
  if (!bucket || now - bucket.start > 60000) {
    if (rateBuckets.size > 10000) rateBuckets.clear();
    rateBuckets.set(source, { start: now, count: 1 });
    return false;
  }
  bucket.count += 1;
  return bucket.count > RATE_LIMIT_PER_MIN;
}

let disksDir = null;
try {
  disksDir = join(
    dirname(fileURLToPath(import.meta.url)),
    "../../public/aesthetic.computer/disks",
  );
  if (!existsSync(disksDir)) disksDir = null;
} catch {
  disksDir = null;
}

function pieceOnDisk(slug) {
  if (!disksDir || !/^[a-z0-9-]+$/i.test(slug)) return false;
  return (
    existsSync(join(disksDir, `${slug}.mjs`)) ||
    existsSync(join(disksDir, `${slug}.lisp`))
  );
}

const EMAIL = /[^\s@~<>()[\]"',;]+@[^\s@~<>()[\]"',;]+\.[a-z]{2,}/gi;
// +country numbers, 3-3-4 groups joined by - or . or a bracketed area code,
// and a bare run of 10 or 11 digits. Spaced digits are left: `line 100 200 3000`.
const PHONE = /(?<![\w$#.])(?:\+\d[\d\-. ()]{6,18}\d|(?:1[-.]?)?(?:\(\d{3}\) ?|\d{3}[-.])\d{3}[-.]\d{4}|\d{10,11})(?![\w.])/g;
const SUB = /\b(?:auth0|google-oauth2|oauth2|apple|github|email|sms)\|[\w|.:-]+/gi; // account ids, as typed to `mute`
// A long run of letters and digits is a pasted key or token; `eyJ` starts a JWT.
const key = (token) =>
  (/^[\w-]{24,}$/.test(token) && /[a-z]/i.test(token) && /\d/.test(token)) ||
  /^eyJ[\w-]{10,}\.[\w.-]+$/.test(token);

const head = (text) => text.split(/[\s~:]/)[0].toLowerCase();
// `aesel words` is a private request (see `aeselLine`): the prompt never
// sends one, and it is refused here too.
const hidden = (text) => /^aesel(\s+|~)(?!tui$)\S/i.test(text);

// A password typed into the prompt by mistake: one token of 8 or more that
// mixes letters, digits and marks no piece, $code, #code or @handle carries.
function secret(text) {
  if (/\s/.test(text) || text.length < 8 || /^[$#@'(]/.test(text) || /\.[a-z]{2,}\/|:\/\//i.test(text)) return false; // not a pasted address
  if (!/[a-z]/i.test(text) || !/\d/.test(text) || !/[^a-z0-9:~\-./,']/i.test(text)) return false;
  return !COMMANDS.has(head(text)) && !pieceOnDisk(head(text));
}

// Take contact details and secrets out of a line. Ordinary words stay.
// Safe to run twice: the placeholders match none of the patterns.
export function scrub(text) {
  text = `${text || ""}`.trim().slice(0, MAX_LENGTH);
  if (head(text) === "email") return "email"; // the argument is an address
  if (text.startsWith("(") || text.includes("\n")) return text.replace(EMAIL, "[email]"); // KidLisp is full of numbers
  if (secret(text)) return "[secret]";
  return text
    .replace(EMAIL, "[email]")
    .replace(SUB, "[sub]")
    .replace(PHONE, "[phone]")
    .replace(/\S+/g, (token) => (key(token) ? "[secret]" : token));
}

// A command line and not a sentence that opens with `no` or `new`: alone,
// with one argument, or with an argument that is not a plain word.
function commandLine(text) {
  const [first, ...rest] = text.split(/\s+/);
  if (!COMMANDS.has(head(first)) && !COMMANDS.has(first.toLowerCase())) return false;
  return rest.length <= 1 || rest.some((word) => /[^a-z']/i.test(word));
}

// The row as stored, or null for a line that is never stored. Every write
// passes through here, and so does the script that redacts old rows
// (system/scripts/redact-prompt-log-emails.mjs).
// `handled` and `sketched` are the prompt's own report, when there is one.
export function row({ text, kind, resolved, handled, sketched }) {
  if (hidden(`${text || ""}`.trim())) return null;
  text = scrub(text);
  if (!text) return null;
  if (text === "email") return { text, kind: "command", resolved: true };
  if (kind === "word") {
    // Trust the prompt first, then the command list: an old client sends no
    // flag, and a sketch row comes from the server with none.
    if (handled === true) return { text, kind: sketched ? "sketch" : "command", resolved: true };
    if (commandLine(text)) return { text, kind: "command", resolved: true };
  }
  return { text, kind, resolved };
}

// One row in the corpus. Also called by the server for entries it answers
// itself (a sketch), so they land even when the tab that typed them is gone.
export async function logPrompt(db, entry) {
  const stored = row(entry);
  if (!stored) return;
  const prompts = db.collection(COLLECTION);
  try {
    await prompts.createIndex({ createdAt: -1 });
    await prompts.createIndex({ text: 1 });
    await prompts.createIndex({ kind: 1, resolved: 1 });
  } catch {} // already there
  // Coarsen the timestamp to the hour so stored rows cannot be strung
  // into fine-grained submission sequences.
  const now = new Date();
  const hour = new Date(now);
  hour.setMinutes(0, 0, 0);
  await prompts.insertOne({ ...stored, day: now.toISOString().split("T")[0], createdAt: hour });
}

// Classify a submission: what kind of thing was entered, and did it resolve?
// `resolved: false` on kind "word" is the miss corpus. This sees only files
// and codes; `row` moves the prompt's own commands out of it.
async function classify(text, db) {
  const head = text.split(/\s+/)[0];

  if (text.startsWith("(") || text.includes("\n")) {
    return { kind: "kidlisp-source", resolved: true };
  }

  if (/^\$[a-z0-9]+$/i.test(head)) {
    const record = await db
      .collection("kidlisp")
      .findOne({ code: head.slice(1) }, { projection: { _id: 1 } });
    return { kind: "kidlisp-code", resolved: !!record };
  }

  if (head.startsWith("@")) return { kind: "user-piece", resolved: null };

  const slug = head.split(":")[0].split("~")[0];
  if (pieceOnDisk(slug) || pieceOnDisk(slug.toLowerCase()))
    return { kind: "piece", resolved: true };

  return { kind: "word", resolved: false };
}

export async function handler(event) {
  if (event.httpMethod === "OPTIONS") return respond(204, "");

  let database;
  try {
    database = await connect();
  } catch (err) {
    console.error("❌ Database connection failed:", err);
    return respond(500, { error: "Database connection failed" });
  }

  try {
    const prompts = database.db.collection(COLLECTION);

    if (event.httpMethod === "GET") {
      const user = await authorize(event.headers);
      if (!user) {
        await database.disconnect();
        return respond(401, { error: "Authentication required" });
      }
      if (!(await hasAdmin(user))) {
        await database.disconnect();
        return respond(403, { error: "Admin access required" });
      }

      const qs = event.queryStringParameters || {};
      const limit = Math.min(500, Math.max(1, Number(qs.limit || 50)));

      if (qs.stats) {
        const match = {};
        if (qs.since) match.createdAt = { $gte: new Date(qs.since) };
        if (qs.kind) match.kind = qs.kind;
        if (qs.resolved === "true") match.resolved = true;
        if (qs.resolved === "false") match.resolved = false;

        const top = await prompts
          .aggregate([
            { $match: match },
            {
              $group: {
                _id: "$text",
                count: { $sum: 1 },
                kind: { $first: "$kind" },
                resolved: { $first: "$resolved" },
                first: { $min: "$createdAt" },
                last: { $max: "$createdAt" },
              },
            },
            { $sort: { count: -1 } },
            { $limit: limit },
          ])
          .toArray();

        const totals = await prompts
          .aggregate([
            { $match: match },
            { $group: { _id: "$kind", count: { $sum: 1 } } },
            { $sort: { count: -1 } },
          ])
          .toArray();

        await database.disconnect();
        return respond(200, { top, totals });
      }

      const query = {};
      if (qs.q) {
        const escaped = qs.q.replace(/[.*+?^${}()|[\]\\]/g, "\\$&");
        query.text = { $regex: escaped, $options: "i" };
      }
      if (qs.kind) query.kind = qs.kind;

      const entries = await prompts
        .find(query)
        .sort({ createdAt: -1 })
        .limit(limit)
        .toArray();

      await database.disconnect();
      return respond(200, { entries });
    }

    if (event.httpMethod === "POST") {
      const source =
        event.headers?.["x-forwarded-for"]?.split(",")[0]?.trim() ||
        event.headers?.["client-ip"] || "unknown";
      if (rateLimited(source)) {
        await database.disconnect();
        return respond(429, { error: "Rate limited" });
      }

      const body = JSON.parse(event.body || "{}");
      const text = scrub(body.text);

      if (!text) {
        await database.disconnect();
        return respond(400, { error: "text required" });
      }

      const { kind, resolved } = await classify(text, database.db);
      await logPrompt(database.db, { text, kind, resolved, handled: body.handled, sketched: body.sketched });

      await database.disconnect();
      return respond(200, { success: true });
    }

    await database.disconnect();
    return respond(405, { error: "Method not allowed" });
  } catch (err) {
    console.error("❌ prompt-log error:", err);
    if (database) await database.disconnect();
    return respond(500, { error: "Internal server error" });
  }
}
