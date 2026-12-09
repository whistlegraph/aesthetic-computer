// aesel-install.mjs — what the Aesel installer says as it runs, so a failed
// install is something we can see and fix rather than someone else's quiet
// afternoon. The installer's counterpart to /api/boot-log.
//
// POST /api/aesel-install  one step of one run, sent by aesel.sh (also served
//                          as the aesel.app page itself)
// GET  /api/aesel-install  admins: recent runs, newest first, steps in order
//
// A run is one `curl … | sh`, named by a random id the script makes. Each step
// it reaches sends: the step, whether it worked, a short detail, how long the
// run has taken, and the machine's broad shape (OS, processor, shell name, how
// Node was found, whether `a` was free). No account, no IP address, no host or
// user name, no paths: the script strips $HOME and keeps to plain words, and
// this keeps only printable ASCII within the limits below. Records expire after
// 35 days, like the site's own measurement. AESEL_NO_REPORT=1 or DO_NOT_TRACK=1
// on the installer sends nothing.

import { connect } from "../../backend/database.mjs";
import { authorize, hasAdmin } from "../../backend/authorization.mjs";
import { respond } from "../../backend/http.mjs";

const COLLECTION = "aesel-installs";
const KEEP_MS = 35 * 24 * 60 * 60 * 1000;
const STEPS = new Set(["start", "node", "download", "unpack", "links", "done", "fail"]);
const clip = (value, max) => String(value ?? "").replace(/[^\x20-\x7e]/g, "").trim().slice(0, max);

let indexed = false;
async function installs(database) {
  const collection = database.db.collection(COLLECTION);
  if (!indexed) {
    await collection.createIndex({ expiresAt: 1 }, { name: "aesel_install_expiry", expireAfterSeconds: 0 });
    await collection.createIndex({ run: 1, receivedAt: 1 }, { name: "aesel_install_run" });
    indexed = true;
  }
  return collection;
}

export async function handler(event) {
  if (event.httpMethod === "OPTIONS") return respond(204, "");

  if (event.httpMethod === "GET") {
    const user = await authorize(event.headers);
    if (!user) return respond(401, { error: "Authentication required" });
    if (!(await hasAdmin(user))) return respond(403, { error: "Admin access required" });
    const limit = Math.min(200, Math.max(1, Number(event.queryStringParameters?.limit || 40)));
    const database = await connect();
    try {
      const records = await (await installs(database))
        .find({}, { projection: { _id: 0, expiresAt: 0 } })
        .sort({ receivedAt: -1 }).limit(limit * 8).toArray();
      const runs = new Map();
      for (const record of records) {
        if (!runs.has(record.run)) runs.set(record.run, { run: record.run, steps: [] });
        runs.get(record.run).steps.unshift(record);
      }
      return respond(200, { runs: [...runs.values()].slice(0, limit) });
    } finally {
      await database.disconnect();
    }
  }

  if (event.httpMethod !== "POST") return respond(405, { error: "Method not allowed" });
  let body;
  try { body = JSON.parse(event.body || "{}"); } catch { return respond(400, { error: "Invalid JSON" }); }
  const run = clip(body?.run, 40);
  const step = clip(body?.step, 16);
  if (!/^[a-z0-9]{8,40}$/.test(run) || !STEPS.has(step)) return respond(400, { error: "Invalid install report" });

  const now = Date.now();
  const at = Number(body.at);
  const record = {
    run, step,
    ok: body.ok !== false && body.ok !== "false",
    detail: clip(body.detail, 200),
    at: Number.isFinite(at) && at >= 0 ? Math.round(at) : null,
    version: clip(body.version, 32),
    os: clip(body.os, 24),
    arch: clip(body.arch, 24),
    shell: clip(body.shell, 16),
    node: clip(body.node, 32),
    shortcut: clip(body.shortcut, 8),
    via: clip(body.via, 8),
    receivedAt: new Date(now),
    expiresAt: new Date(now + KEEP_MS),
  };
  const database = await connect();
  try {
    await (await installs(database)).insertOne(record);
  } finally {
    await database.disconnect();
  }
  return respond(200, { ok: true });
}
