#!/usr/bin/env node
// ig.mjs — aesthetic.computer Instagram management CLI.
//
// This file only ever speaks the official "Instagram API with Instagram
// Login" (graph.instagram.com) — the lane xbox/live/marketing/publish.mjs
// opened for @oskiewar. No session cookies, no app login, no private mobile
// endpoint anywhere; that road ended in a `login_required` and a soft-locked
// account during a ban wave, and it is not worth revisiting.
//
// Credentials live in the vault, NOT this repo:
//   <aesthetic-computer>/vault/<account>/instagram.env
//     <PREFIX>_IG_USER_ID=...    prefix = OSKIEWAR / WHISTLEGRAPH / AESTHETIC
//     <PREFIX>_IG_TOKEN=...      60-day long-lived token — refresh monthly
//     <PREFIX>_SPACES_*          DO Spaces creds (fall back to shared ART_SPACES_*)
// The prefixed vars are honored from the environment first, then read out of
// the vault file, so `source instagram.env && ig.mjs ...` and a bare
// `ig.mjs ...` both work. Provisioning walkthrough: xbox/live/MARKETING.md.
//
// usage:
//   node toolchain/instagram/ig.mjs --as oskiewar me
//   node toolchain/instagram/ig.mjs --as oskiewar quota
//   node toolchain/instagram/ig.mjs --as oskiewar refresh
//   node toolchain/instagram/ig.mjs refresh --all         # monthly cron
//   node toolchain/instagram/ig.mjs --as oskiewar post reel.mp4 \
//        [--caption "..."] [--cover cover.jpg] [--audio-name "..."]
//        [--trial [manual|auto]] [--shorts | --no-shorts]
//   node toolchain/instagram/ig.mjs --as oskiewar insights <media-id>
//   node toolchain/instagram/ig.mjs --as oskiewar snapshot
//
// Every publish writes a sidecar <video>.instagram.json receipt with the
// media id and the exact metadata that was sent, and appends the same post to
// the account's ledger at social/instagram/<account>-ledger.json — the file
// Slab's Reels player reads. `insights --refresh` hangs the numbers on it.

import { existsSync, readFileSync, writeFileSync } from "node:fs";
import { spawnSync } from "node:child_process";
import { basename, join, resolve } from "node:path";
import { INSTAGRAM_ACCOUNTS, requireCredentials, credentialStatus, vaultPath as resolvedVaultPath, redactCredentials } from "../vault/credentials.mjs";

const root = resolve(import.meta.dirname, "../..");

const HOST = "https://graph.instagram.com";
const API_VERSION = "v25.0";

// Accounts and their service-specific credential fields live in the shared
// vault registry, also used by the MCP's availability tool.
const ACCOUNTS = INSTAGRAM_ACCOUNTS;

// ── tiny arg parser ──────────────────────────────────────────────────
const argv = process.argv.slice(2);
const flags = {};
const positional = [];
for (let i = 0; i < argv.length; i++) {
  const a = argv[i];
  if (a.startsWith("--")) {
    const key = a.slice(2);
    const next = argv[i + 1];
    if (next !== undefined && !next.startsWith("--")) { flags[key] = next; i++; }
    else flags[key] = true;
  } else positional.push(a);
}
const cmd = positional.shift();

function die(msg) { console.error(`✗ ${msg}`); process.exit(1); }

const mask = (t) => (t ? "[redacted]" : "(none)");

// ── account credentials ──────────────────────────────────────────────
function vaultPath(account) {
  return resolvedVaultPath(`${account}/instagram.env`);
}

function loadAccount(account) {
  if (!Object.hasOwn(ACCOUNTS, account)) die(`unknown account "${account}" — one of: ${Object.keys(ACCOUNTS).join(", ")}`);
  const prefix = ACCOUNTS[account];
  const resolved = requireCredentials(`instagram:${account}`);
  const envPath = resolved.path || (cmd === "refresh" ? vaultPath(account) : null);
  const get = name => resolved.values[name];
  const igUserId = get(`${prefix}_IG_USER_ID`);
  const token = get(`${prefix}_IG_TOKEN`);
  if (!igUserId || !token) {
    die(`@${account} is not provisioned yet — no ${prefix}_IG_USER_ID/${prefix}_IG_TOKEN ` +
        `in the environment and no ${envPath}.\n` +
        `  See the provisioning section of xbox/live/MARKETING.md.`);
  }
  return { account, prefix, envPath, igUserId, token, get };
}

// Provisioned means the credentials resolve — vault file or environment.
function isProvisioned(account) {
  return credentialStatus(`instagram:${account}`).state === "ready";
}

// ── graph calls ──────────────────────────────────────────────────────
// On failure this surfaces Meta's own error message, which is almost always
// the actual answer (expired token, bad scope, quota) — never a stack trace.
async function call(url, init = {}) {
  const secrets = { token: new URL(url).searchParams.get("access_token") };
  let response;
  try { response = await fetch(url, init); }
  catch (error) { throw new Error(redactCredentials(error.message, secrets)); }
  const body = await response.json().catch(() => ({}));
  if (!response.ok) {
    const err = body.error || body;
    // `message` is often the useless half. A reel that will not publish reports
    // `Fatal (code -1/2207032)` and nothing else, while the reason a person can
    // act on — "we limit how often you can post", an account restriction, a
    // media problem — rides in `error_user_title`/`error_user_msg`. Dropping
    // those turned 32 consecutive @menuband publish failures into one
    // indistinguishable word, and cost a day of guessing at the cause.
    const parts = [];
    if (err.message) parts.push(err.message);
    else if (Object.keys(err).length) parts.push(JSON.stringify(err));
    if (err.code !== undefined)
      parts.push(`(code ${err.code}${err.error_subcode ? `/${err.error_subcode}` : ""})`);
    if (err.error_user_title) parts.push(`· ${err.error_user_title}`);
    if (err.error_user_msg) parts.push(`· ${err.error_user_msg}`);
    // The trace id is what Meta asks for first in any support thread, and it is
    // the only handle on a failure whose message says nothing.
    if (err.fbtrace_id) parts.push(`[fbtrace ${err.fbtrace_id}]`);
    const e = new Error(redactCredentials(`${response.status} · ${parts.join(" ")}`, secrets));
    e.meta = err;
    throw e;
  }
  return body;
}

const api = (path) => `${HOST}/${API_VERSION}/${path}`;
const wait = (ms) => new Promise((done) => setTimeout(done, ms));

// ── me ───────────────────────────────────────────────────────────────
async function fetchMe(creds) {
  return call(api(`me?fields=user_id,username,account_type,followers_count,media_count` +
    `&access_token=${creds.token}`));
}

async function doMe(creds) {
  const me = await fetchMe(creds);
  console.log(`✓ @${me.username} · token ${mask(creds.token)} is alive`);
  console.log(`  user id    · ${me.user_id ?? creds.igUserId}`);
  console.log(`  type       · ${me.account_type}`);
  console.log(`  followers  · ${me.followers_count ?? "?"}`);
  console.log(`  media      · ${me.media_count ?? "?"}`);
}

// ── quota ────────────────────────────────────────────────────────────
async function fetchQuota(creds) {
  const body = await call(api(`${creds.igUserId}/content_publishing_limit` +
    `?fields=config,quota_usage&access_token=${creds.token}`));
  const row = body.data?.[0] || {};
  return { used: row.quota_usage ?? 0, total: row.config?.quota_total ?? 0 };
}

async function doQuota(creds) {
  const q = await fetchQuota(creds);
  console.log(`✓ content publishing quota · ${q.used}/${q.total} used in the last 24h` +
    ` · ${Math.max(0, q.total - q.used)} left`);
}

// ── refresh ──────────────────────────────────────────────────────────
// A long-lived token lasts 60 days and refreshes any time after its first
// 24 hours. Meta enforces the 24h rule server-side; we ask, and treat the
// "not old enough" answer as a graceful skip instead of precomputing ages.
// The refresh endpoint is unversioned in Meta's docs, so no v25.0 here.
async function refreshOne(account) {
  const creds = loadAccount(account);
  const body = await call(`${HOST}/refresh_access_token` +
    `?grant_type=ig_refresh_token&access_token=${creds.token}`);
  const newToken = body.access_token;
  if (!newToken) throw new Error(`refresh returned no access_token: ${JSON.stringify(body)}`);

  // Rewrite only the token line; every other byte of the vault file stays.
  if (!existsSync(creds.envPath)) {
    die(`refreshed, but ${creds.envPath} does not exist to persist it — ` +
        `new token ${mask(newToken)} is NOT saved. Create the vault file first.`);
  }
  const file = readFileSync(creds.envPath, "utf8");
  const tokenLine = new RegExp(`^${creds.prefix}_IG_TOKEN=.*$`, "m");
  if (!tokenLine.test(file)) {
    die(`no ${creds.prefix}_IG_TOKEN= line in ${creds.envPath} to rewrite — ` +
        `new token ${mask(newToken)} is NOT saved.`);
  }
  writeFileSync(creds.envPath, file.replace(tokenLine, () => `${creds.prefix}_IG_TOKEN=${newToken}`));

  const expires = new Date(Date.now() + (body.expires_in ?? 0) * 1000);
  console.log(`✓ @${account} · token refreshed ${mask(creds.token)} → ${mask(newToken)}`);
  console.log(`  expires · ${expires.toISOString()} (${Math.round((body.expires_in ?? 0) / 86400)} days)`);
  console.log(`  saved   · ${creds.envPath}`);
}

const tooFresh = (e) => /not old enough|24 hours/i.test(e.meta?.message || e.message || "");

async function doRefresh(creds) {
  try {
    await refreshOne(creds.account);
  } catch (e) {
    if (tooFresh(e)) {
      console.log(`• @${creds.account} · token is under 24h old — Meta refuses to refresh it yet. Nothing to do.`);
      return;
    }
    throw e;
  }
}

// The monthly cron entry point: refresh every account that has credentials,
// keep going past failures, and exit nonzero if any real failure happened
// so the cron mail actually fires.
async function doRefreshAll() {
  let failed = 0;
  for (const account of Object.keys(ACCOUNTS)) {
    if (!isProvisioned(account)) {
      console.log(`• @${account} · not provisioned — skipped (see xbox/live/MARKETING.md)`);
      continue;
    }
    try {
      await refreshOne(account);
    } catch (e) {
      if (tooFresh(e)) {
        console.log(`• @${account} · token is under 24h old — skipped`);
      } else {
        console.error(`✗ @${account} · ${e.message}`);
        failed++;
      }
    }
  }
  if (failed) process.exit(1);
}

// ── post (reel) ──────────────────────────────────────────────────────
// Meta cURLs `video_url` — the Instagram Login path has no local upload
// (resumable is Facebook Login only) — so the bytes go to DO Spaces first,
// public-read, same creds pattern as xbox/live/marketing/publish.mjs.
async function uploadPublic(creds, files) {
  const { S3Client, PutObjectCommand } = await import("@aws-sdk/client-s3");
  const endpoint = creds.get(`${creds.prefix}_SPACES_ENDPOINT`) ||
    process.env.ART_SPACES_ENDPOINT || "https://sfo3.digitaloceanspaces.com";
  const region = endpoint.match(/https:\/\/([^.]+)\./)?.[1] || "sfo3";
  const accessKeyId = creds.get(`${creds.prefix}_SPACES_KEY`) || process.env.ART_SPACES_KEY;
  const secretAccessKey = creds.get(`${creds.prefix}_SPACES_SECRET`) || process.env.ART_SPACES_SECRET;
  if (!accessKeyId || !secretAccessKey) {
    die(`no Spaces credentials — set ${creds.prefix}_SPACES_KEY/SECRET (or shared ART_SPACES_*)`);
  }
  const bucket = creds.get(`${creds.prefix}_SPACES_BUCKET`) ||
    process.env.ART_SPACES_BUCKET || "art-aesthetic-computer";
  const client = new S3Client({ endpoint, region,
    credentials: { accessKeyId, secretAccessKey } });
  // A per-upload stamp keeps same-day posts from overwriting each other's
  // hosted files (every staged reel is named reel.mp4 / cover.jpg).
  const stamp = new Date().toISOString().replace(/[:.]/g, "-");
  const prefix = `ig/${creds.account}/${stamp.slice(0, 10)}/${stamp.slice(11, 19)}`;
  const urls = {};
  for (const [name, path] of Object.entries(files)) {
    const key = `${prefix}/${basename(path)}`;
    await client.send(new PutObjectCommand({
      Bucket: bucket, Key: key, Body: readFileSync(path), ACL: "public-read",
      ContentType: path.endsWith(".mp4") ? "video/mp4"
        : path.endsWith(".png") ? "image/png" : "image/jpeg",
    }));
    urls[name] = `https://${bucket}.${endpoint.replace("https://", "")}/${key}`;
    console.log(`  ↑ ${urls[name]}`);
  }
  return urls;
}

async function doPost(creds) {
  const file = positional[0];
  if (!file) die(`usage: ig.mjs --as <account> post <video.mp4> [--caption "..."] [--cover img.jpg] [--audio-name "..."] [--collaborators user1,user2]`);
  const videoPath = resolve(process.cwd(), file);
  if (!existsSync(videoPath)) die(`video not found: ${videoPath}`);
  if (flags.caption === true) die(`--caption needs a value`);
  const caption = typeof flags.caption === "string" ? flags.caption : null;
  if (caption && caption.length > 2200) die(`caption is ${caption.length} chars — Meta's limit is 2200`);
  let coverPath = null;
  if (flags.cover) {
    coverPath = resolve(process.cwd(), String(flags.cover));
    if (!existsSync(coverPath)) die(`cover not found: ${coverPath}`);
  }
  // Renames the reel's original audio track — the name other users see when
  // they tap the audio. Meta only honors it on the first reel that mints the
  // audio; it cannot be edited after publish.
  const audioName = typeof flags["audio-name"] === "string" ? flags["audio-name"] : null;
  if (flags["audio-name"] === true) die(`--audio-name needs a value`);

  // Invite accounts as collaborators (comma-separated usernames, max 3).
  // Each invitee must accept before the reel appears on their profile.
  if (flags.collaborators === true) die(`--collaborators needs a value`);
  const collaborators = typeof flags.collaborators === "string"
    ? flags.collaborators.split(",").map((s) => s.trim().replace(/^@/, "")).filter(Boolean)
    : null;
  if (collaborators && collaborators.length > 3) die(`Instagram allows at most 3 collaborators`);

  // Trial reel: shown to non-followers first. "manual" (the default) waits
  // for a human to graduate it in the app; "auto" lets Instagram graduate it
  // to followers if it performs (SS_PERFORMANCE).
  const TRIAL = { manual: "MANUAL", auto: "SS_PERFORMANCE" };
  const trial = flags.trial ? TRIAL[flags.trial === true ? "manual" : String(flags.trial)] : null;
  if (flags.trial && !trial) die(`--trial takes manual or auto`);

  // Quota first — a spent budget should stop us before any bytes move.
  const quota = await fetchQuota(creds);
  console.log(`▸ quota ${quota.used}/${quota.total} used in the last 24h`);
  if (quota.total && quota.used >= quota.total) {
    die(`content publishing limit reached — try again after the 24h window rolls`);
  }

  console.log(`▸ uploading to Spaces…`);
  const urls = await uploadPublic(creds,
    { reel: videoPath, ...(coverPath ? { cover: coverPath } : {}) });

  const body = {
    media_type: "REELS",
    video_url: urls.reel,
    share_to_feed: true, // a reel that only lives in the Reels tab is invisible to followers
  };
  if (caption) body.caption = caption;
  if (urls.cover) body.cover_url = urls.cover;
  if (audioName) body.audio_name = audioName;
  if (collaborators?.length) body.collaborators = collaborators;
  if (trial) body.trial_params = { graduation_strategy: trial };
  const created = await call(api(`${creds.igUserId}/media?access_token=${creds.token}`), {
    method: "POST", headers: { "content-type": "application/json" },
    body: JSON.stringify(body),
  });
  console.log(`▸ container ${created.id}`);

  // Meta's own cadence: once a minute, no more than five; containers expire at 24h.
  let state = "IN_PROGRESS";
  for (let attempt = 0; attempt < 5 && state === "IN_PROGRESS"; attempt++) {
    await wait(60000);
    const status = await call(api(`${created.id}?fields=status_code,status&access_token=${creds.token}`));
    state = status.status_code;
    console.log(`  status ${state}${status.status ? ` — ${status.status}` : ""}`);
  }
  if (state !== "FINISHED") die(`container ended ${state} — nothing was published`);

  // `media_publish` can post the reel AND still answer 400. @menuband.app did
  // exactly that 33 times: every hourly run reported "Cannot Create Media",
  // every hourly run put another copy of the same waltz on the grid, and none
  // of them reached the ledger — which is why the account carried 33 more
  // posts than its record knew about, and why this looked like a publishing
  // ban instead of a publishing loop. So a refusal is not believed until the
  // account agrees: if the media count moved, the reel went up, and the honest
  // report is success with the id Meta declined to hand back.
  const before = (await fetchMe(creds)).media_count;
  let published;
  try {
    published = await call(api(`${creds.igUserId}/media_publish?access_token=${creds.token}`), {
      method: "POST", headers: { "content-type": "application/json" },
      body: JSON.stringify({ creation_id: created.id }),
    });
  } catch (error) {
    const after = (await fetchMe(creds).catch(() => ({}))).media_count;
    if (!(Number.isFinite(before) && Number.isFinite(after) && after > before)) throw error;
    const recent = await call(api(`${creds.igUserId}/media?fields=id&limit=1` +
      `&access_token=${creds.token}`)).catch(() => null);
    const id = recent?.data?.[0]?.id;
    console.log(`⚠ media_publish answered "${error.message}" but the account ` +
      `went ${before} → ${after} media — the reel published anyway.`);
    if (!id) throw new Error(
      `published despite the error, but its media id could not be read back — ` +
      `ledger it by hand before the lane reposts it`);
    published = { id };
  }
  console.log(`✓ published · ${published.id}`);

  // The permalink is the one field only Meta can supply, and only after the
  // publish — everything else we already know. A failure here is cosmetic, so
  // it must not cost us the receipt for a reel that is already live.
  let permalink = null;
  try {
    permalink = (await call(api(
      `${published.id}?fields=permalink&access_token=${creds.token}`))).permalink ?? null;
  } catch { /* leave null; `insights --refresh` fills it in later */ }

  const publishedAt = new Date().toISOString();
  const receipt = {
    mediaId: published.id,
    containerId: created.id,
    account: creds.account,
    publishedAt,
    permalink,
    videoUrl: urls.reel,
    coverUrl: urls.cover || null,
    caption,
    audioName,
    collaborators,
    trial,
    file: videoPath,
  };
  const sidecar = videoPath.replace(/\.[^.]+$/, "") + ".instagram.json";
  writeFileSync(sidecar, JSON.stringify(receipt, null, 2) + "\n");
  console.log(`✓ receipt · ${sidecar}`);

  appendLedger(creds.account, {
    mediaId: published.id,
    containerId: created.id,
    publishedAt,
    permalink,
    caption,
    source: relativeToRoot(videoPath),
    audioName,
    collaborators,
    trial,
    urls: { reel: urls.reel, ...(urls.cover ? { cover: urls.cover } : {}) },
    insights: null,
  });

  // The same reel goes up as a YouTube Short (toolchain/social/syndicate.mjs),
  // recorded on this ledger entry under platforms.youtube. The whistlegraph
  // trials do this by default; any other account opts in with --shorts.
  // Syndication never fails the post: a skip or an error is one log line.
  if (!flags["no-shorts"] && (flags.shorts || SHORTS_BY_DEFAULT.has(creds.account))) {
    const run = spawnSync(process.execPath, [join(root, "toolchain/social/syndicate.mjs"), videoPath,
      "--account", creds.account, "--media-id", String(published.id), "--caption", caption || ""],
      { cwd: root, stdio: "inherit", timeout: 15 * 60_000 });
    if (run.status !== 0) console.log(`⚠ shorts: syndicate exited ${run.status}`);
  }
}

const SHORTS_BY_DEFAULT = new Set(["whistlegraph"]);

// ── ledger ───────────────────────────────────────────────────────────
// The sidecar receipt sits next to one mp4 and answers "what did we send?".
// The ledger is the account's whole publishing history in one file, which is
// what a dashboard can actually read — Slab's Reels player merges these
// per-account ledgers alongside the oskiewar factory's own.
//
// `insights: null` is deliberate and load-bearing: it means "Meta has not
// measured this yet", which a reader must render as "—" rather than as a reel
// that got zero views. `insights --refresh` fills it in on a later pass.
const LEDGER_FORMAT = "ac.instagram.reel-ledger";

function ledgerPath(account) {
  return join(root, "social", "instagram", `${account}-ledger.json`);
}

function relativeToRoot(path) {
  return path.startsWith(root + "/") ? path.slice(root.length + 1) : path;
}

function readLedger(account) {
  const path = ledgerPath(account);
  if (!existsSync(path)) return { format: LEDGER_FORMAT, version: 1, account, posts: [] };
  const ledger = JSON.parse(readFileSync(path, "utf8"));
  ledger.posts ??= [];
  return ledger;
}

function writeLedger(account, ledger) {
  const path = ledgerPath(account);
  writeFileSync(path, JSON.stringify(ledger, null, 2) + "\n");
  return path;
}

function appendLedger(account, entry) {
  const ledger = readLedger(account);
  ledger.posts.push(entry);
  console.log(`✓ ledger · ${writeLedger(account, ledger)} (${ledger.posts.length} posts)`);
}

// ── insights ─────────────────────────────────────────────────────────
// `views` replaced `plays`/`impressions`, which Meta retired in April 2025.
// `reposts` and `reels_skip_rate` arrived 2025-12-03; skip rate measures the
// first three seconds, which is the only number that judges a hook.
const reelMetrics = ["views", "reach", "likes", "comments", "saved",
  "shares", "total_interactions", "reposts", "ig_reels_avg_watch_time",
  "ig_reels_video_view_total_time", "reels_skip_rate"];

// Meta rejects the WHOLE request if any single metric is unsupported, and which
// ones are supported drifts with the API version and the login path (`reposts`
// is documented but refused on Instagram Login). The error names the offenders,
// so drop exactly those and ask again — cheaper than a hardcoded list that rots.
const UNSUPPORTED = /does not support the metrics:\s*([a-z_,\s]+)/i;

async function pullInsights(mediaId, token, metrics = reelMetrics) {
  let body;
  try {
    body = await call(api(`${mediaId}/insights?metric=${metrics.join(",")}&access_token=${token}`));
  } catch (error) {
    const named = UNSUPPORTED.exec(error.message || "");
    const dropped = (named?.[1] || "").split(",").map((n) => n.trim()).filter(Boolean);
    const kept = metrics.filter((name) => !dropped.includes(name));
    // Only retry when the error actually narrowed the set — otherwise this is a
    // different failure (dead token, deleted post) and it belongs upstream.
    if (!kept.length || kept.length === metrics.length) throw error;
    return pullInsights(mediaId, token, kept);
  }
  return Object.fromEntries((body.data || []).map((row) =>
    [row.name, row.values?.[0]?.value ?? row.total_value?.value ?? null]));
}

async function doInsights(creds) {
  if (flags.refresh) return refreshLedgerInsights(creds);
  const mediaId = positional[0];
  if (!mediaId) die(`usage: ig.mjs --as <account> insights <media-id> | insights --refresh`);
  const values = await pullInsights(mediaId, creds.token);
  // --json prints the object and nothing else, so a machine (reelboy) can
  // read the same numbers a person does without scraping the table.
  if (flags.json) { console.log(JSON.stringify(values)); return; }
  console.log(`✓ insights · ${mediaId}`);
  const width = Math.max(...reelMetrics.map((m) => m.length));
  for (const metric of reelMetrics) {
    console.log(`  ${metric.padEnd(width)} · ${values[metric] ?? "—"}`);
  }
}

// ── comments ─────────────────────────────────────────────────────────
// The other half of a reel's feedback: what people actually typed under it.
// Replies ride along flattened — a nested answer is still feedback — and
// rows come back oldest-first so a digest reads as a conversation.
// Reelboy (reelboy.mjs beside this file) polls this and wakes an agent on
// new rows; it is also a plain CLI verb for reading a post's thread.
async function pullComments(mediaId, token, limit = 50) {
  const fields = "id,text,username,timestamp,like_count," +
    "replies{id,text,username,timestamp,like_count}";
  const body = await call(api(`${mediaId}/comments?fields=${fields}` +
    `&limit=${Math.min(50, limit)}&access_token=${token}`));
  const rows = [];
  for (const row of body.data || []) {
    rows.push({ id: row.id, text: row.text || "", username: row.username || "",
      at: row.timestamp || "", likes: row.like_count || 0 });
    for (const reply of row.replies?.data || [])
      rows.push({ id: reply.id, text: reply.text || "",
        username: reply.username || "", at: reply.timestamp || "",
        likes: reply.like_count || 0, replyTo: row.id });
  }
  rows.sort((a, b) => String(a.at).localeCompare(String(b.at)));
  return rows;
}

async function doComments(creds) {
  const mediaId = positional[0];
  if (!mediaId) die(`usage: ig.mjs --as <account> comments <media-id> [--json]`);
  const rows = await pullComments(mediaId, creds.token);
  if (flags.json) { console.log(JSON.stringify(rows)); return; }
  console.log(`✓ comments · ${mediaId} · ${rows.length}`);
  for (const row of rows)
    console.log(`  ${row.at} @${row.username}${row.replyTo ? " ↳" : ""}` +
      ` · ${row.text}${row.likes ? ` (♥${row.likes})` : ""}`);
}

// Walk the account's ledger and hang fresh numbers on every post. A post whose
// pull fails keeps whatever it had — one dead media id must not blank the rest.
async function refreshLedgerInsights(creds) {
  const ledger = readLedger(creds.account);
  if (!ledger.posts.length) die(`no posts in ${ledgerPath(creds.account)} yet`);
  let updated = 0, failed = 0;
  for (const post of ledger.posts) {
    if (!post.mediaId) continue;
    try {
      post.insights = await pullInsights(post.mediaId, creds.token);
      post.insightsAt = new Date().toISOString();
      // Captions are editable in the app long after publish, so Meta's copy is
      // the truth and what we sent is only what we sent. Re-sync both it and
      // the permalink rather than trusting the publish-time record forever.
      const live = await call(api(
        `${post.mediaId}?fields=permalink,caption&access_token=${creds.token}`));
      post.permalink = live.permalink ?? post.permalink ?? null;
      if (live.caption != null) post.caption = live.caption;
      updated++;
      const v = post.insights;
      console.log(`  ${post.mediaId} · views ${v.views ?? "—"} · reach ${v.reach ?? "—"}` +
        ` · ♥ ${v.likes ?? "—"} · saved ${v.saved ?? "—"}`);
    } catch (error) {
      failed++;
      console.log(`  ${post.mediaId} · ✗ ${error.message.slice(0, 90)}`);
    }
  }
  console.log(`✓ ledger · ${writeLedger(creds.account, ledger)}` +
    ` (${updated} refreshed${failed ? `, ${failed} failed` : ""})`);
}

// ── snapshot ─────────────────────────────────────────────────────────
// One JSON object shaped for social/accounts.json's `snapshots` arrays,
// ready to paste. Deliberately does not write the file — the ledger is
// append-by-hand so a human sees every number that lands in it.
async function doSnapshot(creds) {
  const me = await fetchMe(creds);
  console.log(JSON.stringify({
    date: new Date().toISOString().slice(0, 10),
    followers: me.followers_count ?? null,
    following: null, // graph.instagram.com does not expose follows_count on this path
    posts: me.media_count ?? null,
    notes: `From graph.instagram.com /me via ig.mjs; account_type ${me.account_type}`,
  }));
}

function doAccounts() {
  for (const account of Object.keys(ACCOUNTS))
    console.log(`${isProvisioned(account) ? "✓" : "•"} @${account} · ` +
      `${isProvisioned(account) ? "provisioned" : "not provisioned"} · ${vaultPath(account)}`);
}

// ── dispatch ─────────────────────────────────────────────────────────
// ── recent ───────────────────────────────────────────────────────────
// The account's posts from the last --hours (default 24), newest first, with
// the same insights a person reads. For the network report: --json only.
async function doRecent(creds) {
  const hours = Number(flags.hours ?? 24);
  if (!Number.isFinite(hours) || hours <= 0 || hours > 24 * 90) die("--hours must be 1..2160");
  const since = Date.now() - hours * 3600_000;
  const me = await fetchMe(creds);
  const fields = "id,caption,media_type,media_product_type,permalink,timestamp,like_count,comments_count";
  const posts = [];
  let url = api(`${creds.igUserId}/media?fields=${fields}&limit=25&access_token=${creds.token}`);
  for (let page = 0; url && page < 8; page++) {
    const body = await call(url);
    const rows = body.data || [];
    for (const row of rows) if (Date.parse(row.timestamp) >= since) posts.push(row);
    url = rows.length && Date.parse(rows.at(-1).timestamp) >= since ? body.paging?.next : null;
  }
  const out = [];
  for (const post of posts) {
    let insights = null;
    try { insights = await pullInsights(post.id, creds.token); } catch (error) { insights = { unavailable: error.message.slice(0, 120) }; }
    out.push({ id: post.id, at: post.timestamp, kind: post.media_product_type || post.media_type, permalink: post.permalink,
      caption: String(post.caption || "").split("\n")[0].slice(0, 100), likes: post.like_count ?? null, comments: post.comments_count ?? null, insights });
  }
  const report = { account: `@${me.username}`, followers: me.followers_count ?? null, media: me.media_count ?? null, hours, posts: out };
  if (flags.json) { console.log(JSON.stringify(report)); return; }
  console.log(`✓ @${me.username} · ${report.followers} followers · ${out.length} post(s) in ${hours}h`);
  for (const p of out) console.log(`  ${p.at} ${p.kind} views ${p.insights?.views ?? "—"} likes ${p.likes ?? "—"} · ${p.caption}`);
}

const COMMANDS = {
  recent: doRecent,
  accounts: doAccounts,
  me: doMe,
  quota: doQuota,
  refresh: doRefresh,
  post: doPost,
  insights: doInsights,
  comments: doComments,
  snapshot: doSnapshot,
};

function help(code = 0) {
  console.log(`ig.mjs — aesthetic.computer Instagram CLI (official graph.instagram.com only)

usage: node toolchain/instagram/ig.mjs --as <account> <command>
accounts: ${Object.keys(ACCOUNTS).join(" | ")}   (creds: <repo>/vault/<account>/instagram.env)

commands:
  accounts                 list aliases and vault provisioning state (no secrets)
  me                       account identity + follower/media counts (token health check)
  quota                    content_publishing_limit — posts used/allowed per 24h
  refresh                  refresh the 60-day token, rewrite the vault env file in place
  refresh --all            refresh every provisioned account (monthly cron; no --as needed)
  post <video.mp4> [--caption "..."] [--cover img.jpg] [--audio-name "..."]
       [--trial [manual|auto]]  trial reel: non-followers first; auto = SS_PERFORMANCE
       [--shorts|--no-shorts]   also post it as a YouTube Short (on by default for whistlegraph)
                           publish a reel: Spaces upload → container → poll → publish
  recent [--hours 24]      posts in the window with their insights (--json for machines)
  insights <media-id>      per-reel metrics (views, reach, skip rate, …; --json for machines)
  insights --refresh       pull metrics for every post in the account's ledger
  comments <media-id>      the post's comment thread, replies flattened (--json for machines)
                           and write them back (social/instagram/<acct>-ledger.json)
  snapshot                 print a social/accounts.json snapshots entry (does not write it)

Tokens are never printed in full. Provisioning a new account:
xbox/live/MARKETING.md → Provisioning.`);
  process.exit(code);
}

if (flags.help || cmd === "help") help(0);
if (!cmd || !COMMANDS[cmd]) help(cmd ? 1 : 0);

try {
  if (cmd === "accounts") {
    doAccounts();
  } else if (cmd === "refresh" && flags.all) {
    await doRefreshAll();
  } else {
    if (flags.as === true || !flags.as) {
      die(`--as <account> is required (${Object.keys(ACCOUNTS).join(" | ")})` +
          (cmd === "refresh" ? ` — or refresh --all for every account` : ""));
    }
    await COMMANDS[cmd](loadAccount(String(flags.as)));
  }
} catch (e) {
  die(e.message || String(e));
}
