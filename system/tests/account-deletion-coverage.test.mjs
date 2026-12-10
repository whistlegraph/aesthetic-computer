// node --test system/tests/account-deletion-coverage.test.mjs
// Keeps account deletion up to date with the code. It finds every MongoDB
// collection the server code names, learns which ones a purge writes by
// running one against the fakes, and fails on any collection in neither the
// purge nor account-deletion-map.mjs's LEFT, where each collection the purge
// leaves alone says why. A new kind of record has to be decided on before it
// can land.
//
// What the scan can see: `.collection("name")`, and `.collection(NAME)` where
// NAME is a string constant in the same file or imported from a relative
// module, across the server code (ROOTS), following the private products'
// links into the vault when they resolve. It cannot see a name built while
// the server runs; each of those is in DYNAMIC with what it can be, so a new
// one fails until someone looks. It does not know which fields a collection
// holds, so it asks about every collection, personal or not, and the reasons
// in LEFT are the answer. Redis hashes are out of its sight.

import test from "node:test";
import assert from "node:assert/strict";
import { existsSync, readFileSync, readdirSync, statSync } from "node:fs";
import { dirname, join, relative, resolve } from "node:path";
import { fileURLToPath } from "node:url";
import { requestDeletion, runDueDeletions, GRACE_MS } from "../backend/account-deletion.mjs";
import { KEPT_FIELDS, LEFT } from "../backend/account-deletion-map.mjs";
import { T0, fakeDb, fakeDeps, later, user, world } from "./account-deletion-fakes.mjs";

const repo = join(dirname(fileURLToPath(import.meta.url)), "..", "..");
const ROOTS = ["system/netlify/functions", "system/backend", "shared", "lith", "session-server"];

// Names built at run time, by file and the expression the scan saw, with
// every collection each can be.
const CHATS = ["chat-system", "chat-clock", "chat-sotce"];
const MEDIA = ["paintings", "pieces", "tapes", "kidlisp", "whistlegraph-mints"];
const DYNAMIC = {
  "system/netlify/functions/chat-messages.mjs collectionName": CHATS,
  "system/netlify/functions/pruttivox.mjs collection": CHATS,
  "session-server/chat-manager.mjs collectionName": CHATS,
  "session-server/chat-manager.mjs instance.config.name": CHATS,
  "system/netlify/functions/media-collection.js template": MEDIA,
  "system/netlify/functions/track-media.mjs type": MEDIA,
  "system/netlify/functions/track-media-stream.mjs type": MEDIA,
  "system/backend/mime-feed-engine.mjs MEDIA_KINDS.kidlisp": MEDIA,
  "system/backend/profile-card.mjs collection": MEDIA,
  "system/backend/ac-oauth.mjs name": ["oauth-clients", "oauth-codes", "oauth-tokens"],
  "system/backend/choir-events.mjs name": ["choir-events", "app-devices", "choir-prefs", "choir-posts", "choir-invites"],
  "system/backend/whistlegraph-iap-store.mjs name": [
    "whistlegraph-iap-accounts", "whistlegraph-iap-notifications", "whistlegraph-iap-purchases",
    "ac-credit-wallets", "account-deletions", "account-tombstones",
  ],
  "shared/push.mjs APP_DEVICES": ["app-devices"],
  // The deletion's own loops over the names above.
  "system/backend/account-deletion.mjs name": [],
  "system/backend/account-deletion.mjs chat": CHATS,
  "system/backend/account-deletion.mjs template": ["chat-system-mutes", "chat-clock-mutes"],
  "system/backend/account-deletion-sweep.mjs name": [],
};

const CONST = /(?:export\s+)?const\s+([A-Za-z_]\w*)\s*=\s*(?:process\.env\.\w+\s*(?:\|\||\?\?)\s*)?(["'`])([^"'`$\n]+)\2/g;

function scan() {
  const files = [], unreadable = [];
  const walk = (dir) => {
    for (const name of readdirSync(dir)) {
      if (name === "node_modules" || name.startsWith(".")) continue;
      const path = join(dir, name);
      let stat;
      try { stat = statSync(path); } catch { unreadable.push(relative(repo, path)); continue; }
      if (stat.isDirectory()) { if (!/^(tests?|__tests__|fixtures)$/.test(name)) walk(path); }
      else if (/\.(mjs|js|cjs)$/.test(name) && !/\.test\.m?js$/.test(name)) files.push(path);
    }
  };
  for (const root of ROOTS) if (existsSync(join(repo, root))) walk(join(repo, root));

  const constants = new Map();
  const constantsOf = (path) => {
    if (!constants.has(path)) {
      const found = new Map();
      try { for (const m of readFileSync(path, "utf8").matchAll(CONST)) if (!found.has(m[1])) found.set(m[1], m[3]); } catch {}
      constants.set(path, found);
    }
    return constants.get(path);
  };

  const named = new Map(), dynamic = new Map();
  for (const file of files) {
    const text = readFileSync(file, "utf8");
    const where = relative(repo, file);
    const local = new Map(constantsOf(file));
    for (const im of text.matchAll(/import\s*\{([^}]+)\}\s*from\s*["'](\.[^"']+)["']/g)) {
      const theirs = constantsOf(resolve(dirname(file), im[2]));
      for (const part of im[1].split(",")) {
        const [original, alias = original] = part.trim().split(/\s+as\s+/).map((s) => s.trim());
        if (theirs.has(original)) local.set(alias, theirs.get(original));
      }
    }
    const line = (index) => text.slice(0, index).split("\n").length;
    for (const m of text.matchAll(/\.collection\(\s*(?:(["'`])([^"'`$]+)\1|([A-Za-z_][\w.]*))\s*[,)]/g)) {
      const name = m[2] ?? local.get(m[3]);
      const map = name ? named : dynamic;
      const key = name ?? `${where} ${m[3]}`;
      if (!map.has(key)) map.set(key, []);
      map.get(key).push(`${where}:${line(m.index)}`);
    }
    for (const m of text.matchAll(/\.collection\(\s*`[^`]*\$\{/g)) {
      const key = `${where} template`;
      if (!dynamic.has(key)) dynamic.set(key, []);
      dynamic.get(key).push(`${where}:${line(m.index)}`);
    }
  }
  return { files: files.length, unreadable, named, dynamic };
}

// The collections a purge writes, learned by running one. Some steps write
// only when there is something to retire, so the world has one of each.
async function purged() {
  // Rows that only some steps write to, when they exist.
  const seed = world();
  seed.paintings.push({ user: user.sub, code: "w1", wip: { id: "w", snapshot: "state1" } });
  Object.assign(seed, {
    "whistlegraph-mints": [{ _id: "m", user: user.sub }],
    "painting-states.files": [{ _id: "state1" }],
    "painting-states.chunks": [{ _id: "c1", files_id: "state1" }],
    "oskiewar-verified-matches": [{ _id: "v1", players: [{ subject: user.sub, handle: "me" }] }],
    "oskiewar-replays": [{ _id: "r1", fighters: ["@ME", "@THEM"], winner: "@ME" }],
  });
  const db = fakeDb(seed);
  const deps = fakeDeps(db);
  await requestDeletion(deps, { user, now: T0 });
  assert.deepEqual(await runDueDeletions(deps, { now: later(GRACE_MS) }), [{ state: "completed" }]);
  return db.writes;
}

const code = scan();

test("the scan reads the server code", (t) => {
  assert.ok(code.files > 100, `only ${code.files} files`);
  assert.ok(code.named.size > 100, `only ${code.named.size} collections`);
  if (code.unreadable.length) {
    t.diagnostic(`${code.unreadable.length} files could not be read (the private products' vault is not here?): ${code.unreadable.slice(0, 5).join(", ")}`);
  }
});

test("every name the scan cannot read is accounted for", () => {
  const unknown = [...code.dynamic].filter(([key]) => !DYNAMIC[key]);
  assert.deepEqual(
    unknown.map(([key, at]) => `${key} (${at[0]})`),
    [],
    "add each to DYNAMIC in this file, with every collection it can be",
  );
});

test("every collection the server code names is purged, or left alone for a stated reason", async () => {
  const writes = await purged();
  const names = new Set([...code.named.keys(), ...Object.values(DYNAMIC).flat()]);
  const missing = [...names].filter((name) => !writes.has(name) && !LEFT[name]).sort();
  assert.deepEqual(
    missing.map((name) => `${name} (${code.named.get(name)?.[0] || "dynamic"})`),
    [],
    "purge each in backend/account-deletion.mjs, or say in backend/account-deletion-map.mjs why it stays",
  );
});

test("the map says each thing once, with a reason, and lists nothing the code no longer names", async (t) => {
  const writes = await purged();
  const names = new Set([...code.named.keys(), ...Object.values(DYNAMIC).flat()]);
  for (const [name, reason] of Object.entries(LEFT)) {
    assert.ok(typeof reason === "string" && reason.length > 12, `${name} needs a reason`);
    assert.ok(!writes.has(name), `${name} is purged, so it does not belong in LEFT`);
  }
  for (const name of Object.keys(KEPT_FIELDS)) {
    assert.ok(names.has(name) || writes.has(name), `KEPT_FIELDS names ${name}, which nothing writes`);
  }
  // With part of the code unreadable, a missing name proves nothing.
  if (code.unreadable.length) return t.skip("part of the code could not be read");
  const stale = Object.keys(LEFT).filter((name) => !names.has(name));
  assert.deepEqual(stale, [], "the code no longer names these; take them out of LEFT");
});
