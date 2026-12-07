import { readFile, rename, writeFile } from "node:fs/promises";
import { homedir } from "node:os";
import { join } from "node:path";
import { isDeepStrictEqual } from "node:util";
import { pathToFileURL } from "node:url";
import { authority, catalogCollection, inviteOnly, readPolicy, space, spaceClient } from "../login-prototype/space-client.mjs";

export function desiredRecords(snapshot) {
  if (snapshot.format !== 1 || !Array.isArray(snapshot.entries) || !snapshot.entries.length) {
    throw Error("Expected a complete, nonempty AC artwork snapshot");
  }
  const records = new Map();
  for (const { kind, code, createdAt, creatorHandle } of snapshot.entries) {
    if (!["tape", "kidlisp"].includes(kind) || typeof code !== "string" ||
        !/^[a-zA-Z0-9_-]{1,128}$/.test(code) || new Date(createdAt).toISOString() !== createdAt) {
      throw Error("Invalid artwork metadata");
    }
    const key = kind + "-" + code;
    if (records.has(key)) throw Error("Duplicate artwork key " + key);
    records.set(key, {
      $type: catalogCollection, kind, code, createdAt,
      url: "https://aesthetic.computer/" + (kind === "tape" ? "!" : "$") + code,
      ...(creatorHandle ? { creatorHandle } : {}),
    });
  }
  return records;
}

export function changes(desired, existing) {
  const writes = [];
  for (const [rkey, value] of desired) {
    const previous = existing.get(rkey);
    if (isDeepStrictEqual(previous, value)) continue;
    if (previous && (previous.$type !== catalogCollection || previous.kind !== value.kind || previous.code !== value.code)) {
      throw Error("Conflicting catalog entry " + rkey);
    }
    writes.push({ $type: "com.atproto.space.applyWrites#" + (previous ? "update" : "create"),
      collection: catalogCollection, rkey, value });
  }
  for (const [rkey, value] of existing) {
    if (!desired.has(rkey) && value.$type === catalogCollection && ["tape", "kidlisp"].includes(value.kind) &&
        rkey === value.kind + "-" + value.code) {
      writes.push({ $type: "com.atproto.space.applyWrites#delete", collection: catalogCollection, rkey });
    }
  }
  return writes;
}

async function rpc(session, method, query, body) {
  const path = "/xrpc/com.atproto.space." + method + (query ? "?" + new URLSearchParams(query) : "");
  const response = await session.fetchHandler(path, body && {
    method: "POST", headers: { "Content-Type": "application/json" }, body: JSON.stringify(body),
  });
  const result = await response.json();
  if (!response.ok) {
    if (method === "listRecords" && result.error === "RepoNotFound") return { records: [] };
    const error = Error(method + " " + response.status + " " + (result.error || "unknown error"));
    error.keyRejected = method === "applyWrites" && result.error === "InvalidRequest" && result.message === "Unacceptable slur in record key";
    throw error;
  }
  return result;
}

async function readCatalog(session) {
  const existing = new Map();
  const seen = new Set();
  let cursor;
  do {
    const page = await rpc(session, "listRecords", {
      space, repo: authority, collection: catalogCollection, limit: "1000", ...(cursor ? { cursor } : {}),
    });
    for (const row of page.records) {
      if (row.collection !== catalogCollection || !row.value || existing.has(row.rkey)) throw Error("Invalid catalog page");
      existing.set(row.rkey, row.value);
    }
    cursor = page.cursor;
    if (cursor && seen.has(cursor)) throw Error("Repeated catalog cursor");
    seen.add(cursor);
  } while (cursor);
  return existing;
}

// The PDS rejects the entire transaction when a generated AC code trips its
// record-key filter. Isolate that entry and keep the PDS decision across runs.
export async function applyBatch(writes, send, hold) {
  try {
    await send(writes);
  } catch (error) {
    if (!error.keyRejected) throw error;
    if (writes.length === 1) {
      if (!writes[0].$type.endsWith("#create")) throw error;
      await hold(writes[0].rkey);
      return;
    }
    const split = Math.floor(writes.length / 2);
    await applyBatch(writes.slice(0, split), send, hold);
    await applyBatch(writes.slice(split), send, hold);
  }
}

async function run() {
  const [file, mode] = process.argv.slice(2);
  if (!file || !["--inventory", "--apply"].includes(mode)) throw Error("Usage: sync.mjs SNAPSHOT --inventory|--apply");
  const desired = desiredRecords(JSON.parse(await readFile(file, "utf8")));
  const counts = { tape: 0, kidlisp: 0 };
  for (const { kind } of desired.values()) counts[kind]++;
  if (mode === "--inventory") return console.log(JSON.stringify(counts));
  const session = await spaceClient(undefined, true).restore(authority);
  const policy = await readPolicy(session);
  if (!policy.ok || !inviteOnly((await policy.json()).policy)) throw Error("Expected the invite-only AC Space");
  const holdFile = join(homedir(), ".local/state/aesthetic-computer/at-space/artwork-held.json");
  let held;
  try { held = new Set(JSON.parse(await readFile(holdFile, "utf8"))); }
  catch (error) { if (error.code !== "ENOENT") throw error; held = new Set(); }
  const existing = await readCatalog(session);
  for (const key of held) if (!existing.has(key)) desired.delete(key);
  const writes = changes(desired, existing);
  let applied = 0;
  const send = async batch => {
    await rpc(session, "applyWrites", null, { space, repo: authority, writes: batch });
    applied += batch.length;
  };
  const hold = async key => {
    held.add(key);
    desired.delete(key);
    const tmp = holdFile + "." + process.pid;
    await writeFile(tmp, JSON.stringify([...held]), { mode: 0o600 });
    await rename(tmp, holdFile);
  };
  for (let i = 0; i < writes.length; i += 50) {
    await applyBatch(writes.slice(i, i + 50), send, hold);
  }
  if (writes.length && changes(desired, await readCatalog(session)).length) throw Error("Catalog readback mismatch");
  console.log(JSON.stringify({ time: new Date().toISOString(), ...counts, synced: desired.size, writes: applied, held: counts.tape + counts.kidlisp - desired.size, verified: true }));
}

if (process.argv[1] && pathToFileURL(process.argv[1]).href === import.meta.url) {
  run().catch(error => { console.error(error.message); process.exitCode = 1; });
}
