#!/usr/bin/env node
// 🗄️ Garage probe: AC's S3 cluster (storage/garage) for the wallpaper's
// constellation, carried in the infra snapshot as `garage`.
//
// Two levels, so it never needs more than it has:
//   - every node's admin port answers GET /health with no token: up or not,
//     and whether that node sees quorum (200) or not (503);
//   - with a read-only admin token it also asks the cluster itself
//     (GetClusterHealth, GetClusterStatus, ListBuckets, GetBucketInfo): which
//     nodes the cluster sees up, their free disk, and what the buckets hold.
//     A node this Mac cannot reach (a droplet on a tailnet it is not on) is
//     drawn from the cluster's view rather than as down.
//
// The token is scoped to exactly those calls (see storage/garage/README.md)
// and read from $GARAGE_STATUS_TOKEN or ~/.config/garage/status.token.
//
//   node toolchain/analytics/ac-garage-probe.mjs   one snapshot to stdout
import { readFileSync } from "node:fs";
import { homedir } from "node:os";
import { join, dirname } from "node:path";
import { fileURLToPath } from "node:url";

const here = dirname(fileURLToPath(import.meta.url));
const NODES = join(here, "..", "..", "storage", "garage", "nodes.json");
const TEMPLATE = join(here, "..", "..", "storage", "garage", "garage.toml.tmpl");
const TIMEOUT_MS = 3000;
const SLOW_MS = 600;

function token() {
  if (process.env.GARAGE_STATUS_TOKEN) return process.env.GARAGE_STATUS_TOKEN.trim();
  try {
    return readFileSync(join(homedir(), ".config", "garage", "status.token"), "utf8").trim();
  } catch {
    return "";
  }
}

async function health(host) {
  const t0 = performance.now();
  try {
    const res = await fetch(`http://${host}:3903/health`, { signal: AbortSignal.timeout(TIMEOUT_MS) });
    await res.arrayBuffer();
    return { host, answered: true, quorum: res.status === 200, ms: Math.round(performance.now() - t0) };
  } catch {
    return { host, answered: false, quorum: false, ms: null };
  }
}

async function api(host, call, bearer, query = "") {
  const res = await fetch(`http://${host}:3903/v2/${call}${query}`, {
    headers: { authorization: `Bearer ${bearer}` },
    signal: AbortSignal.timeout(TIMEOUT_MS),
  });
  if (!res.ok) throw new Error(`${call} ${res.status}`);
  return res.json();
}

/** One snapshot, or null when there is no cluster on record. `state`
 *  remembers which address of each node answered last. */
export async function probeGarage(state = {}) {
  let cluster;
  try {
    cluster = JSON.parse(readFileSync(NODES, "utf8"));
  } catch {
    return null;
  }
  const routes = (state.routes ||= {});
  const entries = Object.entries(cluster.nodes);

  // Each node by the address that answered last, then its others.
  const probes = await Promise.all(entries.map(async ([name, n]) => {
    const hosts = [...new Set([routes[name], n.tailnet, n.lan].filter(Boolean))];
    for (const host of hosts) {
      const r = await health(host);
      if (r.answered) { routes[name] = host; return { name, ...r }; }
    }
    return { name, answered: false, quorum: false, ms: null };
  }));

  // The cluster's own view, from the first node that answered.
  let view = null;
  const bearer = token();
  const entry = probes.find(p => p.answered);
  if (bearer && entry) {
    try {
      const [h, s, buckets] = await Promise.all([
        api(entry.host, "GetClusterHealth", bearer),
        api(entry.host, "GetClusterStatus", bearer),
        api(entry.host, "ListBuckets", bearer).catch(() => []),
      ]);
      const infos = await Promise.all(buckets.slice(0, 32).map(b =>
        api(entry.host, "GetBucketInfo", bearer, `?id=${b.id}`).catch(() => null)));
      view = { health: h, status: s, buckets, infos: infos.filter(Boolean) };
    } catch {}
  }

  // Each node keeps replication_factor / nodes of what the buckets hold; its
  // room is what is left of its share (its capacity) or of its disk, whichever
  // is less. jastow's disk is a whole drive, so its share is the real limit.
  let rf = 1;
  try { rf = Number(readFileSync(TEMPLATE, "utf8").match(/^replication_factor\s*=\s*(\d+)/m)?.[1]) || 1; } catch {}
  const stored = view ? view.infos.reduce((a, b) => a + (b.bytes || 0), 0) : null;
  const perNode = stored == null ? null : (stored * Math.min(rf, entries.length)) / entries.length;

  const byName = new Map();
  for (const n of view?.status.nodes || []) byName.set(n.role?.tags?.[0] || n.hostname, n);

  const nodes = entries.map(([name, n], i) => {
    const p = probes[i], seen = byName.get(name);
    const up = seen ? seen.isUp : p.answered;
    const ms = p.ms;
    return {
      name, zone: n.zone,
      state: !up ? "down" : ms != null && ms > SLOW_MS ? "slow" : "up",
      ms,
      // Reached from here, or only seen by the cluster.
      direct: p.answered,
      free: seen?.dataPartition?.available ?? null,
      total: seen?.dataPartition?.total ?? null,
      capacity: seen?.role?.capacity ?? null,
      room: seen?.role?.capacity != null && perNode != null
        ? Math.max(0, Math.min(seen.dataPartition?.available ?? Infinity, seen.role.capacity - perNode))
        : null,
    };
  });

  const h = view?.health;
  const anyQuorum = probes.some(p => p.quorum);
  const status = h?.status || (anyQuorum ? "healthy" : probes.some(p => p.answered) ? "unavailable" : "down");
  return {
    observedAt: Date.now() / 1000,
    status, // healthy | degraded | unavailable | down
    nodesUp: h?.connectedNodes ?? nodes.filter(n => n.state !== "down").length,
    nodesKnown: h?.knownNodes ?? nodes.length,
    partitions: h?.partitions ?? null,
    partitionsOk: h?.partitionsAllOk ?? null,
    buckets: view ? view.buckets.length : null,
    objects: view ? view.infos.reduce((a, b) => a + (b.objects || 0), 0) : null,
    bytes: stored,
    nodes,
  };
}

if (process.argv[1] && fileURLToPath(import.meta.url) === process.argv[1]) {
  console.log(JSON.stringify(await probeGarage(), null, 2));
}
