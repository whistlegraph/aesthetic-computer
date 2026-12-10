#!/usr/bin/env node
// garage.mjs — run AC's Garage cluster (S3-compatible object storage).
//
//   node storage/garage/garage.mjs install <node>   push config + install/update
//   node storage/garage/garage.mjs connect          introduce every node to the first
//   node storage/garage/garage.mjs layout           zones + capacities from nodes.json
//   node storage/garage/garage.mjs status [--json]  health, nodes, disk, buckets
//   node storage/garage/garage.mjs cli <node> ...   run the garage CLI on a node
//
// Nodes live in nodes.json. Secrets come from the vault's garage/.env
// (GARAGE_RPC_SECRET, GARAGE_ADMIN_TOKEN, GARAGE_METRICS_TOKEN) and never
// reach stdout. Nodes talk over the tailnet; a machine off the tailnet reaches
// a node through its `via` jump host.

import { readFileSync, writeFileSync, mkdtempSync, rmSync, copyFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join, dirname } from "node:path";
import { fileURLToPath } from "node:url";
import { spawnSync } from "node:child_process";
import { Socket } from "node:net";

const here = dirname(fileURLToPath(import.meta.url));
const repo = join(here, "..", "..");
const cluster = JSON.parse(readFileSync(join(here, "nodes.json"), "utf8"));
const names = Object.keys(cluster.nodes);

// 🔐 Secrets
function secrets() {
  const path =
    process.env.GARAGE_ENV || join(repo, "aesthetic-computer-vault", "garage", ".env");
  let text;
  try {
    text = readFileSync(path, "utf8");
  } catch {
    die(`no ${path} — unlock the vault (fish vault-tool.fish unlock)`);
  }
  const env = {};
  for (const line of text.split("\n")) {
    const m = line.match(/^([A-Z_]+)=(.*)$/);
    if (m) env[m[1]] = m[2];
  }
  for (const k of ["GARAGE_RPC_SECRET", "GARAGE_ADMIN_TOKEN", "GARAGE_METRICS_TOKEN"])
    if (!env[k]) die(`${k} missing from ${path}`);
  return env;
}

function node(name) {
  const n = cluster.nodes[name];
  if (!n) die(`unknown node "${name}" (have: ${names.join(", ")})`);
  return { name, ...n };
}

function render(n) {
  const s = secrets();
  const vars = {
    META_DIR: `${n.root}/meta`,
    DATA_DIR: `${n.root}/data`,
    RPC_PUBLIC_ADDR: `${n.tailnet}:3901`,
    RPC_SECRET: s.GARAGE_RPC_SECRET,
    ADMIN_TOKEN: s.GARAGE_ADMIN_TOKEN,
    METRICS_TOKEN: s.GARAGE_METRICS_TOKEN,
  };
  const tmpl = readFileSync(join(here, "garage.toml.tmpl"), "utf8");
  return tmpl.replace(/\{\{([A-Z_]+)\}\}/g, (_, k) => {
    if (!(k in vars)) die(`template asks for unknown {{${k}}}`);
    return vars[k];
  });
}

// 🔌 Reaching a node
function reachable(host, port, ms = 2500) {
  return new Promise((resolve) => {
    const sock = new Socket();
    const done = (ok) => (sock.destroy(), resolve(ok));
    sock.setTimeout(ms, () => done(false));
    sock.once("error", () => done(false));
    sock.connect(port, host, () => done(true));
  });
}

const routes = {};
async function sshArgs(n) {
  if (!routes[n.name]) {
    // Tailnet first, then the LAN, then through the jump host.
    let host = null;
    for (const h of [n.tailnet, n.lan].filter(Boolean))
      if (await reachable(h, 22)) { host = h; break; }
    if (!host && !n.via) die(`${n.name}: no ssh route (tailnet ${n.tailnet}, lan ${n.lan})`);
    routes[n.name] = [
      "-o", "BatchMode=yes",
      "-o", "ConnectTimeout=8",
      "-o", `HostKeyAlias=${n.name}`,
      ...(host ? [] : ["-J", n.via]),
      `${n.user}@${host || n.tailnet}`,
    ];
  }
  return routes[n.name];
}

async function ssh(n, command, { input, quiet } = {}) {
  const r = spawnSync("ssh", [...(await sshArgs(n)), command], {
    input,
    encoding: input instanceof Buffer ? undefined : "utf8",
    stdio: [input ? "pipe" : "ignore", "pipe", quiet ? "pipe" : "inherit"],
    maxBuffer: 64 << 20,
  });
  if (r.status !== 0) die(`ssh ${n.name}: exit ${r.status}`);
  return String(r.stdout);
}

function garageCmd(n) {
  return n.os === "macos"
    ? `/opt/homebrew/bin/garage -c ~/.config/garage/garage.toml`
    : `${n.sudo ? "sudo -n " : ""}/usr/local/bin/garage -c /etc/garage.toml`;
}

const cli = (n, args) => ssh(n, `${garageCmd(n)} ${args}`, { quiet: true });

// 🧰 Commands
async function install(name) {
  const n = node(name);
  const dir = mkdtempSync(join(tmpdir(), "garage-"));
  try {
    writeFileSync(join(dir, "garage.toml"), render(n), { mode: 0o600 });
    const script = n.os === "macos" ? "install-macos.sh" : "install-linux.sh";
    copyFileSync(join(here, script), join(dir, script));
    const tar = spawnSync("tar", ["-C", dir, "-cf", "-", "garage.toml", script]);
    if (tar.status !== 0) die("tar failed");
    const remote =
      `d=$(mktemp -d) && tar -xf - -C "$d" && ` +
      `${n.sudo ? "sudo -n " : ""}${n.volume ? "GARAGE_REQUIRE_MOUNT=1 " : ""}` +
      `bash "$d/${script}" "$d/garage.toml" ${cluster.version} '${n.root}' '${n.capacity}'; ` +
      `s=$?; rm -rf "$d"; exit $s`;
    process.stdout.write(await ssh(n, remote, { input: tar.stdout }));
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

async function nodeId(n) {
  const out = await cli(n, "node id -q");
  return out.trim().split("\n").pop();
}

async function connect() {
  const [first, ...rest] = names.map(node);
  for (const n of rest) {
    const id = await nodeId(n);
    console.log(`${first.name} → ${n.name} ${id.slice(0, 16)}…`);
    console.log((await cli(first, `node connect ${id}`)).trim());
  }
}

async function layout() {
  const ns = names.map(node);
  const first = ns[0];
  for (const n of ns) {
    const id = (await nodeId(n)).split("@")[0];
    // The id goes first: -t takes several values and would swallow it.
    await cli(first, `layout assign ${id} -z ${n.zone} -c ${n.capacity} -t ${n.name}`);
  }
  const show = await cli(first, "layout show");
  console.log(show.trim());
  const m = show.match(/apply --version (\d+)/);
  if (m) console.log((await cli(first, `layout apply --version ${m[1]}`)).trim());
}

// Admin API v2 over the tailnet (or LAN): the first node that answers.
async function admin(endpoint, { optional } = {}) {
  const token = secrets().GARAGE_ADMIN_TOKEN;
  for (const n of names.map(node)) {
    for (const host of [n.tailnet, n.lan].filter(Boolean)) {
      if (!(await reachable(host, 3903, 1500))) continue;
      const res = await fetch(`http://${host}:3903/v2/${endpoint}`, {
        headers: { Authorization: `Bearer ${token}` },
        signal: AbortSignal.timeout(5000),
      });
      if (!res.ok) {
        if (optional) return { via: n.name, body: null, error: `HTTP ${res.status}` };
        die(`${endpoint} on ${n.name}: HTTP ${res.status}`);
      }
      return { via: n.name, body: await res.json() };
    }
  }
  die("no node answered on :3903");
}

async function status(json) {
  const health = await admin("GetClusterHealth");
  const cs = await admin("GetClusterStatus");
  const buckets = await admin("ListBuckets", { optional: true }); // 500 until a layout applies
  const nodes = cs.body.nodes.map((x) => ({
    name: x.role?.tags?.[0] || x.hostname,
    id: x.id.slice(0, 16),
    zone: x.role?.zone ?? null,
    up: x.isUp,
    capacity: x.role?.capacity ?? null,
    dataFree: x.dataPartition?.available ?? null,
    dataTotal: x.dataPartition?.total ?? null,
    version: x.garageVersion,
  }));
  const report = {
    at: new Date().toISOString(),
    via: health.via,
    health: health.body,
    layoutVersion: cs.body.layoutVersion,
    nodes,
    buckets: buckets.body?.map((b) => ({ id: b.id.slice(0, 16), aliases: b.globalAliases })) ?? null,
  };
  if (json) return console.log(JSON.stringify(report, null, 2));
  const h = report.health;
  console.log(
    `garage ${h.status} · ${h.connectedNodes}/${h.knownNodes} nodes up · ` +
      `${h.partitionsAllOk}/${h.partitions} partitions whole · layout v${report.layoutVersion} (via ${report.via})`,
  );
  for (const n of nodes) {
    const gb = (b) => (b == null ? "?" : `${Math.round(b / 1e9)}G`);
    console.log(
      `  ${n.up ? "●" : "○"} ${String(n.name).padEnd(10)} ${String(n.zone ?? "-").padEnd(6)} ` +
        `cap ${gb(n.capacity).padStart(5)}  disk free ${gb(n.dataFree)}/${gb(n.dataTotal)}  ${n.version}`,
    );
  }
  if (!report.buckets) console.log("  buckets: unavailable (no layout applied yet?)");
  else console.log(`  buckets: ${report.buckets.map((b) => b.aliases.join(",") || b.id).join(" ") || "none"}`);
}

function die(msg) {
  console.error(`garage: ${msg}`);
  process.exit(1);
}

const [cmd, ...rest] = process.argv.slice(2);
if (cmd === "install") await install(rest[0] ?? die("install <node>"));
else if (cmd === "connect") await connect();
else if (cmd === "layout") await layout();
else if (cmd === "status") await status(rest.includes("--json"));
else if (cmd === "cli") {
  const n = node(rest[0] ?? die("cli <node> <args>"));
  process.stdout.write(await cli(n, rest.slice(1).join(" ")));
} else {
  console.log(readFileSync(fileURLToPath(import.meta.url), "utf8").split("\n").slice(1, 9).join("\n"));
}
