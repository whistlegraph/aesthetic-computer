// Rax on a named FF1. ff-cli owns signing keys and normal cast transport.
import { execFile } from "node:child_process";
import { mkdtemp, readFile, rm, writeFile } from "node:fs/promises";
import { homedir, tmpdir } from "node:os";
import { join } from "node:path";
import { promisify } from "node:util";
import { randomUUID } from "node:crypto";

const exec = promisify(execFile);
const name = process.env.RAX_FF1_DEVICE || "art-computer";
// FF OS keys the browser profile to the artwork. Keep it through boot and recast.
const liveItemId = "adce2c44-d937-591b-8abb-ffcc641d37e8";
const liveUrl = "https://rax.ac/?console=ff1";
const isLive = source => source === liveUrl || source === "https://rax.ac/";

async function device() {
  const base = process.env.XDG_CONFIG_HOME || join(homedir(), ".config");
  const config = JSON.parse(await readFile(join(base, "ff-cli/config.json"), "utf8"));
  const selected = config.ff1Devices?.devices?.find(entry => entry.name === name);
  if (!selected?.host || !selected.id) throw new Error("Configure the named FF1 with ff-cli device add --host, --name and --id.");
  const status = await request(selected, "/api/status");
  if (status.device_id !== selected.id) throw new Error("The responding FF1 differs from the configured device ID. Check its address.");
  return { selected, status };
}

async function request(target, path, payload) {
  const response = await fetch(new URL(path, target.host), {
    method: payload ? "POST" : "GET",
    headers: { "Content-Type": "application/json", ...(target.apiKey && { "API-KEY": target.apiKey }) },
    body: payload && JSON.stringify(payload),
    redirect: "error", signal: AbortSignal.timeout(12000),
  });
  const data = await response.json();
  if (!response.ok || data.error || data.message?.ok === false) {
    throw new Error(`FF1 ${path}: ${data.error?.code || data.message?.error || response.status}`);
  }
  return data;
}

export async function ff1Status() {
  const { selected, status } = await device();
  const summary = { device: name, id: status.device_id, version: status.version, branch: status.branch, lan: status.control?.lan };
  try {
    const { message } = await request(selected, "/api/cast", { command: "checkStatus", request: {} });
    const source = message?.items?.[message.index ?? 0]?.source;
    let ff1Sessions;
    if (isLive(source)) {
      // These are self-reported FF1 sessions. A playlist identifies the artwork;
      // multiple screens can run it, so never pick one as this device's account.
      const people = await fetch(new URL('people', liveUrl), { signal: AbortSignal.timeout(4000) })
        .then(r => r.ok ? r.json() : null).catch(() => null);
      ff1Sessions = Array.isArray(people?.ff1Sessions) ? people.ff1Sessions : null;
    }
    return { ...summary, ff1Sessions, playingRax: isLive(source), playingDevelopment: Boolean(source && source === process.env.RAX_FF1_DEV_URL), renderStatus: message?.renderStatus, playlistId: message?.playlist?.id };
  } catch (err) {
    return { ...summary, playbackError: err.message };
  }
}

export async function ff1Play({ atBoot = false, development = false } = {}) {
  if (typeof development !== "boolean") throw new Error("development must be a boolean.");
  if (development && atBoot) throw new Error("Use the production Rax address for the saved boot playlist.");
  const source = development ? process.env.RAX_FF1_DEV_URL : liveUrl;
  if (!source) throw new Error("Set RAX_FF1_DEV_URL to your reachable Rax development server.");
  const url = new URL(source);
  if (!["http:", "https:"].includes(url.protocol) || url.username || url.password) throw new Error("Use an HTTP or HTTPS Rax address without credentials.");
  if (typeof atBoot !== "boolean") throw new Error("atBoot must be a boolean.");
  const { selected, status } = await device();
  if (atBoot && status.control?.lan !== "open") throw new Error("This FF1 boot-playlist adapter requires open LAN control.");
  const dir = await mkdtemp(join(tmpdir(), "rax-ff1-"));
  try {
    const file = join(dir, "rax.json");
    const id = randomUUID();
    const playlist = {
      dpVersion: "1.1.0", id, title: "Rax", slug: "rax", created: new Date().toISOString(),
      items: [{ id: development ? randomUUID() : liveItemId, title: "Rax", source, license: "open", duration: 86400,
        provenance: { type: "offChainURI" } }],
    };
    await writeFile(file, JSON.stringify(playlist), { mode: 0o600 });
    const cli = (args) => exec("ff-cli", args, { cwd: dir, timeout: 60000 });
    await cli(["sign", file]);
    await cli(["validate", file]);
    if (atBoot) {
      const signed = JSON.parse(await readFile(file, "utf8"));
      const reply = await request(selected, "/api/cast", {
        command: "displayPlaylist", request: { dp1_call: signed, intent: { action: "display_at_boot" } },
      });
      if ((reply.message ?? reply).ok !== true) throw new Error("FF1 did not acknowledge the boot playlist.");
    } else {
      await cli(["display", file, "-d", name]);
    }
    return { device: name, accepted: true, atBoot, playlistId: id, source };
  } finally {
    await rm(dir, { recursive: true, force: true });
  }
}
