// Mesh is a local view of the active Tailscale or Headscale profile. Keep
// only the display fields. In particular, don't retain login URLs, keys,
// other users' accounts, or public endpoints from the daemon's response.
import { execFile } from "node:child_process";
import { accessSync, constants } from "node:fs";
import { isIP } from "node:net";
import { delimiter, isAbsolute, join } from "node:path";
import { promisify } from "node:util";

const execute = promisify(execFile);
const REFRESH_MS = 5000;
const CHECK_MS = 60000;

export function tailscalePath() {
  const binary = process.platform === "win32" ? "tailscale.exe" : "tailscale";
  const paths = (process.env.PATH || "").split(delimiter).filter(isAbsolute).map(dir => join(dir, binary));
  // The app's CLI matches the running network extension on macOS.
  if (process.platform === "darwin") paths.unshift("/Applications/Tailscale.app/Contents/MacOS/Tailscale");
  if (process.platform === "win32" && process.env.ProgramFiles) paths.push(join(process.env.ProgramFiles, "Tailscale", binary));
  return paths.find(file => {
    try { accessSync(file, constants.X_OK); return true; } catch { return false; }
  });
}

const label = value => typeof value === "string" ? value
  .replace(/[\x00-\x1f\x7f-\x9f\u200b-\u200f\u2028-\u202e\u2066-\u2069]/g, "")
  .trim().slice(0, 255) : "";

function machine(node) {
  const dns = label(node.DNSName).replace(/\.$/, "");
  const os = label(node.OS);
  const ips = (node.TailscaleIPs || []).filter(ip => typeof ip === "string" && isIP(ip));
  const ip = ips.find(ip => isIP(ip) === 4) || ips[0] || "";
  return {
    id: JSON.stringify([node.ID, ip, dns]),
    name: dns.split(".")[0] || label(node.HostName) || ip || "Unnamed",
    dns, ip, os: os.replace(/^(linux|windows|android)$/, value => value[0].toUpperCase() + value.slice(1)),
    online: node.Online === true,
    handshake: Date.parse(node.LastHandshake) > 0 ? node.LastHandshake : null,
    rx: Number(node.RxBytes) || 0, tx: Number(node.TxBytes) || 0,
  };
}

export function meshSnapshot(data) {
  if (data?.BackendState !== "Running" || !data.Self) {
    const message = {
      NeedsLogin: "Sign in to Tailscale.",
      NeedsMachineAuth: "Waiting for device approval.",
      Stopped: "Tailscale is disconnected.",
      Starting: "Connecting to Tailscale…",
    }[data?.BackendState];
    return { message: typeof message === "string" ? message : "Tailscale is unavailable.", peers: [] };
  }
  const self = machine(data.Self);
  const network = label(data.CurrentTailnet?.Name) || label(data.MagicDNSSuffix) || "Tailscale";
  const peers = Object.values(data.Peer || {}).map(machine)
    .sort((a, b) => b.online - a.online || a.name.localeCompare(b.name, undefined, { numeric: true }));
  return { network, self, peers, id: JSON.stringify([network, self.id]), time: Date.now() };
}

// Count only bytes added by peers in both samples. Joining, leaving and
// counter resets must not look like bursts of traffic.
function bytesPerSecond(before, after) {
  const old = new Map(before.peers.map(peer => [peer.id, peer]));
  let bytes = 0;
  for (const peer of after.peers) {
    const prev = old.get(peer.id);
    if (prev) bytes += Math.max(0, peer.rx - prev.rx) + Math.max(0, peer.tx - prev.tx);
  }
  return Math.round(bytes * 1000 / (after.time - before.time));
}

async function run(args, signal) {
  const file = tailscalePath();
  if (!file) throw Object.assign(new Error(), { code: "ENOENT" });
  return (await execute(file, args, {
    signal, timeout: 4500, maxBuffer: 8 * 1024 * 1024, windowsHide: true,
  })).stdout;
}

// A discovery reply alone doesn't prove packets can cross the tunnel.
// Only test the one peer the user chose, and never pass a name to a shell.
async function probe(call, ip, signal) {
  for (const tunnel of [true, false]) {
    if (signal.aborted) return;
    const args = ["ping", ...(tunnel ? ["--tsmp"] : []), "--c=1", "--timeout=2s", ip];
    try {
      const reply = await call(args, signal);
      if (!/^pong from /mi.test(reply)) continue;
      if (!tunnel) return "Discovery only";
      return reply.match(/\bin (\d+(?:\.\d+)?(?:µs|ms|s))\b/)?.[1] || "Reached";
    } catch (error) {
      if (signal.aborted) return;
      if (!/timed out|no reply/i.test([error.stdout, error.stderr].join(" "))) return "Check failed";
    }
  }
  return "No reply";
}

export class Mesh {
  constructor({ redraw, close, call = run }) {
    this.redraw = redraw;
    this.close = close;
    this.call = call;
    this.controller = new AbortController();
    this.snapshot = { peers: [], message: "Reading Tailscale…" };
    this.index = 0;
    this.pageSize = 1;
    this.rates = [];
    this.results = new Map();
  }

  get peers() { return this.snapshot.peers; }
  get current() { return this.peers[this.index]; }
  get closed() { return this.controller.signal.aborted; }

  async refresh() {
    if (this.closed || this.loading) return;
    clearTimeout(this.timer);
    this.loading = true;
    let next;
    try {
      next = meshSnapshot(JSON.parse(await this.call(["status", "--json"], this.controller.signal)));
    } catch (error) {
      const message = error.code === "ENOENT" ? "Tailscale CLI not found." : "Cannot read Tailscale status.";
      next = { message, peers: [] };
    }
    if (this.closed) return;
    this.loading = false;
    const previous = this.current?.id;
    if (this.snapshot.id !== next.id) {
      this.cancelCheck();
      this.results.clear();
      this.rates = [];
      this.index = 0;
    } else {
      if (next.time - this.snapshot.time >= 1000) {
        this.rates = [...this.rates.slice(-11), bytesPerSecond(this.snapshot, next)];
      }
      const index = next.peers.findIndex(peer => peer.id === previous);
      this.index = index < 0 ? Math.max(0, Math.min(this.index, next.peers.length - 1)) : index;
      const online = new Set(next.peers.filter(peer => peer.online).map(peer => peer.id));
      if (this.checking && !online.has(this.checking)) this.cancelCheck();
      for (const [id, result] of this.results) {
        if (!online.has(id) || Date.now() - result.time >= CHECK_MS) this.results.delete(id);
      }
    }
    this.snapshot = next;
    this.timer = setTimeout(() => this.refresh(), REFRESH_MS);
    this.timer.unref?.();
    this.redraw();
  }

  cancelCheck() {
    this.probing?.abort();
    this.probing = this.checking = null;
  }

  async check() {
    const peer = this.current;
    if (this.closed || this.loading || this.checking || !peer?.online || !peer.ip) return;
    const controller = this.probing = new AbortController();
    this.checking = peer.id;
    this.redraw();
    // Profiles can reuse the same IP. Recheck identity before sending a ping.
    await this.refresh();
    if (controller.signal.aborted) return;
    const result = await probe(this.call, peer.ip, controller.signal);
    if (controller.signal.aborted) return;
    this.results.set(peer.id, { result, time: Date.now() });
    this.checking = this.probing = null;
    this.redraw();
  }

  select(index) {
    this.index = Math.max(0, Math.min(this.peers.length - 1, index));
    this.redraw();
  }

  key(input) {
    if (input === "\x1b" || input === "\x03" || input === "q") return this.close();
    if (input === "r" || input === "R") return this.refresh();
    if (input === "\r" || input === "\n") return this.check();
    if (input === "\x1b[A" || input === "k") this.select(this.index - 1);
    if (input === "\x1b[B" || input === "j") this.select(this.index + 1);
    if (input === "\x1b[H" || input === "g") this.select(0);
    if (input === "\x1b[F" || input === "G") this.select(this.peers.length - 1);
    if (input === "\x1b[5~") this.select(this.index - this.pageSize);
    if (input === "\x1b[6~") this.select(this.index + this.pageSize);
  }

  pointer(mouse) {
    if (mouse.wheel) return this.select(this.index + mouse.wheel);
    if (!(mouse.click ?? mouse.release)) return;
    const hit = this.hits?.find(h => h.row === mouse.y && mouse.x >= h.left && mouse.x <= h.right);
    if (hit?.key) return this.key(hit.key);
    if (hit?.peer) {
      const index = this.peers.findIndex(p => p.id === hit.peer);
      if (index >= 0) this.select(index);
    }
  }

  dispose() {
    clearTimeout(this.timer);
    this.controller.abort();
    this.cancelCheck();
    this.results.clear();
    this.rates = [];
    this.snapshot = { peers: [] };
    this.hits = [];
  }
}
