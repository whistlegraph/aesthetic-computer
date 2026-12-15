import { spawn } from "node:child_process";
import { randomUUID } from "node:crypto";

export function validateSequence({ target, steps, timeout = 5000, browser = "chrome" }) {
  if (browser !== "chrome" || typeof target !== "string" || !target.trim())
    throw new Error("A Chrome page ID is required");
  if (!Array.isArray(steps) || !steps.length || steps.length > 8 ||
      !Number.isInteger(timeout) || timeout < 1 || timeout > 10000)
    throw new Error("Expected 1–8 steps and a total timeout of 1–10000 ms");
  for (const step of steps) {
    if (!["fill", "click"].includes(step?.action) ||
        (step.action === "fill" && typeof step.value !== "string") ||
        !["visible", "hidden", "attached", "detached"].includes(step.after?.state ?? "visible"))
      throw new Error("Each step needs a click or fill and an after condition");
    for (const loc of [step.locator, step.after?.locator]) {
      const keys = Object.keys(loc || {});
      const key = keys.find(k => ["role", "label", "text", "testId"].includes(k));
      if (!key || typeof loc[key] !== "string" || !loc[key].trim() ||
          (key === "role" ? keys.length !== 2 || typeof loc.name !== "string" || !loc.name.trim() : keys.length !== 1))
        throw new Error("Use one exact label, text, testId, or role with name per locator");
    }
  }
}

// One channel per SSH destination, one outstanding request per channel.
// Never reconnect to replay a lost reply. The next explicit call starts fresh.
const channels = new Map();
function openChannel(host) {
  const child = spawn("ssh", ["-T", "-o", "BatchMode=yes", "-o", "ConnectTimeout=5", "--", host,
    '/usr/bin/nc -U "$HOME/.local/share/puppet/puppet.sock"'], {stdio:["pipe","pipe","ignore"]});
  const channel = {child, pending:null, timer:null};
  channels.set(host, channel);
  let buffer = "";
  function close() {
    if (channels.get(host) !== channel) return;
    channels.delete(host);
    clearTimeout(channel.timer);
    child.stdin.destroy();
    child.kill();
    channel.pending?.reject(new Error("Destination sequence outcome unknown. Observe before further input. Never replay the sequence."));
  }
  channel.close = close;
  child.on("error", close);
  child.stdin.on("error", close);
  child.stdout.on("error", close);
  child.stdout.on("end", close);
  child.on("close", close);
  child.stdout.setEncoding("utf8");
  child.stdout.on("data", chunk => {
    buffer += chunk;
    if (!channel.pending || buffer.length > 65536) return close();
    if (!buffer.includes("\n")) return;
    let reply;
    try { reply = JSON.parse(buffer); } catch { return close(); }
    const {id, target, resolve} = channel.pending;
    if (reply?.id !== id || reply.result?.target !== target) return close();
    buffer = "";
    channel.pending = null;
    clearTimeout(channel.timer);
    channel.timer = setTimeout(close, 60000).unref();
    // An idle SSH pipe must not keep a short-lived stdio client alive.
    for (const handle of [child, child.stdin, child.stdout]) handle.unref();
    resolve(reply.result);
  });
  return channel;
}

export async function remoteSequence(host, args) {
  if (!/^[a-zA-Z0-9_][a-zA-Z0-9_.@-]*$/.test(host)) throw new Error("Configure an SSH host alias");
  validateSequence(args);
  const channel = channels.get(host) || openChannel(host);
  if (channel.pending) throw new Error("Sequence already in progress on this destination. No input sent.");
  const id = randomUUID();
  const line = JSON.stringify({id, cmd:"sequence", machine:"local", args}) + "\n";
  const {child} = channel;
  clearTimeout(channel.timer);
  for (const handle of [child, child.stdin, child.stdout]) handle.ref();
  return new Promise((resolve, reject) => {
    channel.pending = {id, target:args.target, resolve, reject};
    channel.timer = setTimeout(channel.close, 145000);
    child.stdin.write(line);
  });
}
