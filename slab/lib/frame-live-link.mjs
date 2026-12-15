// A live read is a bounded observation. Only the destination constructs a
// native request. There is no generic input command on this channel.
import { spawn } from "node:child_process";
import { createInterface } from "node:readline";
import { once } from "node:events";
import { join } from "node:path";
import { homedir } from "node:os";
import { socketFrame } from "./frame-socket.mjs";
import { withMachineLease } from "./computer-use-lease.mjs";

const limit = 16 * 1024 * 1024;
const channels = new Map();

export async function serveLiveReads() {
  const input = createInterface({input:process.stdin, crlfDelay:Infinity});
  const path = join(homedir(), ".local/share/slab/state/frame-native.sock");
  for await (const line of input) {
    if (line.length > 4096) throw new Error("Oversized live read");
    const {session, live} = JSON.parse(line);
    if (typeof session !== "string" || !/^[a-zA-Z0-9_-]{1,64}$/.test(session) ||
        typeof live?.requestID !== "string" || !/^[0-9a-f-]{36}$/i.test(live.requestID))
      throw new Error("Invalid live request");
    const mode = "session=" + session + " live=" + Buffer.from(JSON.stringify(live)).toString("base64");
    let result;
    try {
      result = await withMachineLease({local:true}, () => socketFrame(path, mode));
      if (!result) throw new Error("Native live socket unavailable");
    } catch (error) {
      result = {json:JSON.stringify({error:error.message}),jpg:Buffer.alloc(0)};
    }
    const json = Buffer.from(JSON.stringify({id:live.requestID, frame:JSON.parse(result.json)}));
    const header = Buffer.alloc(12);
    header.write("ACF2");
    header.writeUInt32BE(json.length,4);
    header.writeUInt32BE(result.jpg.length,8);
    if (json.length + result.jpg.length > limit) throw new Error("Oversized live response");
    if (!process.stdout.write(Buffer.concat([header,json,result.jpg]))) await once(process.stdout,"drain");
  }
}

function open(host) {
  const child = spawn("ssh", ["-T","-o","BatchMode=yes","-o","ConnectTimeout=5","--",host,
    '"$HOME/.local/bin/frame" live-relay'], {stdio:["pipe","pipe","ignore"]});
  const link = {child, pending:null, timer:null, close};
  channels.set(host, link);
  function close() {
    if (channels.get(host) !== link) return;
    channels.delete(host);
    clearTimeout(link.timer);
    child.stdin.destroy();
    child.kill();
    link.pending?.reject(new Error("Live Frame channel lost. Request a new baseline without a cursor."));
  }
  for (const handle of [child, child.stdout, child.stdin]) handle.on("error",close);
  child.on("close",close);
  child.stdout.on("end",close);
  child.stdout.on("data", chunk => {
    const p = link.pending;
    if (!p || p.size + chunk.length > limit + 12) return close();
    p.chunks.push(chunk);
    p.size += chunk.length;
    if (!p.expected && p.size >= 12) {
      const h = p.chunks.length === 1 ? chunk : Buffer.concat(p.chunks,12);
      if (h.toString("ascii",0,4) !== "ACF2") return close();
      p.end = 12 + h.readUInt32BE(4);
      p.expected = p.end + h.readUInt32BE(8);
      if (p.expected > limit + 12) return close();
    }
    if (!p.expected || p.size < p.expected) return;
    if (p.size !== p.expected) return close();
    const packet = Buffer.concat(p.chunks,p.size);
    let reply;
    try { reply = JSON.parse(packet.toString("utf8",12,p.end)); } catch { return close(); }
    if (reply?.id !== p.id || !reply.frame) return close();
    link.pending = null;
    clearTimeout(link.timer);
    p.resolve({json:JSON.stringify(reply.frame),jpg:packet.subarray(p.end)});
    if (p.stop) return close();
    link.timer = setTimeout(close, 10000).unref();
    for (const handle of [child, child.stdout, child.stdin]) handle.unref();
  });
  return link;
}

export async function remoteLiveRead(host,session,live) {
  if (!/^[a-zA-Z0-9_][a-zA-Z0-9_.@-]*$/.test(host)) throw new Error("Configure an SSH host alias");
  const line = JSON.stringify({session,live}) + "\n";
  const link = channels.get(host) || open(host);
  if (link.pending) throw new Error("Live read already pending on this machine");
  const {child} = link;
  clearTimeout(link.timer);
  for (const handle of [child, child.stdout, child.stdin]) handle.ref();
  return new Promise((resolve,reject) => {
    link.pending = {id:live.requestID, stop:live.stop, resolve,reject,chunks:[],size:0};
    link.timer = setTimeout(link.close, 15000);
    child.stdin.write(line);
  });
}
