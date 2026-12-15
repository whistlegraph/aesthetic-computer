// A live read is a bounded observation. Only the destination constructs a
// native request. There is no generic input command on this channel.
import { spawn } from "node:child_process";
import { createInterface } from "node:readline";
import { once } from "node:events";
import { join } from "node:path";
import { homedir } from "node:os";
import { existsSync } from "node:fs";
import { isIPv4 } from "node:net";
import { socketFrame } from "./frame-socket.mjs";
import { withMachineLease } from "./computer-use-lease.mjs";

const limit = 16 * 1024 * 1024;
const channels = new Map();
const binary = join(import.meta.dirname, "../bin/frame-quic");
const enabled = () => process.env.SLAB_FRAME_QUIC !== "0" && existsSync(binary);
const tail = address => isIPv4(address) && /^100\.(?:6[4-9]|[7-9]\d|1[01]\d|12[0-7])\./.test(address);

// Start only after the native capture has accepted this session. The ephemeral
// certificate and token travel inside SSH, outside the tool's frame metadata.
async function sender() {
  const [peer,,host] = (process.env.SSH_CONNECTION || "").split(" ");
  if (!enabled() || !tail(peer) || !tail(host) || peer === host) return;
  const child = spawn(binary, ["send"], {stdio:["pipe","pipe","ignore"]});
  const lines = createInterface({input:child.stdout});
  const failed = () => child.kill();
  child.stdin.on("error",failed);
  child.stdout.on("error",failed);
  return new Promise(resolve => {
    const timer = setTimeout(stop, 500);
    function stop() {
      clearTimeout(timer);
      child.kill();
      resolve();
    }
    child.on("error",stop);
    child.once("close",() => { clearTimeout(timer); resolve(); });
    lines.once("line",line => {
      clearTimeout(timer);
      try {
        const offer = JSON.parse(line);
        if (offer.Host === host && offer.Peer === peer) return resolve({child,offer});
      } catch {}
      stop();
    });
  });
}

export async function serveLiveReads() {
  const input = createInterface({input:process.stdin, crlfDelay:Infinity});
  const path = join(homedir(), ".local/share/slab/state/frame-native.sock");
  let tx;
  try {
    for await (const line of input) {
      if (line.length > 4096) throw new Error("Oversized live read");
      const {session, live, transport} = JSON.parse(line);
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
      const frame = JSON.parse(result.json);
      const reply = {id:live.requestID, frame};
      if (transport === "offer" && frame.status === "baseline" && !live.stop) {
        tx?.child.kill();
        tx = await sender();
        if (tx) reply.offer = tx.offer;
      } else if (transport === "release") {
        tx?.child.kill();
        tx = undefined;
      }
      const json = Buffer.from(JSON.stringify(reply));
      const header = Buffer.alloc(12);
      header.write("ACF2");
      header.writeUInt32BE(json.length,4);
      header.writeUInt32BE(result.jpg.length,8);
      if (json.length + result.jpg.length > limit) throw new Error("Oversized live response");
      // Requests and stop receipts always use the original SSH connection.
      const out = transport === "quic" && !live.stop && tx && !tx.child.killed &&
        tx.child.exitCode === null && tx.child.stdin.writable ? tx.child.stdin : process.stdout;
      if (!out.write(Buffer.concat([header,json,result.jpg]))) await once(out,"drain");
    }
  } finally { tx?.child.kill(); }
}

function open(host) {
  const child = spawn("ssh", ["-T","-o","BatchMode=yes","-o","ConnectTimeout=5","--",host,
    '"$HOME/.local/bin/frame" live-relay'], {stdio:["pipe","pipe","ignore"]});
  const link = {child, pending:null, timer:null, close, attempted:false, ready:false, rx:null};
  channels.set(host, link);
  function close() {
    if (channels.get(host) !== link) return;
    channels.delete(host);
    clearTimeout(link.timer);
    link.rx?.kill();
    child.stdin.destroy();
    child.kill();
    link.pending?.reject(new Error("Live Frame channel lost. Request a new baseline without a cursor."));
  }
  for (const handle of [child, child.stdout, child.stdin]) handle.on("error",close);
  child.on("close",close);
  child.stdout.on("end",close);
  function receive(offer) {
    const rx = spawn(binary, ["receive"], {stdio:["pipe","pipe","ignore"]});
    link.rx = rx;
    function lost() {
      if (rx !== link.rx) return;
      link.ready = false;
      link.rx = null;
      rx.kill();
      // Never replay an outstanding request when delivery is uncertain.
      if (link.pending?.quic) close();
    }
    for (const h of [rx,rx.stdin,rx.stdout]) h.on("error",lost);
    rx.on("close",lost);
    rx.stdout.on("data",chunk => {
      if (rx !== link.rx) return;
      if (!link.ready) {
        if (chunk.toString("utf8") !== "Q") return lost();
        link.ready = true;
      } else accept(chunk,true);
    });
    rx.stdin.end(JSON.stringify(offer)+"\n");
    for (const h of [rx,rx.stdout]) h.unref();
  }
  child.stdout.on("data", chunk => accept(chunk,false));
  function accept(chunk,quic) {
    const p = link.pending;
    if (!p || (quic && !p.quic) || (p.size && p.source !== quic) || p.size + chunk.length > limit + 12) return close();
    p.source = quic;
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
    if (reply?.id !== p.id || !reply.frame || typeof reply.frame !== "object") return close();
    if (p.offer && !quic && reply.offer && !link.rx) receive(reply.offer);
    reply.frame.transport = quic ? "quic" : "ssh";
    link.pending = null;
    clearTimeout(link.timer);
    p.resolve({json:JSON.stringify(reply.frame),jpg:packet.subarray(p.end)});
    if (p.stop) return close();
    link.timer = setTimeout(close, 10000).unref();
    for (const handle of [child, child.stdout, child.stdin]) handle.unref();
  }
  return link;
}

export async function remoteLiveRead(host,session,live) {
  if (!/^[a-zA-Z0-9_][a-zA-Z0-9_.@-]*$/.test(host)) throw new Error("Configure an SSH host alias");
  const link = channels.get(host) || open(host);
  if (link.pending) throw new Error("Live read already pending on this machine");
  let transport;
  if (!live.stop && live.fps <= 12 && link.attempted) {
    transport = "release";
    link.rx?.kill();
    link.rx = null;
    link.ready = link.attempted = false;
  } else if (!live.stop && live.fps > 12 && !link.attempted && enabled()) {
    link.attempted = true;
    transport = "offer";
  } else if (!live.stop && link.ready && process.env.SLAB_FRAME_QUIC !== "0") transport = "quic";
  const line = JSON.stringify({session,live,transport}) + "\n";
  const {child} = link;
  clearTimeout(link.timer);
  for (const handle of [child, child.stdout, child.stdin]) handle.ref();
  return new Promise((resolve,reject) => {
    link.pending = {id:live.requestID, stop:live.stop, offer:transport==="offer",
      quic:transport==="quic", resolve,reject,chunks:[],size:0};
    link.timer = setTimeout(link.close, 15000);
    child.stdin.write(line);
  });
}
