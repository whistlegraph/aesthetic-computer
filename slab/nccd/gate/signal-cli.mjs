#!/usr/bin/env node
// signal-cli.mjs — signal-cli's commands, through the gate's daemon.
//
// While the gate runs, signal-cli's daemon holds the account, and a plain
// `signal-cli` call waits on its lock forever. This takes the same arguments
// for the commands other tools use (slab/bin/dm-mcp.mjs), sends them to the
// daemon's JSON-RPC socket, and prints what signal-cli would have printed:
//
//   listAccounts                         Number: +1…
//   [-a +1…] listContacts                Number: … ACI: … Name: … Profile name: … Username: …
//   [-a +1…] --output=json listGroups    the groups, as JSON
//   [-a +1…] send [-m TEXT] [--edit-timestamp TS] (--group-id ID | RECIPIENT…) [--attachment FILE…]
//                                        the message's timestamp
//
// Anything else is refused. Installed beside gate.mjs (~/.local/lib/nccd-gate).

import { connect } from "node:net";
import { readFileSync } from "node:fs";
import { homedir } from "node:os";
import { join, resolve } from "node:path";
import { fileURLToPath } from "node:url";

const HOME = homedir();

// argv → {command, json, send fields}. Throws on what it does not know.
export function parse(argv) {
  const out = { json: false, recipients: [], attachments: [] };
  const a = [...argv];
  while (a.length) {
    const x = a.shift();
    if (x === "--output=json") out.json = true;
    else if ((x === "-o" || x === "--output") && a[0] === "json") (a.shift(), (out.json = true));
    else if (!out.command) {
      if (x === "-a" || x === "--account") a.shift(); // before the command, -a is the account
      else if (x.startsWith("-")) throw new Error(`the gate's signal-cli does not take ${x}`);
      else out.command = x;
    } else if (out.command === "send") {
      if (x === "-m" || x === "--message") out.message = a.shift() ?? "";
      else if (x === "--edit-timestamp") out.editTimestamp = Number(a.shift());
      else if (x === "-g" || x === "--group-id") out.groupId = a.shift();
      else if (x === "-a" || x === "--attachment") {
        // in send, -a is an attachment
        while (a.length && !a[0].startsWith("-")) out.attachments.push(a.shift());
      } else if (!x.startsWith("-")) out.recipients.push(x);
      else throw new Error(`the gate's signal-cli does not take ${x}`);
    } else throw new Error(`the gate's signal-cli does not take ${x}`);
  }
  if (!["listAccounts", "listContacts", "listGroups", "send"].includes(out.command)) {
    throw new Error(`the gate's signal-cli does not offer ${out.command || "(nothing)"}`);
  }
  return out;
}

// signal-cli's own one-line form of a contact.
export function contactLine(c) {
  const profile = [c.profile?.givenName, c.profile?.familyName].filter(Boolean).join(" ");
  const name = c.name || [c.givenName, c.familyName].filter(Boolean).join(" ");
  return `Number: ${c.number || ""} ACI: ${c.uuid || ""} Name: ${name || ""} Profile name: ${profile} Username: ${c.username || ""}`;
}

export function sendParams(p) {
  const params = {};
  if (p.message !== undefined) params.message = p.message;
  if (p.editTimestamp) params.editTimestamp = p.editTimestamp;
  if (p.groupId) params.groupId = p.groupId;
  else if (p.recipients.length) params.recipient = p.recipients;
  else throw new Error("send needs a recipient or --group-id");
  if (p.attachments.length) params.attachments = p.attachments.map((f) => resolve(f)); // the daemon's own directory is not ours
  return params;
}

function call(sock, method, params) {
  return new Promise((resolve, reject) => {
    const s = connect(sock);
    let buf = "";
    const timer = setTimeout(() => (s.destroy(), reject(new Error(`signal-cli's daemon did not answer ${method}`))), 90_000);
    s.setEncoding("utf8");
    s.on("connect", () => s.write(JSON.stringify({ jsonrpc: "2.0", id: "1", method, params }) + "\n"));
    s.on("error", (e) => (clearTimeout(timer), reject(new Error(`the gate's daemon is not running (${e.code || e.message})`))));
    s.on("data", (chunk) => {
      buf += chunk;
      let i;
      while ((i = buf.indexOf("\n")) >= 0) {
        const line = buf.slice(0, i);
        buf = buf.slice(i + 1);
        let msg;
        try {
          msg = JSON.parse(line);
        } catch {
          continue;
        }
        if (msg.id !== "1") continue; // the daemon's other lines (received messages) are not ours
        clearTimeout(timer);
        s.end();
        return msg.error ? reject(new Error(msg.error.message || "signal-cli error")) : resolve(msg.result);
      }
    });
  });
}

async function main() {
  const p = parse(process.argv.slice(2));
  const conf = JSON.parse(readFileSync(process.env.NCCD_GATE_CONFIG || join(HOME, ".config/nccd-gate/config.json"), "utf8"));
  if (p.command === "listAccounts") return console.log(`Number: ${conf.account}`);
  const run = process.env.XDG_RUNTIME_DIR || `/run/user/${process.getuid()}`;
  const sock = join(run, "nccd-gate", "signal.sock");
  if (p.command === "listContacts") {
    for (const c of (await call(sock, "listContacts", {})) || []) console.log(contactLine(c));
  } else if (p.command === "listGroups") {
    const groups = (await call(sock, "listGroups", {})) || [];
    console.log(p.json ? JSON.stringify(groups) : groups.map((g) => `Id: ${g.id} Name: ${g.name}`).join("\n"));
  } else {
    const r = await call(sock, "send", sendParams(p));
    console.log(String(r?.timestamp ?? ""));
  }
}

if (process.argv[1] && fileURLToPath(import.meta.url) === process.argv[1]) {
  main().catch((e) => {
    console.error(e.message);
    process.exit(1);
  });
}
