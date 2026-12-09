#!/usr/bin/env node
// dm-mcp.mjs — one MCP surface over a person's real DMs: iMessage + Signal,
// read AND send, so any agent can digest "what did X say" and reply without
// knowing which app or CLI it lives in.
//
// It wraps the sibling bridges that already exist in slab/bin:
//   • signal.mjs  — reads Signal Desktop's synced SQLCipher DB (status / read /
//                   attachments / save). Read-only; carries no send verb.
//   • signal-cli  — the linked-device CLI (Homebrew). Adds the SEND path Signal
//                   Desktop can't script, plus contact resolution + receive.
//   • imsg.mjs    — reads Messages' chat.db + sends via Messages.app
//                   (status / indexed chats / history / FTS search / send).
//
// House style: hand-rolled JSON-RPC over stdio (newline-delimited), matching
// frame-mcp.mjs / ants/mail-mcp / artery/emacs-mcp.mjs — no SDK, node builtins
// only, so it travels with the repo and needs no PATH setup. `--http [port]`
// runs one resident daemon every session shares (toolchain/mcp/http-front.mjs).
//
// LOCAL-FIRST. This instance operates on the machine it runs on. neo and
// blueberry are linked to the SAME Signal account and the SAME iMessage account,
// so their message CONTENT mirrors — the reason to have both is availability,
// not different inboxes. The `machine` arg is accepted and, for signal-cli-
// backed calls (send / contacts / receive), routes over `ssh <machine>` using
// the host in ~/.config/slab/puppet.json (same registry `frame` reads).
// Desktop-DB reads (signal.mjs / imsg.mjs) stay local — to read blueberry's
// Desktop DB, run a dm-mcp instance THERE. That per-machine daemon is the
// documented next step, mirroring how the http-front daemons already deploy.
//
// SAFETY: dm_send NEVER sends on the first call. It resolves + echoes the target
// and the message and asks for `confirm: true` — outward, hard-to-unsend, often
// to NDA contacts. This is the send guardrail baked in, not bolted on.
import { createHash } from "node:crypto";
import { execFile } from "node:child_process";
import { existsSync, readFileSync, statSync } from "node:fs";
import { homedir, hostname } from "node:os";
import { dirname, isAbsolute, join, resolve } from "node:path";
import { fileURLToPath } from "node:url";
import { httpPort, serveHttp, serveStdio } from "../../toolchain/mcp/http-front.mjs";
import { formatProse, PROSE_STYLES } from "../lib/imessage-rich-text.mjs";
import { revealSignatures, sign } from "../lib/prox-signature.mjs";
import { callerRock } from "../lib/prox-caller.mjs";
import { describeVoiceMemo, renderVoiceMemo, VOICES, VOICE_MEMO_MAX_CHARS } from "../lib/voice-memo.mjs";

const HERE = dirname(fileURLToPath(import.meta.url));
const SIGNAL = join(HERE, "signal.mjs");
const IMSG = join(HERE, "imsg.mjs");
const FINDMY = join(HERE, "findmy.mjs");
const VISUAL_EVIDENCE = join(HERE, "visual-evidence.mjs");
const PUPPET_JSON = join(homedir(), ".config", "slab", "puppet.json");

// ── shell helpers ───────────────────────────────────────────────────────────
// Run a command, resolve { stdout, stderr }. Rejects with stderr (not a bare
// exit code) so tool errors read cleanly back to the agent.
function run(cmd, args, { timeoutMs = 30000, input } = {}) {
  return new Promise((resolve, reject) => {
    const child = execFile(
      cmd, args,
      { timeout: timeoutMs, maxBuffer: 32 * 1024 * 1024, encoding: "utf8" },
      (err, stdout, stderr) => {
        if (err && !stdout) return reject(new Error((stderr || err.message).trim()));
        resolve({ stdout, stderr });
      },
    );
    if (input != null) { child.stdin.write(input); child.stdin.end(); }
  });
}

// The ssh host for a machine name, from the registry `frame`/`puppet` share.
// Falls back to the bare name (works when it's already an ssh alias, e.g. blueberry).
function sshHost(machine) {
  try {
    if (existsSync(PUPPET_JSON)) {
      const reg = JSON.parse(readFileSync(PUPPET_JSON, "utf8"));
      const m = (reg.machines || reg)[machine];
      if (m) return m.ssh || m.host || machine;
    }
  } catch { /* fall through */ }
  return machine;
}

// "Local" is whichever machine this instance runs on — matched by hostname, so
// `machine: neo` runs signal-cli here on neo but routes over ssh from frisbee.
const HOST = hostname().split(".")[0].toLowerCase();
const LOCAL = new Set(["", "local", "this", HOST, undefined, null]);
const isLocal = (machine) => LOCAL.has(typeof machine === "string" ? machine.toLowerCase() : machine);

// ONE Signal device for every machine: the gate's (slab/nccd/gate). With
// ~/.config/slab/signal.json {"gate": {"ssh": "jas@jasellite.aesthetic.computer",
// "name": "jasellite", "hostKeyAlias": "jasellite"}}, signal-cli calls that name
// no machine (or name the gate) run there, through the gate's signal-cli daemon
// (gate/signal-cli.mjs), so this machine needs no Signal link of its own — Signal
// allows only five linked devices. A file sent goes over first, and is removed after.
const SIGNAL_JSON = join(homedir(), ".config", "slab", "signal.json");
function signalGate() {
  try {
    const g = JSON.parse(readFileSync(SIGNAL_JSON, "utf8")).gate;
    return g?.ssh ? g : null;
  } catch {
    return null;
  }
}
function gateSsh(gate) {
  const opts = ["-o", "BatchMode=yes", "-o", "ConnectTimeout=15"];
  if (gate.hostKeyAlias) opts.push("-o", `HostKeyAlias=${gate.hostKeyAlias}`);
  return [...opts, gate.ssh];
}
async function runOnGate(gate, args, opts) {
  args = [...args];
  const staged = [];
  const at = args.indexOf("--attachment");
  if (at >= 0) {
    for (let i = at + 1; i < args.length; i++) {
      const local = args[i];
      const name = `${createHash("sha256").update(local + Date.now() + Math.random()).digest("hex").slice(0, 12)}-${local.split("/").pop().replace(/[^\w.-]/g, "_")}`;
      const remote = `.cache/dm-send/${name}`;
      await run("ssh", [...gateSsh(gate), `umask 077; mkdir -p .cache/dm-send && cat > ${shq(remote)}`], { input: readFileSync(local), timeoutMs: 120000 });
      staged.push(remote);
      args[i] = remote; // relative to the gate's home; its signal-cli.mjs resolves it
    }
  }
  try {
    const script = `exec node ~/.local/lib/nccd-gate/signal-cli.mjs ${args.map(shq).join(" ")}\n`;
    return await run("ssh", [...gateSsh(gate), "bash -s"], { ...opts, input: script });
  } finally {
    if (staged.length) run("ssh", [...gateSsh(gate), `rm -f ${staged.map(shq).join(" ")}`]).catch(() => {});
  }
}

// Run a signal-cli invocation, locally or over ssh for a remote machine.
function runSignalCli(args, machine, opts) {
  const gate = signalGate();
  if (gate && (isLocal(machine) || machine === gate.name)) return runOnGate(gate, args, opts);
  if (isLocal(machine)) return run("signal-cli", args, opts);
  // quote each arg for the remote shell; signal-cli is on PATH on linked machines
  const remote = ["signal-cli", ...args].map((a) => `'${String(a).replace(/'/g, "'\\''")}'`).join(" ");
  return run("ssh", [sshHost(machine), remote], opts);
}

// imsg.mjs SENDS may run on another Mac signed into the same iMessage account.
// A decorated send types into that machine's Messages.app and needs it in
// front, so routing it to an idle one (blueberry) keeps this keyboard free.
// Reads stay local — see runBridge.
const shq = (a) => `'${String(a).replace(/'/g, "'\\''")}'`;
const IMSG_REMOTE_OK = new Set(["send", "resolve", "styles", "ack"]);
function runImsg(args, machine, opts) {
  if (isLocal(machine) || !IMSG_REMOTE_OK.has(args[0])) return runBridge(IMSG, args, machine, opts);
  // The remote login shell is fish, whose quoting differs from bash's, and
  // node lives under fnm — so the script goes to `bash -s` over stdin and no
  // remote shell ever parses it. imsg.json (the contacts) must exist there.
  // node is under fnm on the MacBooks and a $HOME tarball on poorslice.
  const script = `export PATH="$HOME/node/bin:$HOME/bin:$PATH"; eval "$(fnm env --shell bash 2>/dev/null)"; cd ~/aesthetic-computer && node slab/bin/imsg.mjs ${args.map(shq).join(" ")}\n`;
  return run("ssh", [sshHost(machine), "bash -s"], { ...opts, input: script });
}

// A node bridge (signal.mjs / imsg.mjs) only runs where its Desktop DB lives.
function runBridge(bridge, args, machine, opts) {
  if (!isLocal(machine)) {
    throw new Error(
      `Desktop-DB read for "${machine}" isn't available from this instance — ` +
      `run a dm-mcp instance on ${machine} for its view. (signal-cli-backed ` +
      `tools like dm_send/dm_contacts DO route to ${machine} over ssh.)`,
    );
  }
  return run("node", [bridge, ...args], opts);
}

// ── Signal account (the linked +number) — detected once, cached ──────────────
let _acctCache;
async function signalAccount(machine) {
  if (isLocal(machine) && _acctCache) return _acctCache;
  const { stdout } = await runSignalCli(["listAccounts"], machine);
  const m = stdout.match(/\+[0-9]+/);
  if (!m) throw new Error("no linked signal-cli account (run: signal-cli link)");
  if (isLocal(machine)) _acctCache = m[0];
  return m[0];
}

// Resolve a Signal recipient the agent named. Accept ACI/UUID, +E164, or a
// profile-name substring (resolved via signal-cli listContacts → its ACI).
async function resolveSignalRecipient(to, machine) {
  if (!to) throw new Error("`to` is required for a Signal send (ACI, +number, or a name)");
  if (/^\+[0-9]{6,}$/.test(to)) return { id: to, label: to, how: "e164" };
  // signal-cli takes the bare UUID as a recipient; an `aci:` prefix makes it
  // fall through to phone-number normalization (strips to digits) and the
  // send silently misfires.
  if (/^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$/i.test(to))
    return { id: to, label: `ACI ${to}`, how: "aci" };
  const acct = await signalAccount(machine);
  const { stdout } = await runSignalCli(["-a", acct, "listContacts"], machine);
  const needle = to.toLowerCase();
  const hits = stdout.split("\n").filter((l) => l.toLowerCase().includes(needle));
  const withAci = hits.map((l) => l.match(/ACI:\s*([0-9a-f-]{36})/i)?.[1]).filter(Boolean);
  if (!withAci.length) throw new Error(`no Signal contact matched "${to}" — try dm_contacts to find the ACI`);
  if (withAci.length > 1) throw new Error(`"${to}" matched ${withAci.length} contacts — pass the exact ACI (dm_contacts)`);
  return { id: withAci[0], label: `${to} (ACI ${withAci[0]})`, how: "name→aci" };
}

// Resolve a Signal group from signal-cli's canonical group id or an
// unambiguous name. Desktop conversation ids are deliberately not accepted:
// they are UUID-shaped and can otherwise be mistaken for a person's ACI.
async function resolveSignalGroup(group, machine) {
  if (!group) throw new Error("`group` is required for a Signal group send (group name or signal-cli group id)");
  const acct = await signalAccount(machine);
  const { stdout } = await runSignalCli(["-a", acct, "--output=json", "listGroups"], machine, { timeoutMs: 60000 });
  let groups;
  try { groups = JSON.parse(stdout); } catch { throw new Error("could not parse signal-cli group list"); }
  const requested = String(group).trim();
  const byId = groups.find((g) => g.id === requested);
  if (byId) return { id: byId.id, label: byId.name || "(unnamed Signal group)", how: "group-id" };
  if (/^[0-9a-f-]{36}$/i.test(requested)) {
    throw new Error(
      `"${requested}" looks like a Signal Desktop conversation id, not a signal-cli group id; ` +
      "pass the group name from dm_groups instead",
    );
  }
  const needle = requested.toLowerCase();
  const exact = groups.filter((g) => String(g.name || "").toLowerCase() === needle);
  const hits = exact.length ? exact : groups.filter((g) => String(g.name || "").toLowerCase().includes(needle));
  if (!hits.length) throw new Error(`no Signal group matched "${group}" — try dm_groups to find its name`);
  if (hits.length > 1) throw new Error(`"${group}" matched ${hits.length} Signal groups — pass the exact group name or signal-cli group id`);
  return { id: hits[0].id, label: hits[0].name || "(unnamed Signal group)", how: exact.length ? "exact group name" : "group name" };
}

function inspectOutgoingFiles(inputs) {
  return inputs.map((input) => {
    const path = resolve(String(input));
    if (!existsSync(path)) throw new Error(`attachment does not exist: ${path}`);
    const stat = statSync(path);
    if (!stat.isFile()) throw new Error(`attachment is not a file: ${path}`);
    if (stat.size > 100 * 1024 * 1024) throw new Error(`attachment exceeds 100 MB: ${path}`);
    const sha256 = createHash("sha256").update(readFileSync(path)).digest("hex");
    return { path, bytes: stat.size, sha256 };
  });
}

const text = (s) => [{ type: "text", text: s }];

// ── tools ────────────────────────────────────────────────────────────────────

// Unified "what's waiting" across both channels. Returning the snapshot is
// ingestion, so both Slab-owned notification cursors advance afterward.
async function toolInbox({ machine } = {}) {
  const L = [];
  const names = ["Signal", "iMessage"];
  const results = await Promise.allSettled([
    runBridge(SIGNAL, ["status"], machine),
    runBridge(IMSG, ["status"], machine),
  ]);
  // Capturing the summaries is ingestion: clear Slab's passive notification
  // cursors only after both snapshots have been obtained.
  await Promise.allSettled([
    runBridge(SIGNAL, ["ack"], machine),
    runBridge(IMSG, ["ack"], machine),
  ]);
  results.forEach((r, i) => {
    const name = names[i];
    if (r.status === "rejected") { L.push(`${name}: ⚠️ ${r.reason.message}`); return; }
    let j; try { j = JSON.parse(r.value.stdout); } catch { L.push(`${name}: ${r.value.stdout.trim()}`); return; }
    const last = j.last || {};
    const direction = last.dir || last.direction ||
      (last.fromMe === true ? "outgoing" : last.fromMe === false ? "incoming" : "");
    L.push(
      `${name}: ${j.name || j.displayName || "(contact)"} — un-ingested ${j.unread ?? "?"}` +
      (last.text ? ` · last ${direction} "${String(last.text).slice(0, 80)}" (${last.ago || "?"})` : ""),
    );
  });
  return text(L.join("\n"));
}

// The recent-conversation list — who's talking, unread, last message. Find a
// thread here, then pass its name/id to dm_read's `to`.
async function toolChats({ channel = "signal", n = 20, machine } = {}) {
  const ch = String(channel).toLowerCase();
  if (!["signal", "imessage", "imsg"].includes(ch)) {
    throw new Error(`unknown channel "${channel}" (use "signal" or "imessage")`);
  }
  const bridge = ch === "imessage" || ch === "imsg" ? IMSG : SIGNAL;
  const { stdout } = await runBridge(bridge, ["chats", String(n)], machine, { timeoutMs: 120000 });
  return text(stdout.trim() || "(no conversations)");
}

// The groups-only view of the above (Signal group threads: name + id).
async function toolGroups({ n = 20, machine } = {}) {
  const { stdout } = await runBridge(SIGNAL, ["groups", String(n)], machine);
  return text(stdout.trim() || "(no groups)");
}

// Thread history. Both channels accept an optional target without changing the
// notification/default contact. iMessage history comes from its private local
// incremental FTS index; Signal reads its Desktop database directly. Reading
// the watched conversation acknowledges its Slab cursor on both channels.
// `to` (alias `group`) targets ANY conversation — group or person — by name or
// conversationId; omit for the configured 1:1 contact. Group reads attribute
// each sender. An ambiguous target fails loudly rather than guessing.
async function toolRead({ channel, n = 15, to, group, machine } = {}) {
  const ch = (channel || "signal").toLowerCase();
  const dest = to || group;
  if (ch === "signal") {
    const toArgs = dest ? ["--to", String(dest)] : [];
    const { stdout } = await runBridge(SIGNAL, ["read", String(n), ...toArgs], machine);
    return text(revealSignatures(stdout.trim()) || "(no messages)");
  }
  if (ch === "imessage" || ch === "imsg") {
    if (group) throw new Error("iMessage group lookup uses `to`, not the Signal-only `group` alias");
    const toArgs = dest ? ["--to", String(dest)] : [];
    const { stdout } = await runBridge(IMSG, ["read", String(n), ...toArgs], machine, { timeoutMs: 120000 });
    return text(revealSignatures(stdout.trim()) || "(no messages)");
  }
  throw new Error(`unknown channel "${channel}" (use "signal" or "imessage")`);
}

// Full-text iMessage search, optionally scoped to one configured contact or
// raw handle. This never changes or acknowledges the watched/default thread.
async function toolSearch({ query, to, n = 25, machine } = {}) {
  if (!String(query || "").trim()) throw new Error("`query` is required");
  const args = ["search", String(query), "--limit", String(n)];
  if (to) args.push("--to", String(to));
  const { stdout } = await runBridge(IMSG, args, machine, { timeoutMs: 120000 });
  return text(revealSignatures(stdout.trim()) || "(no matching iMessages)");
}

// List / decrypt Signal attachments (the voice-memo → transcribe pipeline).
async function toolAttachments({ n = 10, save, machine } = {}) {
  if (save !== undefined && save !== null) {
    const { stdout } = await runBridge(SIGNAL, ["save", String(save)], machine);
    const path = stdout.trim().split("\n").pop();
    return text(
      `saved → ${path}\n` +
      `(audio? transcribe: ffmpeg -y -i "${path}" -ar 16000 -ac 1 -c:a pcm_s16le /tmp/x.wav ` +
      `&& whisper-cli -m ~/.whisper-models/ggml-small.bin -f /tmp/x.wav -otxt -of /tmp/x)`,
    );
  }
  const { stdout } = await runBridge(SIGNAL, ["attachments", String(n)], machine);
  return text(stdout.trim() || "(no attachments)");
}

// Find a Signal contact's ACI by name.
async function toolContacts({ query, machine } = {}) {
  const acct = await signalAccount(machine);
  const { stdout } = await runSignalCli(["-a", acct, "listContacts"], machine);
  const lines = stdout.split("\n").filter(Boolean);
  const shown = query ? lines.filter((l) => l.toLowerCase().includes(query.toLowerCase())) : lines;
  return text(shown.slice(0, 40).join("\n") || `(no contacts${query ? ` matching "${query}"` : ""})`);
}

// Send — two-step by design. First call previews the resolved target + message;
// only `confirm: true` actually sends.
// decorative-reply: a small flourish leading the bubble. `true` gets the
// whistlegraph pen; a string is its own motif. Text-only — an empty body
// stays empty rather than sending a bare ornament. Agent sends carry it by
// default (DM_DECORATIVE_REPLY=0 turns the default off; `false` per send).
// Prose styling lives in slab/lib/imessage-rich-text.mjs (DM_PROSE_STYLE sets
// the default); the invisible prox signature in slab/lib/prox-signature.mjs.
const PROSE_DEFAULT = process.env.DM_PROSE_STYLE ?? "sans";
const DECOR_MOTIF = "🖋️〰️";
function decorate(message, decorativeReply) {
  if (!decorativeReply || !message) return message;
  const motif = decorativeReply === true ? DECOR_MOTIF : String(decorativeReply).trim();
  return message.startsWith(motif) ? message : `${motif} ${message}`;
}

async function toolSend({
  channel,
  to,
  group,
  text: body,
  image,
  attachments,
  linkPreview,
  decorativeReply = process.env.DM_DECORATIVE_REPLY !== "0",
  prose: proseStyle = PROSE_DEFAULT,
  signature = process.env.DM_PROX_SIGNATURE !== "0",
  decorated,
  voice,
  voiceName = process.env.DM_VOICE || "jeffrey",
  editTimestamp,
  confirm,
  machine,
} = {}, context) {
  const ch = (channel || "").toLowerCase();
  // A voice memo is words rendered in Jeffrey's own voice (slab/lib/voice-memo.mjs)
  // and sent as an audio attachment, so it takes the attachment's seat. The
  // file is rendered for the preview too — the preview tells how long it runs.
  const memo = voice ? await renderVoiceMemo(voice, { voice: voiceName }) : null;
  const requestedFiles = [image, ...(Array.isArray(attachments) ? attachments : [attachments]), memo?.path].filter(Boolean);
  const files = inspectOutgoingFiles(requestedFiles);
  // Typed text effects walk plain characters, so a `decorated` send skips prose.
  // A signature is invisible tag characters at the end, so it rides along when
  // the words are copied; the caller's rock is told apart by its loopback port.
  const styled = decorated ? String(body || "") : formatProse(String(body || ""), proseStyle);
  const rock = signature && !decorated && styled ? await callerRock(context) : null;
  const message = sign(decorate(styled, decorativeReply), rock);
  if (!message && !files.length && !linkPreview) {
    throw new Error("provide `text`, `image`/`attachments`, `voice`, or `linkPreview`");
  }
  const fileLine = (file) => (memo && file.path === memo.path ? describeVoiceMemo(memo) : `attachment: ${file.path} (${file.bytes} bytes, sha256 ${file.sha256})`);

  if (decorated && ch !== "imessage" && ch !== "imsg") throw new Error("`decorated` (Messages text effects) is iMessage-only");
  if (decorated && (files.length || linkPreview)) throw new Error("`decorated` applies to a text-only message");
  if (decorated && !message) throw new Error("`decorated` needs `text` to decorate");

  // An edit replaces a sent Signal message, identified by the ts its send
  // printed. Signal accepts edits for 24 hours and labels them "Edited"; the
  // edit is a whole new body, so re-attach any image the original carried.
  const editTs = editTimestamp === undefined || editTimestamp === null || editTimestamp === "" ? null : String(editTimestamp).trim();
  if (editTs !== null) {
    if (ch !== "signal") throw new Error("`editTimestamp` is Signal-only");
    if (!/^\d{13}$/.test(editTs)) throw new Error("`editTimestamp` must be the 13-digit ms timestamp a Signal send printed (✅ sent … (ts N))");
    if (Date.now() - Number(editTs) > 24 * 3600 * 1000) throw new Error("Signal only accepts edits within 24 hours of the original send");
    if (!message) throw new Error("an edit needs `text`");
  }

  if (ch === "signal") {
    if (to && group) throw new Error("pass either `to` or `group` for a Signal send, not both");
    const isGroup = Boolean(group);
    const rcpt = isGroup
      ? await resolveSignalGroup(group, machine)
      : await resolveSignalRecipient(to, machine);
    if (!confirm) {
      return text(
        `PREVIEW — not sent. Re-call with confirm:true to send.\n` +
        `channel: Signal   machine: ${isLocal(machine) ? "local" : machine}\n` +
        `${isGroup ? "group" : "to"}: ${rcpt.label}  [${rcpt.how}]\n` +
        (editTs ? `EDIT of message ts ${editTs} (${new Date(Number(editTs)).toISOString()}) — replaces its text${files.length ? " and attachments" : "; it carries no attachment, so any image on the original is dropped"}\n` : "") +
        files.map(fileLine).join("\n") +
        `${files.length ? "\n" : ""}--- message ---\n${message}`,
      );
    }
    const acct = await signalAccount(machine);
    const sendArgs = ["-a", acct, "send"];
    if (message) sendArgs.push("-m", message);
    if (editTs) sendArgs.push("--edit-timestamp", editTs);
    if (isGroup) sendArgs.push("--group-id", rcpt.id);
    else sendArgs.push(rcpt.id);
    // signal-cli's --attachment accepts a variadic tail. Keep the recipient
    // before it or the recipient is consumed as an attachment path.
    if (files.length) sendArgs.push("--attachment", ...files.map((file) => file.path));
    const { stdout, stderr } = await runSignalCli(sendArgs, machine, { timeoutMs: 60000 });
    // signal-cli confirms a send by printing the 13-digit ms timestamp; treat
    // anything else as failure — run() resolves on nonzero exit when stdout is
    // non-empty, so without this check a failed send reads as "✅ sent".
    const out = `${stdout}\n${stderr || ""}`;
    const ts = (out.match(/\b\d{13}\b/) || [])[0];
    if (!ts || /failed|error|unregistered|invalid/i.test(out)) {
      throw new Error(`signal-cli did not confirm the send: ${out.trim().slice(0, 400) || "(no output)"}`);
    }
    // Best effort: if this is the conversation Slab watches, replying is also
    // an acknowledgement. Other conversations keep independent cursors.
    await runBridge(SIGNAL, ["ack", "--to", String(group || to)], machine).catch(() => {});
    return text(`✅ ${editTs ? `edited message ts ${editTs} in` : "sent to"} ${isGroup ? "Signal group " : ""}${rcpt.label} (ts ${ts})`);
  }

  if (ch === "imessage" || ch === "imsg") {
    const hasDistinctText = message && message.trim() !== String(linkPreview || "").trim();
    const sendParts = files.length + (linkPreview ? 1 : 0) + (hasDistinctText ? 1 : 0);
    if (sendParts > 1) {
      throw new Error(
        "Messages sends accept one attachment, link preview, or text part per confirmed call; preview and send each part separately to prevent partial-success retries",
      );
    }
    // Never silently fall back to imsg.json's default contact. An explicit
    // recipient is required, resolved before preview, and resolved again by
    // imsg.mjs at send time.
    if (!to) throw new Error("`to` is required for an iMessage send (named contact or raw handle)");
    const toArgs = ["--to", String(to)];
    const { stdout: resolved } = await runImsg(["resolve", ...toArgs], machine, { timeoutMs: 30000 });
    const rcpt = JSON.parse(resolved);
    // A remote Mac may still have the older parser. Never pass flag-like body
    // text to that parser, which could consume it as a routing option.
    if (hasDistinctText && message.startsWith("-") && !rcpt.literalSendText) {
      throw new Error("Update the iMessage helper on the sending Mac to send text beginning with a dash");
    }
    const bodyArgs = rcpt.literalSendText ? ["--", message] : [message];
    // A decorated message is typed into Messages.app and walked character by
    // character with Format-menu text effects (imsg.mjs sendDecorated). The
    // preview shows exactly which decoration each character will get.
    let decor = null;
    if (decorated) {
      const { stdout } = await runImsg(["styles", String(decorated), message], machine, { timeoutMs: 30000 });
      decor = JSON.parse(stdout.trim());
    }
    if (!confirm) {
      const previewLines = [
        "PREVIEW — not sent. Re-call with confirm:true to send.",
        `channel: Messages (iMessage/RCS/SMS)   machine: ${isLocal(machine) ? "local" : machine}`,
        `to: ${rcpt.displayName}  [requested: "${to}"]`,
        ...files.map(fileLine),
        ...(linkPreview ? [`rich link preview: ${linkPreview}`] : []),
        ...(decor ? [`decorated: ${decor.style} — ${decor.about}`, `per character: ${decor.plan}`, "(types into Messages.app; it must be idle — a draft in the compose field aborts the send)"] : []),
        ...(message ? ["--- message ---", message] : []),
      ];
      return text(
        previewLines.join("\n"),
      );
    }
    const receipts = [];
    if (files.length && !isLocal(machine)) throw new Error("attachments are local files; send them from the local machine");
    for (const file of files) {
      const { stdout } = await runImsg(["send", "--media", file.path, ...toArgs], machine, { timeoutMs: 60000 });
      receipts.push({ kind: memo && file.path === memo.path ? "voice memo" : "attachment", ...JSON.parse(stdout.trim()) });
    }
    if (linkPreview) {
      const { stdout } = await runImsg(["send", "--link-preview", String(linkPreview), ...toArgs], machine, { timeoutMs: 60000 });
      receipts.push({ kind: "link-preview", ...JSON.parse(stdout.trim()) });
    }
    // If text is exactly the rich-preview URL, the URL balloon already carries
    // it; do not emit a duplicate plain bubble.
    if (hasDistinctText && decor) {
      // ~0.4 s per decorated character plus the app round-trip.
      const { stdout } = await runImsg(["send", "--decorated", String(decorated), ...toArgs, ...bodyArgs], machine, { timeoutMs: 180000 });
      receipts.push(JSON.parse(stdout.trim()));
    } else if (hasDistinctText) {
      const { stdout } = await runImsg(["send", ...toArgs, ...bodyArgs], machine, { timeoutMs: 30000 });
      receipts.push({ kind: "text", ...JSON.parse(stdout.trim()) });
    }
    for (const receipt of receipts) {
      if (receipt.status === "failed") throw new Error(`Messages rejected ${receipt.kind} to ${rcpt.displayName}`);
    }
    return text(JSON.stringify({ ok: true, to: rcpt.displayName, receipts }, null, 2));
  }

  throw new Error(`unknown channel "${channel}" (use "signal" or "imessage")`);
}

async function toolVisualCapture({ kind = "url", url, selector, label, machine, region, out } = {}) {
  const mode = String(kind).toLowerCase();
  const args = [mode];
  if (mode === "url") {
    if (!url || !selector) throw new Error("URL evidence requires `url` and a CSS `selector`");
    args.push("--url", String(url), "--selector", String(selector));
    if (label) args.push("--label", String(label));
  } else if (mode === "frame") {
    args.push("--machine", String(machine || "local"));
    if (region) args.push("--region", String(region));
  } else {
    throw new Error('`kind` must be "url" or "frame"');
  }
  if (out) args.push("--out", String(out));
  const { stdout } = await run(process.execPath, [VISUAL_EVIDENCE, ...args], { timeoutMs: 90000 });
  return text(stdout.trim());
}

const TAPBACK_LABELS = new Map([
  ["heart", "heart"], ["love", "heart"],
  ["thumbs-up", "thumbs up"], ["thumbsup", "thumbs up"], ["like", "thumbs up"],
  ["thumbs-down", "thumbs down"], ["thumbsdown", "thumbs down"], ["dislike", "thumbs down"],
  ["haha", "Ha Ha"], ["laugh", "Ha Ha"],
  ["emphasis", "emphasis"], ["!!", "emphasis"],
  ["question", "question mark"], ["?", "question mark"],
]);

// Classic iMessage Tapback on the selected contact's most recent incoming
// message. Apple exposes this through Messages' Cmd-T, 1–6 shortcuts rather
// than its scripting dictionary, so execution uses guarded UI automation.
async function toolReact({ to, reaction, confirm, machine } = {}) {
  if (!to) throw new Error("`to` is required for an iMessage reaction (named contact or raw handle)");
  const requested = String(reaction || "").trim().toLowerCase();
  const label = TAPBACK_LABELS.get(requested);
  if (!label) throw new Error("unknown `reaction` — use heart, thumbs-up, thumbs-down, haha, emphasis, or question");
  const toArgs = ["--to", String(to)];
  const { stdout: resolved } = await runBridge(IMSG, ["resolve", ...toArgs], machine, { timeoutMs: 30000 });
  const rcpt = JSON.parse(resolved);
  if (!confirm) {
    return text(
      `PREVIEW — no reaction added. Re-call with confirm:true to react.\n` +
      `channel: iMessage   machine: ${isLocal(machine) ? "local" : machine}\n` +
      `to: ${rcpt.displayName}  [requested: "${to}"]\n` +
      `target: most recent incoming message\nreaction: ${label}`,
    );
  }
  const { stdout } = await runBridge(IMSG, ["react", requested, ...toArgs], machine, { timeoutMs: 30000 });
  const result = JSON.parse(stdout);
  return text(`✅ added ${result.reaction} Tapback to ${result.displayName}'s most recent incoming message`);
}

// Where people who share their location with this Apple ID are, read from
// Find My (kept hidden) by findmy.mjs. Naming someone also returns the map
// center after selecting them: approximate coordinates of their pin.
async function toolLocation({ name, machine } = {}) {
  const { stdout } = await runBridge(FINDMY, ["people", ...(name ? [String(name)] : [])], machine, { timeoutMs: 90000 });
  return text(stdout.trim());
}

const TOOLS = [
  {
    name: "dm_inbox",
    description: "Unified 'what's waiting' across Signal + iMessage on this machine: per channel, the configured contact, un-ingested count, and the last message (direction, text, how long ago). Reading this snapshot acknowledges both Slab notification cursors.",
    inputSchema: { type: "object", properties: { machine: { type: "string", description: "Machine to read (default local). Desktop-DB reads are local-only." } } },
  },
  {
    name: "dm_chats",
    description: "List recent conversations for Signal or iMessage (most-recent-first). iMessage uses a private local incremental index and does not change the watched/default contact. Pass a result's name/id to dm_read's `to`.",
    inputSchema: {
      type: "object",
      properties: {
        channel: { type: "string", enum: ["signal", "imessage"], description: "Channel to list (default signal)." },
        n: { type: "number", description: "How many conversations (default 20)." },
        machine: { type: "string", description: "Machine (default local; Signal Desktop DB is local-only)." },
      },
    },
  },
  {
    name: "dm_read",
    description: "Read recent thread history (← inbound / → outbound). `to` targets a person/thread without changing the channel's watched/default contact. Reading the watched conversation marks its Slab notification cursor ingested; unrelated thread reads remain passive. Signal accepts a name or conversationId; iMessage accepts a configured contact name or raw handle and reads its private local incremental index.",
    inputSchema: {
      type: "object",
      properties: {
        channel: { type: "string", enum: ["signal", "imessage"], description: "Which channel (default signal)." },
        n: { type: "number", description: "How many recent messages (default 15)." },
        to: { type: "string", description: "Conversation target. Signal: name/conversationId. iMessage: configured contact name or raw +number/email. Omit for the channel's default contact." },
        group: { type: "string", description: "Signal only: alias for `to` — a group/person name substring or conversationId (find ids with dm_groups)." },
        machine: { type: "string", description: "Machine (default local)." },
      },
    },
  },
  {
    name: "dm_search",
    description: "Full-text search the private local iMessage index, optionally scoped to a configured contact name or raw handle. Search is read-only and does not change or acknowledge the watched/default contact.",
    inputSchema: {
      type: "object",
      properties: {
        query: { type: "string", description: "Words to find (all terms must match)." },
        to: { type: "string", description: "Optional configured iMessage contact name or raw +number/email." },
        n: { type: "number", description: "Maximum results (default 25, max 200)." },
        machine: { type: "string", description: "Machine (default local; Messages DB reads are local-only)." },
      },
      required: ["query"],
    },
  },
  {
    name: "dm_groups",
    description: "List recently-active Signal group threads (name + conversationId, newest first). Use this to find the `group` argument for dm_read.",
    inputSchema: {
      type: "object",
      properties: {
        n: { type: "number", description: "How many groups to list (default 20)." },
        machine: { type: "string", description: "Machine (default local; Signal Desktop DB is local-only)." },
      },
    },
  },
  {
    name: "dm_attachments",
    description: "List recent Signal attachments (indexed: type, size, filename), or decrypt one to a temp path by passing `save: <index>`. Voice memos come back as m4a/aac — the result includes the exact ffmpeg+whisper line to transcribe them.",
    inputSchema: {
      type: "object",
      properties: {
        n: { type: "number", description: "How many recent attachments to list (default 10)." },
        save: { type: "number", description: "Index from the list to decrypt to a temp file." },
        machine: { type: "string", description: "Machine (default local; Signal Desktop DB is local-only)." },
      },
    },
  },
  {
    name: "dm_contacts",
    description: "Find a Signal contact and its ACI (the stable id used to send), filtered by a name substring. Use this to resolve who to send to before dm_send.",
    inputSchema: {
      type: "object",
      properties: {
        query: { type: "string", description: "Name substring to filter (omit to list all)." },
        machine: { type: "string", description: "Machine (default local; routes over ssh for remote)." },
      },
    },
  },
  {
    name: "dm_send",
    description: "Send a direct or group message. TWO-STEP AND SAFE: the first call PREVIEWS the resolved destination + message and does NOT send; call again with confirm:true to actually send. For Signal, pass either `to` (ACI, +E164, or contact name) or `group` (exact/unambiguous group name or signal-cli group id). iMessage requires `to` and shows the resolved display name in the preview.",
    inputSchema: {
      type: "object",
      properties: {
        channel: { type: "string", enum: ["signal", "imessage"], description: "Which channel." },
        to: { type: "string", description: "Direct recipient. Signal: ACI / +number / contact name. iMessage: named imsg.json contact or raw +number/email." },
        group: { type: "string", description: "Signal only: exact/unambiguous group name or signal-cli group id. Use dm_groups to find names. Mutually exclusive with `to`." },
        text: { type: "string", description: "The message body (multi-line ok)." },
        image: { type: "string", description: "Optional image or file path to attach." },
        attachments: { type: "array", items: { type: "string" }, description: "Optional local file paths to attach." },
        linkPreview: { type: "string", description: "iMessage only: URL to send as a rich link preview." },
        voice: { type: "string", maxLength: VOICE_MEMO_MAX_CHARS, description: "Words to speak as a voice memo in Jeffrey's own ElevenLabs voice. Rendered to an Opus `Audio Message.caf` (the format Messages records) and sent as a playable audio attachment; it takes the attachment's seat, so send any text as its own call. The preview renders the clip and shows its length and path. Not `text`: this is spoken, so write it to be heard." },
        voiceName: { type: "string", enum: VOICES, description: "Which cloned voice speaks `voice` (default jeffrey)." },
        decorativeReply: { anyOf: [{ type: "boolean" }, { type: "string" }], description: "decorative-reply: lead the text with a flourish. Default ON for agent sends (the whistlegraph pen 🖋️〰️); a string is a custom motif; false sends without it. Shown in the preview." },
        signature: { type: "boolean", description: "Append the sending session's prox handle (host:name) as invisible Unicode tag characters. Nothing shows in the bubble, but it survives copy/paste, and dm_read shows it as ⟨prox host:name⟩. Default on; false for text the recipient will paste elsewhere." },
        prose: { type: "string", enum: PROSE_STYLES, description: "Set the whole body in Unicode letters no keyboard types (default sans, so agent sends read as machined). Inside the text, *x* becomes the style's italic, **x** its bold, `x` mono. Links, @handles, #tags and emails stay plain and tappable. 'plain' sends ordinary text — use it when the recipient must copy, search or paste the words (codes, addresses, captions they will post)." },
        decorated: { type: "string", description: "iMessage only: a decorated message — Messages' animated text effects applied character by character. A style name (nod, shake, jitter, ripple, bloom, explode, big, small, wobble, seesaw, carnival, ransom, shout, whisper) or a custom comma list that cycles per character (\"nod,big\"; \"+\" stacks: \"big+bold,small\"). Text only, under 280 characters; the preview shows the per-character plan. Typed into Messages.app, so the app must be idle." },
        editTimestamp: { type: "string", description: "Signal only: edit a message already sent, by the 13-digit ts its send printed (✅ sent … (ts N)). Same `to`/`group` as the original. Replaces the whole body, so pass the full corrected `text` and re-attach any image the original had. Signal allows edits for 24 hours and marks them Edited." },
        confirm: { type: "boolean", description: "Must be true to actually send. Omit/false = preview only." },
        machine: { type: "string", description: "Machine (default local). Signal sends route over ssh. iMessage sends may name another Mac on the same iMessage account (e.g. blueberry) — for a decorated send that keeps this machine's keyboard and focus untouched, since the effects are typed into that machine's Messages.app." },
      },
      required: ["channel", "to"],
    },
  },
  {
    name: "dm_visual_capture",
    description: "Create send-ready visual evidence without raw browser control. URL mode loads one http(s) page, applies a Captutor spotlight to one ordinary CSS selector, labels it, and crops until the evidence dominates. Frame mode captures the focused window from a named fleet Mac and can crop an explicit x,y,width,height region. Returns path, hash, bounds, and source metadata; it never sends.",
    inputSchema: {
      type: "object",
      properties: {
        kind: { type: "string", enum: ["url", "frame"], description: "Capture source (default url)." },
        url: { type: "string", description: "URL mode: http(s) page to capture." },
        selector: { type: "string", description: "URL mode: ordinary CSS selector to spotlight; js=/text= selectors are refused." },
        label: { type: "string", description: "URL mode: short visible evidence label (max 80 characters)." },
        machine: { type: "string", description: "Frame mode: fleet machine (default local)." },
        region: { type: "string", description: "Frame mode: optional x,y,width,height crop in image pixels." },
        out: { type: "string", description: "Optional output path; defaults under ~/.local/share/slab/visual-evidence/." },
      },
    },
  },
  {
    name: "dm_react",
    description: "Add a classic iMessage Tapback to a contact's most recent incoming message. TWO-STEP AND SAFE: preview first, then re-call with confirm:true. Requires explicit `to`. Supported reactions: heart, thumbs-up, thumbs-down, haha, emphasis, question.",
    inputSchema: {
      type: "object",
      properties: {
        to: { type: "string", description: "Required named imsg.json contact or raw +number/email." },
        reaction: { type: "string", enum: ["heart", "thumbs-up", "thumbs-down", "haha", "emphasis", "question"], description: "Classic Tapback to add." },
        confirm: { type: "boolean", description: "Must be true to actually react. Omit/false = preview only." },
        machine: { type: "string", description: "Machine (default local; Messages UI automation is local-only)." },
      },
      required: ["to", "reaction"],
    },
  },
  {
    name: "dm_location",
    description: "Where people who share their location with you (Find My → People) are: name, distance, place, how long ago. Reads Find My while keeping it hidden. Pass `name` to also get approximate coordinates and a Maps link for that person.",
    inputSchema: {
      type: "object",
      properties: {
        name: { type: "string", description: "Optional person, matched against the start of their Find My name (e.g. \"fía\")." },
        machine: { type: "string", description: "Machine (default local; Find My is read on this Mac)." },
      },
    },
  },
];

async function callTool(name, args, context) {
  switch (name) {
    case "dm_inbox": return toolInbox(args || {});
    case "dm_chats": return toolChats(args || {});
    case "dm_read": return toolRead(args || {});
    case "dm_search": return toolSearch(args || {});
    case "dm_groups": return toolGroups(args || {});
    case "dm_attachments": return toolAttachments(args || {});
    case "dm_contacts": return toolContacts(args || {});
    case "dm_send": return toolSend(args || {}, context);
    case "dm_visual_capture": return toolVisualCapture(args || {});
    case "dm_react": return toolReact(args || {});
    case "dm_location": return toolLocation(args || {});
    default: throw new Error(`Unknown tool: ${name}`);
  }
}

async function handleMessage(message, context) {
  const { id, method, params } = message;
  try {
    switch (method) {
      case "initialize":
        return {
          jsonrpc: "2.0", id,
          result: {
            protocolVersion: "2024-11-05",
            capabilities: { tools: {} },
            serverInfo: { name: "dm-mcp", version: "1.2.0" },
          },
        };
      case "initialized":
      case "notifications/initialized":
        return null;
      case "ping":
        return { jsonrpc: "2.0", id, result: {} };
      case "tools/list":
        return { jsonrpc: "2.0", id, result: { tools: TOOLS } };
      case "tools/call": {
        const content = await callTool(params?.name, params?.arguments, context);
        return { jsonrpc: "2.0", id, result: { content } };
      }
      default:
        return { jsonrpc: "2.0", id, error: { code: -32601, message: `Method not found: ${method}` } };
    }
  } catch (error) {
    if (method === "tools/call") {
      return { jsonrpc: "2.0", id, result: { isError: true, content: text(String(error.message || error)) } };
    }
    return { jsonrpc: "2.0", id, error: { code: -32000, message: String(error.message || error) } };
  }
}

const port = httpPort(process.argv, 7771);
if (port) serveHttp({ handleMessage, port, banner: "✉️  dm-mcp shared daemon" });
else serveStdio({ handleMessage, banner: "✉️  dm-mcp server started (dm_inbox, dm_chats, dm_read, dm_search, dm_groups, dm_attachments, dm_contacts, dm_send, dm_visual_capture, dm_react, dm_location)" });
