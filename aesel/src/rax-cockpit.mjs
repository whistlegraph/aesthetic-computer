#!/usr/bin/env node
// 🛸 The RAX cockpit (2026-12-09, @jeffrey: "in aeseltui have a rax / branded
// rax button … opens a fresh full screen tui for just raxing prompts … a sort
// of mechwarrior style kid-cli"; "like clauding into rax"). A screen of its
// own: Aesel dials the rax lane (rax-link.mjs), your open rax tab asks you to
// let it fly (⏎ there), and from then on this screen is the cockpit.
//   - a few words run at once, no model: go trampoline · look north · say hi ·
//     jump · use · drop · stop · scan · forward 2 · turn left
//   - with the line empty, the arrow keys are the stick
//   - anything else goes to the pilot (rax-pilot.mjs): hosted inference with
//     the drone's calls as tools, paid in braincells
// Esc with an empty line (or bye) leaves; the tab is let go.

import { hostname } from "node:os";
import { spawn } from "node:child_process";
import { pathToFileURL } from "node:url";
import { ACSession } from "./ac-session.mjs";
import { RaxLink } from "./rax-link.mjs";
import { pilotTurn } from "./rax-pilot.mjs";

export const RAX_PAGE = "https://rax.ac";
const COMPASS = { n: 0, north: 0, ne: 45, northeast: 45, e: 90, east: 90, se: 135, southeast: 135, s: 180, south: 180, sw: -135, southwest: -135, w: -90, west: -90, nw: -45, northwest: -45 };
const POINTS = [["N", 0], ["NE", 45], ["E", 90], ["SE", 135], ["S", 180], ["SW", 225], ["W", 270], ["NW", 315]];
const norm = (deg) => ((((deg + 180) % 360) + 360) % 360) - 180;
const heading = (yaw) => POINTS[((Math.round((((yaw % 360) + 360) % 360) / 45) % 8) + 8) % 8][0];

export const HELP = [
  "go <thing>      walk to it (a name from contacts, or north/south/east/west side)",
  "look <thing>    face it; look north · look left · look back",
  "say <words>     speak in the room;  \"words  works too",
  "forward [s]     hold the stick forward (back · strafe left · strafe right)",
  "turn left|right a quarter turn;  jump · use · drop · stop · scan",
  "anything else   goes to the pilot, who flies it for you (braincells)",
  "↑ ↓ ← →         with the line empty: stick and turn;  esc or bye: leave",
];

// What a typed line means: a call to make now, a word to the pilot, or the cockpit's own.
export function parseCommand(line, you = null) {
  const text = String(line || "").trim();
  const lower = text.toLowerCase().replace(/\s+/g, " ");
  if (!lower) return null;
  if (["help", "?", "h"].includes(lower)) return { kind: "help" };
  if (["bye", "exit", "quit", "q", "leave"].includes(lower)) return { kind: "exit" };
  if (["redial", "again", "reconnect"].includes(lower)) return { kind: "redial" };
  if (["open", "open rax"].includes(lower)) return { kind: "open" };
  if (["scan", "where", "where am i", "look around", "state", "contacts"].includes(lower)) return { kind: "call", verb: "describe", args: [], words: "scan" };
  const call = (verb, args = [], words = lower) => ({ kind: "call", verb, args, words });
  if (["jump", "j", "hop"].includes(lower)) return call("jump");
  if (["use", "u", "e", "press"].includes(lower)) return call("use");
  if (["drop", "let go"].includes(lower)) return call("drop");
  if (["stop", "halt", "x", "wait"].includes(lower)) return call("stop");
  let m;
  if ((m = /^(?:say|tell|shout)\s+(.+)$/i.exec(text)) || (m = /^["“'](.+?)["”']?$/.exec(text))) return call("say", [m[1].trim().slice(0, 200)], `say "${m[1].trim().slice(0, 40)}"`);
  if ((m = /^(?:go|walk|fly|run|head)(?:\s+to)?(?:\s+the)?\s+(.+)$/.exec(lower))) {
    const target = m[1].replace(/\s+side$/, "");
    return call("walkTo", [COMPASS[target] !== undefined && target.length > 1 ? target.replace(/^(north|south|east|west).*/, "$1") : target, { within: 1.5, seconds: 30 }], `go ${target}`);
  }
  const relative = (by) => (Number.isFinite(you?.yaw) ? call("look", [{ yaw: norm(you.yaw + by) }]) : null);
  if ((m = /^(?:turn|look)\s+(left|right|back|around)(?:\s+(\d+))?$/.exec(lower))) {
    const by = m[1] === "left" ? -(Number(m[2]) || 90) : m[1] === "right" ? Number(m[2]) || 90 : 180;
    return relative(by) || { kind: "pilot", ask: text };
  }
  if ((m = /^look(?:\s+at)?(?:\s+the)?\s+(.+)$/.exec(lower))) {
    const where = m[1];
    if (COMPASS[where] !== undefined) return call("look", [{ yaw: COMPASS[where] }]);
    return call("look", [where]);
  }
  if ((m = /^(forward|fwd|ahead|f|back|backward|backwards|reverse|strafe left|strafe right|sidestep left|sidestep right)(?:\s+(\d+(?:\.\d+)?)s?)?$/.exec(lower))) {
    const way = m[1], seconds = Math.min(20, Number(m[2]) || 1);
    const fwd = /^(forward|fwd|ahead|f)$/.test(way) ? 1 : /^(back|backward|backwards|reverse)$/.test(way) ? -1 : 0;
    const right = /left$/.test(way) ? -1 : /right$/.test(way) ? 1 : 0;
    return call("move", [{ fwd, right, seconds }]);
  }
  return { kind: "pilot", ask: text };
}

// ── the screen ────────────────────────────────────────────────────────────
const width = (s) => [...s].length;
function paint(segments, inner, color) {
  let out = "", used = 0;
  for (const [text, tone] of segments) {
    if (used >= inner) break;
    const piece = [...String(text)].slice(0, inner - used).join("");
    used += width(piece);
    out += tone && color ? `\x1b[${tone}m${piece}\x1b[0m` : piece;
  }
  return out + " ".repeat(Math.max(0, inner - used));
}
export const TONE = { teal: "38;5;43", gold: "38;5;221", pink: "38;5;205", dim: "38;5;244", red: "38;5;203", green: "38;5;114", ink: "38;5;252", frame: "38;5;31", bold: "1" };

// A strip of compass, `w` wide, centred on `yaw`, 180° across.
export function compassTape(yaw, w) {
  const cells = Array(w).fill(" ");
  const per = 180 / Math.max(1, w);
  for (let c = 0; c < w; c++) {
    const a = yaw + (c - w / 2) * per;
    if (Math.abs(norm(a) % 15) < per / 2 || Math.abs(Math.abs(norm(a) % 15) - 15) < per / 2) cells[c] = "·";
  }
  for (const [label, deg] of POINTS) {
    const off = norm(deg - yaw);
    if (Math.abs(off) > 90) continue;
    const c = Math.round(w / 2 + off / per - label.length / 2);
    for (let i = 0; i < label.length; i++) if (c + i >= 0 && c + i < w) cells[c + i] = label[i];
  }
  return cells.join("");
}

const STATUS = {
  idle: ["READY", "dim"], connecting: ["DIALING", "gold"], waiting: ["NO TAB", "gold"], asking: ["ASKING", "gold"],
  flying: ["FLYING", "green"], ended: ["LINE CLOSED", "red"],
};
const KIND = { person: ["●", "pink"], thing: ["◆", "teal"], vehicle: ["◆", "gold"], screen: ["▣", "teal"], way: ["▸", "dim"], balloon: ["○", "gold"], soldier: ["✕", "red"] };

// The whole cockpit as rows of text, `columns` × `rows`.
export function cockpitRows(view, columns, rows, color = true) {
  const W = Math.max(40, columns), H = Math.max(12, rows), inner = W - 2;
  const frame = (s) => (color ? `\x1b[${TONE.frame}m${s}\x1b[0m` : s);
  const line = (segments) => frame("│") + paint(segments, inner, color) + frame("│");
  const tint = (text, tone) => (color && tone ? `\x1b[${tone}m${text}\x1b[0m` : text);
  const rule = (label = "", right = "", rightTone = TONE.dim) => {
    right = [...right].slice(0, Math.max(0, inner - width(label) - 8)).join("");
    const fill = Math.max(0, inner - width(label) - width(right) - (label ? 3 : 0) - (right ? 3 : 0));
    return frame("├" + (label ? "─ " : "")) + (label ? tint(label, TONE.dim) + frame(" ") : "") + frame("─".repeat(fill)) + (right ? frame(" ") + tint(right, rightTone) + frame(" ─") : "") + frame("┤");
  };
  const out = [];
  const [word, tone] = STATUS[view.status] || STATUS.idle;
  const who = view.handle ? `@${view.handle}` : "";
  const title = " RAX ◆ cockpit ";
  const topFill = Math.max(0, inner - width(title) - width(who) - 4);
  if (topFill === 0 && inner - width(title) - width(who) - 4 < 0) return cockpitRows({ ...view, handle: null }, columns, rows, color);
  out.push(frame("╭─") + (color ? `\x1b[1;${TONE.pink}m${title}\x1b[0m` : title) + frame("─".repeat(topFill)) + (who ? " " + (color ? `\x1b[${TONE.ink}m${who}\x1b[0m` : who) + " " : "──") + frame("─╮"));
  const you = view.you;
  const say = {
    idle: "", connecting: "dialing rax…",
    waiting: `open ${RAX_PAGE} signed in${who ? ` as ${who}` : ""} — or type open`,
    asking: "your rax tab is asking: press ⏎ there to let aesel fly",
    flying: view.place ? `over ${view.place}` : "flying",
    ended: view.reason ? `${view.reason} — type redial, or esc` : "type redial, or esc",
  }[view.status] || "";
  out.push(line([[" ● ", tone && TONE[tone]], [word.padEnd(12), TONE.bold], [say, TONE.ink]]));
  if (you && Number.isFinite(you.x)) {
    const hdg = `${heading(you.yaw)} ${String(Math.round((((you.yaw % 360) + 360) % 360))).padStart(3, "0")}°`;
    out.push(line([[" HDG ", TONE.dim], [hdg.padEnd(9), TONE.gold], ["  POS ", TONE.dim], [`${you.x.toFixed(1)} ${you.z.toFixed(1)}`.padEnd(12), TONE.ink],
      ["  ALT ", TONE.dim], [`${(you.y ?? 0).toFixed(1)}`.padEnd(6), TONE.ink], ["  HP ", TONE.dim], [`${you.health ?? "—"}`.padEnd(5), TONE.green], ["  HOLD ", TONE.dim], [you.holding || "—", TONE.ink]]));
    out.push(line([[" ".repeat(Math.floor(inner / 2)) + "▼", TONE.pink]]));
    out.push(line([[compassTape(you.yaw, inner), TONE.teal]]));
  } else {
    out.push(line([[" HDG —      POS —        no readout yet", TONE.dim]]));
    out.push(line([[""]]));
    out.push(line([[compassTape(0, inner).replace(/[^ ]/g, "·"), TONE.dim]]));
  }
  const room = H - out.length - 5; // (rules, the line, the bottom)
  const contacts = (view.nearby || []).slice(0, Math.max(1, Math.min(8, Math.floor(room / 2))));
  out.push(rule("CONTACTS", view.room || ""));
  if (!contacts.length) out.push(line([["  nothing near, or no readout yet — try scan", TONE.dim]]));
  for (const t of contacts) {
    const [mark, mt] = KIND[t.kind] || ["·", "dim"];
    const name = String(t.name || "?").slice(0, Math.max(8, inner - 40));
    const short = String(t.compass || "").split("-").map((w) => w[0] || "").join("").toUpperCase();
    out.push(line([["  " + mark + " ", TONE[mt]], [name.padEnd(Math.max(8, inner - 40)), TONE.ink], [`${Number(t.distance).toFixed(1)} m`.padStart(8), TONE.gold], ["  " + String(t.where || "").padEnd(20), TONE.dim], [short, TONE.dim]]));
  }
  out.push(rule("LOG", view.busy || "", TONE.gold));
  const logRows = Math.max(1, H - out.length - 3);
  const log = (view.log || []).slice(-logRows);
  for (let i = 0; i < logRows; i++) {
    const entry = log[i];
    out.push(line(entry ? [[" " + entry.text, TONE[entry.tone] || TONE.ink]] : [[""]]));
  }
  out.push(rule());
  out.push(line([[" ▸ ", TONE.pink], [view.input || "", TONE.ink], ["█", TONE.pink]]));
  const hint = [..." go · look · say · jump · use · stop · scan · ↑↓←→ · help · esc "].slice(0, Math.max(0, inner - 2)).join("");
  out.push(frame("╰─") + tint(hint, TONE.dim) + frame("─".repeat(Math.max(0, inner - 1 - width(hint))) + "╯"));
  return out.slice(0, H);
}

// ── the program ───────────────────────────────────────────────────────────
export async function runCockpit({ session = new ACSession(), stdin = process.stdin, stdout = process.stdout, color = !process.env.NO_COLOR } = {}) {
  const view = { status: "idle", reason: "", handle: session.handle || null, you: null, place: null, room: null, nearby: [], log: [], input: "", busy: "" };
  const say = (text, tone = "ink") => { for (const part of String(text).split("\n")) view.log.push({ text: part, tone }); view.log = view.log.slice(-200); draw(); };
  const name = `aesel on ${hostname().split(".")[0].toLowerCase().replace(/[^a-z0-9 ._-]/g, "-").slice(0, 28) || "a computer"}`;
  let link = null, history = [], pilotBusy = false, closing = false, poll = null, drawTimer = null;

  function draw() {
    if (drawTimer || closing) return;
    drawTimer = setTimeout(() => {
      drawTimer = null;
      const rows = cockpitRows(view, stdout.columns || 80, stdout.rows || 24, color);
      stdout.write("\x1b[H" + rows.map((r) => r + "\x1b[K").join("\r\n") + "\x1b[J");
    }, 16);
  }

  async function readout() {
    if (link?.status !== "flying" || link.inFlight() > 1) return;
    const s = await link.call("state");
    if (!s || s.ok === false || !s.you) return;
    Object.assign(view, { you: s.you, place: s.place || null, room: s.room || null, nearby: s.nearby || [] });
    draw();
  }

  function dial() {
    link?.removeAllListeners();
    link = new RaxLink({ name, token: async () => (session.signedIn ? session.token() : null) });
    link.on("status", (status, l) => {
      Object.assign(view, { status, reason: l.reason, handle: l.handle || view.handle });
      if (status === "waiting") say(`no rax tab open as @${l.handle || view.handle}: open ${RAX_PAGE} (or type open)`, "gold");
      if (status === "asking") say("your rax tab is asking — press ⏎ in rax to let aesel fly", "gold");
      if (status === "flying") { say(`✓ flying @${l.handle}'s drone. try: scan · go <thing> · say hi · or just ask`, "green"); void readout(); }
      if (status === "ended") say(`line closed: ${l.reason}`, "red");
      draw();
    });
    link.connect();
  }

  async function run(command) {
    if (!command) return;
    if (command.kind === "help") return say(HELP.join("\n"), "dim");
    if (command.kind === "exit") return leave();
    if (command.kind === "redial") return link?.status === "ended" || !link ? dial() : say("still on the line", "dim");
    if (command.kind === "open") {
      const opener = process.platform === "darwin" ? "open" : process.platform === "win32" ? "explorer" : "xdg-open";
      try { spawn(opener, [RAX_PAGE], { stdio: "ignore", detached: true }).unref(); say(`opening ${RAX_PAGE}`, "dim"); } catch { say(`open ${RAX_PAGE} yourself`, "red"); }
      return;
    }
    if (command.kind === "call") {
      say(`▸ ${command.words}`, "pink");
      const result = await link.call(command.verb, ...command.args);
      if (command.verb === "describe" && typeof result === "string") say(result, "ink");
      else if (result?.ok === false) say(`✕ ${command.words}: ${result.error}${Array.isArray(result.nearby) && result.nearby.length ? ` — try: ${result.nearby.slice(0, 4).join(", ")}` : ""}`, "red");
      else say(`✓ ${command.words}${command.verb === "walkTo" ? ", there" : ""}${Number.isFinite(result?.distance) ? ` (${result.distance} m)` : ""}`, "green");
      void readout();
      return;
    }
    if (command.kind === "pilot") {
      if (pilotBusy) return say("the pilot is still on the last one", "dim");
      if (link?.status !== "flying") return say("not flying yet: " + (link?.status === "asking" ? "press ⏎ in your rax tab" : "the cockpit needs your rax tab"), "gold");
      pilotBusy = true;
      view.busy = "pilot ▸ thinking";
      say(`▸ ${command.ask}`, "pink");
      try {
        const turn = await pilotTurn({
          ask: command.ask, history, call: (verb, ...args) => link.call(verb, ...args),
          token: () => session.token(),
          onEvent: (e) => {
            if (e.kind === "tool") { view.busy = `pilot ▸ ${e.name.replace(/^rax_/, "").replace("_", " ")}`; draw(); }
            if (e.kind === "result" && !e.ok) say(`  ✕ ${e.error}`, "red");
          },
        });
        history = turn.history;
        if (turn.text) say(`pilot: ${turn.text}`, "teal");
      } catch (error) {
        say(`✕ pilot: ${error.status === 401 ? "your sign-in was refused — leave with esc and run /login" : error.status === 402 ? `${error.message} — top up at aesthetic.computer/braincells` : error.message}`, "red");
      } finally {
        pilotBusy = false;
        view.busy = "";
        void readout();
      }
    }
  }

  // Keys: a line editor, with the arrows as the stick while the line is empty.
  const STICK = { "\x1b[A": { verb: "move", args: [{ fwd: 1, right: 0, seconds: 0.6 }] }, "\x1b[B": { verb: "move", args: [{ fwd: -1, right: 0, seconds: 0.6 }] } };
  // A read can hold several keys (typing fast, a paste, a script): one at a time.
  function keys(data) {
    for (const token of String(data).match(/\x1b\[[0-9;?<>]*[A-Za-z~]|\x1bO[A-Za-z]|\x1b|[\s\S]/gu) || []) key(token);
  }
  function key(s) {
    if (closing) return;
    if (s === "\x03") return leave();
    if (s === "\x1b") { if (view.input) { view.input = ""; return draw(); } return leave(); }
    if (!view.input && link?.status === "flying") {
      if (STICK[s]) return void link.call(STICK[s].verb, ...STICK[s].args).then(readout);
      if ((s === "\x1b[D" || s === "\x1b[C") && Number.isFinite(view.you?.yaw)) {
        view.you.yaw = norm(view.you.yaw + (s === "\x1b[D" ? -30 : 30));
        draw();
        return void link.call("look", { yaw: view.you.yaw });
      }
    }
    if (s === "\r" || s === "\n") {
      const line = view.input;
      view.input = "";
      draw();
      return void run(parseCommand(line, view.you));
    }
    if (s === "\x7f" || s === "\b") { view.input = [...view.input].slice(0, -1).join(""); return draw(); }
    if (s.startsWith("\x1b") || s < " ") return; // (other keys)
    view.input = (view.input + s).slice(0, 300);
    draw();
  }

  let done;
  const finished = new Promise((resolve) => (done = resolve));
  function leave() {
    if (closing) return;
    closing = true;
    clearInterval(poll);
    clearTimeout(drawTimer);
    try { link?.end(); } catch {}
    stdin.off("data", keys);
    try { stdin.setRawMode?.(false); } catch {}
    stdin.pause();
    stdout.off?.("resize", draw);
    stdout.write("\x1b[?25h\x1b[?1049l");
    done();
  }

  stdout.write("\x1b[?1049h\x1b[?25l\x1b[2J");
  try { stdin.setRawMode?.(true); } catch {}
  stdin.resume();
  stdin.on("data", keys);
  stdout.on?.("resize", draw);
  if (!session.signedIn) {
    Object.assign(view, { status: "ended", reason: "not signed in" });
    say("sign in first: leave with esc and run /login (or a login)", "red");
  } else {
    say(`RAX cockpit. aesel will ask your rax tab to let it fly @${session.handle}'s drone.`, "dim");
    dial();
  }
  poll = setInterval(() => void readout(), 900);
  draw();
  await finished;
}

if (process.argv[1] && import.meta.url === pathToFileURL(process.argv[1]).href) {
  runCockpit().then(() => process.exit(0), (error) => { process.stdout.write("\x1b[?25h\x1b[?1049l"); console.error(error); process.exit(1); });
}
