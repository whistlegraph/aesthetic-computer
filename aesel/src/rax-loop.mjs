// A single session can listen without taking over the player's Rax tab.
// Only the server's verified, addressed events reach the normal inbox queue.
import { existsSync, writeFileSync, unlinkSync } from "node:fs";
import { hostname } from "node:os";
import { join } from "node:path";
import { RAX_AGENT_URL } from "./rax-link.mjs";
import { continuesTask } from "./task-handoff.mjs";

export function raxLoop({ session, inbox, notify, watch = () => {}, provider = () => "aesel", machine = hostname().split(".")[0], connect = () => new WebSocket(RAX_AGENT_URL) }) {
  const flag = join(inbox.dir, "rax-loop");
  let socket, retry, pulse, delay = 1000, status = "off", owner;
  let publish;
  const board = missionBoard(data => {
    if (owner && owner === account()) publish?.(data);
  }, machine.replace(/[^a-zA-Z0-9_-]/g, "-").slice(0, 24), provider, watch);
  function report(value) {
    if (status !== value) notify("Rax loop · " + value);
    status = value;
  }
  function release() {
    publish = null;
    clearTimeout(retry);
    clearInterval(pulse);
    const old = socket;
    socket = null;
    old?.close();
  }
  function stop(reason = "off") {
    release();
    board.clear();
    owner = null;
    if (existsSync(flag)) unlinkSync(flag);
    report(reason);
  }
  function account() {
    const user = session.read()?.user;
    return user?.handle?.replace(/^@/, "").toLowerCase() === "jeffrey" && user.sub;
  }
  function reconnect() {
    release();
    report("reconnecting");
    retry = setTimeout(dial, delay);
    delay = Math.min(30000, delay * 2);
  }
  function dial() {
    if (!owner || owner !== account()) return stop("off · sign in as @jeffrey");
    let ws;
    try { ws = socket = connect(); } catch { return reconnect(); }
    let alive = true, listening = false;
    const send = data => {
      if (ws === socket && ws.readyState === 1) ws.send(JSON.stringify(data));
    };
    pulse = setInterval(() => {
      if (owner !== account()) return stop("off · account changed");
      if (!alive || !listening) return reconnect();
      alive = false;
      send({ type: "lane:ping" });
    }, 20000);
    ws.onclose = () => { if (socket === ws) reconnect(); };
    ws.onerror = ws.onclose;
    ws.onmessage = async ({ data }) => {
      if (socket !== ws) return;
      let m;
      try { m = JSON.parse(data); } catch { return; }
      if (m?.type === "lane:welcome") {
        try { send({ type: "lane:missions", token: await session.token() }); }
        catch { if (ws === socket) stop("off · sign in again"); }
      } else if (m?.type === "lane:listening" && m.handle?.toLowerCase() === "jeffrey") {
        listening = true;
        publish = send;
        board.flush();
        delay = 1000;
        report("listening · aesel followed by a request");
      } else if (m?.type === "lane:pong") {
        alive = true;
      } else if (m?.type === "lane:ended") {
        stop("off · " + m.reason);
      } else if (listening && m?.type === "lane:mission" && /^[a-f0-9]{16}$/.test(m.id)
        && typeof m.task === "string" && /^[ -~]{1,140}$/.test(m.task) && m.task.trim()) {
        if (owner !== account()) return stop("off · account changed");
        const ticket = m.id.slice(0, 6);
        const key = "rax-" + m.id;
        const fresh = !inbox.seen.has(key);
        if (fresh) board.enqueue(key, m.task);
        // The working rules are added when the turn starts (ticketPrompt), so
        // tickets that queue up together can share one turn and one deploy.
        const ok = inbox.accept({ id: key, from: "rax:@jeffrey", text: `Rax ticket ${ticket}. ${m.task}` });
        if (!ok && fresh) board.reject(key);
        send({ type: "lane:ack", id: m.id, ok });
      }
    };
  }
  function start() {
    if (owner) return notify("Rax loop · " + status);
    owner = account();
    if (!owner) return stop("off · sign in as @jeffrey");
    writeFileSync(flag, "on\n", { mode: 0o600 });
    report("connecting");
    dial();
  }
  return {
    start, stop, board,
    status: () => status,
    resume(queue = []) {
      if (!existsSync(flag)) return;
      start();
      for (const line of queue) {
        if (owner && line.ticketId && inbox.seen.has(line.ticketId)) board.enqueue(line.ticketId, ticketTask(line.text));
      }
    },
    close(restarting) {
      if (!restarting) return stop();
      release();
      owner = null;
    },
  };
}

// The inbox groups by arrival time. The agent sees the full batch and can
// judge which tickets describe the same task before assigning any work.
const OLD_RULE = /\nWork only on this Rax request\.[^]*$/;
export const TICKET_GATHER_MS = 3000;
export const FRESH_TICKET_TOKENS = 60000;

export function ticketTask(text = "") {
  return /Rax ticket [a-f0-9]{6}\. ([^\n]*)/.exec(String(text))?.[1] || "";
}

// Tickets are typed one thought at a time, so a short one ("with all the
// kidlisp enemies", "and dont make them so huge") often finishes the ticket
// before it. The last few tickets ride along with every prompt, even after a
// fresh thread, so a follow-up is read with the request it amends.
export const RECENT_TICKETS = 5;
export const RECENT_TICKET_MS = 45 * 60 * 1000;

// The watermark alone says nothing about whether the next request can
// reuse the work. Keep the shared context for amendments and mixed batches.
export function freshTicketNeeded(lastInput, lines, recent = []) {
  if (!(lastInput > FRESH_TICKET_TOKENS) || !lines.length) return false;
  const previous = recent.map(r => r.ticket + " " + r.task);
  return lines.every(line => {
    const task = ticketTask(line.text);
    return task && !continuesTask(task, previous);
  });
}

function earlier(recent) {
  const list = [].concat(recent || []).filter(r => r?.ticket && r?.task).slice(-RECENT_TICKETS);
  if (!list.length) return "";
  return [
    "Earlier Rax tickets, oldest first, for context only:",
    ...list.map(r => `- ${r.ticket}: ${r.task}`),
    "A ticket that only makes sense next to one of these (it starts with \"and\", \"also\", \"with\", \"so\", \"when\", names no subject of its own, or corrects one) amends that ticket: read the two together and change that ticket's work. Do not treat it alone, and say which ticket it amends.",
    "",
  ].join("\n");
}

export function ticketPrompt(lines, recent = []) {
  const texts = lines.map(line => String(line.text || "").replace(OLD_RULE, "").trim());
  const context = earlier(recent);
  if (texts.length === 1) {
    return `${context}${texts[0]}\nWork only on this Rax request${context ? " and the earlier ticket it amends, if any" : ""}. For a code change, test the affected behavior, commit only that change, deploy with ac-deploy rax --push and verify production. Report the ticket number and outcome. Keep normal approval checks. If unclear, ask before deploying.`;
  }
  return [
    ...(context ? [context.trimEnd(), ""] : []),
    `${texts.length} Rax tickets arrived together. Work only on these requests.`,
    ...texts.map((text, i) => `${i + 1}. ${text}`),
    "",
    "- Before editing or delegating, read the whole batch and group tickets by intended outcome. Briefly show each task with its ticket numbers.",
    "- Combine duplicates, clarifications and refinements of one request into one task, even across files. Attach context to the request it explains. A follow-up and the ticket it amends stay with the same worker.",
    "- Keep independently useful outcomes separate even if they touch the same file or start with “also”. Do work on shared files in sequence.",
    "- For independent tasks with disjoint files, run one helper agent per task in parallel. Give each helper all its tickets and its files. Helpers test and commit only their task, report the commit and never deploy. Keep shared or risky work yourself.",
    "- Test each task and make one scoped commit per task that changes code. For tested Rax changes, deploy once with ac-deploy rax --push and verify production.",
    "- Keep normal approval checks. If a request is unclear, ask before deploying it and finish the others. Report every ticket number with its outcome.",
  ].join("\n");
}

// Only the listening account's own ticket IDs and measured turn counters leave
// the terminal. Keep prompts, command lines, thread IDs and results local:
// task text reaches only `watch`, which draws this terminal's own queue.
function missionBoard(send, machine, provider, watch = () => {}) {
  const waiting = new Set(), recent = [], workers = new Set();
  const names = new Map(), tasks = new Map();
  let active, timer, previous;
  function updateHelpers() {
    active.helpers = workers.size;
    active.names = [...workers].map(id => names.get(id)).filter(Boolean).slice(0, 3);
    changed();
  }
  // The first ticket of a batch carries the batch's counters, so a total over
  // the board never counts one turn twice.
  function rows() {
    if (!active) return [];
    const { ids, since, ...lead } = active;
    return ids.map((id, i) => i ? { id, agent: lead.agent, status: lead.status } : { id, ...lead });
  }
  function view() {
    const task = id => tasks.get(id) || "";
    return {
      waiting: [...waiting].map(id => ({ id, task: task(id) })),
      active: active ? { ...active, names: [...(active.names || [])], tickets: active.ids.map(id => ({ id, task: task(id) })) } : null,
      recent: recent.map(r => ({ ...r, task: task(r.id) })),
    };
  }
  function flush() {
    clearTimeout(timer);
    timer = null;
    const queued = [];
    for (const id of waiting) {
      queued.push({ id, status: "queued" });
      if (queued.length === 4) break;
    }
    send({
      type: "lane:tickets", machine, agent: provider(), waiting: waiting.size,
      tickets: [ ...rows(), ...queued, ...recent.map(({ since, ...r }) => r) ].slice(0, 5),
    });
    watch(view());
  }
  function changed() {
    timer ||= setTimeout(flush, 150);
  }
  function finish(status) {
    if (!active) return;
    const done = rows().map(row => ({ ...row, status, helpers: 0, names: [] }));
    recent.unshift(...done);
    recent.length = Math.min(recent.length, 5);
    const keep = new Set([...waiting, ...recent.map(r => r.id)]);
    for (const id of tasks.keys()) if (!keep.has(id)) tasks.delete(id);
    active = null;
    workers.clear();
    names.clear();
    flush();
  }
  return {
    flush,
    view,
    clear() {
      clearTimeout(timer);
      timer = active = null;
      waiting.clear();
      workers.clear();
      names.clear();
      tasks.clear();
      recent.length = 0;
      watch(view());
    },
    waiting: id => waiting.has(id),
    enqueue(id, task) {
      if (typeof task === "string" && task) tasks.set(id, task);
      waiting.add(id);
      changed();
    },
    reject(id) { waiting.delete(id); tasks.delete(id); changed(); },
    // One ticket or a batch of them; IDs that are not waiting are ignored.
    begin(ids) {
      const taken = [].concat(ids).filter(id => waiting.delete(id));
      if (!taken.length) return;
      previous = null;
      active = { ids: taken, agent: provider(), status: "working", helpers: 0, since: Date.now() };
      changed();
    },
    started() {
      if (!active) return;
      previous = { tokens: active.tokens, usd: active.usd };
      active.status = "working";
      changed();
    },
    phase(status) {
      if (!active || active.status === status) return;
      active.status = status;
      changed();
    },
    usage(turn) {
      if (!active || !turn?.metered) return;
      active.tokens = (previous?.tokens || 0) + turn.tokens;
      if (turn.pricedReports && !turn.unpricedReports && (previous?.tokens == null || previous.usd != null)) {
        active.usd = (previous?.usd || 0) + turn.usd;
      } else delete active.usd;
      changed();
    },
    child(thread) {
      if (!active || !thread?.id || !/^[a-z0-9_-]{1,16}$/i.test(thread.agentNickname || "")) return;
      names.set(thread.id, thread.agentNickname);
      if (workers.has(thread.id)) updateHelpers();
    },
    thread(id, status) {
      if (active && ["idle", "notLoaded", "systemError"].includes(status) && workers.delete(id)) {
        updateHelpers();
      }
    },
    worker(item, done) {
      if (!active || !item) return;
      // Codex reports child states on collaboration calls. Claude wraps a
      // foreground helper in an Agent/Task tool call.
      if (item.type === "collabAgentToolCall") {
        for (const id of item.receiverThreadIds || []) {
          if (item.tool === "closeAgent" && done) workers.delete(id);
          else if (item.tool === "spawnAgent" && item.status !== "failed") workers.add(id);
        }
        for (const [id, state] of Object.entries(item.agentsStates || {})) {
          if (["running", "pendingInit"].includes(state?.status)) workers.add(id);
          else workers.delete(id);
        }
      } else if (item.type === "dynamicToolCall" && /^(Agent|Task)( |$)/.test(item.tool)) {
        if (done) workers.delete(item.id);
        else workers.add(item.id);
      } else return;
      updateHelpers();
    },
    dropQueue() {
      if (!waiting.size) return;
      for (const id of waiting) recent.unshift({ id, status: "stopped" });
      waiting.clear();
      recent.splice(5);
      changed();
    },
    finish,
  };
}
