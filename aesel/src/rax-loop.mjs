// A single session can listen without taking over the player's Rax tab.
// Only the server's verified, addressed events reach the normal inbox queue.
import { existsSync, writeFileSync, unlinkSync } from "node:fs";
import { hostname } from "node:os";
import { join } from "node:path";
import { RAX_AGENT_URL } from "./rax-link.mjs";

export function raxLoop({ session, inbox, notify, provider = () => "aesel", machine = hostname().split(".")[0], connect = () => new WebSocket(RAX_AGENT_URL) }) {
  const flag = join(inbox.dir, "rax-loop");
  let socket, retry, pulse, delay = 1000, status = "off", owner;
  let publish;
  const board = missionBoard(data => {
    if (owner && owner === account()) publish?.(data);
  }, machine.replace(/[^a-zA-Z0-9_-]/g, "-").slice(0, 24), provider);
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
        if (fresh) board.enqueue(key);
        const ok = inbox.accept({
          id: key, from: "rax:@jeffrey",
          text: `Rax ticket ${ticket}. ${m.task}\nWork only on this Rax request. For a code change, test the affected behavior, commit only that change, deploy with ac-deploy rax --push and verify production. Report the ticket number and outcome. Keep normal approval checks. If unclear, ask before deploying.`,
        });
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
        if (owner && line.ticketId && inbox.seen.has(line.ticketId)) board.enqueue(line.ticketId);
      }
    },
    close(restarting) {
      if (!restarting) return stop();
      release();
      owner = null;
    },
  };
}

// Only the listening account's own ticket IDs and measured turn counters leave
// the terminal. Keep prompts, command lines, thread IDs and results local.
function missionBoard(send, machine, provider) {
  const waiting = new Set(), recent = [], workers = new Set();
  const names = new Map();
  let active, timer, previous;
  function updateHelpers() {
    active.helpers = workers.size;
    active.names = [...workers].map(id => names.get(id)).filter(Boolean).slice(0, 3);
    changed();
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
      tickets: [ ...(active ? [active] : []), ...queued, ...recent ].slice(0, 5),
    });
  }
  function changed() {
    timer ||= setTimeout(flush, 150);
  }
  function finish(status) {
    if (!active) return;
    recent.unshift({ ...active, status, helpers: 0, names: [] });
    recent.length = Math.min(recent.length, 5);
    active = null;
    workers.clear();
    names.clear();
    flush();
  }
  return {
    flush,
    clear() {
      clearTimeout(timer);
      timer = active = null;
      waiting.clear();
      workers.clear();
      names.clear();
      recent.length = 0;
    },
    waiting: id => waiting.has(id),
    enqueue(id) { waiting.add(id); changed(); },
    reject(id) { waiting.delete(id); changed(); },
    begin(id) {
      if (!waiting.delete(id)) return;
      previous = null;
      active = { id, agent: provider(), status: "working", helpers: 0 };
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
