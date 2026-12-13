// A single session can listen without taking over the player's Rax tab.
// Only the server's verified, addressed events reach the normal inbox queue.
import { existsSync, writeFileSync, unlinkSync } from "node:fs";
import { join } from "node:path";
import { RAX_AGENT_URL } from "./rax-link.mjs";

export function raxLoop({ session, inbox, notify, connect = () => new WebSocket(RAX_AGENT_URL) }) {
  const flag = join(inbox.dir, "rax-loop");
  let socket, retry, pulse, delay = 1000, status = "off", owner;
  function report(value) {
    if (status !== value) notify("Rax loop · " + value);
    status = value;
  }
  function release() {
    clearTimeout(retry);
    clearInterval(pulse);
    const old = socket;
    socket = null;
    old?.close();
  }
  function stop(reason = "off") {
    release();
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
        const ok = inbox.accept({
          id: "rax-" + m.id, from: "rax:@jeffrey",
          text: `Rax ticket ${ticket}. ${m.task}\nWork only on this Rax request. For a code change, test the affected behavior, commit only that change, deploy with ac-deploy rax --push and verify production. Report the ticket number and outcome. Keep normal approval checks. If unclear, ask before deploying.`,
        });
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
    start, stop,
    status: () => status,
    resume() { if (existsSync(flag)) start(); },
    close(restarting) {
      if (!restarting) return stop();
      release();
      owner = null;
    },
  };
}
