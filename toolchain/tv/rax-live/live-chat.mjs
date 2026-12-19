import { chromium } from "playwright-core";
import { setTimeout as sleep } from "node:timers/promises";
import { readComment } from "./live-voice.mjs";

export function observeComments() {
  if (window.top && window !== window.top) return;
  // TikTok renders some emoji as images. Read their accessible text in order.
  function content(node) {
    if (node.nodeType === 3) return node.textContent;
    if (node.tagName === "IMG") return node.alt || "";
    return Array.from(node.childNodes, content).join("");
  }
  const selector = '[data-e2e="chat-message"],[data-e2e="enter-message"]';
  // Nicknames and the title attribute are editable. Take identity AND words
  // from one TikTok chat event. If the page changes, only relay a guest.
  function eventFor(author) {
    const key = Object.keys(author).find(k => k.startsWith("__reactFiber$"));
    let node = author[key];
    for (let n = 0; node && n < 15; n++, node = node.return) {
      const message = node.memoizedProps?.message;
      if (message?.payload?.user) return message;
    }
  }
  const hosts = new Map([
    ["6747493538319287301", "whistlegraph"],
    ["7493858866959434757", "rax.ac"],
  ]);
  const seen = new WeakSet(document.querySelectorAll(selector));
  const recent = new Set();
  const arrivals = new Map();
  function duplicate(id) {
    if (recent.has(id)) return true;
    recent.add(id);
    if (recent.size > 512) recent.delete(recent.values().next().value);
    return false;
  }
  const scan = () => {
    for (const row of document.querySelectorAll(selector)) {
      if (seen.has(row)) continue;
      const author = row.querySelector('[data-e2e="message-owner-name"]');
      const event = (author && eventFor(author)) || eventFor(row);
      if (event?.isHistory) { seen.add(row); continue; }
      const id = event?.payload.user.id;
      const fresh = event?.isHistory === false && typeof event.msgId === "string" &&
        /^\d{12,22}$/.test(event.msgId);
      if (row.dataset?.e2e === "enter-message") {
        // Consume a real arrival only. A gift, like, renamed host, or a
        // chat line that says "joined" has no authority to announce one.
        if (!fresh || event.method !== "WebcastMemberMessage" ||
            String(event.payload.action) !== "1" || typeof id !== "string" || !id) continue;
        const nickname = event.payload.user.nickname;
        if (typeof nickname !== "string") continue;
        const user = nickname.trim().replace(/^@/, "");
        if (!user) continue;
        seen.add(row);
        const now = Date.now();
        if (duplicate(event.msgId) || arrivals.get(id) > now) continue;
        arrivals.set(id, now + 120000);
        if (arrivals.size > 512) arrivals.delete(arrivals.keys().next().value);
        // Existing rooms already render emoji and skip speaking lines
        // without letters. Never give a join a host ID or a chat command.
        window.comment({user, text:"+1 👋", join:true});
        continue;
      }
      const host = hosts.get(id);
      const verified = host && fresh && event.method === "WebcastChatMessage" &&
        typeof event.payload.content === "string";
      // Host badges and pinned layouts can move the visible text. Identity
      // and speech must come from the same fresh event, never from the DOM.
      const body = row.children[1]?.children[1];
      if (!verified && (!author || !body || body.contains(author))) continue;
      const user = verified ? host : (author.title || content(author)).trim().replace(/^@/, "");
      const text = (verified ? event.payload.content : content(body)).trim();
      if (!text || !user) continue;
      seen.add(row);
      if (verified && duplicate(event.msgId)) continue;
      window.comment({ user, text: Array.from(text).slice(0, 140).join(""),
        ...(verified ? { hostId: id, commentId: event.msgId } : {}) });
    }
  };
  new MutationObserver(scan).observe(
    document,
    { childList: true, subtree: true, characterData: true },
  );
}

// Rax accepts one message per camera every 700 ms. At each free slot let
// the host speak first, then comments, then fresh arrivals. Do not replay
// an old backlog when the camera reconnects.
export function incomingQueue(send, {ready, enabled, now = Date.now, wait = sleep}) {
  const queues = [[], [], []];
  let running = false;
  async function drain() {
    running = true;
    try {
      while (queues.some(q => q.length)) {
        const time = now();
        for (const q of queues) while (q.length && q[0].until <= time) q.shift();
        if (!enabled()) { for (const q of queues) q.length = 0; return; }
        const q = queues.find(q => q.length);
        if (!q) return;
        if (!ready()) { await wait(150); continue; }
        const slot = q.shift();
        const {message} = slot;
        let received;
        try { received = await send(message); } catch { /* the page can reload */ }
        await wait(780);
        // A scene change can delay the eye long enough to lose a join.
        // Retry only a fresh silent notice once, after higher-priority
        // traffic. The server deduplicates the same viewer and notice.
        if (message.join && !message.hostId && !slot.retried && slot.until>now() &&
            typeof received==="function" && !received() && q.length<16)
          q.unshift({...slot,retried:true});
      }
    } finally { running = false; }
  }
  return message => {
    if (!enabled()) return;
    const q = queues[message.hostId ? 0 : message.join ? 2 : 1];
    if (q.length >= 16) q.shift();
    q.push({message, until:now() + (message.join ? 6000 : 12000)});
    if (!running) return drain();
  };
}

// The encoder can start minutes before Go LIVE. A page for the previous
// ended show never gets a new chat container. Reuse the viewer and stop
// refreshing as soon as a socket speaks or the room is no longer ended.
export async function enterPublicRoom(page, live, wait, pending) {
  do {
    await page.goto(live, { waitUntil: "domcontentloaded", timeout: 15000 });
    if (!pending()) return;
    const ended = await page.evaluate(() => {
      try {
        const data = JSON.parse(document.getElementById("SIGI_STATE")?.textContent);
        const info = data.LiveRoom?.liveRoomUserInfo;
        return info?.user?.uniqueId === "whistlegraph" && info.liveRoom?.status === 4;
      } catch {
        return false;
      }
    });
    if (!ended || !pending()) return;
    await wait(4000);
  } while (pending());
}

// Isolated public viewer. Never open a profile or touch the composer.
export function listenPublic(sendToRax, status = () => {}) {
  const live = "https://www.tiktok.com/@whistlegraph/live";
  const stop = new AbortController();
  let context;
  const wait = (ms) => sleep(ms, null, { signal: stop.signal }).catch(() => {});
  async function listen() {
    while (!stop.signal.aborted) {
      try {
        context = await chromium.launchPersistentContext("", {
          channel: process.env.RAX_TV_GPU === "1" ? "chromium" : "chrome",
          handleSIGTERM: process.env.RAX_TV_FOLLOW !== "1",
          headless: true,
          viewport: { width: 1200, height: 900 },
          args: ["--mute-audio", "--disable-background-timer-throttling"],
        });
        if (stop.signal.aborted) return;
        const page = context.pages()[0] || (await context.newPage());
        let lastPacket = 0, guestsReady = false;
        page.on("websocket", (socket) => {
          if (!new URL(socket.url()).pathname.startsWith("/webcast/im/"))
            return;
          socket.on("framereceived", () => {
            lastPacket = Date.now();
          });
        });
        const inRoom = () => page.url().split("?")[0] === live;
        // Observe before the first live packet. A fresh authenticated host
        // event can arrive while the initial guest history is still loading.
        await page.exposeBinding("comment", ({ frame }, m) => {
          if (
            !stop.signal.aborted &&
            frame === page.mainFrame() &&
            inRoom() &&
            (guestsReady || m?.hostId || m?.join === true) &&
            typeof m?.user === "string" &&
            typeof m?.text === "string"
          )
            sendToRax({
              user: m.user.slice(0, 128),
              text: m.text.slice(0, 280),
              hostId: m.hostId,
              commentId: m.commentId,
              join: m.join === true,
            });
        });
        await page.addInitScript(observeComments);
        await enterPublicRoom(page, live, wait, () => !lastPacket && !stop.signal.aborted);
        if (stop.signal.aborted) return;
        const container = page
          .locator("[data-e2e=live-chat-container]")
          .first();
        await container.waitFor({ timeout: 12000 });
        // Unverified rows still need the original history guard.
        for (let i = 0; i < 24 && !lastPacket && !stop.signal.aborted; i++)
          await wait(500);
        if (!lastPacket || !inRoom()) throw Error("No live chat socket");
        await wait(2000);
        guestsReady = true;
        status("incoming");
        console.log("TikTok public chat connected (incoming only)");
        while (
          !stop.signal.aborted &&
          !page.isClosed() &&
          inRoom() &&
          Date.now() - lastPacket < 60000 &&
          (await container.isVisible())
        )
          await wait(5000);
      } catch {
        // A viewer failure must never interrupt the encoder.
      } finally {
        status("lost");
        await context?.close().catch(() => {});
        context = undefined;
      }
      if (!stop.signal.aborted) {
        console.warn("TikTok public chat disconnected, retrying");
        await wait(5000);
      }
    }
  }
  const task = listen();
  return {
    async close() {
      stop.abort();
      await context?.close().catch(() => {});
      await task;
    },
  };
}

export async function openChat(profile, sendToRax, status = () => {}) {
  const context = await chromium.launchPersistentContext(profile, {
    headless: true,
    channel: "chrome",
    viewport: { width: 1200, height: 900 },
    args: ["--mute-audio", "--disable-background-timer-throttling"],
  });
  try {
    const page = context.pages()[0] || (await context.newPage());
    await page.goto("https://www.tiktok.com/profile", {
      waitUntil: "domcontentloaded",
    });
    await page.waitForURL("https://www.tiktok.com/@whistlegraph*", {
      timeout: 12000,
    });
    if (new URL(page.url()).pathname !== "/@whistlegraph")
      throw Error("Wrong TikTok profile");
    const live = "https://www.tiktok.com/@whistlegraph/live";
    await page.goto(live, { waitUntil: "domcontentloaded" });
    const field = page.locator(
      "[data-e2e=room-chat-input-field][contenteditable]",
    );
    await field.waitFor({ timeout: 15000 });
    await page.locator("[data-e2e=live-chat-container]").first().waitFor();
    const echoes = new Map();
    await page.exposeBinding("comment", ({ frame }, m) => {
      if (frame !== page.mainFrame()) return;
      if (m?.hostId === "6747493538319287301" && echoes.get(m.text) > Date.now()) {
        echoes.delete(m.text);
        return;
      }
      if (
        page.url().split("?")[0] === live &&
        typeof m?.user === "string" &&
        typeof m?.text === "string"
      )
        sendToRax(m);
    });
    await page.evaluate(observeComments);
    page.on("close", () => status("lost"));
    page.on("crash", () => status("lost"));
    page.on("framenavigated", frame => {
      if (frame === page.mainFrame() && page.url().split("?")[0] !== live) status("lost");
    });
    status("both");
    console.log("TikTok chat connected");
    return {
      async post(text) {
        if (page.url().split("?")[0] !== live || !(await field.isVisible()))
          throw Error("Chat offline");
        if ((await field.innerText()).trim())
          throw Error("Chat already has a draft");
        await field.fill(text, { timeout: 3000 });
        for (const [key, until] of echoes) if (until <= Date.now()) echoes.delete(key);
        echoes.set(text, Date.now() + 15000);
        await field.press("Enter", { timeout: 3000 });
        await page.waitForFunction(
          () =>
            !document
              .querySelector("[data-e2e=room-chat-input-field]")
              ?.innerText.trim(),
          null,
          { timeout: 3200 },
        );
        console.log("Submitted one host message to TikTok");
      },
      close: () => context.close(),
    };
  } catch (e) {
    await context.close();
    throw e;
  }
}

// Only the host can post to TikTok. Incoming comments reach the separate
// local speaker only after the Rax server has filtered and broadcast them.
export function roomBridge({
  post,
  comment,
  hush,
  read = readComment,
  now = Date.now,
}) {
  let next = 0,
    generation = 0,
    reading = false;
  const recent = new Map();
  function interrupt() {
    generation++;
    next = Math.max(next, now() + 5000);
    hush?.();
  }
  async function speak(text) {
    const time = now();
    if (!comment || reading || time < next || text.length > 80) return;
    const clean = text.normalize("NFKC").trim().replace(/\s+/gu, " ");
    if (
      !/\p{L}/u.test(clean) ||
      clean.split(" ").length > 12 ||
      /https?:|www\.|\w+\.\w{2,}|[\p{C}<>\[\]]|(.)\1{5,}/iu.test(clean)
    )
      return;
    const key = clean.toLowerCase().replace(/[^\p{L}\p{N}]/gu, "");
    for (const [word, until] of recent) if (until <= time) recent.delete(word);
    if (recent.has(key)) return;
    recent.set(key, time + 60000);
    const token = generation;
    next = time + 8000;
    reading = true;
    try {
      const audio = await read(clean);
      if (token === generation && audio && now() - time < 4000)
        await comment(audio);
    } catch {
      console.warn("Local comment voice unavailable");
    } finally {
      reading = false;
    }
  }
  let messages = Promise.resolve();
  return (msg, host) => {
    if (msg.source === "tiktok") {
      if (
        msg.type === "said" &&
        msg.seat === -1 &&
        !msg.handle &&
        typeof msg.text === "string"
      )
        void speak(msg.text);
      return;
    }
    if (
      !(host >= 0) ||
      msg.seat !== host ||
      typeof msg.text !== "string" ||
      !msg.text.trim()
    )
      return;
    if (msg.type === "said" && msg.handle === "jeffrey") {
      interrupt();
      if (msg.source || /^\s*\/tiktok(?:\s|$)/i.test(msg.text)) return;
      messages = messages
        .then(() => post(msg.text))
        .then(() => sleep(850))
        .catch(() => console.warn("TikTok chat submission unavailable"));
    }
    if (msg.type === "voiced" && typeof msg.audio === "string") {
      interrupt();
    }
  };
}
