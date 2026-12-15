// Production runtime benchmark. Use an isolated Linux test host and a fresh
// Chrome process per pair. Never attach to a personal browser or persist bodies.
import puppeteer from "puppeteer";
import { covered } from "./runtime-summary.mjs";
import { mkdir, writeFile } from "node:fs/promises";
import { setTimeout as delay } from "node:timers/promises";
import { join } from "node:path";

const port = process.env.RAX_LOCAL_PORT;
if (port !== undefined && (!/^[1-9]\d{0,4}$/.test(port) || Number(port) > 65535))
  throw Error("RAX_LOCAL_PORT must be a valid loopback port");
const routes = {
  rax: port ? `http://127.0.0.1:${port}/?debug&room=origin` : "https://rax.ac/",
  prompt: "https://aesthetic.computer/",
  notepat: "https://aesthetic.computer/notepat",
};
const [mode = "timing", output = "tmp/runtime-profile", repetitions = "1", ...names] =
  process.argv.slice(2);
// Opening rax.ac creates a named public guest. Require that route explicitly.
const selected = names.length ? [...new Set(names)] : ["prompt", "notepat"];
if (
  !["timing", "cpu", "coverage"].includes(mode) ||
  selected.some((n) => !Object.hasOwn(routes, n)) ||
  !/^[1-9]\d?$/.test(repetitions)
)
  throw Error("Expected timing|cpu|coverage OUT_DIR COUNT [rax prompt notepat]");
if (process.platform !== "linux") throw Error("Run on an isolated Linux test host.");
if (selected.includes("rax") && !port)
  console.warn("Visiting rax.ac will show a guest camera in the public room.");
const seconds = mode === "timing" ? 10 : 16;
const args = [
  "--mute-audio",
  "--enable-gpu",
  "--use-angle=vulkan",
  "--enable-features=Vulkan",
  "--disable-vulkan-surface",
];
const viewport = { width: 1280, height: 720, deviceScaleFactor: 1 };
const round = Math.round;

// Keep only public code paths. Drop query strings, hashes, IDs and asset names.
function resource(url) {
  if (!/^https?:/.test(url)) return url.startsWith("blob:") ? "(blob)" : "(inline)";
  const { hostname, pathname } = new URL(url);
  if (!["rax.ac", "aesthetic.computer", "127.0.0.1"].includes(hostname)) return "(external)";
  if (pathname.startsWith("/bowl-paint/")) return hostname + "/bowl-paint/*";
  if (!/\.[cm]?js$/i.test(pathname)) return hostname + (pathname === "/" ? "/" : "/*");
  return hostname + pathname.replace(/\/[a-f0-9-]{20,}\//gi, "/*/");
}

function instrument() {
  performance.setResourceTimingBufferSize(3000);
  const data = (globalThis.__runtimeSample = { long: [], raf: [] });
  new PerformanceObserver((list) => {
    for (const e of list.getEntries())
      data.long.push([Math.round(e.startTime), Math.round(e.duration)]);
  }).observe({ type: "longtask", buffered: true });
  function frame(t) {
    data.raf.push(t);
    if (document.getElementById("game")?.raxStats && !data.draw)
      data.draw = Math.round(performance.now());
    if (t < 30000) requestAnimationFrame(frame);
  }
  requestAnimationFrame(frame);
}

function readPage() {
  const n = performance.getEntriesByType("navigation")[0];
  const s = document.getElementById("game")?.raxStats;
  const boot = window.raxBoot;
  const { long, raf, draw } = globalThis.__runtimeSample;
  const gaps = raf.slice(1).map((t, i) => t - raf[i]);
  const last = gaps.slice(-240).sort((a, b) => a - b);
  return {
    elapsed: Math.round(performance.now()),
    focus: document.hasFocus(),
    visible: !document.hidden,
    ttfb: Math.round(n.responseStart),
    dcl: Math.round(n.domContentLoadedEventEnd),
    load: Math.round(n.loadEventEnd),
    fcp: performance.getEntriesByName("first-contentful-paint")[0]?.startTime,
    ready:
      boot?.welcome ??
      (window.acPieceReadyTime
        ? Math.round(window.acPieceReadyTime - performance.timeOrigin)
        : null),
    guests: Array.from(document.querySelectorAll("iframe"), (frame) => {
      try {
        const w = frame.contentWindow;
        return {
          kind: frame.src.includes("/rax/") ? "rax" : "other",
          start: Math.round(w.performance.timeOrigin - performance.timeOrigin),
          ready: w.acPieceReadyTime
            ? Math.round(w.acPieceReadyTime - performance.timeOrigin)
            : undefined,
          boot: w.raxBoot,
        };
      } catch {
        return { kind: "cross-origin" };
      }
    }),
    version: document.querySelector('meta[name="rax-build"]')?.dataset.version,
    boot,
    draw,
    build:
      document.querySelector('meta[name="rax-build"]')?.content ??
      window.acWORKER_BUNDLE_HINT?.filename,
    earlyWorkerAdopted: window.acEARLY_WORKER?.adopted,
    bundled: window.acWORKER_BUNDLE?.active,
    sw: !!navigator.serviceWorker?.controller,
    long,
    rafP95: last[Math.floor(last.length * 0.95)],
    rafMax: Math.max(...gaps),
    rax: s && {
      backend: s.backend,
      triangles: s.triangles,
      draws: s.drawCalls,
      watched: window.raxWatch?.().watched,
      frames: window.raxFrames?.(240, 25),
    },
    // Independent check on the warm fetch, the worker constructor and the piece.
    checks: performance
      .getEntriesByType("resource")
      .filter((r) =>
        /disk\.worker\.|\/(?:boot|bios|prompt|notepat|client|view|graph)\.mjs|\/bowl-paint\//.test(
          r.name,
        ),
      )
      .map((r) => [
        r.name.includes("/bowl-paint/") ? "*" : new URL(r.name).pathname.split("/").pop(),
        r.initiatorType,
        Math.round(r.startTime),
        Math.round(r.responseEnd),
        r.transferSize,
        r.encodedBodySize,
        r.decodedBodySize,
      ]),
  };
}

function network() {
  const rows = new Map();
  const sockets = { incoming: 0, outgoing: 0, inBytes: 0, outBytes: 0 };
  let zero;
  function observe(c, thread) {
    c.on("Network.requestWillBeSent", ({ requestId: id, request, timestamp, type, initiator }) => {
      if (!/^https?:/.test(request.url)) return;
      zero ??= timestamp;
      if (rows.has(id)) return;
      const url = resource(request.url);
      const from = initiator.url || initiator.stack?.callFrames?.[0]?.url;
      const variant = url.includes("disk.worker.")
        ? [...new URL(request.url).searchParams.keys()]
            .filter((k) => ["mime", "reel", "nosource", "noauth", "nogap"].includes(k))
            .join(",")
        : undefined;
      rows.set(id, {
        thread,
        url,
        variant,
        type,
        start: round((timestamp - zero) * 1000),
        from: from && resource(from),
        decoded: 0,
        wire: 0,
        body: 0,
      });
    });
    c.on("Network.responseReceived", ({ requestId: id, response: r, type }) => {
      const row = rows.get(id);
      if (!row) return;
      const h = Object.fromEntries(Object.entries(r.headers).map(([k, v]) => [k.toLowerCase(), v]));
      Object.assign(row, {
        type,
        status: r.status,
        js: /javascript/.test(r.mimeType) || /\.m?js$/i.test(row.url),
        encoding: h["content-encoding"],
        cache: r.fromDiskCache ? "disk" : r.fromServiceWorker ? "sw" : row.cache,
        protocol: r.protocol,
        policy: h["cache-control"],
        edge: h["cf-cache-status"],
      });
    });
    c.on("Network.requestServedFromCache", ({ requestId: id }) => {
      if (rows.has(id)) rows.get(id).cache = "memory";
    });
    c.on("Network.dataReceived", ({ requestId: id, dataLength, encodedDataLength }) => {
      const row = rows.get(id);
      if (row) {
        row.decoded += dataLength;
        row.body += encodedDataLength;
      }
    });
    c.on("Network.loadingFinished", ({ requestId: id, timestamp, encodedDataLength }) => {
      const row = rows.get(id);
      if (row) {
        row.wire = encodedDataLength;
        row.end = round((timestamp - zero) * 1000);
      }
    });
    c.on("Network.loadingFailed", ({ requestId: id }) => {
      if (rows.has(id)) rows.get(id).failed = true;
    });
    for (const [event, count, bytes] of [
      ["Received", "incoming", "inBytes"],
      ["Sent", "outgoing", "outBytes"],
    ]) {
      c.on("Network.webSocketFrame" + event, ({ response: r }) => {
        sockets[count]++;
        sockets[bytes] += Buffer.byteLength(r.payloadData, r.opcode === 1 ? "utf8" : "base64");
      });
    }
    return c.send("Network.enable");
  }
  return { observe, sockets, rows };
}

async function startProfiler(session) {
  await session.send("Profiler.enable");
  if (mode === "coverage") {
    await session.send("Profiler.startPreciseCoverage", {
      callCount: true,
      detailed: true,
    });
  } else {
    await session.send("Profiler.setSamplingInterval", { interval: 1000 });
    await session.send("Profiler.start");
  }
}
async function stopProfiler(session) {
  if (mode === "coverage") {
    const { result } = await session.send("Profiler.takePreciseCoverage");
    await session.send("Profiler.stopPreciseCoverage");
    const files = result
      .filter((s) => /^https?:|^blob:/.test(s.url))
      .map((s) => ({
        file: resource(s.url),
        ...covered(s.functions),
      }))
      .filter((s) => s.length >= 1000)
      .sort((a, b) => b.length - a.length);
    return { files };
  }
  const { profile: p } = await session.send("Profiler.stop");
  const hits = new Map(),
    frames = new Map(p.nodes.map((n) => [n.id, n.callFrame]));
  for (const id of p.samples) {
    const cf = frames.get(id);
    const file = resource(cf.url);
    const fn = file === "(external)" ? "(external)" : cf.functionName || "(anonymous)";
    const key = JSON.stringify([file, fn, cf.lineNumber + 1]);
    if (!hits.has(key)) hits.set(key, { file, fn, line: cf.lineNumber + 1, samples: 0 });
    hits.get(key).samples++;
  }
  const samples = p.samples.length;
  const idle = [...hits.values()]
    .filter((h) => h.fn === "(idle)")
    .reduce((s, h) => s + h.samples, 0);
  const hot = [...hits.values()]
    .filter((h) => h.fn !== "(idle)")
    .sort((a, b) => b.samples - a.samples)
    .slice(0, 40);
  return { samples, idle, ms: round((p.endTime - p.startTime) / 1000), hot };
}

async function visit(browser, name, state, id) {
  const page = await browser.newPage();
  await page.setViewport(viewport);
  const c = await page.createCDPSession();
  await c.send("Emulation.setFocusEmulationEnabled", { enabled: true });
  await c.send("Performance.enable");
  await page.evaluateOnNewDocument(instrument);
  const net = network();
  const targets = [];
  const errors = [];
  const register = async (session, name) => {
    const target = { session, name };
    targets.push(target);
    const tasks = [net.observe(session, name)];
    if (mode !== "timing") tasks.push(startProfiler(session));
    await Promise.all(tasks);
  };
  await register(c, "main");
  const local = name === "rax" && !!port;
  if (local) await c.send("Network.setBlockedURLs", { urls: ["https://*", "wss://*"] });
  // The prompt over rax.ac runs in a separate renderer. Its requests and CPU
  // are invisible on the root CDP session. Follow the frame as Chrome attaches.
  function followFrames(parent) {
    parent.on("Target.attachedToTarget", ({ targetInfo, sessionId }) => {
      if (targetInfo.type !== "iframe") return;
      const child = parent.connection()?.session(sessionId);
      if (!child) {
        errors.push("unobserved-frame");
        return;
      }
      followFrames(child);
      register(child, "frame").catch((e) => errors.push(e.name));
    });
  }
  followFrames(page.mainFrame().client);
  page.on("workercreated", (w) =>
    register(w.client, "worker:" + resource(w.url())).catch((e) => errors.push(e.name)),
  );
  page.on("pageerror", (e) => errors.push(e.name));
  const workers = new Map();
  function service(target) {
    if (target.type() !== "service_worker" || workers.has(target)) return;
    workers.set(
      target,
      target
        .createCDPSession()
        .then(async (session) => {
          await net.observe(session, "sw");
          return session;
        })
        .catch((e) => {
          errors.push(e.name);
        }),
    );
  }
  browser.on("targetcreated", service);
  browser.targets().forEach(service);
  const date = new Date().toISOString();
  const navigation = await page.goto(routes[name], {
    waitUntil: "domcontentloaded",
    timeout: 35000,
  });
  const wait = async (ms) =>
    delay(Math.max(0, ms - (await page.evaluate(() => performance.now()))));
  if (mode === "cpu") {
    await wait(6000);
    await Promise.all(
      targets.map(async (t) => {
        if (t.session.detached) return;
        t.startup = await stopProfiler(t.session);
        await t.session.send("Profiler.start");
      }),
    );
  }
  await wait(seconds * 1000);
  const snapshot = await page.evaluate(readPage);
  const rows = [...net.rows.values()].map((r) => ({ ...r }));
  const sockets = { ...net.sockets };
  const { metrics } = await c.send("Performance.getMetrics");
  const main = Object.fromEntries(
    metrics
      .filter((m) =>
        /^(TaskDuration|ScriptDuration|LayoutDuration|RecalcStyleDuration|V8CompileDuration|JSHeapUsedSize|Nodes)$/.test(
          m.name,
        ),
      )
      .map((m) => [m.name, m.value]),
  );
  const profiles = await Promise.all(
    targets.map(async ({ session, name, startup }) => {
      if (session.detached) return { name, closed: true };
      const { usedSize, backingStorageSize } = await session.send("Runtime.getHeapUsage");
      const profile = mode !== "timing" ? await stopProfiler(session) : {};
      return { name, usedSize, backingStorageSize, startup, ...profile };
    }),
  );
  const result = {
    date,
    name,
    state,
    mode,
    local,
    revision: navigation?.headers()["x-ac-commit"] ?? snapshot.version,
    browser: await browser.version(),
    viewport,
    args,
    seconds,
    ...snapshot,
    main,
    errors,
    sockets,
    profiles,
    rows,
  };
  await writeFile(join(output, id + ".json"), JSON.stringify(result) + "\n", {
    flag: "wx",
  });
  console.log(
    id,
    snapshot.ready,
    snapshot.rax?.backend || snapshot.bundled,
    snapshot.rax?.frames?.fps,
    rows.length,
    rows.reduce((s, r) => s + r.wire, 0),
    "bytes",
    errors,
  );
  browser.off("targetcreated", service);
  for (const session of await Promise.all(workers.values())) {
    if (session && !session.detached) await session.detach();
  }
  await page.close();
}

await mkdir(output, { recursive: true });
for (let i = 0; i < Number(repetitions); i++) {
  for (const name of [
    ...selected.slice(i % selected.length),
    ...selected.slice(0, i % selected.length),
  ]) {
    const browser = await puppeteer.launch({
      headless: true,
      pipe: true,
      executablePath: process.env.CHROME || "/usr/bin/google-chrome",
      args: [...args],
    });
    try {
      const pair = mode === "timing" ? ["cold", "return"] : ["cold"];
      for (const state of pair) await visit(browser, name, state, [mode, i, name, state].join("-"));
    } finally {
      await browser.close();
    }
  }
}
