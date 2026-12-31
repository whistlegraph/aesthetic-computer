import { createBootDiagnostics } from "./lib/boot-diagnostics.mjs";
import { savedPixelDensity, savePixelDensity } from "./lib/pixel-density.mjs";
import { createSignupCanvas } from "./lib/signup-canvas.mjs";
import { createOnboardingAudio } from "./lib/onboarding-audio.mjs";
import { createSignupFlow } from "./lib/signup-flow.mjs";
import { NOPAINT_SESSION_SEED_KEY, noPaintStartingPiece } from "./lib/nopaint-navigation.mjs";
import { legitimate as ledgerParams, parseQuery, cleanSearch, withoutDefaultGap, present as presentParams } from "./lib/params.mjs";

// The query, typed by the ledger (lib/params.mjs). Flags are read from here
// by name — never by substring, which is how `?console` used to switch on solo.
const urlQuery = parseQuery(window.location.search);
// Old bookmarks can spell out the default. Embedded previews still use the
// explicit flag to identify their host, including after a frame reload.
if (window.self === window.top && urlQuery.nogap) {
  const search = withoutDefaultGap(location.search);
  history.replaceState(history.state, "", location.pathname + search + location.hash);
}

// `aesthetic.computer` Bootstrap, 23.02.16.19.23

// Temporary Aesel draft codes open the current live artifact.
const draftCode = /^#~([a-f0-9]{12})$/i.exec(window.location.hash);
if (draftCode) {
  window.location.replace(`https://aesthetic.computer/watch/?code=${draftCode[1].toLowerCase()}`);
  await new Promise(() => {});
}

// Painting permalinks belong to Aesthetic Computer. Fragments never reach the
// server, so branded Laklok hosts must hand them off before booting the piece.
const laklokHost =
  window.location.hostname === "laklok.com" ||
  window.location.hostname === "www.laklok.com";
const laklokHash = window.location.hash.slice(1).trim();
const laklokPaintingHash =
  /^[A-Za-z0-9]{3,12}$/.test(laklokHash) &&
  laklokHash.toLowerCase() !== "debug" &&
  laklokHash.toLowerCase() !== "nodebug";

if (laklokHost && laklokPaintingHash) {
  window.location.replace(
    `https://aesthetic.computer/${window.location.search}${window.location.hash}`,
  );
  await new Promise(() => {});
}

// 📦 Optional WebSocket module loader for local hot reload and diagnostics.
let moduleLoader = null;
let moduleLoaderReady = Promise.resolve(false); // Promise that resolves when loader is ready
const moduleWsParam = new URLSearchParams(window.location.search).get("modulews");
const moduleWsEnabled =
  window.location.hostname === "localhost" ||
  window.location.hostname === "127.0.0.1" ||
  moduleWsParam === "1" ||
  moduleWsParam === "true";

if (!window.acPACK_MODE && moduleWsEnabled) {
  try {
    // Dynamic import of module-loader (this one file loads via HTTP)
    const { moduleLoader: ml } = await import("./module-loader.mjs");
    moduleLoader = ml;
    
    // 🚀 Start connecting immediately with shorter timeout (800ms)
    // Store the promise so we can await it before importing modules
    moduleLoaderReady = moduleLoader.init(800).then(connected => {
      if (connected) {
        // Show connection status in boot canvas (static indicator)
        if (window.acBootCanvas?.setSessionConnected) {
          window.acBootCanvas.setSessionConnected(true);
        }
        // Prefetch disk.mjs for when bios needs it
        moduleLoader.prefetch(["lib/disk.mjs"]);
      }
      return connected;
    });
    
    // Store globally for use by importWithRetry
    window.acModuleLoader = moduleLoader;
  } catch (err) {
    console.warn("📦 Module loader not available:", err.message);
  }
}

// 🧵 Start the disk worker now, not when bios gets to it. The worker spends
// most of a second compiling and evaluating its ~1.8 MB bundle before it can
// say `worker-ready`, and nothing the page does is needed for that, so the
// time can overlap the import of bios.mjs instead of following it. Only the
// shell's named bundle is started (window.acWORKER_BUNDLE_HINT), and only
// once its warm-up download is done, so the bytes are fetched once. bios
// adopts the worker if it would have made the same one (`acEARLY_WORKER`),
// and terminates it otherwise. Its first messages wait in `early.messages`.
{
  const hint = window.acWORKER_BUNDLE_HINT;
  const bundleParam = new URLSearchParams(location.search).get("workerbundle");
  if (
    hint && /^disk\.worker\.[a-f0-9]{12}\.mjs$/.test(hint.filename || "") &&
    typeof Worker !== "undefined" &&
    !window.acPACK_MODE && !window.acSPIDER &&
    window.origin && window.origin !== "null" &&
    bundleParam !== "0" && bundleParam !== "false"
  ) {
    const early = (window.acEARLY_WORKER = { filename: hint.filename, worker: null, messages: [], error: null });
    Promise.race([hint.warm, new Promise((r) => setTimeout(r, 8000))]).then(() => {
      if (early.adopted === false) return; // bios already went its own way.
      try {
        // The same URL bios builds: the query minus the auth names, and a
        // hash so Safari does not hand back a worker from memory.
        const url = `/aesthetic.computer/lib/${hint.filename}` + cleanSearch(location.search, { drop: ["auth"] }) + "#" + Date.now();
        const worker = new Worker(new URL(url, location.href), { type: "module" });
        worker.onmessage = (e) => early.messages.push(e);
        worker.onerror = (e) => { early.error = e; };
        early.worker = worker;
      } catch (error) {
        early.error = error;
      }
    });
  }
}

// �🔧 Register Service Worker for module caching (production + dev)
// Skip in PACK mode (NFT bundles), sandboxed iframes, and the Menu Band
// webview — Menu Band wants the live site to always reflect recent changes,
// so it runs cache-free (the SW's module cache would pin it to an old build;
// the HTML template also unregisters any lingering SW in this mode).
const acIsMenuBand =
  new URLSearchParams(location.search).get('menuband') === 'true' ||
  (window.acElectron && window.acElectron.isMenuBand === true);
if ('serviceWorker' in navigator && !window.acPACK_MODE && window === window.top && !acIsMenuBand) {
  // 📦 A newer deploy finished downloading (sw.js BUILD): it serves the next
  // launch. The Mac app may also take it quietly while nobody is looking.
  navigator.serviceWorker.addEventListener('message', (event) => {
    if (event.data?.type !== 'ac:build-ready') return;
    const { commit, copied, fetched, ms } = event.data;
    console.log(`📦 Build ${commit.slice(0, 7)} ready for next launch (${copied} kept, ${fetched} fetched, ${ms} ms)`);
    try {
      window.webkit?.messageHandlers?.iOSApp?.postMessage(JSON.stringify({ type: 'build:ready', commit }));
    } catch {}
  });
  // Ask for the deployed build only once this page has loaded and settled:
  // on a first visit the worker claims the page mid-boot, and a build
  // download started then competes with the boot for the link. A later visit
  // has already asked (sw.js checks 2 s after a navigation), and sw.js drops
  // a second ask inside 20 s.
  const askForBuild = () => {
    const ask = () => navigator.serviceWorker.controller?.postMessage({ type: 'ac:build-check' });
    if (navigator.serviceWorker.controller) ask();
    else navigator.serviceWorker.addEventListener('controllerchange', ask, { once: true });
  };
  const afterLoad = () => setTimeout(askForBuild, 4000);
  if (document.readyState === 'complete') afterLoad();
  else window.addEventListener('load', afterLoad, { once: true });
  const registerModules = () => navigator.serviceWorker.register('/sw.js', { scope: '/' })
    .then((registration) => {
      // Check for updates periodically (every 5 minutes): the worker script
      // itself, and whether a newer deploy's build is waiting to download.
      setInterval(() => {
        registration.update();
        navigator.serviceWorker.controller?.postMessage({ type: 'ac:build-check' });
      }, 5 * 60 * 1000);
      
      // Handle updates
      registration.addEventListener('updatefound', () => {
        const newWorker = registration.installing;
        newWorker?.addEventListener('statechange', () => {
          if (newWorker.state === 'installed' && navigator.serviceWorker.controller) {
            console.log('🔧 SW: New version available, will activate on reload');
          }
        });
      });
    })
    .catch((err) => {
      // SW registration failed - not critical, continue without caching
      console.warn('🔧 SW: Registration failed:', err.message);
    });
  // A first install precaches the evaluator, graph and other large modules.
  // Leave the connection free for the room and keep existing workers active.
  if (!navigator.serviceWorker.controller && ["laklok", "laer-klokken"].includes(window.acPIECE_SOURCE?.slug)) {
    const register = () => {
      clearTimeout(timer);
      window.removeEventListener("ac:booted", register);
      registerModules();
    };
    const timer = setTimeout(register, 8000);
    window.addEventListener("ac:booted", register, { once: true });
  } else registerModules();
}

// Track boot timing
const bootStartTime = performance.now();
window.acBOOT_START_TIME = bootStartTime;

const bootDiagnostics = createBootDiagnostics({
  document, window, performance, origin: location.origin, start: bootStartTime,
  setInterval, clearInterval,
  onLifecycle(event) {
    bootTelemetry.enqueue(`page lifecycle: ${event}`);
    // A final observable checkpoint; absence of completion is not a crash.
    if (event === "pagehide" || event === "freeze" || event === "hidden") {
      bootTelemetry.flush("lifecycle");
    }
  },
});

// 🧾 Boot telemetry (logs to /api/boot-log)
const bootTelemetry = (() => {
  const bootId = (crypto?.randomUUID?.() || `${Date.now()}-${Math.random().toString(16).slice(2)}`);
  const queue = [];
  let flushTimer = null;
  let started = false;
  const ua = navigator?.userAgent || "";
  // Every pattern captures the VERSION in group 1; the name travels alongside it.
  // The previous version had three alternations but only the first captured a
  // name — so for Chrome and Safari `m[1]` was the version and `m[2]` was
  // undefined, and both logged as e.g. "150 undefined". Chrome is the most
  // common browser here and was invisible in the data for as long as this has
  // been collecting.
  //
  // Order matters, and the UA strings overlap on purpose: Edge, Opera, Samsung
  // and Chrome-on-iOS all carry "Chrome/", and Chrome itself carries "Safari/".
  // Most specific first; Safari last, and only when it presents a Version/.
  const BROWSERS = [
    ["Edge", /\bEdg\/(\d+)/],
    ["Opera", /\bOPR\/(\d+)/],
    ["Samsung", /\bSamsungBrowser\/(\d+)/],
    ["Chrome iOS", /\bCriOS\/(\d+)/],
    ["Firefox iOS", /\bFxiOS\/(\d+)/],
    ["Firefox", /\bFirefox\/(\d+)/],
    ["Chrome", /\bChrome\/(\d+)/],
    ["Safari", /\bVersion\/(\d+)[\s\S]*\bSafari\//],
  ];
  const parseBrowser = (s) => {
    if (!s) return null;
    for (const [name, re] of BROWSERS) {
      const m = s.match(re);
      if (m) return `${name} ${m[1]}`;
    }
    return null;
  };
  // The first log can run before Auth0 consumes the callback. Redact both
  // copies of the query without changing the URL the SDK needs to read.
  const address = typeof location !== "undefined" && location.href ? new URL(location.href) : null;
  if (address) address.search = cleanSearch(address.search, { drop: ["auth"] });
  const meta = {
    bootId,
    startedAt: new Date().toISOString(),
    href: address?.href ?? null,
    host: typeof location !== "undefined" ? location.host : null,
    path: typeof location !== "undefined" ? location.pathname : null,
    search: address?.search ?? null,
    params: typeof location !== "undefined" ? presentParams(location.search) : [], // names only
    hash: typeof location !== "undefined" ? location.hash : null,
    referrer: document?.referrer || null,
    userAgent: ua,
    browser: parseBrowser(ua),
    mobile: /Mobi|Android|iPhone|iPad/i.test(ua),
    language: navigator?.language,
    timezone: Intl?.DateTimeFormat?.().resolvedOptions?.().timeZone,
    screen: window.screen ? { w: screen.width, h: screen.height, dpr: devicePixelRatio } : null,
    connection: navigator?.connection?.effectiveType || null,
    embedded: window !== window.top,
    // Driven browsers (Puppeteer, Playwright, our puppet/frame fleet) keep a
    // normal UA but set navigator.webdriver; without this the audience report
    // counts them as people.
    webdriver: navigator?.webdriver === true,
    packMode: Boolean(window.acPACK_MODE),
    localDev: typeof location !== "undefined" && location.hostname === "localhost",
  };

  // Read the user at SEND time. `meta` above is built while boot.mjs is still
  // evaluating — long before auth resolves and assigns window.acUSER — and it
  // was then captured in this closure and reused for every event, so `user` was
  // null on every boot ever recorded (0 of 2,314 last week, including everyone
  // who was in fact signed in).
  const currentUser = () =>
    window.acUSER
      ? { sub: window.acUSER.sub, handle: window.acUSER.handle }
      : null;

  async function sendBootEvent(phase, data = {}) {
    const controller = new AbortController();
    const timeout = setTimeout(() => controller.abort(), 10000);
    try {
      await fetch("/api/boot-log", {
        method: "POST",
        referrerPolicy: "no-referrer",
        headers: { "Content-Type": "application/json" },
        body: JSON.stringify({
          bootId,
          phase,
          // The fleet marker is read at send time like `user`: it can be set
          // after boot.mjs starts evaluating.
          meta: { ...meta, user: currentUser(), automation: window.acAutomation === true },
          data,
        }),
        keepalive: true,
        signal: controller.signal,
      });
    } catch {
      // Telemetry must not hold resources indefinitely on a stalled network.
    } finally {
      clearTimeout(timeout);
    }
  }

  function enqueue(message, level = "info") {
    const elapsed = Math.round(performance.now() - bootStartTime);
    queue.push({ message, level, elapsed, at: Date.now(), timing: bootDiagnostics.snapshot() });
    if (queue.length >= 10) flush("batch");
    else if (!flushTimer) flushTimer = setTimeout(() => flush("timer"), 1500);
  }

  async function flush(reason = "manual") {
    if (flushTimer) {
      clearTimeout(flushTimer);
      flushTimer = null;
    }
    if (!queue.length) return;
    const events = queue.splice(0, queue.length);
    await sendBootEvent("log", { reason, events });
  }

  if (typeof window !== "undefined") window.acBOOT_ID = bootId;

  return {
    bootId,
    meta,
    start: async () => {
      if (started) return;
      started = true;
      await sendBootEvent("start", { bootStartTime: Date.now() });
    },
    enqueue,
    flush,
    error: async (error) => {
      await sendBootEvent("error", { error, timing: bootDiagnostics.snapshot(), resources: bootDiagnostics.resources() });
    },
    complete: async (data = {}) => {
      // A stalled log POST must not withhold the successful lifecycle signal.
      // Capture before either request so network latency is not boot duration.
      const timing = bootDiagnostics.finish();
      const resources = bootDiagnostics.resources();
      await Promise.all([
        flush("complete"),
        sendBootEvent("complete", { ...data, timing, resources }),
      ]);
    },
  };
})();

bootTelemetry.start();

// Get the boot canvas element (if present in the DOM)
const bootCanvas = document.getElementById("boot-canvas");
const MAX_BOOT_LINES = 12; // Maximum lines to show
let lastBootMessage = ""; // Track last message to prevent duplicates

// Helper to send boot progress messages to parent and update the UI overlay
// Store timing data globally for debugging
window._bootTimings = window._bootTimings || [];

// Buffer boot logs until the boot canvas logger is ready
const pendingBootMessages = [];
let bootCanvasReady = false;
let bootCanvasPoll = null;

function flushBootCanvasLogs() {
  if (bootCanvasReady) return;
  if (window.acBOOT_LOG_CANVAS) {
    bootCanvasReady = true;
    if (pendingBootMessages.length > 0) {
      for (const msg of pendingBootMessages) {
        window.acBOOT_LOG_CANVAS(msg);
      }
      pendingBootMessages.length = 0;
    }
    if (bootCanvasPoll) {
      clearInterval(bootCanvasPoll);
      bootCanvasPoll = null;
    }
  }
}

function ensureBootCanvasPoll() {
  if (bootCanvasReady || bootCanvasPoll) return;
  bootCanvasPoll = setInterval(flushBootCanvasLogs, 50);
  // Stop polling after 30s to avoid runaway timers in edge cases
  setTimeout(() => {
    if (bootCanvasPoll && !bootCanvasReady) {
      clearInterval(bootCanvasPoll);
      bootCanvasPoll = null;
    }
  }, 30000);
}

function bootLog(message, level = "info") {
  // Skip logging in PACK mode (NFT bundles should be silent)
  if (window.acPACK_MODE) return;
  
  // Skip verbose console logging when embedded (kidlisp.com iframe)
  const isEmbedded = window !== window.top;
  
  // Prevent duplicate messages
  if (message === lastBootMessage) return;
  lastBootMessage = message;
  
  const elapsed = Math.round(performance.now() - bootStartTime);
  // Only log to console when not embedded (reduce noise in kidlisp.com)
  if (!isEmbedded) {
    console.log(`🚀 [BOOT] ${message} (+${elapsed}ms)`);
  }
  window._bootTimings.push({ message, elapsed });
  bootTelemetry.enqueue(message, level);
  
  // Update the boot canvas (via the canvas animation system)
  if (window.acBOOT_LOG_CANVAS) {
    window.acBOOT_LOG_CANVAS(message);
  } else {
    pendingBootMessages.push(message);
    ensureBootCanvasPoll();
  }
  
  // Also send to parent for embedded contexts
  if (window.parent) {
    window.parent.postMessage({ type: "boot-log", message }, "*");
  }
}

// 🧾 Boot success — the telemetry "this boot worked" signal, kept deliberately
// SEPARATE from the overlay UI below. A boot has succeeded the moment the disk
// has loaded and run its boot lifecycle (`disk-loaded-and-booted` in disk.mjs),
// which fires for every piece, with or without a custom paint function.
//
// This used to be welded to hideBootLog(), which only fires once a piece's paint
// takes over the boot overlay. Pieces on the default paint never sent
// `piece-paint-ready`, fell through to an unreliable 500ms fallback, and were
// recorded as never-finished forever — ~20% of all boots, and 73% of /kidlisp,
// none of which had actually failed. Idempotent: the first caller wins, and
// later piece navigations within the same page session are no-ops (a page load
// is one boot, however many pieces the user then jumps between).
let bootCompleted = false;
function markBootSuccess() {
  if (bootCompleted) return;
  bootCompleted = true;
  if (connectionRetryTimer) clearTimeout(connectionRetryTimer);
  connectionRetryTimer = null;
  try { sessionStorage.removeItem(CONNECTION_RETRY_KEY); } catch {}
  bootTelemetry.complete({
    elapsedTotal: Math.round(performance.now() - bootStartTime),
    timings: window._bootTimings || [],
  });
}
if (typeof window !== "undefined") window.acBOOT_SUCCESS = markBootSuccess;

// Hide the boot log overlay. Purely a UI concern now — it no longer decides
// whether the boot succeeded (that is markBootSuccess, above).
let bootLogHidden = false;
let hideBootLogFirstCall = 0;
const HIDE_BOOT_MAX_WAIT_MS = 8000; // cap motd wait so boot can never stall forever
function hideBootLog() {
  if (bootLogHidden) return;
  if (!hideBootLogFirstCall) hideBootLogFirstCall = performance.now();
  // Wait for the motd to finish revealing before jumping off the boot screen
  const waited = performance.now() - hideBootLogFirstCall;
  const bc = window.acBootCanvas;
  if (waited < HIDE_BOOT_MAX_WAIT_MS && bc?.motd && bc?.motdComplete === false) {
    setTimeout(hideBootLog, 100);
    return;
  }
  bootLogHidden = true;
  window.acNativeBootReady?.(); // Tell a native host now, not on its next tick.
  if (bc?.hide) {
    bc.hide();
  }
  // 🐚 The piece is on screen now. `ready` (disk loaded) fires earlier, while
  // the overlay still stands, so a hosting page that dresses the runtime
  // needs this later moment to avoid drawing its
  // chrome over the boot log.
  window.parent?.postMessage({ type: "ac:boot-hidden" }, "*");
  // Third-party analytics (PostHog's array.js, gtag) wait for this so they
  // stop competing with the piece's own modules for a slow link during boot.
  window.acBOOTED = true;
  try { window.dispatchEvent(new Event("ac:booted")); } catch (e) {}
  // Safety net: if the disk-loaded path somehow never marked success, getting
  // far enough to hide the overlay still counts as a boot.
  markBootSuccess();
}

// Bound connection recovery across page reloads. A page-local counter resets
// on every retry and can never reach its limit.
const CONNECTION_RETRY_KEY = "aesthetic:connection-retries";
const MAX_RETRIES = 5;
const RETRY_DELAY = 2000;
let connectionRetryTimer = null;
let connectionErrorHandled = false;

function showConnectionError(error) {
  // Background requests must not tear down a piece that already booted.
  if (bootCompleted || connectionErrorHandled) return;
  connectionErrorHandled = true;
  let retryCount = MAX_RETRIES + 1;
  try {
    const previous = Number(sessionStorage.getItem(CONNECTION_RETRY_KEY) || 0);
    retryCount = Number.isInteger(previous) && previous >= 0
      ? previous + 1 : MAX_RETRIES + 1;
    sessionStorage.setItem(CONNECTION_RETRY_KEY, String(retryCount));
  } catch {
    // Without persistent accounting, leave retrying to the visitor.
    retryCount = MAX_RETRIES + 1;
  }
  const message = retryCount <= MAX_RETRIES
    ? `⚠️ connection error - retrying (${retryCount}/${MAX_RETRIES})...`
    : `❌ connection failed - please refresh`;
  bootLog(message);
  bootTelemetry.error({
    message: error?.message || String(error),
    retryCount,
    maxRetries: MAX_RETRIES,
  });

  if (retryCount <= MAX_RETRIES) {
    connectionRetryTimer = setTimeout(() => {
      bootLog(`🔄 retry attempt ${retryCount}...`);
      window.location.reload();
    }, RETRY_DELAY);
  }
}

// Global error handler for module load failures
window.addEventListener('error', (event) => {
  if (event.message?.includes('net::ERR_') || 
      event.message?.includes('Failed to fetch') ||
      event.message?.includes('timed out') ||
      event.message?.includes('NetworkError')) {
    showConnectionError(event.error || event.message);
    event.preventDefault();
  }
});

// Handle unhandled promise rejections (for dynamic imports)
window.addEventListener('unhandledrejection', (event) => {
  const reason = event.reason?.message || String(event.reason);
  if (reason.includes('net::ERR_') || 
      reason.includes('Failed to fetch') ||
      reason.includes('timed out') ||
      reason.includes('NetworkError')) {
    showConnectionError(event.reason);
    event.preventDefault();
  }
  
  // Detect stale module cache errors (export not found, usually after deploy)
  // These require a hard refresh to clear the browser's module cache
  if (reason.includes('does not provide an export') ||
      reason.includes('SyntaxError') ||
      reason.includes('Unexpected token')) {
    showFatalBootError(event.reason);
    event.preventDefault();
  }
});

// Show fatal boot error with red flash and auto-refresh
let fatalErrorCount = 0;
const MAX_FATAL_RETRIES = 2;

function showFatalBootError(error) {
  fatalErrorCount++;
  const errorMsg = error?.message || String(error);
  
  // Trigger red error mode on boot canvas
  if (window.acBootCanvas?.setErrorMode) {
    window.acBootCanvas.setErrorMode(true, errorMsg);
  }
  
  bootLog(`❌ module error - refreshing...`);
  bootTelemetry.error({
    type: 'fatal-module-error',
    message: errorMsg,
    retryCount: fatalErrorCount,
    maxRetries: MAX_FATAL_RETRIES,
  });
  
  if (fatalErrorCount <= MAX_FATAL_RETRIES) {
    // Flash red for a moment, then hard refresh to clear module cache
    setTimeout(() => {
      // Force hard refresh by adding cache-bust param
      const url = new URL(window.location.href);
      url.searchParams.set('_bust', Date.now().toString());
      window.location.replace(url.toString());
    }, 1500);
  } else {
    bootLog(`❌ boot failed - please clear cache`);
  }
}

// Expose hideBootLog globally so bios can call it when fully ready
window.acHIDE_BOOT_LOG = hideBootLog;

// Expose bootLog globally so bios and disk can update the overlay
window.acBOOT_LOG = bootLog;

// 📱 iOS native heartbeat — lets the WKWebView host detect a stalled boot
// (e.g. a half-loaded module that never throws because the underlying
// fetch silently hangs on a flaky cell connection). The Swift host runs a
// watchdog that loads the page afresh if no heartbeat arrives for ~25
// seconds; we ping every second during boot, then once on `ready`.
(() => {
  const ios = window.webkit?.messageHandlers?.iOSApp;
  if (!ios) return;
  const send = (type) => {
    try {
      const elapsed = Math.round(performance.now() - bootStartTime);
      ios.postMessage(JSON.stringify({ type, elapsed }));
    } catch {}
  };
  send("boot:heartbeat");
  let readySent = false;
  const ready = () => {
    if (readySent) return;
    readySent = true;
    send("boot:ready");
    clearInterval(beat);
    // After ready, a slow pulse (every 8s; cheap) that says one thing: this
    // page's thread still answers. The host's live watch loads the page again
    // only when it stops. A picture gone quiet on a live thread is not the
    // host's to judge: the page wears away instead (lib/decay.mjs). Only the
    // top page says it: a frame inside it would speak for it.
    if (window === window.top) setInterval(() => send("boot:heartbeat"), 8000);
  };
  window.acNativeBootReady = ready; // hideBootLog calls it the moment boot ends.
  const beat = setInterval(() => {
    if (bootLogHidden) return ready();
    send("boot:heartbeat");
  }, 1000);
  // Safety net: if hideBootLog never fires (catastrophic boot failure),
  // stop the boot-phase pings after 90s so we don't keep masking the stall.
  setTimeout(() => {
    if (!bootLogHidden) clearInterval(beat);
  }, 90000);
})();

// Fetch moods-of-the-day for the boot canvas (fallback in case HTML boot didn't set it)
async function fetchBootMoodOfDay() {
  if (!window.acBootCanvas || window.acBootCanvas.empty || window.acBootCanvas.motd) return;
  try {
    const res = await fetch("/api/mood/moods-of-the-day", {
      cache: "no-store",
      headers: { Accept: "application/json" },
    });
    if (!res.ok) return;
    const data = await res.json();
    if (data?.mood) {
      window.acBootCanvas.motd = data.mood;
      if (data.handle) window.acBootCanvas.motdHandle = data.handle;
    }
  } catch {
    // ignore boot mood errors
  }
}

fetchBootMoodOfDay();

// 📊 Auth0/Session timing telemetry - exposed globally for CDP inspection
window.acAuthTiming = {
  bootStart: bootStartTime,
  auth0ScriptLoadStart: null,
  auth0ScriptLoadEnd: null,
  auth0ClientCreateStart: null,
  auth0ClientCreateEnd: null,
  isAuthenticatedStart: null,
  isAuthenticatedEnd: null,
  getTokenStart: null,
  getTokenEnd: null,
  getUserStart: null,
  getUserEnd: null,
  userExistsFetchStart: null,
  userExistsFetchEnd: null,
  sessionStartedSent: null,
  // Computed durations (populated after boot)
  durations: {},
  // Helper to compute all durations
  computeDurations() {
    const t = window.acAuthTiming;
    const d = t.durations;
    if (t.auth0ScriptLoadStart && t.auth0ScriptLoadEnd) 
      d.scriptLoad = t.auth0ScriptLoadEnd - t.auth0ScriptLoadStart;
    if (t.auth0ClientCreateStart && t.auth0ClientCreateEnd)
      d.clientCreate = t.auth0ClientCreateEnd - t.auth0ClientCreateStart;
    if (t.isAuthenticatedStart && t.isAuthenticatedEnd)
      d.isAuthenticated = t.isAuthenticatedEnd - t.isAuthenticatedStart;
    if (t.getTokenStart && t.getTokenEnd)
      d.getToken = t.getTokenEnd - t.getTokenStart;
    if (t.getUserStart && t.getUserEnd)
      d.getUser = t.getUserEnd - t.getUserStart;
    if (t.userExistsFetchStart && t.userExistsFetchEnd)
      d.userExistsFetch = t.userExistsFetchEnd - t.userExistsFetchStart;
    if (t.bootStart && t.sessionStartedSent)
      d.totalToSessionStarted = t.sessionStartedSent - t.bootStart;
    return d;
  },
  // Pretty print summary
  summary() {
    const d = this.computeDurations();
    return `Auth0 Timing:
  Script Load: ${d.scriptLoad?.toFixed(0) || 'N/A'}ms
  Client Create: ${d.clientCreate?.toFixed(0) || 'N/A'}ms
  isAuthenticated: ${d.isAuthenticated?.toFixed(0) || 'N/A'}ms
  getTokenSilently: ${d.getToken?.toFixed(0) || 'N/A'}ms
  getUser: ${d.getUser?.toFixed(0) || 'N/A'}ms
  userExists fetch: ${d.userExistsFetch?.toFixed(0) || 'N/A'}ms
  Total to session:started: ${d.totalToSessionStarted?.toFixed(0) || 'N/A'}ms`;
  }
};

// Listen for retry messages from parent (VS Code extension)
window.addEventListener('message', (event) => {
  if (event.data?.type === 'boot-retry') {
    bootLog(`🔄 reconnecting (${event.data.attempt}/${event.data.maxAttempts})...`);
  }
});

bootLog("initializing aesthetic.computer");

// Check if we're embedded in kidlisp.com or similar iframe context
// If so, we'll wait for theme from parent instead of using OS preference
const isEmbeddedInKidlisp = window.parent !== window && 
  (urlQuery.nolabel === true || urlQuery.nogap === true);
if (isEmbeddedInKidlisp) {
  window.acWAIT_FOR_PARENT_THEME = true;
}

// Alert the parent we are initialized (but not fully ready yet).
if (window.parent !== window) {
  window.parent.postMessage({ type: "init" }, "*");
  // Send ready message early so VS Code extension doesn't keep reloading
  window.parent.postMessage({ type: "ready" }, "*");
  // Send kidlisp-ready for editor controls (boot is complete enough to accept commands)
  window.parent.postMessage({ type: "kidlisp-ready", ready: true }, "*");
}

// Early message listener for kidlisp messages that arrive before full boot
// (The main `receive` listener is added at the end of boot.mjs)
const earlyKidlispQueue = [];
function earlyKidlispReceiver(e) {
  const type = e.data?.type;
  if (type === "kidlisp-console-enable") {
    earlyKidlispQueue.push({ type: "kidlisp-console-enable" });
  }
}
window.addEventListener("message", earlyKidlispReceiver);

// Process early queued messages once acSEND is available
function processEarlyKidlispQueue() {
  if (earlyKidlispQueue.length === 0) return;
  if (window.acSEND) {
    for (const msg of earlyKidlispQueue) {
      if (msg.type === "kidlisp-console-enable") {
        window.__acKidlispConsoleEnabled = true;
        window.acSEND({ type: "kidlisp-console-enable" });
        window.parent.postMessage({ type: "kidlisp-console-enabled" }, "*");
      }
    }
    earlyKidlispQueue.length = 0;
  } else {
    setTimeout(processEarlyKidlispQueue, 50);
  }
}

// 🎹 DAW mode: Send ready signal to Max/MSP via jweb~ outlet
// This triggers the Live API sync (tempo, transport observers)
if (window.max?.outlet) {
  window.max.outlet("ready", 1);
  console.log("🎹 Sent ready signal to Max");
}

// Legitimate query parameters: every name the ledger knows (lib/params.mjs).
const LEGITIMATE_PARAMS = ledgerParams();

// Auth0 parameters that need to be temporarily processed but then removed
const AUTH0_PARAMS = ['state', 'error', 'error_description'];

// Extract only legitimate query parameters from URL, preserving kidlisp ? characters in path
function extractLegitimateParams(fullUrl) {
  const params = new URLSearchParams();
  
  // Look for legitimate parameters at the end of the URL
  for (const paramName of LEGITIMATE_PARAMS) {
    const regex = new RegExp(`[?&]${paramName}=([^&]*)`);
    const match = fullUrl.match(regex);
    if (match) {
      params.set(paramName, decodeURIComponent(match[1]));
    }
    
    // Also check for boolean parameters (without =value)
    const boolRegex = new RegExp(`[?&]${paramName}(?=[&]|$)`);
    if (boolRegex.test(fullUrl)) {
      params.set(paramName, 'true');
    }
  }
  
  return params;
}

// Remove Auth0 parameters from URL
function cleanAuth0Params(url) {
  const urlObj = new URL(url);

  // Check for Auth0 callback BEFORE removing parameters
  const isAuth0Callback = urlObj.searchParams.has('state');

  // Always remove these Auth0 parameters
  AUTH0_PARAMS.forEach(param => {
    urlObj.searchParams.delete(param);
  });

  // Remove 'code' if this was an Auth0 callback
  if (isAuth0Callback) {
    urlObj.searchParams.delete('code');
  }

  return urlObj.pathname + (urlObj.searchParams.toString() ? '?' + urlObj.searchParams.toString() : '');
}

// Create a clean URL without legitimate query parameters
function createCleanUrl(fullUrl) {
  let cleanUrl = fullUrl;
  
  // Remove legitimate parameters but preserve ? in kidlisp content
  for (const paramName of LEGITIMATE_PARAMS) {
    const regexWithValue = new RegExp(`[?&]${paramName}=([^&]*)`);
    const regexBool = new RegExp(`[?&]${paramName}(?=[&]|$)`);
    cleanUrl = cleanUrl.replace(regexWithValue, '');
    cleanUrl = cleanUrl.replace(regexBool, '');
  }
  
  // Clean up any trailing ? or & that might be left
  cleanUrl = cleanUrl.replace(/[?&]+$/, '');
  
  return cleanUrl;
}

const legitParams = extractLegitimateParams(window.location.href);
const previewOrIcon =
  legitParams.has("icon") ||
  legitParams.has("preview");

window.acPREVIEW_OR_ICON = previewOrIcon;

const url = new URL(location);

function cleanUrlParams(url, params) {
  const queryString = params.toString();
  history.pushState(
    {},
    "",
    url.pathname + (queryString ? "?" + queryString : ""),
  );
}

// Test localStorage access early to detect sandbox restrictions
bootLog("checking storage access");
let localStorageBlocked = false;
try {
  // Test both read and write access
  const testKey = 'ac-sandbox-test';
  localStorage.setItem(testKey, 'test');
  localStorage.getItem(testKey);
  localStorage.removeItem(testKey);
} catch (err) {
  localStorageBlocked = true;
  console.warn('🏜️ localStorage access blocked (sandboxed iframe):', err.message);
}

// Test sessionStorage access
let sessionStorageBlocked = false;
try {
  const testKey = 'ac-session-test';
  sessionStorage.setItem(testKey, 'test');
  sessionStorage.getItem(testKey);
  sessionStorage.removeItem(testKey);
} catch (err) {
  sessionStorageBlocked = true;
  console.warn('🏜️ sessionStorage access blocked (sandboxed iframe):', err.message);
}

// Make storage state globally available
window.acLOCALSTORAGE_BLOCKED = localStorageBlocked;
window.acSESSIONSTORAGE_BLOCKED = sessionStorageBlocked;

// Safe localStorage functions
function safeLocalStorageGet(key) {
  if (localStorageBlocked) return null;
  try {
    return localStorage.getItem(key);
  } catch (err) {
    console.warn('localStorage access failed:', err.message);
    return null;
  }
}

function safeLocalStorageSet(key, value) {
  if (localStorageBlocked) return false;
  try {
    localStorage.setItem(key, value);
    return true;
  } catch (err) {
    console.warn('localStorage write failed:', err.message);
    return false;
  }
}

function safeLocalStorageRemove(key) {
  if (localStorageBlocked) return false;
  try {
    localStorage.removeItem(key);
    return true;
  } catch (err) {
    console.warn('localStorage remove failed:', err.message);
    return false;
  }
}

// Safe sessionStorage functions
function safeSessionStorageGet(key) {
  if (sessionStorageBlocked) return null;
  try {
    return sessionStorage.getItem(key);
  } catch (err) {
    console.warn('sessionStorage access failed:', err.message);
    return null;
  }
}

function safeSessionStorageSet(key, value) {
  if (sessionStorageBlocked) return false;
  try {
    sessionStorage.setItem(key, value);
    return true;
  } catch (err) {
    console.warn('sessionStorage write failed:', err.message);
    return false;
  }
}

function safeSessionStorageRemove(key) {
  if (sessionStorageBlocked) return false;
  try {
    sessionStorage.removeItem(key);
    return true;
  } catch (err) {
    console.warn('sessionStorage remove failed:', err.message);
    return false;
  }
}

// Make safe functions globally available
window.safeLocalStorageGet = safeLocalStorageGet;
window.safeLocalStorageSet = safeLocalStorageSet;
window.safeLocalStorageRemove = safeLocalStorageRemove;
window.safeSessionStorageGet = safeSessionStorageGet;
window.safeSessionStorageSet = safeSessionStorageSet;
window.safeSessionStorageRemove = safeSessionStorageRemove;

// 📧 Check to see if the user clicked an 'email' verified link.
{
  const params = extractLegitimateParams(window.location.href);
  if (
    params.get("supportSignUp") === "true" &&
    params.get("success") === "true" &&
    params.get("code") === "success"
  ) {
    params.delete("supportSignUp");
    params.delete("supportForgotPassword");
    params.delete("message");
    params.delete("success");
    params.delete("code");
    params.set("notice", "email-verified");
    cleanUrlParams(url, params);
  }
}

{
  const params = extractLegitimateParams(window.location.href);
  const vscode =
    params.get("vscode") === "true" ||
    safeLocalStorageGet("vscode") === "true";

  if (vscode) {
    params.delete("vscode");
    cleanUrlParams(url, params);
    window.acVSCODE = true;
    safeLocalStorageSet("vscode", "true");
  }
}

// Included as a <script> tag to boot the system on a webpage. (Loads `bios`)
// Dynamic import with retry for network resilience
// Uses WebSocket module loader with dependency bundling when available
const IMPORT_MAX_RETRIES = 3;
const IMPORT_RETRY_DELAY = 1500;

async function importWithRetry(modulePath, retries = IMPORT_MAX_RETRIES, useWsBundle = false) {
  const loader = window.acModuleLoader;
  const isLocalhost = window.location.hostname === 'localhost' || window.location.hostname === '127.0.0.1';
  const retryDelay = isLocalhost ? 300 : IMPORT_RETRY_DELAY;
  let triedWs = false;

  const clearLoaderCacheForPath = async (relativePath) => {
    if (!loader || !relativePath) return;
    try { loader.modules?.delete?.(relativePath); } catch (_) {}
    try { loader.blobUrls?.delete?.(relativePath); } catch (_) {}
    try { loader.bundleContents?.delete?.(relativePath); } catch (_) {}
    if (loader.db) {
      try {
        const tx = loader.db.transaction("modules", "readwrite");
        tx.objectStore("modules").delete(relativePath);
      } catch (_) {}
    }
  };

  const waitForWsConnection = async () => {
    if (!loader?.connecting) return;
    // Short grace: if WS is almost connected, let it finish.
    // Otherwise HTTP wins the race anyway.
    await Promise.race([
      loader.connecting,
      new Promise(resolve => setTimeout(resolve, isLocalhost ? 400 : 50))
    ]);
  };

  const tryLoadViaWs = async () => {
    if (!loader?.loadWithDeps) throw new Error('ws-unavailable');
    triedWs = true;
    await waitForWsConnection();
    if (!loader.connected) throw new Error('ws-not-connected');
    const relativePath = modulePath.replace(/^\.\//, '').split('?')[0];
    // Respect cache-busted URLs by clearing cached module before WS load.
    if (modulePath.includes('?v=')) {
      await clearLoaderCacheForPath(relativePath);
    }
    const blobUrl = await loader.loadWithDeps(relativePath, 5000);
    if (blobUrl && blobUrl.startsWith('blob:')) {
      return await import(blobUrl);
    }
    throw new Error('ws-missing-blob');
  };

  // The browser caches a FAILED dynamic import against its specifier: once
  // import("./bios.mjs?v=123") rejects, every later import() of that exact URL
  // returns the same rejected promise without re-fetching (ES module spec). So
  // the retry loop below, re-importing an unchanged modulePath, was a no-op on
  // the "Failed to fetch dynamically imported module" case — the steady-state
  // boot error. Append a unique query on every attempt after the first so the
  // browser treats it as a new module and actually re-requests it. The first
  // attempt uses the URL as-is, to still benefit from any SW/precache hit.
  let httpAttempted = false;
  const tryLoadViaHttp = async () => {
    const url = httpAttempted
      ? `${modulePath}${modulePath.includes("?") ? "&" : "?"}r=${Date.now()}-${Math.random().toString(36).slice(2, 7)}`
      : modulePath;
    httpAttempted = true;
    return import(url);
  };

  const raceToSuccess = async (promises) => new Promise((resolve, reject) => {
    let pending = promises.length;
    let lastErr = null;
    for (const promise of promises) {
      promise.then(resolve).catch((err) => {
        lastErr = err;
        pending -= 1;
        if (pending === 0) reject(lastErr);
      });
    }
  });

  // Race WS vs HTTP — fastest wins. Always include HTTP.
  // If WS is connected (or connecting on localhost), race both paths.
  const wsAvailable = loader?.connected || ((useWsBundle || isLocalhost) && loader?.connected !== false);
  if (wsAvailable) {
    try {
      return await raceToSuccess([tryLoadViaWs(), tryLoadViaHttp()]);
    } catch (err) {
      // Fall through to retry loop
    }
  }
  
  // Standard HTTP import with retry
  for (let attempt = 1; attempt <= retries; attempt++) {
    try {
      const module = await tryLoadViaHttp();
      return module;
    } catch (err) {
      // A transient module-load failure worth retrying. Each browser phrases the
      // same "the module fetch didn't complete" event differently: Chrome
      // "Failed to fetch dynamically imported module", Safari "Importing a module
      // script failed.", Firefox "error loading dynamically imported module".
      // The last two were previously unmatched, so Safari/Firefox never retried
      // at all — they were the whole "import script failed" error bucket.
      const msg = err.message || "";
      const isNetworkError = msg.includes('net::ERR_') ||
                             msg.includes('Failed to fetch') ||
                             msg.includes('timed out') ||
                             msg.includes('NetworkError') ||
                             msg.includes('Content-Length') ||
                             msg.includes('Importing a module script failed') ||
                             msg.includes('error loading dynamically imported module');
      
      if (isNetworkError && !triedWs) {
        try {
          return await tryLoadViaWs();
        } catch (wsErr) {
          // Continue to retry loop
        }
      }

      if (attempt < retries && isNetworkError) {
        bootLog(`⚠️ module load failed - retry ${attempt}/${retries}`);
        await new Promise(resolve => setTimeout(resolve, retryDelay));
      } else {
        throw err;
      }
    }
  }
}

// Load core modules with retry support.
// No cache-busting query on the first attempt: `?v=<now>` made every boot
// re-download bios.mjs (244 KB gz) and parse.mjs a second time, ignoring the
// copy the HTML's <link rel="modulepreload"> had already fetched, and skipped
// the service worker (NEVER_CACHE matches `?v=`). Freshness comes from the
// origin instead — bios.mjs and lib/disk.mjs are served `Cache-Control:
// no-cache`, so the preload revalidates (ETag → 304 when unchanged) — and the
// retry path in importWithRetry still appends a unique `r=` on a failed
// import (the browser pins a failed import() to its specifier).
// In PACK_MODE, use bare specifiers (no ./) so import maps work from blob URLs
const isLocalhost = window.location.hostname === 'localhost' || window.location.hostname === '127.0.0.1';
const cacheBust = '';
const pathPrefix = window.acPACK_MODE ? '' : './';

// Helper to fetch and display source file in boot canvas
// Uses WebSocket module loader cache when available to avoid HTTP proxy errors
async function fetchAndShowSource(path, displayName) {
  if (window.acPACK_MODE) return; // Skip in PACK mode
  if (window.acBootCanvas?.empty) return; // Empty boot draws nothing
  try {
    const loader = window.acModuleLoader;
    const modulePath = path.replace(/^\.\//, ''); // Strip ./ prefix
    
    // Try to get from bundle contents first (loaded via WebSocket, avoids HTTP entirely)
    if (loader?.getSourceContent) {
      const bundleContent = loader.getSourceContent(modulePath);
      if (bundleContent) {
        if (window.acBOOT_ADD_FILE) {
          window.acBOOT_ADD_FILE(displayName || path, bundleContent);
        }
        return;
      }
    }
    
    // Try IndexedDB cache next
    if (loader?.db) {
      const cached = await loader.getCachedModule(modulePath);
      if (cached?.content) {
        if (window.acBOOT_ADD_FILE) {
          window.acBOOT_ADD_FILE(displayName || path, cached.content);
        }
        return;
      }
    }
    
    // Fallback: the browser/SW cache only. This is boot-screen decoration —
    // by now the module has been imported, so a copy is in the HTTP cache (or
    // the SW cache); `only-if-cached` shows it without ever touching the
    // network. It was `fetch('./bios.mjs')`: relative to the page URL that
    // resolved to /bios.mjs — a wrong path the server happened to answer with
    // a fresh 244 KB download on every boot, in parallel with the real one.
    // Only try HTTP if not on localhost (where proxy is flaky)
    const isLocalhost = window.location.hostname === 'localhost' || window.location.hostname === '127.0.0.1';
    if (!isLocalhost) {
      const response = await fetch(`/aesthetic.computer/${modulePath}`, {
        cache: 'only-if-cached',
        mode: 'same-origin',
      });
      if (response.ok) {
        const text = await response.text();
        if (window.acBOOT_ADD_FILE) {
          window.acBOOT_ADD_FILE(displayName || path, text);
        }
      }
    }
  } catch (e) {
    // Ignore fetch errors - this is just visual
  }
}

let boot, parse, slug;
try {
  // 🚀 Module loading strategy: always race WS vs HTTP — fastest wins.
  // Production: don't block on WS connection. If WS is already connected
  //   (from early init), it races. Otherwise HTTP goes alone.
  // Dev: allow a short WS wait (800ms) since hot-reload needs it.
  const wsWaitMs = isLocalhost ? 800 : 100; // 100ms grace for already-connecting WS
  const useWsBundle = await Promise.race([
    moduleLoaderReady,
    new Promise(resolve => setTimeout(() => resolve(false), wsWaitMs))
  ]);
  const loader = window.acModuleLoader;
  
  // Update boot canvas with session status
  if (typeof window.setSessionConnected === 'function') {
    window.setSessionConnected(useWsBundle || false);
  }
  
  bootLog("loading core modules" + (useWsBundle ? ' ⚡' : ''));
  
  const [biosModule, parseModule] = await Promise.all([
    importWithRetry(`${pathPrefix}bios.mjs${cacheBust}`, IMPORT_MAX_RETRIES, useWsBundle),
    importWithRetry(`${pathPrefix}lib/parse.mjs${cacheBust}`, IMPORT_MAX_RETRIES, useWsBundle)
  ]);
  boot = biosModule.boot;
  parse = parseModule.parse;
  slug = parseModule.slug;

  // The core modules and their static imports are in the browser's caches
  // now; the boot canvas waits for this before it reads them back (cache-only)
  // to draw source text. Before this signal existed it fetched the same files
  // over the network while the preloads were still in flight.
  window.acBOOT_CORE_RESOLVE?.();

  // Show source files in boot canvas (non-blocking)
  fetchAndShowSource(`${pathPrefix}bios.mjs`, 'bios.mjs');
  fetchAndShowSource(`${pathPrefix}lib/parse.mjs`, 'lib/parse.mjs');
} catch (err) {
  bootLog(`❌ critical module load failed`);
  showConnectionError(err);
  throw err;
}

// 0. Environment Configuration

let debug;

window.preloaded = false; // This gets set to true either automatically or
// manually by a disk. It's used by the thumbnail
// system to know when to take screenshots of each
// piece.

// Check for the debug constant in index.html which overrides all defaults.
// (And assumes we are not in a production environment)
if (window.acDEBUG === true || window.acDEBUG === false) {
  debug = window.acDEBUG;
} else if (
  window.location.hostname === "aesthetic.computer" ||
  window.location.hostname.endsWith(".ac") ||
  window.location.hostname === "notepat.com" ||
  window.location.hostname === "www.notepat.com" ||
  window.location.hostname === "nopaint.art" ||
  window.location.hostname === "www.nopaint.art" ||
  window.location.hostname === "oskiewar.com" ||
  window.location.hostname === "www.oskiewar.com" ||
  window.location.hostname === "laklok.com" ||
  window.location.hostname === "www.laklok.com" ||
  window.location.hostname === "m2w2.whistlegraph.com" ||
  window.acPACK_MODE // Disable debug mode in OBJKT packages
) {
  debug = false; // Turn debugging off by default in production and OBJKT mode.
  window.production = true;
} else {
  debug = true; // Turn debuging on by default everywhere else.
  // TODO: This should eventually be upgraded for IPFS exports.
}

// Check to see if we have a "#debug" hash.
if (window.location.hash === "#debug") debug = true;
if (window.location.hash === "#nodebug") debug = false;

window.acDEBUG = debug; // Set window.acDEBUG again just in case any code relies
// on it down the line. Should it need to? 22.07.15.00.21

// Get the current LAN host if it exists...
if (window.acDEBUG) window.acLAN_HOST = document.body.dataset.lanHost;

// 🥾 Boot the aesthetic.computer system.

// Or it can be set by a custom host...
if (location.hostname === "m2w2.whistlegraph.com")
  window.acSTARTING_PIECE = "wg~m2w2";
if (location.hostname === "botce.ac") window.acSTARTING_PIECE = "botce";
if (
  location.hostname === "wipppps.world" ||
  location.hostname === "www.wipppps.world"
) {
  window.acSTARTING_PIECE = "wipppps";
}
if (
  location.hostname === "notepat.com" ||
  location.hostname === "www.notepat.com"
) {
  window.acSTARTING_PIECE = "notepat";
}
if (
  location.hostname === "nopaint.art" ||
  location.hostname === "www.nopaint.art"
) {
  window.acSTARTING_PIECE = noPaintStartingPiece(
    new URL(location.href),
    performance.getEntriesByType("navigation")[0]?.type,
    safeSessionStorageGet(NOPAINT_SESSION_SEED_KEY),
  );
}
if (
  location.hostname === "oskiewar.com" ||
  location.hostname === "www.oskiewar.com"
) {
  window.acSTARTING_PIECE = "oskiewar";
}
if (
  location.hostname === "laklok.com" ||
  location.hostname === "www.laklok.com"
) {
  window.acSTARTING_PIECE = "laklok";
}

if (window.acSTARTING_PIECE === undefined) window.acSTARTING_PIECE = "prompt";

// In OBJKT/PACK mode and SPIDER mode, always use acSTARTING_PIECE instead of URL slug
let originalUrl = location.href;
let sluggedUrl = null;

if (!window.acPACK_MODE && !window.acSPIDER) {
  sluggedUrl = slug(originalUrl) || window.acSTARTING_PIECE;
} else {
  sluggedUrl = window.acSTARTING_PIECE;
}

// oskiewar.com serves the playable browser build at `/`; live match
// spectators use a dedicated, shareable `/watch/<match-name>` route.
if (
  location.hostname === "oskiewar.com" ||
  location.hostname === "www.oskiewar.com"
) {
  const watchMatch = location.pathname.match(/^\/watch\/([^/]+)\/?$/);
  if (location.pathname === "/watch" || location.pathname === "/watch/") {
    sluggedUrl = "oskiewar";
  } else if (watchMatch) {
    sluggedUrl = `oskiewar:${watchMatch[1]}`;
  }
}

const rawHashCandidate =
  typeof window !== "undefined" && window.location && window.location.hash
    ? window.location.hash.slice(1)
    : typeof window !== "undefined" && window.acSTARTING_HASH
      ? window.acSTARTING_HASH
      : "";
const hashCandidate = rawHashCandidate ? rawHashCandidate.trim() : "";
const loweredHashCandidate = hashCandidate.toLowerCase();
const hashLooksLikePaintingCode =
  hashCandidate.length > 0 &&
  /^[A-Za-z0-9]{3,12}$/.test(hashCandidate) &&
  loweredHashCandidate !== "debug" &&
  loweredHashCandidate !== "nodebug";

// Allow stample~#code to pass the code as a param instead of stripping it.
if (
  hashLooksLikePaintingCode &&
  sluggedUrl &&
  (sluggedUrl === "stample" || sluggedUrl.startsWith("stample~"))
) {
  sluggedUrl = `stample~%23${hashCandidate}`;
  if (typeof window !== "undefined") {
    window.acSTARTING_PIECE = "stample";
  }
}

// Allow clock with {#code} syntax - append the hash back into the braces
// e.g., clock~{#abc}cdefg where #abc}cdefg was stripped becomes clock~{%23abc}cdefg
// The hash contains everything after # including } and the notes
if (
  hashCandidate.length > 0 &&
  sluggedUrl &&
  (sluggedUrl.startsWith("clock~") || sluggedUrl.startsWith("clock:"))
) {
  // Check if the slug has an unclosed brace (the # was stripped from inside {#...})
  if (sluggedUrl.includes("{") && !sluggedUrl.includes("}")) {
    // The hash contains: "abc}cdefg" - we need to reconstruct as {%23abc}cdefg
    // Reinsert the hash with URL-encoded #
    sluggedUrl = sluggedUrl + `%23${hashCandidate}`;
  }
}

if (
  hashLooksLikePaintingCode &&
  (!sluggedUrl || sluggedUrl === "" || sluggedUrl === "prompt")
) {
  sluggedUrl = "painting";
  if (typeof window !== "undefined") {
    window.acSTARTING_PIECE = window.acSTARTING_PIECE || "painting";
    window.acSTARTING_HASH = hashCandidate;
  }
}

const pieceToLoad = sluggedUrl;
bootLog(`parsing: ${pieceToLoad || 'prompt'}`);
const parsed = parse(pieceToLoad);

if (hashLooksLikePaintingCode && hashCandidate && !parsed.hash) {
  parsed.hash = hashCandidate;
}

// Preserve the original search parameters that were stripped by slug() —
// minus the auth scope. A session or an Auth0 code is boot's business alone;
// it used to ride into every piece's `$.query` and the worker script URL.
const workerSearch = cleanSearch(location.search, { drop: ["auth"] });
if (workerSearch) {
  parsed.search = workerSearch;
}

const bpm = 120; // Set the starting bpm. Is this still necessary?
// Wait for fonts to load before booting.

// Parse the query string to detect both ?nogap and ?nolabel parameters
const params = extractLegitimateParams(window.location.href);

// Set global flags for noauth and nocache
if (params.has("noauth")) window.acNOAUTH = true;
if (params.has("nocache")) window.acNOCACHE = true;

// `parse` is handed the piece slug alone — the query string was split off the
// URL long before this line — so `parsed.search` is empty on every first load,
// and the piece layer decides `hideLabel` from exactly that. Which is how
// `?nolabel=true` could be obeyed by boot, which reads `location`, and ignored
// by the piece, which does not: the corner label kept drawing inside Slab's
// preview cards, whose whole request is to be rid of it.
//
// Only the three flags the piece layer actually reads are handed over, and they
// are read out of the sanitised set rather than off `location`, so an auth
// `code` arriving in the same query has no way through.
if (!parsed.search) {
  const forPiece = new URLSearchParams();
  for (const name of ["nolabel", "nosource", "preview", "icon", "autoreload"]) {
    if (params.has(name)) forPiece.set(name, params.get(name));
  }
  const query = forPiece.toString();
  if (query) parsed.search = query;
}

const nogap = true; // Full-bleed by default everywhere.

// Check for nolabel parameter (no localStorage persistence). `desktop` used to
// imply it too, back when the Electron pane had its own card chrome; the pane
// wears the native title bar now and wants the corner label like any page. The
// implied flag also got written into the URL (`preservedParams`), so the label
// drew on the first piece and vanished for good on the next reload.
const nolabel = urlQuery.nolabel === true;

// An embedded view has nobody to tap the update badge: a green arrow parked
// in the corner of a 128-point preview card is a control nobody can reach,
// sitting on top of the piece it is announcing. `autoreload` says take the
// update instead of offering it — no badge, no chime, just the new piece.
const autoreload = urlQuery.autoreload === true;

// Check for desktop mode (Electron app) - implies nogap
const desktop = urlQuery.desktop === true;

// Check for device parameter early (needed for density handling)
// FF1/display device mode - auto-enables audio, combines tv+nogap+noauth
const deviceMode = urlQuery.device === true;

// A URL override lasts for this tab. Device mode has its own setting.
const densityParam = parseFloat(params.get("density"));
let density;
if (Number.isFinite(densityParam) && densityParam > 0) {
  density = densityParam;
  if (!deviceMode) savePixelDensity(density);
} else if (!deviceMode) {
  density = savedPixelDensity() ?? undefined;
}

// Check for zoom parameter (device/navigator zoom level) with localStorage persistence
const zoomParam = params.get("zoom");
let zoom;

if (zoomParam) {
  // URL parameter provided - use it and save to localStorage
  zoom = parseFloat(zoomParam);
  safeLocalStorageSet("ac-zoom", zoom.toString());
} else {
  // No URL parameter - check localStorage for saved zoom
  const savedZoom = safeLocalStorageGet("ac-zoom");
  zoom = savedZoom ? parseFloat(savedZoom) : undefined;
}

// Check for duration parameter (for timed pieces with progress bars) with localStorage persistence
const durationParam = params.get("duration");
let duration;

if (durationParam) {
  // URL parameter provided - use it and save to localStorage
  duration = parseFloat(durationParam);
  // Duration is in seconds, validate it's a positive number
  if (isNaN(duration) || duration <= 0) {
    duration = undefined;
    safeLocalStorageRemove("ac-duration"); // Remove invalid duration
  } else {
    safeLocalStorageSet("ac-duration", duration.toString());
    // Optional: Remove duration from URL after consumption (uncomment next 2 lines)
    // params.delete("duration");
    // cleanUrlParams(url, params);
  }
} else {
  // No URL parameter - check localStorage for saved duration
  const savedDuration = safeLocalStorageGet("ac-duration");
  if (savedDuration) {
    duration = parseFloat(savedDuration);
    // Validate saved duration
    if (isNaN(duration) || duration <= 0) {
      duration = undefined;
      safeLocalStorageRemove("ac-duration");
    }
  }
}

// Check for tv parameter (disables touch/keyboard input for TV display mode)
const tv = urlQuery.tv === true;

// Use the device mode flag computed earlier (for density handling)
const device = deviceMode;

// In device mode, default density to 8 if not explicitly set (matches FF1's typical setting)
if (device && density === undefined) {
  density = 8;
}

// Check for highlight parameter (enables HUD background highlighting with optional color)
const highlightParam = params.get("highlight");
const highlight = highlightParam ? (highlightParam === "true" ? true : highlightParam) : false;

// Check for perf parameter (enables KidLisp performance/FPS HUD overlay)
const perf = urlQuery.perf === true;

// Check for auto-scale parameter (enables automatic density scaling to maintain target FPS)
const autoScale = urlQuery["auto-scale"] === true; // `autoScale` is an alias in the ledger

// Check for solo parameter (locks piece in place, prevents navigation away)
const solo = urlQuery.solo === true;

// Check for maxfps parameter (caps render framerate, e.g. maxfps=60 for calm display mode)
const maxfpsParam = params.get("maxfps");
const maxfps = maxfpsParam ? parseInt(maxfpsParam, 10) : null;

// Check for spoofaudio parameter (synthetic audio amplitude for headless captures)
const spoofaudio = urlQuery.spoofaudio === true;
const heat = urlQuery.heat === true; // 🌡️ send only what changed, and show it
const lcd = urlQuery.lcd === true; // 💧 background windows at ~12 fps, crossfaded

// Note: zoom parameter is available but not automatically applied to avoid text rendering issues
// It's passed to the boot function for selective use

// Apply nogap class immediately to prevent flash
if (nogap) {
  document.body.classList.add("nogap");
}
// A plain browser tab has nothing behind the page, so a letterboxed piece
// keeps the dark backdrop there. Iframes and the native shells stay clear.
if (window.parent === window && !window.acNativeWindowColor && !window.acElectron) {
  document.body.classList.add("toplevel");
}

// Apply desktop class for Electron-specific styling
if (desktop) {
  document.body.classList.add("desktop");
}

// Force dark background when in VSCode (like when not embedded)
if (window.acVSCODE) {
  document.body.classList.add("vscode");
}

// Pass the parameters directly without stripping them
bootLog(`booting: ${parsed?.text || 'prompt'}`);
boot(parsed, bpm, { gap: nogap ? 0 : undefined, nolabel, autoreload, density, zoom, duration, tv, highlight, desktop, device, perf, autoScale, solo, maxfps, spoofaudio, heat, lcd }, debug);

// Start processing any early kidlisp messages that arrived before boot completed
processEarlyKidlispQueue();

// noauth mode should skip all authentication (for embedded iframes like kidlisp.com editor)
let sandboxed = (window.origin === "null" && !window.acVSCODE) || localStorageBlocked || sessionStorageBlocked || window.acPACK_MODE || window.acSPIDER || window.acNOAUTH;

// Rax owns the top-level sign-in. Chrome partitions this frame's storage
// from both that page and a direct visit to aesthetic.computer.
const raxPrompt = window.origin === "https://aesthetic.computer" &&
  window !== parent && parent === top && window.name === "rax-prompt" &&
  /^https:\/\/rax\.ac\//.test(document.referrer) && /^\/prompt(?::noglaze)?$/.test(location.pathname) &&
  !window.acNOAUTH && !window.acSPIDER && !window.acPACK_MODE && !previewOrIcon;

// 🚀 Fast-path for anonymous users: check localStorage before loading Auth0
// Auth0 SPA SDK stores auth state with keys starting with "@@auth0spajs@@"
let likelyLoggedIn = false;
if (!raxPrompt && !sandboxed && !localStorageBlocked) {
  try {
    // Check if Auth0 has any cached auth state
    for (let i = 0; i < localStorage.length; i++) {
      const key = localStorage.key(i);
      if (key && key.startsWith('@@auth0spajs@@')) {
        likelyLoggedIn = true;
        break;
      }
    }
  } catch (e) {
    // localStorage access failed, assume not logged in
  }
  // A session handed in by a host (the desktop app, the VS Code extension)
  // counts too, or the fast path below would never read it.
  const handed = /[?&]session-aesthetic=(?!null(?:&|$))/.test(location.search);
  if (handed || safeLocalStorageGet("session-aesthetic")) likelyLoggedIn = true;
}

const AUTH0_CLIENT_ID = "LVdZaMbyXctkGfZDnpzDATB5nR0ZhmMt"; // the aesthetic SPA
// Social providers offered in the sign-in dialog, by Auth0 connection name.
// `live` providers show for everyone; the rest only under the preview flag.
const SOCIAL_CONNECTIONS = [
  { connection: "google-oauth2", label: "Google", live: true }, // since 2026-10-08
  { connection: "apple", label: "Apple", live: true }, // since 2026-10-08
];

// If noauth mode OR no Auth0 cache found, skip auth entirely
const authQuery = parseQuery(location.search);
const skipAuth = raxPrompt || window.acNOAUTH || (!likelyLoggedIn && !sandboxed && authQuery.code === undefined && authQuery.state === undefined);

// Login must survive a failed or expired saved session, including early returns
// from the restore flow below. Install it before attempting authentication.
if (raxPrompt) {
  const host = "https://rax.ac";
  const ask = (action) => parent.postMessage({ type: "rax:prompt", action }, host);
  window.acRaxPrompt = true;
  window.acLOGIN = (mode) => ask(mode === "signup" ? "signup" : "login");
  window.acLOGOUT = () => ask("logout");
  // Each reply goes to this document's port, never the window message bus.
  const request = (subject) => new Promise(resolve => {
    const { port1, port2 } = new MessageChannel();
    const finish = value => { clearTimeout(timer); port1.close(); resolve(value); };
    const timer = setTimeout(() => finish(null), 15000);
    port1.onmessage = e => finish(e.data);
    parent.postMessage({ type: "rax:prompt", action: "session", value: subject }, host, [port2]);
  });
  const start = user => window.acDISK_SEND({ type: "session:started", content: { user } });
  // A slow refresh or an older game must not block typing. Prompt already
  // updates its buttons when a signed-in session arrives after boot.
  let guest = setTimeout(() => { guest = null; start(null); }, 350);
  request().then(user => {
    clearTimeout(guest);
    if (!user?.sub) {
      if (guest !== null) start(null);
      return;
    }
    const { sub } = user;
    window.acUSER = user;
    window.auth0Client = {
      getUser: async () => user,
      getTokenSilently: () => request(sub),
    };
    start(user);
  });
} else if (!sandboxed && !window.acNOAUTH) {
  // The hosted Universal Login redirect: the fallback door, and the only one
  // where the in-page email-code door can't run (embedded, or a tenant fault).
  const redirectLogin = async (mode) => {
    window.acSignup.start(mode === "signup" ? "signup" : "login");
    try {
      // Lazy-load Auth0 if not already loaded
      if (!window.auth0Client) {
        console.log("🔐 Loading Auth0 on-demand for login...");
        await loadAuth0Script();
        await setupAuth0Client();
      }
      const opts = { prompt: "login" };
      if (mode === "signup") opts.screen_hint = mode;
      // An explicit login replaces any session supplied by an embedding host.
      // Otherwise an expired session-aesthetic masks the fresh Auth0 callback.
      safeLocalStorageRemove("session-aesthetic");
      return await window.auth0Client.loginWithRedirect({ authorizationParams: opts });
    } catch (error) {
      window.acSignup.failed();
      throw error;
    }
  };
  // 🌐 Google, Apple and other providers show their own sign-in page, so the
  // in-page door opens them in a popup and the piece stays put. A blocked
  // popup falls back to the full redirect. Resolves to the signed-in Auth0
  // client, or null when the redirect took over.
  const socialLogin = async (connection) => {
    if (!window.auth0Client) {
      await loadAuth0Script();
      await setupAuth0Client();
    }
    safeLocalStorageRemove("session-aesthetic");
    safeLocalStorageRemove("ac-otp-session");
    // A phone can leave the browser for Bluesky, then return in this tab.
    if (connection === "bluesky") {
      await window.auth0Client.loginWithRedirect({ authorizationParams: { connection, prompt: "login" } });
      return null;
    }
    try {
      await window.auth0Client.loginWithPopup({ authorizationParams: { connection, prompt: "login" } });
      return window.auth0Client;
    } catch (error) {
      if (/popup/i.test(error?.message || "") && /null/.test(error?.message || "")) {
        await window.auth0Client.loginWithRedirect({ authorizationParams: { connection } });
        return null;
      }
      throw error;
    }
  };
  window.acOnboardingAudio = createOnboardingAudio(window);
  window.acSignupCanvas = createSignupCanvas(window, document, window.acOnboardingAudio);
  window.acSignup = createSignupFlow(window, document, {
    canvas: window.acSignupCanvas,
    clientId: AUTH0_CLIENT_ID,
    redirect: redirectLogin,
    social: socialLogin,
    bluesky: async () => {
      if (location.hostname !== "aesthetic.computer") return false;
      const response = await fetch("/api/bluesky-login/status", { cache: "no-store", credentials: "omit",
        referrerPolicy: "no-referrer", signal: AbortSignal.timeout(3000) });
      return response.ok && (await response.json()).enabled === true;
    },
    // A provider must exist as an Auth0 connection enabled for the aesthetic
    // app (auth0-actions/social.sh) before it is marked `live`. Until then
    // `localStorage["ac:social"] = "on"` previews its button.
    socials: SOCIAL_CONNECTIONS.filter((p) => p.live || safeLocalStorageGet("ac:social") === "on"),
  });
  window.acLOGIN = async (mode, { redirect = false } = {}) => {
    // 🖥️ The desktop app signs in the way every AC Mac app does — the
    // system browser and the shared ~/.ac-token — and hands the session back
    // (see ac-electron's `ac:desktop-login`). An in-app Auth0 redirect can
    // only return to an allow-listed origin, which a local page isn't.
    if (typeof window.acDESKTOP?.login === "function") {
      return window.acDESKTOP.login(mode);
    }
    // 🚪 The in-page door — handle first, then an emailed code, without
    // leaving the page (signup-flow.mjs) — is flagged off as of 2026-10-20.
    // Every login and signup goes to the hosted page at hi.aesthetic.computer
    // until the flows across AC, mime.ac, notepaint.art and oskiewar.com are
    // consolidated. `localStorage["ac:door"] = "on"` previews the door;
    // `?login=password` always reaches the hosted page.
    const door = safeLocalStorageGet("ac:door") === "on";
    if (!door || redirect || new URLSearchParams(location.search).get("login") === "password") {
      return redirectLogin(mode);
    }
    window.acSignup.open(mode === "signup" ? "signup" : "login");
  };
}

if (!raxPrompt && skipAuth && !sandboxed && !window.acNOAUTH) {
  window.acLOGOUT = () => {
    console.log("⚠️ Not logged in, nothing to log out from.");
  };
}

if (!raxPrompt && skipAuth && !sandboxed) {
  if (window === window.top) console.log("🚀 Fast boot: no auth cache found, skipping Auth0");
  bootLog("skipping auth (anonymous user)");
  window.acDISK_SEND({
    type: "session:started",
    content: { user: null },
  });
} else if (window.acNOAUTH) {
  if (window === window.top) console.log("🔕 noauth mode: sending session:started immediately");
  window.acDISK_SEND({
    type: "session:started",
    content: { user: null },
  });
}

// #region 🔐 Auth0: Universal Login & Authentication
function loadAuth0Script() {
  return new Promise((resolve, reject) => {
    const script = document.createElement("script");
    script.src = "/aesthetic.computer/dep/auth0-spa-js.production.js";
    script.crossOrigin = "anonymous";
    document.head.appendChild(script);

    script.onload = () => {
      // console.log("🟢 Auth0 loaded.");
      resolve();
    };

    script.onerror = () => {
      console.error("🔴 Error loading Auth0.");
      reject(new Error("Script loading failed"));
    };
  });
}

// Setup Auth0 client - can be called on-demand or during boot
async function setupAuth0Client() {
  if (window.auth0Client) return window.auth0Client; // Already set up
  
  const clientId = AUTH0_CLIENT_ID;
  window.acAuthTiming.auth0ClientCreateStart = performance.now();
  bootLog("initializing auth0 client");

  const auth0Client = await window.auth0?.createAuth0Client({
    domain: "https://hi.aesthetic.computer",
    clientId,
    cacheLocation: "localstorage",
    useRefreshTokens: true,
    authorizationParams: { redirect_uri: window.location.origin },
    // The SDK gives every token request 10s and retries it three times, so a
    // slow link fails the code-for-token exchange at exactly ~30s and the user
    // lands back on the prompt logged out, with the error swallowed. Boot logs
    // from a Mac on a bad connection (2026-09-04) showed module fetches taking
    // 11–23s and ten logins in two days dying at 20–37s. Give the exchange room.
    httpTimeoutInSeconds: 30,
  });
  window.acAuthTiming.auth0ClientCreateEnd = performance.now();
  bootLog(`auth0 client created (${Math.round(window.acAuthTiming.auth0ClientCreateEnd - window.acAuthTiming.auth0ClientCreateStart)}ms)`);

  window.auth0Client = auth0Client;
  return auth0Client;
}

// 🪪 The user a handed session (session-aesthetic) names. A host that knows the
// handle and whether the address is verified (acin, from ~/.ac-token) says so
// in the account. Then the disk does not fetch /handle before the first piece,
// and the prompt does not poll /user until its handle appears. Both are display
// hints only. The token is still checked, and every request is authorized by it.
function handedUser(account) {
  const user = { email: account.label, sub: account.id };
  const handle = typeof account.handle === "string" ? account.handle.replace(/^@/, "") : "";
  if (/^[a-z0-9._-]{1,32}$/i.test(handle)) user.handle = handle;
  if (typeof account.email_verified === "boolean") user.email_verified = account.email_verified;
  return user;
}

// Call this function at the desired point in your application
// 🚀 Only load Auth0 if user likely has an auth session (or is doing OAuth callback)
if (!sandboxed && !skipAuth) {
  // Still in the synchronous boot task, before the first worker frame.
  const uncover = !previewOrIcon && authQuery.state && authQuery.code
    ? window.acSignup?.coverReturn?.() : undefined;
  // 🛡️ Track whether session:started was sent in the auth flow
  // Hoisted so .catch() can use it as a fallback
  let _authSessionSent = false;
  // 🪪 A session already held (the Mac app hands its shared login over in
  // session-aesthetic) is checked now, alongside loading Auth0 rather than
  // after it, and reaches the disk as soon as /api/authorized says yes: a
  // prompt that boots before it lands offers Log in to someone signed in
  // (2026-12-03). A sign-in callback or an email-code session (renewed
  // below, after Auth0) waits for the full flow.
  const handed = (() => {
    if (previewOrIcon || parseQuery(location.search).state !== undefined) return null;
    if (safeLocalStorageGet("ac-otp-session")) return null;
    let param = extractLegitimateParams(window.location.href).get("session-aesthetic");
    if (param === "null") return null;
    if (param === "retrieve" || param === null) param = safeLocalStorageGet("session-aesthetic");
    if (!param || param === "null") return null;
    let session;
    try { session = JSON.parse(atob(decodeURIComponent(param))); } catch { return null; }
    if (!session?.accessToken || !session?.account) return null;
    const authorized = fetch("/api/authorized", { headers: { Authorization: `Bearer ${session.accessToken}` } })
      .then((r) => (r.ok ? r.json() : null))
      .then((j) => !!j?.authorized)
      .catch(() => false);
    return { param, session, authorized, sent: false };
  })();
  const sendHanded = (why) => {
    window.acTOKEN = handed.session.accessToken;
    window.acUSER = handedUser(handed.session.account);
    handed.sent = _authSessionSent = true;
    bootLog(why);
    // (bios.mjs may not have loaded yet: queue the way it does.)
    if (!window.acDISK_SEND) {
      const q = (window._acDiskSendQ ||= { sends: [], consumed: false });
      window.acDISK_SEND = (message) => (!q.consumed ? q.sends.push(message) : window.acSEND(message));
    }
    window.acDISK_SEND({ type: "session:started", content: { user: window.acUSER } });
  };
  // On a cold cache the check waits on Auth0's /userinfo, which can take
  // seconds (3.4 s on 2026-12-08). Past the disk's 2.5 s safety net the piece
  // booted signed out, and the late session reached the prompt without its
  // handle. So a check still out after 1.5 s sends the held session on trust.
  // If the check then refuses it, the page reloads once and waits for the
  // check, which was the only behavior before.
  let trusted = false;
  let untrusted = false;
  try {
    untrusted = sessionStorage.getItem("ac:handed-untrusted") === "1";
    sessionStorage.removeItem("ac:handed-untrusted");
  } catch { /* storage blocked */ }
  const trustTimer = handed && !untrusted && setTimeout(() => {
    if (_authSessionSent) return;
    trusted = true;
    sendHanded("handed session sent on trust (check still out after 1.5 s)");
  }, 1500);
  handed?.authorized.then((ok) => {
    clearTimeout(trustTimer);
    if (!ok) {
      if (trusted) {
        bootLog("handed session refused after trust: reloading");
        try { sessionStorage.setItem("ac:handed-untrusted", "1"); } catch { /* storage blocked */ }
        location.reload();
      }
      return;
    }
    if (_authSessionSent) return;
    sendHanded("handed session confirmed before auth0");
  });
  window.acAuthTiming.auth0ScriptLoadStart = performance.now();
  bootLog("loading auth0 script");
  loadAuth0Script()
    .then(async () => {
      window.acAuthTiming.auth0ScriptLoadEnd = performance.now();
      bootLog(`auth0 script loaded (${Math.round(window.acAuthTiming.auth0ScriptLoadEnd - window.acAuthTiming.auth0ScriptLoadStart)}ms)`);
      if (!sandboxed && window.auth0 && !previewOrIcon) {
      const auth0Client = await setupAuth0Client();
      let onboarding;

      const callback = parseQuery(location.search);
      if (
        callback.state !== undefined &&
        (callback.code !== undefined || callback.error !== undefined)
      ) {
        // Log the exchange to boot telemetry — a failure here is the "I logged
        // in and came back logged out" report, and console.error never reaches
        // us.
        const redirectStart = performance.now();
        bootLog("auth0 handling redirect callback");
        try {
          await auth0Client.handleRedirectCallback();
          window.acSignup?.track("auth_returned");
          bootLog(`auth0 redirect callback ok (${Math.round(performance.now() - redirectStart)}ms)`);
        } catch (e) {
          window.acSignup?.failed();
          console.error("🔐", e);
          bootLog(
            `auth0 redirect callback failed (${Math.round(performance.now() - redirectStart)}ms): ${e?.error || e?.name || "error"}: ${e?.error_description || e?.message || e}`,
            "error",
          );
        }
        
        // Ensure Auth0 parameters are completely cleaned from URL
        // Skip in pack mode (sandboxed iframe)
        if (!window.acPACK_MODE && window.location?.origin !== 'null') {
          try {
            const cleanUrl = cleanAuth0Params(window.location.href);
            window.history.replaceState({}, document.title, cleanUrl);
          } catch (e) { /* Ignore in restricted context */ }
        }
      }

      // 🚪 A session from the in-page email-code door carries its own refresh
      // token (auth0-otp.mjs); renew the access token before it is checked
      // below. Only while that same account still holds session-aesthetic — a
      // later redirect login clears it and must not be overridden.
      if (safeLocalStorageGet("ac-otp-session") && safeLocalStorageGet("session-aesthetic")) {
        try {
          const { otpSignIn } = await import("./lib/auth0-otp.mjs");
          const otpDoor = otpSignIn({ clientId: AUTH0_CLIENT_ID });
          const held = otpDoor.session();
          const current = JSON.parse(atob(decodeURIComponent(safeLocalStorageGet("session-aesthetic"))));
          if (held && current?.account?.id === held.sub) {
            const access = await otpDoor.token();
            if (access) safeLocalStorageSet("session-aesthetic", btoa(JSON.stringify({ accessToken: access, account: { id: held.sub, label: held.email } })));
            else safeLocalStorageRemove("session-aesthetic");
          }
        } catch (e) { bootLog(`otp session refresh skipped: ${e?.message || e}`); }
      }

      const params = extractLegitimateParams(window.location.href);
      let param = params.get("session-aesthetic");

      {
        // Handle any sotce tenancy from the vscode extension by storing
        // the param in localStorage.
        let sotceParam = params.get("session-sotce");
        if (sotceParam && sotceParam !== "null" && sotceParam !== "retrieve") {
          safeLocalStorageSet("session-sotce", sotceParam);
        }
      }

      if (param === "null") {
        // Returns "null" as a string if logged out.
        safeLocalStorageRemove("session-aesthetic");
      } else if (param === "retrieve" || param === null) {
        // null as a type if a check is needed
        param = safeLocalStorageGet("session-aesthetic");
      }

      const sessionParams = param;
      let encodedSession = sessionParams;
      if (encodedSession === "null") encodedSession = undefined;
      let pickedUpSession;

      let isAuthenticated;
      if (!encodedSession) {
        window.acAuthTiming.isAuthenticatedStart = performance.now();
        isAuthenticated = await auth0Client.isAuthenticated();
        window.acAuthTiming.isAuthenticatedEnd = performance.now();
        bootLog(`auth0 isAuthenticated check (${Math.round(window.acAuthTiming.isAuthenticatedEnd - window.acAuthTiming.isAuthenticatedStart)}ms): ${isAuthenticated}`);
      }

      if (encodedSession) {
        const sessionJsonString = atob(decodeURIComponent(encodedSession));
        const session = JSON.parse(sessionJsonString);
        // Use the session information to authenticate, if it exists.
        // console.log("🥀 Session data:", session);
        if (session.accessToken && session.account) {
          // 🟩 Confirm the session access token and data is live here...
          if (handed && handed.param === encodedSession) {
            pickedUpSession = await handed.authorized; // (asked at boot, above)
          } else try {
            const response = await fetch("/api/authorized", {
              method: "GET",
              headers: {
                Authorization: `Bearer ${session.accessToken}`,
              },
            });

            if (response.ok) {
              const result = await response.json();
              if (result.authorized) {
                // console.log("✅ Session is active and token is valid.");
                pickedUpSession = true;
              } else {
                // console.log("⚠️ Token is invalid or expired.");
                pickedUpSession = false;
              }
            } else {
              // console.log(
              //   "⚠️ Token validation request failed with status:",
              //   response.status,
              // );
              pickedUpSession = false;
            }
          } catch (err) {
            // console.error("❌ Error validating token:", err);
            pickedUpSession = false;
          }

          if (!pickedUpSession) {
            if (window.parent)
              window.parent.postMessage({ type: "logout" }, "*");
            // 🛡️ Still send session:started so disk.mjs can proceed with loading
            _authSessionSent = true;
            window.acDISK_SEND({
              type: "session:started",
              content: { user: null },
            });
            return;
          }

          window.acTOKEN = session.accessToken; // Only set using this flow.
          window.acUSER = handedUser(session.account);
          // Email-code sessions also return from authenticated Give checkout.
          if (window.acSignup?.checkoutPending() && window.name !== "ac-login-popup") {
            window.acSignup.resume({ getTokenSilently: async () => session.accessToken }, window.acUSER);
          }
          // Will get passed to the first message by the piece runner.
          // console.log("🌻 Picked up session!", window.acTOKEN, window.acUSER);
          if (!handed?.sent) { // (unless it already went, as soon as it was confirmed)
            _authSessionSent = true;
            window.acDISK_SEND({
              type: "session:started",
              content: { user: window.acUSER },
            });
          }
        }

        if (sessionParams) {
          safeLocalStorageSet("session-aesthetic", encodedSession);
          params.delete("session-aesthetic"); // Remove the 'session' parameters
          params.delete("session-sotce");
          
          // Also ensure any remaining Auth0 parameters are cleaned
          const hadState = params.has('state');
          AUTH0_PARAMS.forEach(param => params.delete(param));
          // Only remove 'code' if this was an Auth0 callback
          if (hadState) {
            params.delete('code');
          }
          
          const cleanUrl = url.pathname + (params.toString() ? "?" + params.toString() : "");
          history.pushState({}, "", cleanUrl);
        }
      }

      if (location.pathname === "/hi") window.acLOGIN();

      // Redirect to signup with a query parameter.
      const legitParams = extractLegitimateParams(window.location.href);
      if (legitParams.has("signup")) window.acLOGIN("signup");

      window.acLOGOUT = async () => {
        if (isAuthenticated) {
          console.log("🔐 Logging out...");
          window.acSEND({
            type: "logout:broadcast:subscribe",
            content: { user: window.acUSER },
          });
          try {
            await window.iOSUnregisterPushToken?.();
          } catch {}
          auth0Client.logout({
            logoutParams: { returnTo: window.location.origin },
          });
        } else {
          console.log("🔐 Already logged out!");
        }
      };

      if (isAuthenticated && !pickedUpSession) {
        try {
          // const options = localStorage.getItem("aesthetic:refresh-user")
          // ? { cacheMode: "off" }
          // : undefined;
          window.acAuthTiming.getTokenStart = performance.now();
          await auth0Client.getTokenSilently();
          window.acAuthTiming.getTokenEnd = performance.now();
          bootLog(`auth0 getTokenSilently (${Math.round(window.acAuthTiming.getTokenEnd - window.acAuthTiming.getTokenStart)}ms)`);
          // if (options) localStorage.removeItem("aesthetic:refresh-user");

          // console.log("🗝️ Got fresh auth token.");
        } catch (error) {
          console.log("🔐️ ❌ Unauthorized", error);
          console.error(
            "Failed to retrieve token silently. Logging out.",
            error,
          );
          // Redirect the user to logout if the token has failed.
          auth0Client.logout();
          isAuthenticated = false;
        }
      }

      if (isAuthenticated && !pickedUpSession) {
        window.acAuthTiming.getUserStart = performance.now();
        let userProfile = await auth0Client.getUser();
        window.acAuthTiming.getUserEnd = performance.now();
        bootLog(`auth0 getUser (${Math.round(window.acAuthTiming.getUserEnd - window.acAuthTiming.getUserStart)}ms)`);

        // Send session:started IMMEDIATELY — don't block on /user fetch.
        // The disk's own handle() function will fetch the handle separately.
        window.acUSER = userProfile;
        window.acAuthTiming.sessionStartedSent = performance.now();
        _authSessionSent = true;
        window.acDISK_SEND({
          type: "session:started",
          content: { user: window.acUSER },
        });

        // 🔔 If the native iOS app handed us a push token before login, register it now.
        window.iOSTryRegisterPushToken?.();

        // Continue this tab's onboarding only; ordinary restored sessions stay put.
        if (window.name !== "ac-login-popup") {
          onboarding = window.acSignup?.resume(auth0Client, userProfile);
        }

        // Background: fetch handle from /user and refresh token if needed.
        // This runs after the disk already has auth — it just enriches data.
        (async () => {
          try {
            const controller = new AbortController();
            const timeout = setTimeout(() => controller.abort(), 8000);
            const res = await fetch(
              `/user?from=${encodeURIComponent(userProfile.email || userProfile.sub)}&tenant=aesthetic&withHandle=true`,
              { signal: controller.signal, headers: { Authorization: `Bearer ${await auth0Client.getTokenSilently()}` } }, // 🔒 /user answers an email only for its owner.
            );
            clearTimeout(timeout);
            const u = await res.json();
            bootLog(`userExists fetch (background, ${Math.round(performance.now() - window.acAuthTiming.sessionStartedSent)}ms)`);
            if (u.handle && !window.acUSER.handle) {
              window.acUSER.handle = u.handle;
            }
            // 🪪 A known, verified account with no handle is sent to the prompt
            // with `handle ` typed in — the one place a handle gets set — at
            // most once a day, and only when this tab is already on the prompt
            // so no piece gets interrupted. The hosted sign-in page cannot ask.
            const onPrompt = !window.acSTARTING_PIECE && /^\/(prompt)?\/?$/.test(location.pathname);
            const askedAt = Number(safeLocalStorageGet("ac:handle:asked")) || 0;
            if (u.sub && !u.handle && !window.acUSER.handle && userProfile.email_verified !== false &&
                window.name !== "ac-login-popup" && window.acSEND && onPrompt &&
                Date.now() - askedAt > 24 * 60 * 60 * 1000) {
              safeLocalStorageSet("ac:handle:asked", String(Date.now()));
              window.acSEND({ type: "jump", content: { piece: "prompt~handle " } });
            }
            // If user not in DB or email not verified, refresh token for new signups
            if (!u.sub || (userProfile.email && !userProfile.email_verified)) {
              try {
                await window.auth0Client.getTokenSilently({ cacheMode: "off" });
              } catch (err) {
                console.warn("🧔 Could not retrieve user from network.");
              }
            }
          } catch (err) {
            console.warn("🔐 /user background fetch failed:", err.name);
          }
        })();
      } else if (!pickedUpSession) {
        // console.log("🗝️ Not authenticated.");
        window.acAuthTiming.sessionStartedSent = performance.now();
        _authSessionSent = true;
        window.acDISK_SEND({
          type: "session:started",
          content: { user: null },
        });
      }

      window.acAuthTiming.computeDurations();
      const totalAuthTime = window.acAuthTiming.durations.totalToSessionStarted || 
                           (performance.now() - window.acAuthTiming.auth0ScriptLoadStart);
      bootLog(`auth0 complete (${Math.round(totalAuthTime)}ms total auth time)`);
      // Log full summary to console for debugging
      console.log(window.acAuthTiming.summary());
      // Leave handle enrichment running in parallel, but keep the backdrop
      // until the next card has been mounted.
      return onboarding;
    } else {
      // 🛡️ Auth block was skipped (window.auth0 missing, sandboxed, or previewOrIcon)
      // Still need to send session:started so disk.mjs can proceed
      if (!_authSessionSent) {
        _authSessionSent = true;
        window.acDISK_SEND({
          type: "session:started",
          content: { user: null },
        });
      }
    }
  })
  .catch((error) => {
    console.error("Failed to load Auth0 script:", error);
    // 🛡️ Always send session:started even on auth failure so disk.mjs can proceed
    if (!_authSessionSent) {
      _authSessionSent = true;
      window.acDISK_SEND({
        type: "session:started",
        content: { user: null },
      });
    }
  })
  .finally(uncover);
}
// #endregion

// Incoming window-message responder (kidlisp.com embed, vscode, l5, docs, etc.).

// A `load-piece` request held until the worker can load (see below).
let heldPieceLoad = null, heldPieceLoadTimer = null;
function receive(event) {
  // console.log("🌟 Event:", event);
  if (raxPrompt && ["setSession", "clearSession"].includes(event.data?.type)) return;
  if (event.data?.type === "aesthetic-parent:focused") {
    window.acSEND?.({ type: "aesthetic-parent:focused" });
    return;
  }
  if (event.data?.type === "clipboard:copy:confirmation") {
    // Receive a clipboard copy confirmation from a hosted frame.
    // (vscode extension)
    window.acSEND?.({ type: "copy:copied" });
    return;
  }
  if (event.data?.type === "setSession") {
    // Use the session information to authenticate, if it exists.
    const session = event.data.session;
    // console.log("🥀 Session data:", session);
    if (session.accessToken && session.account) {
      window.acTOKEN = session.accessToken; // Only set using this flow.
      window.acUSER = { name: session.account.label, sub: session.account.id }; // Will get passed to the first message by the piece runner.
      console.log("🌻 Picked up session!", window.acTOKEN, window.acUSER);
      window.acSEND({
        type: "session:started",
        content: { user: window.acUSER },
      });
    }
    return;
  } else if (event.data?.type === "clearSession" && window.acTOKEN) {
    window.location.reload();
    return;
  } else if (event.data?.type === "load-piece") {
    // A hosting page (moat.mjs) requests an in-place piece swap.
    // Parse the slug exactly like URL / back-button navigation does, then drive
    // the same worker load path (history-load → $commonApi.load) so there's no
    // full iframe reload. `parse` is already imported for boot-time routing.
    //
    // The worker can't load anything until its first piece has booted
    // (`window.preloaded`). A request that arrives sooner used to be sent
    // anyway, threw "$commonApi.load is not a function" in the worker, and was
    // lost — which is how signup's `join` piece went missing after sign-in,
    // leaving its form invisible. Hold the latest request until then.
    const slug = event.data.slug;
    if (slug) {
      heldPieceLoad = slug;
      if (!heldPieceLoadTimer) {
        const started = performance.now();
        const deliver = () => {
          if (window.preloaded === true && window.acSEND) {
            window.acSEND({ type: "history-load", content: parse(heldPieceLoad) });
          } else if (performance.now() - started < 30000) return;
          clearInterval(heldPieceLoadTimer);
          heldPieceLoadTimer = heldPieceLoad = null;
        };
        heldPieceLoadTimer = setInterval(deliver, 50);
        deliver();
      }
    }
    return;
  } else if (event.data?.type === "kidlisp-reload") {
    // Live reload from kidlisp.com editor
    const code = event.data.code;
    const codeId = event.data.codeId; // The $code identifier (e.g., "nece")
    const createCode = event.data.createCode; // Flag to enable code creation
    const authToken = event.data.authToken; // Token from kidlisp.com login
    const enableTrace = event.data.enableTrace; // Flag to enable execution trace
    if (code) {
      // Track the kidlisp code for console snapshots
      window.__acCurrentKidlispCode = code;
      // Only update codeId if explicitly provided - preserve existing value otherwise
      // This prevents stale values from being lost when reload messages don't include codeId
      if (codeId !== undefined) {
        window.__acCurrentKidlispCodeId = codeId || null;
      }
      // Enable/disable execution trace based on visualization mode
      window.__acKidlispTraceEnabled = enableTrace || false;
      // Reset snap timer so first snap happens ~5s after new code loads
      // (set to now, so the 5s countdown starts fresh)
      window._lastKidlispSnapTime = performance.now();
      window.acSEND({
        type: "piece-reload",
        content: { source: code, codeId: codeId, createCode: createCode, authToken: authToken, enableTrace: enableTrace }
      });
    }
    return;
  } else if (event.data?.type === "l5-reload") {
    // Live reload from L5 playground/editor
    const code = event.data.code;
    const ext = event.data.ext || "lua";
    const liveName = event.data.liveName || "l5-live";
    if (code) {
      window.acSEND({
        type: "piece-reload",
        content: {
          source: code,
          language: "lua",
          ext,
          liveName,
        },
      });
    }
    return;
  } else if (event.data?.type === "kidlisp-slide") {
    // Slide mode update - update source but preserve state/buffers
    const code = event.data.code;
    if (code) {
      window.__acCurrentKidlispCode = code;
      window.acSEND({
        type: "piece-slide",
        content: { source: code }
      });
    }
    return;
  } else if (event.data?.type === "kidlisp-audio") {
    // Audio data from jukebox - store directly on window for instant access
    // AND forward to disk worker for KidLisp
    const data = event.data.data;
    if (data) {
      // Store on window for direct access (lowest latency path)
      window.__acAudioData = data;
      // Also send to worker (for backward compatibility)
      window.acSEND({
        type: "kidlisp-audio",
        content: data
      });
    }
    return;
  } else if (event.data?.type === "kidlisp-pause") {
    window.acPAUSE?.();
    return;
  } else if (event.data?.type === "kidlisp-resume") {
    window.acRESUME?.();
    return;
  } else if (event.data?.type === "kidlisp-soft-stop") {
    // Soft stop - pause execution but keep the $code tab open
    // This allows resuming the same code without creating a new tab
    window.acPAUSE?.();
    window.acCLEAR_BAKE_LAYERS?.(); // Clear bake layers on stop
    return;
  } else if (event.data?.type === "kidlisp-stop") {
    window.acRESUME?.(); // Ensure we are running so we can load the empty piece.
    // Clear tracked kidlisp code when stopping
    window.__acCurrentKidlispCode = null;
    window.acSEND({
      type: "piece-reload",
      content: { source: "kidlisp", createCode: false }
    });
    return;
  } else if (event.data?.type === "kidlisp-reframe") {
    // Immediate reframe request from kidlisp.com (called after panel resize ends)
    if (window.acREFRAME) {
      window.acREFRAME();
    }
    return;
  } else if (event.data?.type === "kidlisp-ping") {
    // Respond to ping requests from kidlisp.com to confirm we're ready
    if (window.parent !== window) {
      window.parent.postMessage({
        type: 'kidlisp-ready',
        ready: true
      }, '*');
    }
    return;
  } else if (event.data?.type === "kidlisp-console-enable") {
    // Enable KidLisp-only console channel for kidlisp.com.
    // Check if already enabled (may have been handled by early listener)
    if (window.__acKidlispConsoleEnabled) {
      return;
    }
    window.__acKidlispConsoleEnabled = true;
    if (window.parent !== window) {
      window.parent.postMessage({ type: "kidlisp-console-enabled" }, "*");
    }

    // Forward into the disk worker too (KidLisp evaluation usually runs there).
    if (window.acSEND) {
      window.acSEND({ type: "kidlisp-console-enable" });
    } else {
      // Worker not ready yet - queue and retry when acSEND becomes available.
      const tryQueue = () => {
        if (window.acSEND) {
          window.acSEND({ type: "kidlisp-console-enable" });
        } else {
          setTimeout(tryQueue, 50);
        }
      };
      tryQueue();
    }
    return;
  } else if (event.data?.type === "kidlisp-theme") {
    // Theme sync from kidlisp.com editor
    const theme = event.data.theme; // 'light' or 'dark'
    const isDark = theme === 'dark';
    document.body.classList.toggle('light-theme', !isDark);
    document.documentElement.style.setProperty("color-scheme", theme);
    // Set flag to prevent OS theme changes from overriding
    window.acMANUAL_THEME_OVERRIDE = true;
    // Tell bios.mjs/worker about the theme change
    window.acSEND?.({ type: "dark-mode", content: { enabled: isDark, auto: true } });
    return;
  } else if (event.data?.type === "kidlisp-gpu-config") {
    // GPU rendering config from kidlisp.com preferences
    window.acSEND?.({ type: "gpu-config", content: event.data.config });
    return;
  } else if (event.data?.type === "keep-mint-prepare") {
    // Handle mint preparation request from kidlisp.com
    // This runs in the iframe which has auth cookies
    handleKeepMintPrepare(event.data);
    return;
  } else if (event.data?.startsWith?.("docs:")) {
    window.acSEND({
      type: "docs:link",
      content: event.data.split(":").pop(),
    });
    return;
  }
}

// Handle keep-mint-prepare from kidlisp.com
// Makes authenticated API call since iframe has session cookies
async function handleKeepMintPrepare(data) {
  const { imageDataUrl, imageFilename, metadataJson, tezosAddress, requestId } = data;
  
  try {
    // Create FormData for the API request
    const formData = new FormData();
    
    // Convert dataURL to blob
    const imageBlob = await fetch(imageDataUrl).then(r => r.blob());
    formData.append('image', imageBlob, imageFilename || 'mint-image.png');
    formData.append('metadata', metadataJson);
    formData.append('tezosAddress', tezosAddress);
    
    // Make authenticated API call
    const response = await fetch('/api/keep-mint', {
      method: 'POST',
      credentials: 'include',
      body: formData
    });
    
    const result = await response.json();
    
    if (response.ok && result.success) {
      // Send prepared data back to parent
      window.parent.postMessage({
        type: 'keep-mint-prepared',
        requestId,
        ...result
      }, '*');
    } else {
      window.parent.postMessage({
        type: 'keep-mint-error',
        requestId,
        error: result.message || result.error || 'Mint preparation failed'
      }, '*');
    }
  } catch (error) {
    window.parent.postMessage({
      type: 'keep-mint-error',
      requestId,
      error: error.message || 'Network error during mint preparation'
    }, '*');
  }
}

window.addEventListener("message", receive);

// The early `ready` signal keeps legacy hosts from reloading, but this one is
// the contract for shells that need the complete postMessage command bridge.
if (window.parent !== window) {
  window.parent.postMessage({ type: "ac:bridge-ready" }, "*");
}

// Forward post-to-parent messages (used by kidlisp.mjs for trace and other messages)
window.addEventListener("message", (event) => {
  if (event.data?.type === "post-to-parent" && event.data.content && window.parent !== window) {
    window.parent.postMessage(event.data.content, "*");
  }
});

// 🔔 Web push notifications — standard Web Push (VAPID), no Firebase.
// The subscription rides the main /sw.js registration; payload + tap handling
// live there (push / notificationclick events). Server side: shared/push.mjs.

const AC_VAPID_PUBLIC_KEY =
  "BIgGeN262eCK5bDaTdifFEsyvgcd6wwRztK_H7m6uhM49egJZsUKz2tiTVgjlD-JypqyVnvTqL3iZK3L4tAeFKk";

// Stable per-install identity so devices can be individually addressed
// (`tell @handle ... device:phone`, /api/push { device }).
function pushDeviceId() {
  let id;
  try {
    id = localStorage.getItem("ac-push-device-id");
    if (!id) {
      id = crypto.randomUUID();
      localStorage.setItem("ac-push-device-id", id);
    }
  } catch {
    id = crypto.randomUUID();
  }
  return id;
}

function pushDeviceLabel() {
  const ua = navigator.userAgent;
  let browser = "Browser";
  if (/Edg\//.test(ua)) browser = "Edge";
  else if (/Chrome\//.test(ua)) browser = "Chrome";
  else if (/Firefox\//.test(ua)) browser = "Firefox";
  else if (/Safari\//.test(ua)) browser = "Safari";
  let os = "";
  if (/iPhone|iPad/.test(ua)) os = "iOS";
  else if (/Android/.test(ua)) os = "Android";
  else if (/Mac/.test(ua)) os = "macOS";
  else if (/Windows/.test(ua)) os = "Windows";
  else if (/Linux/.test(ua)) os = "Linux";
  const pwa = window.matchMedia?.("(display-mode: standalone)")?.matches;
  return `${browser}${os ? " on " + os : ""}${pwa ? " (PWA)" : ""}`;
}

async function pushAuthHeaders() {
  try {
    if (window.auth0Client && window.acUSER) {
      const token = await window.auth0Client.getTokenSilently();
      if (token) return { Authorization: `Bearer ${token}` };
    }
  } catch {
    // Anonymous registration still receives topic broadcasts.
  }
  return {};
}

async function initNotifications(enable = true) {
  try {
    if (!("serviceWorker" in navigator) || !("PushManager" in window)) {
      console.warn("🔔 Push not supported in this browser.");
      return;
    }
    const registration = await navigator.serviceWorker.ready;

    if (!enable) {
      const existing = await registration.pushManager.getSubscription();
      if (existing) {
        await fetch("/api/register-push-token", {
          method: "POST",
          headers: {
            "Content-Type": "application/json",
            ...(await pushAuthHeaders()),
          },
          body: JSON.stringify({
            kind: "webpush",
            token: existing.endpoint,
            remove: true,
          }),
        }).catch(() => {});
        await existing.unsubscribe();
      }
      console.log("🔕 Web push disabled.");
      return;
    }

    const applicationServerKey = Uint8Array.from(
      atob(AC_VAPID_PUBLIC_KEY.replace(/-/g, "+").replace(/_/g, "/")),
      (c) => c.charCodeAt(0),
    );

    // Drop any subscription minted under a previous VAPID key (e.g. the old
    // Firebase one) — its pushes could never be authorized again.
    let subscription = await registration.pushManager.getSubscription();
    if (subscription?.options?.applicationServerKey) {
      const current = new Uint8Array(subscription.options.applicationServerKey);
      const matches =
        current.length === applicationServerKey.length &&
        current.every((b, i) => b === applicationServerKey[i]);
      if (!matches) {
        await subscription.unsubscribe();
        subscription = null;
      }
    }

    subscription ||= await registration.pushManager.subscribe({
      userVisibleOnly: true,
      applicationServerKey,
    });

    const res = await fetch("/api/register-push-token", {
      method: "POST",
      headers: {
        "Content-Type": "application/json",
        ...(await pushAuthHeaders()),
      },
      body: JSON.stringify({
        kind: "webpush",
        subscription: subscription.toJSON(),
        deviceId: pushDeviceId(),
        label: pushDeviceLabel(),
        platform: "web",
        topics: ["scream", "mood"],
      }),
    });
    if (res.ok) {
      console.log("🔔 Web push registered.");
    } else {
      console.warn("🔔 Web push registration failed:", res.status);
    }
  } catch (err) {
    console.warn("🔔 Could not initialize web push:", err);
  }
}

let notificationsInitialized = false;

window.acRequestNotifications = function requestNotifications(content) {
  const enable = content?.enable !== false;
  if (enable && notificationsInitialized) return;
  if (previewOrIcon || sandboxed) return;
  notificationsInitialized = enable;
  initNotifications(enable);
};
