// lith — AC monolith server
// Wraps Netlify function handlers in Express routes + serves static files.

// Shim awslambda before anything imports @netlify/functions.
// Netlify's stream() calls awslambda.streamifyResponse() at wrap time,
// which doesn't exist outside AWS Lambda. This shim adapts the 3-arg
// streaming function (event, responseStream, context) back to a normal
// 2-arg handler (event, context) that returns {statusCode, headers, body}.
import { PassThrough } from "stream";
import { Readable } from "stream";

if (typeof globalThis.awslambda === "undefined") {
  globalThis.awslambda = {
    streamifyResponse: (wrappedFn) => {
      // wrappedFn expects (event, responseStream, context).
      // It calls the real handler(event, context) internally, then pipes
      // the body to responseStream via pipeline(). We provide a PassThrough
      // as the responseStream and return it as the response body.
      return async (event, context) => {
        const pt = new PassThrough();

        // Promise that resolves when HttpResponseStream.from() is called
        // inside wrappedFn, giving us the response metadata (statusCode, headers).
        let resolveMetadata;
        const metadataPromise = new Promise((r) => { resolveMetadata = r; });
        pt._resolveMetadata = resolveMetadata;

        // Start the pipeline (don't await — data streams to pt asynchronously)
        wrappedFn(event, pt, context).catch((err) => {
          if (!pt.destroyed) pt.destroy(err);
        });

        const metadata = await metadataPromise;
        const webStream = Readable.toWeb(pt);

        return { ...metadata, body: webStream };
      };
    },
    HttpResponseStream: {
      from: (stream, metadata) => {
        // Signal metadata to the adapter above
        if (stream._resolveMetadata) stream._resolveMetadata(metadata || {});
        return stream;
      },
    },
  };
}

import express from "express";
import {attachMusicalSocket} from "./musical-socket.mjs";
import { createRaxServer } from "../rax/server.mjs";
import { ROOM_HOSTS } from "../rax/world.mjs";
import { kidlispPublisher } from "../rax/kidlisp-code.mjs";
import { deathLedger } from "../rax/deaths.mjs";
import { gameLedger } from "../rax/game-events.mjs";
import { stateHome } from "../rax/env.mjs";
import { startRax } from "./rax-child.mjs";
import os from "node:os";
import { resolve as resolvePath } from "node:path";
import { optionalProduct } from "../shared/private-product.mjs";
import { operationsAuth } from "./operations-auth.mjs";
import { paintingStorageUrl } from "../system/backend/painting-storage.mjs";
import { sendStream } from "./stream-response.mjs";
import { userMediaTarget, userMediaOrigin, nativePiecePath, nativeNoticeModule, NATIVE_PLATFORM } from "./media-path.mjs";
import { readdirSync, readFileSync, existsSync, mkdirSync, writeFileSync, renameSync, statSync } from "fs";
import { join, dirname } from "path";
import { fileURLToPath, pathToFileURL } from "url";
import { createServer as createHttpsServer } from "https";
import { createServer as createHttpServer } from "http";
import { resolveFunctionName } from "./route-resolution.mjs";
import { siteFolders, caddyHosts, siteFolderRedirect } from "./site-folders.mjs";
import { provenance } from "../shared/provenance.mjs";
import { drainLongWork } from "../system/backend/long-work.mjs";
import {
  browserAnalyticsConfig,
  createEndpointAnalytics,
} from "./product-analytics.mjs";

const __dirname = dirname(fileURLToPath(import.meta.url));
const SYSTEM = join(__dirname, "..", "system");
const PUBLIC = join(SYSTEM, "public");
const FN_DIR = join(SYSTEM, "netlify", "functions");

// Load .env from system/ if present (handles special chars in values)
const envPath = join(SYSTEM, ".env");
if (existsSync(envPath)) {
  for (const line of readFileSync(envPath, "utf-8").split("\n")) {
    if (!line || line.startsWith("#")) continue;
    const idx = line.indexOf("=");
    if (idx === -1) continue;
    const key = line.slice(0, idx).trim();
    const val = line.slice(idx + 1).trim();
    if (key && !process.env[key]) process.env[key] = val;
  }
}

const endpointAnalytics = createEndpointAnalytics();

const PORT = process.env.PORT || 8888;
const DEV = process.env.NODE_ENV !== "production";

// Tell functions we're in dev mode (so index.mjs uses cwd instead of /var/task)
if (DEV) {
  process.env.CONTEXT = process.env.CONTEXT || "dev";
  process.env.NETLIFY_DEV = process.env.NETLIFY_DEV || "true";
}

// Set cwd to system/ so relative paths in functions resolve correctly
process.chdir(SYSTEM);

// SSL certs for local dev (same ones Netlify local context uses)
const SSL_CERT = join(__dirname, "..", "ssl-dev", "localhost.pem");
const SSL_KEY = join(__dirname, "..", "ssl-dev", "localhost-key.pem");
const HAS_SSL = existsSync(SSL_CERT) && existsSync(SSL_KEY);

const app = express();
app.disable("x-powered-by"); // no framework fingerprint (security audit 2026-11-05)
// 🚪 Every request in flight, so a restart can tell a short request it should
// let finish from a stream that never ends by itself (gracefulShutdown).
const inflight = new Set();
app.use((req, res, next) => {
  inflight.add(res);
  res.once("close", () => inflight.delete(res));
  next();
});
// Long polls, radio and subtitle streams, event streams: their clients reconnect.
const longLived = (res) => {
  const type = String(res.getHeader("content-type") || "");
  const url = res.req?.originalUrl || "";
  return type.includes("event-stream") || type.startsWith("audio/") ||
    /^\/api\/version\?(.*&)?current=/.test(url) || /radio-(live|sync|captions)|\.mp3(\?|$)/.test(url);
};
// Every finished build is a KidLisp program: the store gives it a $code under
// the builder's own account (2026-11-03; without this, nothing got a code).
// The room must outlive a restart: without a state directory the object
// store held everything in memory and every deploy emptied the room
// (2026-11-03). Same default as the standalone server.
// 🏠 rax runs in a process of its own (rax-process.mjs), so its 60 Hz clock
// never waits on the rest of the site; RAX_INLINE=1 keeps it in this one.
const rax = process.env.RAX_INLINE === '1'
  ? createRaxServer({
      prefix: '/rax',
      alias: '/dool', // its name until 2026-11-18: old links, pages and the builder still land
      publishKidlisp: kidlispPublisher(),
      deaths: deathLedger(), // ☠️ counted in the database (rax/deaths.mjs)
      gameEvents: gameLedger(), // 📡 scheme runs, for the games genre (rax/game-events.mjs)
      stateDir: stateHome(),
      roomHosts: ROOM_HOSTS, // 🌐 rooms kept on other boxes (rax/satellite.mjs)
    })
  : startRax();
await rax.ready; // The store is read from disk before the first request.
app.use((req, res, next) => {
  if (/^\/(rax|dool)(\/|$)/.test(req.path)) return rax.handle(req, res);
  next();
});
const BOOT_TIME = Date.now();

// --- Response cache for hot GET endpoints ---
const responseCache = new Map(); // key → { body, headers, statusCode, expires }
const CACHE_TTLS = {
  "handle-colors": 60_000,  // 1 min (colors rarely change)
  "version": 0,             // Live deployment state; never cache long-poll replies.
  "handles": 60_000,        // 1 min
  "mood": 30_000,           // 30s
  "tv": 30_000,             // 30s
  "keeps-config": 300_000,  // 5 min (contract addresses)
  "kidlisp-count": 60_000,  // 1 min
  "playlist": 60_000,       // 1 min
  "clock": 0,               // never cache (it's a clock)
};

// Clean expired entries every 30s
setInterval(() => {
  const now = Date.now();
  for (const [k, v] of responseCache) {
    if (v.expires < now) responseCache.delete(k);
  }
}, 30_000);

// --- Function stats & error log ---
const fnStats = {};    // { fnName: { calls, errors, totalMs, lastCall, lastError } }
const errorLog = [];   // [{ time, fn, status, error, path, method }]
const requestLog = []; // [{ time, fn, ms, status, path, method }]
const MAX_ERROR_LOG = 500;
const MAX_REQUEST_LOG = 1000;

function recordCall(name, ms, status, path, method, error) {
  // Gib T artwork and checkout paths contain temporary bearer links.
  if (name === "gib-t") path = "/api/gib-t";
  if (!fnStats[name]) fnStats[name] = { calls: 0, errors: 0, totalMs: 0, lastCall: null, lastError: null };
  const s = fnStats[name];
  s.calls++;
  s.totalMs += ms;
  s.lastCall = new Date().toISOString();

  requestLog.unshift({ time: s.lastCall, fn: name, ms: Math.round(ms), status, path, method });
  if (requestLog.length > MAX_REQUEST_LOG) requestLog.length = MAX_REQUEST_LOG;

  if (error || status >= 500) {
    s.errors++;
    s.lastError = new Date().toISOString();
    errorLog.unshift({ time: s.lastError, fn: name, status, error: error || `HTTP ${status}`, path, method });
    if (errorLog.length > MAX_ERROR_LOG) errorLog.length = MAX_ERROR_LOG;
  }

  endpointAnalytics.capture(name, ms, status, method);
}

function captureRawBody(req, _res, buf) {
  if (buf?.length) req.rawBody = Buffer.from(buf);
}

// --- Body parsing ---
// Preserve the exact form, including duplicate parameters, for the login service.
app.use("/api/bluesky-login", express.text({ type: "*/*", limit: "4kb" }));
app.use(["/api/nopaint-usage", "/.netlify/functions/nopaint-usage"],
  express.text({ type: "*/*", limit: "32kb" }));
app.use(["/api/visit-track", "/.netlify/functions/visit-track", "/api/signup-track", "/.netlify/functions/signup-track"],
  express.text({ type: "*/*", limit: "2kb" }));
app.use(express.json({ limit: "50mb", verify: captureRawBody }));
app.use(express.urlencoded({ extended: true, limit: "50mb", verify: captureRawBody }));
app.use(express.raw({ type: "*/*", limit: "50mb", verify: captureRawBody }));

// --- CORS (mirrors Netlify _headers) ---
app.use((req, res, next) => {
  if (req.path.startsWith("/api/bluesky-login/")) return next();
  res.set("Access-Control-Allow-Origin", "*");
  res.set(
    "Access-Control-Allow-Headers",
    "Content-Type, Authorization, X-Requested-With",
  );
  res.set(
    "Access-Control-Expose-Headers",
    "Content-Length, Content-Disposition, X-AC-OS-Requested-Layout, X-AC-OS-Layout, X-AC-OS-Fallback, X-AC-OS-Fallback-Reason, X-Build, X-Patch",
  );
  res.set("Access-Control-Allow-Methods", "GET, POST, PUT, DELETE, OPTIONS");
  if (req.method === "OPTIONS") return res.sendStatus(204);
  next();
});

// Provenance, in the fleet-wide shape from shared/provenance.mjs. Under /api/
// rather than /health because the root namespace belongs to pieces — a bare
// /health would shadow anyone who publishes a piece by that name.
//
// lith deploys by pulling knot into a real checkout, so it can read its own
// commit; scp-deployed services get theirs stamped at deploy time instead.
app.get("/api/health", (_req, res) => {
  res.set("Cache-Control", "no-store");
  res.json(provenance("lith"));
});

app.get("/api/product-analytics-config", (_req, res) => {
  const config = browserAnalyticsConfig();
  if (!config) return res.status(404).json({ error: "Analytics disabled" });
  res.set("Cache-Control", "public, max-age=60");
  return res.json(config);
});

// Count only reviewed Lith-native product surfaces. The analytics adapter maps
// the path to a static name and discards params, queries, headers and bodies.
app.use((req, res, next) => {
  const startedAt = Date.now();
  res.once("finish", () => {
    endpointAnalytics.captureSurface(
      req.path,
      Date.now() - startedAt,
      res.statusCode,
      req.method,
    );
  });
  next();
});

// --- Whistlegraph prompt routes ---
// commands.json is regenerated with the site model and marks which codes may
// safely occupy AC's bare command namespace. Every work also gets the explicit
// /wg/<code> route, including names that collide with pieces such as `line`.
const WG_COMMANDS_PATH = join(PUBLIC, "whistlegraph.org", "commands.json");
let wgCommandCache = { mtime: 0, byCode: new Map() };

function whistlegraphCommand(code) {
  try {
    const mtime = statSync(WG_COMMANDS_PATH).mtimeMs;
    if (mtime !== wgCommandCache.mtime) {
      const data = JSON.parse(readFileSync(WG_COMMANDS_PATH, "utf8"));
      const commands = Array.isArray(data) ? data : data.commands || [];
      wgCommandCache = {
        mtime,
        byCode: new Map(commands.map((entry) => [String(entry.code).toLowerCase(), entry])),
      };
    }
  } catch (err) {
    return null; // Fail open to the normal AC router during deploys/rebuilds.
  }
  return wgCommandCache.byCode.get(String(code || "").toLowerCase()) || null;
}

app.use((req, res, next) => {
  if (req.method !== "GET" && req.method !== "HEAD") return next();
  const host = (req.headers.host || "").split(":")[0].toLowerCase();
  const isAc = host === "aesthetic.computer" || host === "www.aesthetic.computer";
  const isPrompt = host === "prompt.ac" || host === "www.prompt.ac";
  if (!isAc && !isPrompt) return next();

  if (/^\/whistlegraph\/?$/.test(req.path)) return res.redirect(302, "https://whistlegraph.org/");

  const explicit = req.path.match(/^\/wg\/([A-Za-z0-9]+)\/?$/);
  if (explicit) {
    const entry = whistlegraphCommand(explicit[1]);
    if (entry) return res.redirect(302, entry.url || `https://whistlegraph.org/${entry.code}`);
  }

  const bare = req.path.match(/^\/([A-Za-z0-9]+)\/?$/);
  if (bare) {
    const entry = whistlegraphCommand(bare[1]);
    if (entry?.bare) return res.redirect(302, entry.url || `https://whistlegraph.org/${entry.code}`);
  }

  // prompt.ac is shorthand for aesthetic.computer: same place, every path.
  // Caddy redirects it at the edge; this covers a request that reaches lith
  // directly.
  if (isPrompt) return res.redirect(302, `https://aesthetic.computer${req.originalUrl}`);
  next();
});

// --- Host-based rewrites that Netlify previously handled ---
// Each hosted site lives in a folder named after its domain under public/,
// so the apex would otherwise serve aesthetic.computer/nopaint.art/ai/ as a
// second front door to every site (see site-folders.mjs for the exceptions).
const SITE_FOLDERS = siteFolders(readdirSync(PUBLIC));
const CADDY_HOSTS = existsSync(join(__dirname, "Caddyfile")) ? caddyHosts(readFileSync(join(__dirname, "Caddyfile"), "utf8")) : new Set();
app.use((req, res, next) => {
  const host = (req.headers.host || "").split(":")[0].toLowerCase();

  const ownHost = siteFolderRedirect({ host, path: req.path, search: req.url.slice(req.path.length) }, { folders: SITE_FOLDERS, hosts: CADDY_HOSTS });
  if (ownHost) return res.redirect(301, ownHost);

  // Preserve branded notepat.com URLs while serving the /notepat piece.
  if ((host === "notepat.com" || host === "www.notepat.com") && req.path === "/") {
    req.url = "/notepat" + (req.url === "/" ? "" : req.url.slice(req.path.length));
  }

  // The AI studio (Note Paint) lives at notepaint.art; nopaint.art is the 2021
  // original again (Caddy serves both roots, this is the fallback).
  if (["notepaint.art", "www.notepaint.art"].includes(host) && req.path === "/") {
    res.setHeader("Cache-Control", "no-cache");
    return res.sendFile(join(PUBLIC, "nopaint.art", "ai", "index.html"));
  }

  // api.aesthetic.computer / api.prompt.ac → api-docs function (public API reference)
  if (host === "api.aesthetic.computer" || host === "api.prompt.ac") {
    if (req.path === "/" || req.path === "") {
      req.url = "/api-docs" + (req.url.includes("?") ? req.url.slice(req.url.indexOf("?")) : "");
    }
  }

  // data.aesthetic.computer → crm function (Linked Open Data / CIDOC CRM).
  // Every path under the subdomain routes to the `crm` handler, which dispatches
  // by path internally (landing, /@handle, /painting, /piece, /mood, /sparql).
  if (host === "data.aesthetic.computer" || host === "data.prompt.ac") {
    if (!req.path.startsWith("/api/crm")) {
      req.url = "/api/crm" + (req.url === "/" ? "" : req.url);
    }
  }

  next();
});

// --- Load Netlify functions ---
const functions = {};
const functionFiles = {};   // name → absolute file path (DEV hot-reload)
const functionMtimes = {};  // name → last-loaded mtimeMs (DEV hot-reload)

// Scripts that call process.exit() at import time — not API functions.
const SKIP = new Set(["backfill-painting-codes", "test-tv-hits"]);

// Import one function file and register its handler. In DEV, `bust` appends a
// cache-busting query so re-imports actually pick up edits (ESM caches by URL,
// so without this the first import of e.g. index.mjs is frozen for the life of
// the process — which is why boot-canvas edits never showed up locally).
async function loadFunction(file, bust = false) {
  if (!file.endsWith(".mjs") && !file.endsWith(".js")) return;
  const name = file.replace(/\.(mjs|js)$/, "");
  if (SKIP.has(name)) return;
  try {
    const full = join(FN_DIR, file);
    const spec = pathToFileURL(full).href + (bust ? `?v=${Date.now()}` : "");
    const mod = await import(spec);
    let registered = false;
    if (mod.handler) {
      // Netlify Functions v1: export { handler }
      functions[name] = mod.handler;
      registered = true;
    } else if (mod.default && typeof mod.default === "function") {
      // Netlify Functions v2: export default async (req) => { ... }
      // Wrap v2 handler to match v1 event/context signature
      const v2fn = mod.default;
      functions[name] = async (event, context) => {
        // V2 functions receive a Request-like object; build one from the event
        const url = event.rawUrl || `http://localhost${event.path || "/"}`;
        const req = new Request(url, {
          method: event.httpMethod,
          headers: event.headers,
          body: event.httpMethod !== "GET" && event.httpMethod !== "HEAD" ? event.body : undefined,
        });
        req.query = event.queryStringParameters;
        const resp = await v2fn(req, context);
        // V2 returns a Web Response object. Binary bodies (og-image's
        // proxied thumbnails) go through as base64: text() would swap every
        // invalid UTF-8 byte for U+FFFD and ship a broken image.
        const headers = {};
        resp.headers.forEach((v, k) => { headers[k] = v; });
        const type = headers["content-type"] || "";
        if (resp.body && !/^text\/|json|javascript|xml|svg|x-www-form-urlencoded/i.test(type) && type) {
          const bytes = Buffer.from(await resp.arrayBuffer());
          return { statusCode: resp.status, headers, body: bytes.toString("base64"), isBase64Encoded: true };
        }
        return { statusCode: resp.status, headers, body: await resp.text() };
      };
      registered = true;
    }
    if (registered && DEV) {
      functionFiles[name] = full;
      try { functionMtimes[name] = statSync(full).mtimeMs; } catch {}
    }
  } catch (err) {
    console.warn(`  skip: ${name} (${err.message})`);
  }
}

// ⏩ Production loads lazily (2026-12-03, @jeffrey: shorten the deploy).
// Importing all ~258 handlers took ~3 s of lith's ~4.8 s start-up, and Caddy
// holds every request until lith listens. Now a few handlers load before it
// listens; every other one is a placeholder that imports its file on first
// call, and the rest are imported in the background once lith listens, so the
// set of loaded handlers matches eager loading within seconds. Imports run
// one at a time, as the eager loop did: two at once let screenshot.js
// require() shell.mjs while shell.mjs was still being evaluated, and it
// failed (a35af685e8, reverted). DEV keeps loading everything eagerly.
// (aesel-musical-jev and whistlegraph are imported again below for their sockets: loaded here, those imports find them done.)
const PREWARM = ["index", "oskiewar-replays", "version", "session", "handle", "user", "aesel-musical-jev", "whistlegraph"];
let importChain = Promise.resolve();
const pending = new Map(); // name → file, not yet imported
function ensureFunction(name) {
  const file = pending.get(name);
  if (!file) return Promise.resolve(functions[name]);
  const done = importChain.then(async () => {
    if (!pending.has(name)) return;
    pending.delete(name);
    delete functions[name];          // the placeholder; loadFunction sets the handler if the file exports one
    await loadFunction(file);
  }).then(() => functions[name]);
  importChain = done.catch(() => {});
  return done;
}
// A file is listed when its source could export a handler (v1 `handler` or v2
// `export default`); one that turns out not to is dropped at first import.
function exportsHandler(file) {
  try { return /export\s+(const|let|var|async\s+function|function)\s+handler\b|export\s*\{[^}]*\bhandler\b|exports\.handler|module\.exports|export\s+default\b/.test(readFileSync(join(FN_DIR, file), "utf8")); }
  catch { return false; }
}
if (DEV) {
  for (const file of readdirSync(FN_DIR)) await loadFunction(file);
  console.log(`Loaded ${Object.keys(functions).length} functions`);
} else {
  for (const file of readdirSync(FN_DIR)) {
    if (!file.endsWith(".mjs") && !file.endsWith(".js")) continue;
    const name = file.replace(/\.(mjs|js)$/, "");
    if (SKIP.has(name) || !exportsHandler(file)) continue;
    pending.set(name, file);
    // Callers that hold functions[name] directly (media routes, index) get a
    // placeholder that loads the real handler and hands the call on.
    functions[name] = async (event, context) => {
      const handler = await ensureFunction(name);
      if (!handler) return { statusCode: 404, body: "Function not found: " + name };
      return handler(event, context);
    };
  }
  for (const name of PREWARM) if (pending.has(name)) await ensureFunction(name);
  console.log(`Listed ${Object.keys(functions).length} functions; ${PREWARM.length} loaded, the rest load on first call`);
}
// Called once lith listens (below): imports what no request has asked for yet.
async function warmRemainingFunctions() {
  if (DEV) return;
  const started = Date.now();
  for (const name of [...pending.keys()]) {
    await ensureFunction(name);
    await new Promise((resolve) => setImmediate(resolve)); // let waiting requests run between imports
  }
  console.log(`Loaded ${Object.keys(functions).length} functions (background, ${Date.now() - started} ms)`);
}

// 🔁 DEV hot-reload: re-import the requested function before dispatching so
// source edits (e.g. index.mjs boot HTML) show up without restarting. We reload
// on a short throttle rather than trusting fs.watch/inotify OR file mtime —
// BOTH are unreliable on WSL2 / Docker bind mounts (events don't fire, mtime
// lags). Throttling bounds the cost: a burst of requests re-imports a given
// function at most ~twice/sec, and only the function actually being hit.
const lastReloadAt = {};
async function freshHandler(name) {
  if (DEV && functionFiles[name]) {
    const now = Date.now();
    if (now - (lastReloadAt[name] || 0) > 500) {
      lastReloadAt[name] = now;
      try {
        await loadFunction(functionFiles[name].slice(FN_DIR.length + 1), true);
      } catch {}
    }
  }
  // (Production: the real handler, imported now if this is its first call; undefined → 404 as before.)
  return pending.has(name) ? ensureFunction(name) : functions[name];
}
if (DEV) console.log("🔁 DEV: netlify functions hot-reload (per-request, throttled)");

// --- Netlify event adapter ---
function toEvent(req) {
  // Reconstruct body as string (Netlify handlers expect string or null).
  // Prefer rawBody when available — it preserves the exact bytes the client
  // sent, which is critical for webhook signature verification (Stripe, etc.).
  let body = null;
  if (req.rawBody) {
    body = Buffer.isBuffer(req.rawBody)
      ? req.rawBody.toString("utf-8")
      : String(req.rawBody);
  } else if (req.body) {
    const contentType = (req.headers["content-type"] || "").toLowerCase();
    body =
      typeof req.body === "string"
        ? req.body
        : Buffer.isBuffer(req.body)
          ? req.body.toString("utf-8")
          // Preserve HTML form posts as urlencoded strings so legacy handlers
          // using URLSearchParams(event.body) continue to work after lith.
          : contentType.includes("application/x-www-form-urlencoded")
            ? new URLSearchParams(
                Object.entries(req.body).flatMap(([key, value]) =>
                  Array.isArray(value)
                    ? value.map((item) => [key, item])
                    : [[key, value]],
                ),
              ).toString()
          : JSON.stringify(req.body);
  }

  return {
    httpMethod: req.method,
    headers: req.headers,
    body,
    rawBody: req.rawBody ?? req.body,
    queryStringParameters: req.query || {},
    path: req.path,
    rawUrl: `${req.protocol}://${req.get("host")}${req.originalUrl}`,
    isBase64Encoded: false,
  };
}

// --- Function handler ---
async function handleFunction(req, res) {
  const name = req.params.fn;
  const handler = await freshHandler(name);
  if (!handler) {
    recordCall(name || "unknown", 0, 404, req.path, req.method, "Function not found");
    return res.status(404).send("Function not found: " + name);
  }

  // Netlify-style background functions: filename ends in `-background`. The
  // Netlify runtime responds 202 immediately and keeps the handler running
  // asynchronously. lith must do the same or callers that `await` the
  // invocation (e.g. keep-prepare → keep-prepare-background) hang until the
  // full pipeline completes, blocking the client request.
  if (name.endsWith("-background")) {
    const event = toEvent(req);
    const context = { clientContext: {} };
    const t0 = Date.now();
    res.status(202).send("");
    handler(event, context)
      .then((result) => {
        recordCall(name, Date.now() - t0, result?.statusCode || 202, req.path, req.method, null);
      })
      .catch((err) => {
        recordCall(name, Date.now() - t0, 500, req.path, req.method, err?.message);
        console.error(`fn/${name} background error:`, err);
      });
    return;
  }

  // Check response cache (GET only, with matching query string)
  // KidLisp list and stats reads scan the whole corpus in the Datomic sidecar
  // (256 MB heap); a minute's cache keeps a busy page from exhausting it.
  // Single-code lookups and `since` polls stay live.
  const kidlispList = name === "store-kidlisp" && (req.query.recent || req.query.stats) && !req.query.since;
  const ttl = CACHE_TTLS[name] || (kidlispList ? 60_000 : 0);
  if (ttl && req.method === "GET") {
    const cacheKey = `${name}:${req.originalUrl}`;
    const cached = responseCache.get(cacheKey);
    if (cached && cached.expires > Date.now()) {
      recordCall(name, 0, cached.statusCode, req.path, req.method, null);
      if (cached.headers) res.set(cached.headers);
      res.set("X-Lith-Cache", "HIT");
      return res.status(cached.statusCode).send(cached.body);
    }
  }

  const t0 = Date.now();
  try {
    const event = toEvent(req);
    const context = { clientContext: {} };
    const result = await handler(event, context);

    const statusCode = result.statusCode || 200;
    const ms = Date.now() - t0;
    recordCall(name, ms, statusCode, req.path, req.method, statusCode >= 500 ? result.body : null);

    if (result.headers) res.set(result.headers);
    if (result.multiValueHeaders) {
      for (const [k, vals] of Object.entries(result.multiValueHeaders)) {
        for (const v of vals) res.append(k, v);
      }
    }

    // Handle ReadableStream bodies (from streaming functions like ask, keep-mint)
    if (result.body && typeof result.body === "object" && typeof result.body.getReader === "function") {
      res.status(statusCode);
      return sendStream(res, result.body).catch((err) => {
        if (res.destroyed) return;
        console.error(`fn/${name} stream error:`, err);
        res.destroy(err);
      });
    }

    // Store in cache if cacheable
    if (ttl && req.method === "GET" && statusCode < 400) {
      const cacheKey = `${name}:${req.originalUrl}`;
      responseCache.set(cacheKey, {
        body: result.isBase64Encoded ? Buffer.from(result.body, "base64") : result.body,
        headers: result.headers,
        statusCode,
        expires: Date.now() + ttl,
      });
    }

    if (result.isBase64Encoded) {
      res.status(statusCode).send(Buffer.from(result.body, "base64"));
    } else {
      res.status(statusCode).send(result.body);
    }
  } catch (err) {
    const ms = Date.now() - t0;
    recordCall(name, ms, 500, req.path, req.method, err.message);
    console.error(`fn/${name} error:`, err);
    res.status(500).send("Internal Server Error");
  }
}

// Resolve function name from URL params
function resolveFunction(req) {
  return resolveFunctionName(req.params.fn, req.params.rest, functions);
}

// --- Function handler (updated to use resolveFunction) ---
async function handleFunctionResolved(req, res) {
  req.params.fn = resolveFunction(req);
  return handleFunction(req, res);
}

// --- Deploy webhook (POST /lith/deploy?secret=...) ---
import { execFile, spawn, spawnSync } from "child_process";
import { createHmac, timingSafeEqual } from "crypto";
const DEPLOY_SECRET = process.env.DEPLOY_SECRET || "";
const DEPLOY_BRANCHES = (process.env.DEPLOY_BRANCHES || process.env.DEPLOY_BRANCH || "main,master")
  .split(",")
  .map((branch) => branch.trim())
  .filter(Boolean);
const DEFAULT_DEPLOY_BRANCH = DEPLOY_BRANCHES[0] || "main";
let deployInProgress = false;
let queuedDeployBranch = null;

function normalizeDeployBranch(branch) {
  if (typeof branch !== "string") return null;
  const trimmed = branch.trim();
  if (!trimmed) return null;
  if (!/^[A-Za-z0-9._/-]+$/.test(trimmed)) return null;
  return trimmed;
}

function branchFromRef(ref) {
  if (typeof ref !== "string") return null;
  const prefix = "refs/heads/";
  if (!ref.startsWith(prefix)) return null;
  return normalizeDeployBranch(ref.slice(prefix.length));
}

function requestedDeployBranch(req) {
  const fromRef = branchFromRef(req.body?.ref);
  if (fromRef) return fromRef;
  return (
    normalizeDeployBranch(req.query.branch) ||
    normalizeDeployBranch(req.headers["x-deploy-branch"]) ||
    DEFAULT_DEPLOY_BRANCH
  );
}

function verifyDeploy(req) {
  // GitHub HMAC signature (webhook secret)
  const sig = req.headers["x-hub-signature-256"];
  if (sig && DEPLOY_SECRET) {
    const rawBody = Buffer.isBuffer(req.rawBody)
      ? req.rawBody
      : Buffer.from(
          typeof req.body === "string" ? req.body : JSON.stringify(req.body ?? {}),
          "utf8",
        );
    const hmac = createHmac("sha256", DEPLOY_SECRET)
      .update(rawBody)
      .digest("hex");
    const expected = `sha256=${hmac}`;
    if (sig.length === expected.length &&
        timingSafeEqual(Buffer.from(sig), Buffer.from(expected))) {
      return true;
    }
  }
  // Fallback: query param or header (manual triggers)
  const plain = req.query.secret || req.headers["x-deploy-secret"];
  return plain === DEPLOY_SECRET;
}

function runDeploy(branch) {
  deployInProgress = true;
  console.log(`[deploy] starting branch=${branch}`);

  execFile(
    "/opt/ac/lith/webhook.sh",
    {
      timeout: 120000,
      env: { ...process.env, DEPLOY_BRANCH: branch },
    },
    (err, stdout, stderr) => {
      deployInProgress = false;

      if (stdout?.trim()) {
        console.log(`[deploy][${branch}] ${stdout.trim()}`);
      }
      if (stderr?.trim()) {
        console.error(`[deploy][${branch}] ${stderr.trim()}`);
      }
      if (err) {
        console.error(`[deploy] failed for ${branch}:`, err.message);
      }

      if (queuedDeployBranch) {
        const nextBranch = queuedDeployBranch;
        queuedDeployBranch = null;
        setImmediate(() => runDeploy(nextBranch));
      }
    },
  );
}

app.post("/lith/deploy", (req, res) => {
  if (!DEPLOY_SECRET || !verifyDeploy(req)) {
    return res.status(401).send("Unauthorized");
  }

  const githubEvent = req.headers["x-github-event"];
  if (githubEvent === "ping") {
    return res.send("pong");
  }
  if (githubEvent && githubEvent !== "push") {
    return res.send(`Ignored GitHub event: ${githubEvent}`);
  }

  const ref = req.body?.ref;
  const branch = requestedDeployBranch(req);
  if (!DEPLOY_BRANCHES.includes(branch)) {
    const detail = ref || branch;
    return res.send(`Ignored non-deploy branch: ${detail}`);
  }

  if (deployInProgress) {
    queuedDeployBranch = branch;
    return res.status(202).send(`Deploy queued for ${branch}`);
  }

  runDeploy(branch);
  res.status(202).send(`Deploy started for ${branch}`);
});

// --- gym.anthonyzollo.com single-file publisher ---
// The site lives outside the git checkout so routine lith deploys cannot
// overwrite it. Anthony publishes a complete HTML document with a dedicated
// bearer token; the temporary-file rename keeps readers from seeing a partial
// upload.
const GYM_SITE_DIR = process.env.GYM_SITE_DIR || "/var/lib/aesthetic-computer/gym.anthonyzollo.com";
const GYM_HISTORY_DIR = process.env.GYM_HISTORY_DIR || "/var/lib/aesthetic-computer/gym-history.git";
const GYM_PUBLISH_TOKEN = process.env.GYM_PUBLISH_TOKEN || "";

function authorizeGym(req, res) {
  const host = (req.headers.host || "").split(":")[0].toLowerCase();
  if (host !== "gym.anthonyzollo.com") {
    res.status(404).send("Not found");
    return false;
  }

  const authorization = req.get("authorization") || "";
  if (!GYM_PUBLISH_TOKEN || authorization !== `Bearer ${GYM_PUBLISH_TOKEN}`) {
    res.status(401).set("WWW-Authenticate", "Bearer").json({ error: "Unauthorized" });
    return false;
  }
  return true;
}

function gymGit(args) {
  const result = spawnSync("git", [
    `--git-dir=${GYM_HISTORY_DIR}`,
    `--work-tree=${GYM_SITE_DIR}`,
    ...args,
  ], { encoding: "utf8" });
  if (result.status !== 0) throw new Error((result.stderr || result.stdout || "git command failed").trim());
  return result.stdout.trim();
}

function ensureGymHistory() {
  if (!existsSync(GYM_HISTORY_DIR)) {
    mkdirSync(dirname(GYM_HISTORY_DIR), { recursive: true });
    const initialized = spawnSync("git", ["init", "--bare", "--initial-branch=main", GYM_HISTORY_DIR], { encoding: "utf8" });
    if (initialized.status !== 0) throw new Error((initialized.stderr || "git init failed").trim());
  }
  gymGit(["config", "user.name", "gym.anthonyzollo.com publisher"]);
  gymGit(["config", "user.email", "publisher@gym.anthonyzollo.com"]);
}

function commitGymHtml(message) {
  ensureGymHistory();
  gymGit(["add", "--", "index.html"]);
  const changed = spawnSync("git", [
    `--git-dir=${GYM_HISTORY_DIR}`,
    `--work-tree=${GYM_SITE_DIR}`,
    "diff", "--cached", "--quiet",
  ]);
  if (changed.status === 1) gymGit(["commit", "-m", message]);
  else if (changed.status !== 0) throw new Error("git diff failed");
  return gymGit(["rev-parse", "--short", "HEAD"]);
}

function installGymHtml(html) {
  mkdirSync(GYM_SITE_DIR, { recursive: true });
  const temporary = join(GYM_SITE_DIR, `.index.html.${process.pid}.tmp`);
  writeFileSync(temporary, html, { mode: 0o644 });
  renameSync(temporary, join(GYM_SITE_DIR, "index.html"));
}

app.put("/api/publish-gym", (req, res) => {
  if (!authorizeGym(req, res)) return;

  const html = Buffer.isBuffer(req.body) ? req.body : req.rawBody;
  if (!html?.length) return res.status(400).json({ error: "Send index.html as the request body" });
  if (html.length > 5 * 1024 * 1024) return res.status(413).json({ error: "HTML exceeds 5 MB" });

  const publishedAt = new Date().toISOString();
  installGymHtml(html);
  let revision;
  try {
    revision = commitGymHtml(`Publish ${publishedAt} (${html.length} bytes)`);
  } catch (error) {
    console.error("[gym-publish] history commit failed:", error.message);
    return res.status(500).json({ error: "Page published, but history commit failed" });
  }

  console.log(`[gym-publish] ${html.length} bytes published as ${revision}`);
  res.set("Cache-Control", "no-store").json({
    ok: true,
    bytes: html.length,
    revision,
    url: "https://gym.anthonyzollo.com/",
    publishedAt,
  });
});

app.get("/api/history-gym", (req, res) => {
  if (!authorizeGym(req, res)) return;
  try {
    ensureGymHistory();
    const output = gymGit(["log", "-50", "--date=iso-strict", "--pretty=format:%h%x09%aI%x09%s"]);
    const history = output ? output.split("\n").map((line) => {
      const [revision, publishedAt, ...message] = line.split("\t");
      return { revision, publishedAt, message: message.join("\t") };
    }) : [];
    res.set("Cache-Control", "no-store").json({ history });
  } catch (error) {
    if (error.message.includes("does not have any commits")) return res.json({ history: [] });
    console.error("[gym-history]", error.message);
    res.status(500).json({ error: "Could not read history" });
  }
});

app.post("/api/rewind-gym", (req, res) => {
  if (!authorizeGym(req, res)) return;
  const revision = String(req.body?.revision || "");
  if (!/^(?:HEAD(?:~[1-9][0-9]*)?|[0-9a-f]{7,40})$/.test(revision)) {
    return res.status(400).json({ error: "revision must be HEAD~N or a 7–40 character commit hash" });
  }
  try {
    ensureGymHistory();
    const shown = spawnSync("git", [
      `--git-dir=${GYM_HISTORY_DIR}`,
      "show", `${revision}:index.html`,
    ], { maxBuffer: 6 * 1024 * 1024 });
    if (shown.status !== 0) return res.status(404).json({ error: "Revision not found" });
    installGymHtml(shown.stdout);
    const restoredAs = commitGymHtml(`Rewind to ${revision} at ${new Date().toISOString()}`);
    res.set("Cache-Control", "no-store").json({
      ok: true,
      restoredFrom: revision,
      revision: restoredAs,
      url: "https://gym.anthonyzollo.com/",
    });
  } catch (error) {
    console.error("[gym-rewind]", error.message);
    res.status(500).json({ error: "Could not rewind site" });
  }
});

// --- Routes ---

app.get(["/lith", "/lith/"], (_req, res) => {
  res.redirect(302, "/lith/stats");
});

// --- Lith stats API (consumed by silo dashboard) ---
app.use(["/lith/stats", "/lith/errors", "/lith/requests", "/lith/traffic"], operationsAuth());

app.get("/lith/stats", (req, res) => {
  const uptime = Math.floor((Date.now() - BOOT_TIME) / 1000);
  const mem = process.memoryUsage();
  const sorted = Object.entries(fnStats)
    .map(([name, s]) => ({ name, ...s, avgMs: s.calls ? Math.round(s.totalMs / s.calls) : 0 }))
    .sort((a, b) => b.calls - a.calls);

  res.json({
    uptime,
    boot: new Date(BOOT_TIME).toISOString(),
    functionsLoaded: Object.keys(functions).length,
    memory: { rss: Math.round(mem.rss / 1048576), heap: Math.round(mem.heapUsed / 1048576) },
    totals: {
      calls: sorted.reduce((s, f) => s + f.calls, 0),
      errors: sorted.reduce((s, f) => s + f.errors, 0),
    },
    functions: sorted,
  });
});

app.get("/lith/errors", (req, res) => {
  const limit = Math.min(parseInt(req.query.limit) || 100, MAX_ERROR_LOG);
  res.json({ errors: errorLog.slice(0, limit), total: errorLog.length });
});

app.get("/lith/requests", (req, res) => {
  const limit = Math.min(parseInt(req.query.limit) || 100, MAX_REQUEST_LOG);
  const fn = req.query.fn;
  const filtered = fn ? requestLog.filter((r) => r.fn === fn) : requestLog;
  res.json({ requests: filtered.slice(0, limit), total: filtered.length });
});

// --- Caddy access log summary (for silo dashboard) ---
app.get("/lith/traffic", async (req, res) => {
  try {
    const logPath = "/var/log/caddy/access.log";
    const lines = readFileSync(logPath, "utf-8").trim().split("\n").filter(Boolean);
    const recent = lines.slice(-500); // last 500 entries
    const byPath = {}, byHost = {}, byStatus = {};
    let total = 0;

    for (const line of recent) {
      try {
        const d = JSON.parse(line);
        const r = d.request || {};
        const uri = (r.uri || "/").split("?")[0];
        const host = r.host || "unknown";
        const status = String(d.status || 0);
        // Aggregate by first path segment
        const seg = "/" + (uri.split("/")[1] || "");
        byPath[seg] = (byPath[seg] || 0) + 1;
        byHost[host] = (byHost[host] || 0) + 1;
        byStatus[status] = (byStatus[status] || 0) + 1;
        total++;
      } catch {}
    }

    const sortDesc = (obj) => Object.entries(obj).sort((a, b) => b[1] - a[1]);
    res.json({
      total,
      logLines: lines.length,
      byPath: sortDesc(byPath).slice(0, 30),
      byHost: sortDesc(byHost).slice(0, 20),
      byStatus: sortDesc(byStatus),
    });
  } catch (err) {
    res.json({ total: 0, error: err.message });
  }
});

// --- Farcaster Frame endpoint for KidLisp pieces ---
app.get("/frame/:piece", async (req, res) => {
  const piece = req.params.piece.startsWith("$") ? req.params.piece : `$${req.params.piece}`;
  const code = piece.slice(1);
  const base = "https://aesthetic.computer";
  const pieceUrl = `${base}/${piece}`;
  const keepUrl = `https://keep.kidlisp.com/${code}`;

  // Try to get thumbnail from oven cache
  const thumbUrl = `https://oven.aesthetic.computer/grab/webp/600/400/${piece}`;
  // Fallback OG image
  const ogImage = `https://oven.aesthetic.computer/kidlisp-og.png`;

  const frameEmbed = JSON.stringify({
    version: "1",
    imageUrl: thumbUrl,
    button: {
      title: `View ${piece}`,
      action: {
        type: "launch_frame",
        url: pieceUrl,
        name: `KidLisp ${piece}`,
        splashImageUrl: "https://assets.aesthetic.computer/kidlisp-favicon.gif",
        splashBackgroundColor: "#000000",
      },
    },
  });

  res.setHeader("Content-Type", "text/html; charset=utf-8");
  res.send(`<!DOCTYPE html>
<html>
<head>
  <meta charset="utf-8">
  <meta property="og:title" content="${piece} — KidLisp" />
  <meta property="og:description" content="A KidLisp piece on Aesthetic Computer" />
  <meta property="og:image" content="${thumbUrl}" />
  <meta property="og:url" content="${pieceUrl}" />
  <meta property="fc:frame" content='${frameEmbed.replace(/'/g, "&#39;")}' />
  <meta name="fc:frame" content='${frameEmbed.replace(/'/g, "&#39;")}' />
  <title>${piece} — KidLisp</title>
</head>
<body>
  <h1>${piece}</h1>
  <p><a href="${pieceUrl}">View on Aesthetic Computer</a></p>
  <p><a href="${keepUrl}">Keep on KidLisp</a></p>
</body>
</html>`);
});

// --- /api/os-release-upload (ports Netlify edge function os-release-upload.js) ---
app.post("/api/os-release-upload", async (req, res) => {
  const { createHmac } = await import("crypto");

  // Auth: verify AC token
  const authHeader = req.headers["authorization"] || "";
  const token = authHeader.startsWith("Bearer ") ? authHeader.slice(7).trim() : "";
  if (!token) return res.status(401).json({ error: "Missing Authorization: Bearer <ac_token>" });

  let user;
  try {
    const uiRes = await fetch("https://hi.aesthetic.computer/userinfo", {
      headers: { Authorization: `Bearer ${token}` },
    });
    if (!uiRes.ok) throw new Error(`Auth0 ${uiRes.status}`);
    user = await uiRes.json();
  } catch (err) {
    return res.status(401).json({ error: `Auth failed: ${err.message}` });
  }

  const userSub = user.sub || "unknown";
  const userName = user.name || user.nickname || userSub;

  const accessKey = process.env.DO_SPACES_KEY || process.env.ART_KEY;
  const secretKey = process.env.DO_SPACES_SECRET || process.env.ART_SECRET;
  if (!accessKey || !secretKey) return res.status(503).json({ error: "Spaces creds not configured" });

  const bucket = "releases-aesthetic-computer";
  const host = `${bucket}.sfo3.digitaloceanspaces.com`;

  const buildName = req.headers["x-build-name"] || `upload-${Date.now()}`;
  const gitHash = req.headers["x-git-hash"] || "unknown";
  const buildTs = req.headers["x-build-ts"] || new Date().toISOString().slice(0, 16);
  const commitMsg = req.headers["x-commit-msg"] || "";
  const version = `${buildName} ${gitHash}-${buildTs}`;

  function presignUrl(key, contentType, expiresSec = 900) {
    const expires = Math.floor(Date.now() / 1000) + expiresSec;
    const stringToSign = `PUT\n\n${contentType}\n${expires}\nx-amz-acl:public-read\n/${bucket}/${key}`;
    const sig = createHmac("sha1", secretKey).update(stringToSign).digest("base64");
    return `https://${host}/${key}?AWSAccessKeyId=${encodeURIComponent(accessKey)}&Expires=${expires}&Signature=${encodeURIComponent(sig)}&x-amz-acl=public-read`;
  }

  async function s3Put(key, body, contentType) {
    const dateStr = new Date().toUTCString();
    const stringToSign = `PUT\n\n${contentType}\n${dateStr}\nx-amz-acl:public-read\n/${bucket}/${key}`;
    const sig = createHmac("sha1", secretKey).update(stringToSign).digest("base64");
    const putRes = await fetch(`https://${host}/${key}`, {
      method: "PUT",
      headers: { Date: dateStr, "Content-Type": contentType, "x-amz-acl": "public-read", Authorization: `AWS ${accessKey}:${sig}` },
      body: typeof body === "string" ? body : body,
    });
    if (!putRes.ok) {
      const text = await putRes.text();
      throw new Error(`S3 PUT ${key}: ${putRes.status} ${text.slice(0, 200)}`);
    }
  }

  async function loadMachineTokenSecret() {
    try {
      const connStr = process.env.MONGODB_CONNECTION_STRING;
      if (!connStr) return null;
      const { MongoClient } = await import("mongodb");
      const client = new MongoClient(connStr);
      await client.connect();
      const dbName = process.env.MONGODB_NAME || "aesthetic";
      const doc = await client.db(dbName).collection("secrets").findOne({ _id: "machine-token" });
      await client.close();
      return doc?.secret || null;
    } catch (e) {
      console.error("[os-release-upload] Failed to load machine-token secret:", e.message);
      return null;
    }
  }

  async function generateDeviceToken(sub, handle) {
    const secret = await loadMachineTokenSecret();
    if (!secret) return null;
    const payload = { sub, handle, iat: Math.floor(Date.now() / 1000) };
    const payloadB64 = Buffer.from(JSON.stringify(payload)).toString("base64url");
    const sigB64 = createHmac("sha256", secret).update(payloadB64).digest("base64url");
    return `${payloadB64}.${sigB64}`;
  }

  const isFinalize = req.headers["x-finalize"] === "true";

  if (isFinalize) {
    const sha256 = req.headers["x-sha256"] || "unknown";
    const size = parseInt(req.headers["x-size"] || "0", 10);
    try {
      const versionWithSize = `${version}\n${size}`;
      await Promise.all([
        s3Put("os/native-notepat-latest.version", versionWithSize, "text/plain"),
        s3Put("os/native-notepat-latest.sha256", sha256, "text/plain"),
      ]);
      let releases = { releases: [] };
      try {
        const existing = await fetch(`https://${host}/os/releases.json`);
        if (existing.ok) releases = await existing.json();
      } catch { /* first release */ }
      const userHandle = req.headers["x-handle"] || user.nickname || user.name || userName;
      releases.releases = releases.releases || [];
      for (const r of releases.releases) r.deprecated = true;
      releases.releases.unshift({
        version, name: buildName, sha256, size, git_hash: gitHash, build_ts: buildTs,
        commit_msg: commitMsg, user: userSub, handle: userHandle,
        url: `https://${host}/os/native-notepat-latest.vmlinuz`,
        archive_url: `https://${host}/os/builds/${buildName}.vmlinuz`,
      });
      releases.releases = releases.releases.slice(0, 50);
      releases.latest = version;
      releases.latest_name = buildName;
      const deviceToken = await generateDeviceToken(userSub, userHandle);
      if (deviceToken) releases.device_token = deviceToken;
      await s3Put("os/releases.json", JSON.stringify(releases, null, 2), "application/json");
      return res.json({ ok: true, name: buildName, version, sha256, size, url: `https://${host}/os/native-notepat-latest.vmlinuz`, user: userSub, userName, deviceToken: !!deviceToken });
    } catch (err) {
      return res.status(500).json({ error: `Finalize failed: ${err.message}` });
    }
  }

  if (req.headers["x-versioned-upload"] === "true") {
    try {
      const versionedKey = req.headers["x-versioned-key"] || `os/builds/${buildName}.vmlinuz`;
      return res.json({ step: "versioned-upload", versioned_put_url: presignUrl(versionedKey, "application/octet-stream", 1800), key: versionedKey, user: userSub });
    } catch (err) {
      return res.status(500).json({ error: `Versioned presign failed: ${err.message}` });
    }
  }

  if (req.headers["x-manifest-upload"] === "true") {
    try {
      return res.json({ step: "manifest-upload", manifest_put_url: presignUrl("os/latest-manifest.json", "application/json"), user: userSub });
    } catch (err) {
      return res.status(500).json({ error: `Manifest presign failed: ${err.message}` });
    }
  }

  if (req.headers["x-template-upload"] === "true") {
    try {
      return res.json({ step: "template-upload", image_put_url: presignUrl("os/native-notepat-latest.img", "application/octet-stream"), user: userSub });
    } catch (err) {
      return res.status(500).json({ error: `Template presign failed: ${err.message}` });
    }
  }

  // Step 1: Return presigned URL for vmlinuz upload
  try {
    return res.json({ step: "upload", vmlinuz_put_url: presignUrl("os/native-notepat-latest.vmlinuz", "application/octet-stream"), version, user: userSub, userName });
  } catch (err) {
    return res.status(500).json({ error: `Presign failed: ${err.message}` });
  }
});

// A single RAX RADIO service owns the upstream connections across web workers.
if (process.env.AC_RADIO_ORIGIN) {
  app.get(["/api/radio-live/:station", "/api/radio-captions/:station", "/api/ac-radio-now-playing", "/api/rax-radio-now-playing", "/rax-radio/transition.mp3", "/rax-radio/jeffrey.mp3", "/ac-radio/transition.mp3", "/ac-radio/jeffrey.mp3"], async (req, res) => {
    if (req.params.station && !["ac", "rax", "kpbj", "r8dio"].includes(req.params.station)) {
      return res.sendStatus(404);
    }
    const abort = new AbortController();
    res.once("close", () => abort.abort());
    try {
      const upstream = await fetch(new URL(req.path, process.env.AC_RADIO_ORIGIN), {
        method: req.method, signal: abort.signal, headers: req.headers.range ? { Range: req.headers.range } : {},
      });
      res.status(upstream.status);
      for (const name of ["content-range", "accept-ranges", "content-length"]) {
        if (upstream.headers.has(name)) res.set(name, upstream.headers.get(name));
      }
      res.set("Content-Type", upstream.headers.get("content-type") || "audio/mpeg");
      res.set("Cache-Control", "no-store");
      res.set("X-Accel-Buffering", "no");
      if (upstream.body) await sendStream(res, upstream.body);
      else res.end();
    } catch {
      if (!res.destroyed && !res.headersSent) res.sendStatus(503);
      else if (!res.destroyed) res.end();
    }
  });
}

// --- /api/os-image (ports Netlify edge function os-image.js) ---
app.get("/api/os-image", async (req, res) => {
  const authHeader = req.headers["authorization"] || "";
  if (!authHeader) return res.status(401).json({ error: "Authorization required. Log in at aesthetic.computer first." });

  try {
    const search = new URLSearchParams(req.query || {}).toString();
    const ovenUrl = "https://oven.aesthetic.computer/os-image" + (search ? `?${search}` : "");
    const ovenRes = await fetch(ovenUrl, {
      headers: { Authorization: authHeader },
    });
    res.status(ovenRes.status);
    res.set("Content-Type", ovenRes.headers.get("content-type") || "application/octet-stream");
    if (ovenRes.headers.get("content-disposition")) res.set("Content-Disposition", ovenRes.headers.get("content-disposition"));
    if (ovenRes.headers.get("content-length")) res.set("Content-Length", ovenRes.headers.get("content-length"));
    if (ovenRes.headers.get("x-ac-os-requested-layout")) res.set("X-AC-OS-Requested-Layout", ovenRes.headers.get("x-ac-os-requested-layout"));
    if (ovenRes.headers.get("x-ac-os-layout")) res.set("X-AC-OS-Layout", ovenRes.headers.get("x-ac-os-layout"));
    if (ovenRes.headers.get("x-ac-os-fallback")) res.set("X-AC-OS-Fallback", ovenRes.headers.get("x-ac-os-fallback"));
    if (ovenRes.headers.get("x-ac-os-fallback-reason")) res.set("X-AC-OS-Fallback-Reason", ovenRes.headers.get("x-ac-os-fallback-reason"));
    if (ovenRes.headers.get("x-build")) res.set("X-Build", ovenRes.headers.get("x-build"));
    if (ovenRes.headers.get("x-patch")) res.set("X-Patch", ovenRes.headers.get("x-patch"));
    res.set("Access-Control-Allow-Origin", "*");
    const { Readable } = await import("stream");
    Readable.fromWeb(ovenRes.body).pipe(res);
  } catch (err) {
    return res.status(502).json({ error: `Oven unavailable: ${err.message}` });
  }
});

// --- /api/pack-html, /api/bundle-html, /api/os (proxy to oven) ---
// netlify.toml used status=200 rewrites for these; on lith we must proxy
// explicitly since no `pack-html` / `os` netlify function exists. The
// ableton.mjs offline-amxd builder + `pack` / `m4d` prompt commands all
// depend on pack-html reaching oven's /pack-html?format=m4d endpoint.
async function proxyToOven(ovenPath, req, res) {
  try {
    const search = new URLSearchParams(req.query || {}).toString();
    const ovenUrl = `https://oven.aesthetic.computer${ovenPath}` + (search ? `?${search}` : "");
    const fwdHeaders = {};
    if (req.headers.authorization) fwdHeaders.Authorization = req.headers.authorization;
    if (req.headers.accept) fwdHeaders.Accept = req.headers.accept;
    const ovenRes = await fetch(ovenUrl, { method: "GET", headers: fwdHeaders });
    res.status(ovenRes.status);
    const forward = [
      "content-type", "content-disposition", "content-length", "cache-control",
      "etag", "last-modified",
      "x-ac-os-requested-layout", "x-ac-os-layout",
      "x-ac-os-fallback", "x-ac-os-fallback-reason",
      "x-build", "x-patch",
    ];
    for (const h of forward) {
      const v = ovenRes.headers.get(h);
      if (v) res.set(h, v);
    }
    res.set("Access-Control-Allow-Origin", "*");
    if (!ovenRes.body) return res.end();
    const { Readable } = await import("stream");
    Readable.fromWeb(ovenRes.body).pipe(res);
  } catch (err) {
    console.error(`proxyToOven ${ovenPath} error:`, err.message);
    if (!res.headersSent) res.status(502).json({ error: `Oven unavailable: ${err.message}` });
  }
}
app.get("/api/pack-html", (req, res) => proxyToOven("/pack-html", req, res));
app.get("/api/bundle-html", (req, res) => proxyToOven("/bundle-html", req, res));
app.get("/api/os", (req, res) => proxyToOven("/os", req, res));

// --- /media/* handler (ports Netlify edge function media.js) ---
app.all("/media/*rest", async (req, res) => {
  const parts = req.path.split("/").filter(Boolean); // ["media", ...]
  parts.shift(); // remove "media"
  const resourcePath = parts.join("/");

  if (!resourcePath) return res.status(404).send("Missing media path");

  // Content type from extension
  const ext = resourcePath.split(".").pop()?.toLowerCase();
  const ctMap = { png: "image/png", jpg: "image/jpeg", jpeg: "image/jpeg", gif: "image/gif", webp: "image/webp", zip: "application/zip", mp4: "video/mp4", json: "application/json", mjs: "text/javascript", svg: "image/svg+xml" };

  // Helper: build a clean event for calling functions internally
  function mediaEvent(path, query) {
    return {
      httpMethod: "GET",
      headers: req.headers,
      body: null,
      queryStringParameters: query,
      path,
      rawUrl: `${req.protocol}://${req.get("host")}${path}`,
      isBase64Encoded: false,
    };
  }

  // /media/sack/CODE/FILE[/name][?download=1] → the sack function streams the
  // file from storage itself (Range-aware), so the address stays on this origin.
  if (parts[0] === "sack" && parts[1] && parts[2]) {
    try {
      const sack = await freshHandler("sack");
      const query = { code: decodeURIComponent(parts[1]), file: decodeURIComponent(parts[2]), stream: "1",
        ...(req.query.download !== undefined ? { download: "1" } : {}) };
      const result = await sack(mediaEvent("/api/sack", query), {});
      res.status(result.statusCode || 200);
      if (result.headers) res.set(result.headers);
      const body = result.body;
      if (body && typeof body.getReader === "function") {
        if (req.method === "HEAD") { body.cancel?.().catch?.(() => {}); return res.end(); }
        return sendStream(res, body).catch((err) => { if (!res.destroyed) res.destroy(err); });
      }
      return res.send(body);
    } catch (err) {
      console.error("media/sack error:", err);
      res.set("Cache-Control", "no-store");
      return res.status(502).send("Sack file unavailable");
    }
  }

  // /media/tapes/CODE → get-tape function → redirect to DO Spaces.
  // The backing store is .mp4 for video-based tapes (kind "mp4") and .zip for
  // frame-based recordings (kind "zip", the default for legacy tapes). An
  // explicit extension on the request (CODE.mp4 / CODE.zip) wins over kind.
  if (parts[0] === "tapes" && parts[1]) {
    const reqExt = /\.(mp4|zip)$/.exec(parts[1])?.[1];
    const code = parts[1].replace(/\.(mp4|zip)$/, "");
    try {
      const result = await functions["get-tape"](mediaEvent("/api/get-tape", { code }), {});
      if (result.statusCode === 200) {
        const tape = JSON.parse(result.body);
        const bucket = tape.bucket || "art-aesthetic-computer";
        const ext = reqExt || (tape.kind === "mp4" ? "mp4" : "zip");
        if (ext === "mp4" && tape.rendition) return res.redirect(302, tape.rendition);
        const slug = tape.slug;
        // Slug may already be fully-qualified (e.g. "auth0|.../TS" when the
        // upload pipeline returned the storage key as the slug). Only prepend
        // the user prefix when it's a bare slug, otherwise we double the
        // prefix and 404. Mirrors the /media/paintings/ dedup above.
        const key = tape.user && !slug.startsWith(`${tape.user}/`)
          ? `${tape.user}/${slug}.${ext}`
          : `${slug}.${ext}`;
        return res.redirect(302, `https://${bucket}.sfo3.digitaloceanspaces.com/${key}`);
      }
    } catch {}
    res.set("Cache-Control", "no-store, max-age=0");
    return res.status(404).send("Tape not found");
  }

  // /media/paintings/CODE → get-painting function → redirect
  if (parts[0] === "paintings" && parts[1]) {
    const requestedExt = /\.(png|zip)$/.exec(parts[1])?.[1] || "png";
    const code = parts[1].replace(/\.(png|zip)$/, "");
    try {
      // painting.mjs requests media by slug (e.g. qwfV8wDk), but short codes
      // (e.g. eou) also reach here — try code first, then fall back to slug
      // so anon/slug-addressed paintings resolve instead of 404ing.
      let result = await functions["get-painting"]?.(mediaEvent("/api/get-painting", { code }), {});
      if (result?.statusCode !== 200) {
        result = await functions["get-painting"]?.(mediaEvent("/api/get-painting", { slug: code }), {});
      }
      if (result?.statusCode === 200) {
        const painting = JSON.parse(result.body);
        // Draft pixels live in GridFS until Done uploads their final PNG.
        if (painting.status === "wip") {
          res.set("Cache-Control", "no-store");
          if (requestedExt === "zip") return res.status(404).send("Recording available after Done");
          return res.redirect(302,
            `https://aesthetic.computer/api/pixel/${painting.width}x${painting.height}/${encodeURIComponent(painting.code)}.png`);
        }
        // A user painting's slug may be a bare timestamp (the object sits
        // under painting/), a folder-relative slug, or the whole account key;
        // painting-storage.mjs knows the three shapes, so the record's PNG is
        // found whichever it stored. (Bare timestamps used to miss painting/.)
        return res.redirect(302, paintingStorageUrl(painting, requestedExt));
      }
    } catch {}
    // Legacy anonymous recording ZIPs have object slugs but no tape row.
    if (requestedExt === "zip" && /^[A-Za-z0-9_-]{6,64}$/.test(code)) {
      return res.redirect(302,
        `https://art-aesthetic-computer.sfo3.digitaloceanspaces.com/${code}.zip`);
    }
    // A freshly uploaded object and its Mongo record become visible on
    // separate network hops. Never let Cloudflare turn that brief race into a
    // cached one-hour failure for a valid new #code.
    res.set("Cache-Control", "no-store, max-age=0");
    return res.status(404).send("Painting not found");
  }

  // /media/@handle/type/slug → resolve user ID → redirect to DO Spaces
  if (parts[0]?.startsWith("@") || parts[0]?.match(/^ac[a-z0-9]+$/i)) {
    const userIdentifier = parts[0];
    const subPath = parts.slice(1).join("/");

    // Resolve user ID via user function directly
    try {
      const query = userIdentifier.match(/^ac[a-z0-9]+$/i)
        ? { code: userIdentifier }
        : { from: userIdentifier };
      const event = {
        httpMethod: "GET",
        headers: req.headers,
        body: null,
        queryStringParameters: query,
        path: "/user",
        rawUrl: `${req.protocol}://${req.get("host")}/user`,
        isBase64Encoded: false,
      };
      const result = await functions["user"](event, {});
      if (result.statusCode === 200) {
        const user = JSON.parse(result.body);
        const userId = user.sub;
        if (userId) {
          // An AC OS piece does not run in a browser: the web gets a notice
          // in its place. Any failure here falls through to the piece itself.
          const nativePiece = req.query.source === undefined && userIdentifier.startsWith("@") && nativePiecePath(subPath);
          if (nativePiece && functions["native-piece"]) {
            try {
              const flag = await functions["native-piece"]({ httpMethod: "GET", headers: {}, body: null, queryStringParameters: { sub: userId, slug: nativePiece.slug } }, {});
              if (flag.statusCode === 200 && JSON.parse(flag.body).platform === NATIVE_PLATFORM) {
                res.set("Content-Type", "application/javascript; charset=utf-8");
                res.set("Cache-Control", "no-store");
                res.set("Access-Control-Allow-Origin", "*");
                return res.status(200).send(nativeNoticeModule({ handle: userIdentifier, slug: nativePiece.slug }));
              }
            } catch (err) {
              console.error("native piece notice error:", err.message);
            }
          }
          return res.redirect(302, userMediaTarget({
            userId,
            subPath,
            extension: ext,
          }));
        }
      }
    } catch (err) {
      console.error("media user resolve error:", err.message);
    }
    return res.status(404).send("User media not found");
  }

  // Direct file path → proxy to DO Spaces
  const baseUrl = userMediaOrigin(ext);
  const encoded = resourcePath.split("/").map(encodeURIComponent).join("/");
  return res.redirect(302, `${baseUrl}/${encoded}`);
});

// API functions (matches Netlify redirect rules)
// Bare `/api` serves the public API reference (same function that backs api.aesthetic.computer).
app.all("/api", directFn("api-docs"));
app.all("/api/:fn", handleFunctionResolved);
app.all("/api/:fn/*rest", handleFunctionResolved);
app.all("/.netlify/functions/:fn", handleFunction);

// Non-/api/ function routes (from netlify.toml)
function directFn(fnName) {
  return (req, res) => { req.params = { fn: fnName }; return handleFunction(req, res); };
}
app.all("/handle", directFn("handle"));
app.all("/user", directFn("user"));
app.all("/run", directFn("run"));
app.all("/reload/*rest", directFn("reload"));
app.all("/session/*rest", directFn("session"));
app.all("/authorized", directFn("authorized"));
app.all("/handles", directFn("handles"));
app.all("/redirect-proxy", directFn("redirect-proxy"));
app.all("/redirect-proxy-sotce", directFn("redirect-proxy"));
// Local dev upload fallback (used when S3 credentials are missing).
app.all("/local-upload/:filename", (req, res) => {
  if (req.method === "OPTIONS") return res.sendStatus(204);
  const body = req.rawBody || req.body;
  if (!body || body.length === 0) {
    console.error("❌ Local upload: empty body for", req.params.filename);
    return res.status(400).send("Empty body");
  }
  const dir = join(dirname(fileURLToPath(import.meta.url)), "..", "local-uploads");
  mkdirSync(dir, { recursive: true });
  const filepath = join(dir, req.params.filename);
  writeFileSync(filepath, body);
  console.log("📁 Local upload saved:", filepath, `(${body.length} bytes)`);
  res.status(200).send("OK");
});
app.use("/local-uploads", express.static(join(dirname(fileURLToPath(import.meta.url)), "..", "local-uploads")));
app.all("/presigned-upload-url/*rest", directFn("presigned-url"));
app.all("/presigned-download-url/*rest", directFn("presigned-url"));
app.all("/docs", directFn("docs"));
app.all("/docs.json", directFn("docs"));
app.all("/docs/*rest", directFn("docs"));
app.all("/amail", directFn("amail-web"));
// 📅 dates: the booking page at /dates, /dates~hi and /dates/hi (API: /api/dates).
app.get(/^\/dates(?:(?:~|%7e)[^/.]*|\/[a-z0-9-]*)?\/?$/i, (_req, res) => {
  res.set("Cache-Control", "no-cache");
  res.sendFile(join(PUBLIC, "dates", "index.html"));
});
app.all("/pop", directFn("pop"));
app.all("/pop/*rest", directFn("pop"));
app.all("/api-docs", directFn("api-docs"));
app.all("/api-docs.json", directFn("api-docs"));
app.all("/media-collection", directFn("media-collection"));
app.all("/media-collection/*rest", directFn("media-collection"));
app.all("/device-login", directFn("device-login"));
app.all("/device-auth", directFn("device-auth"));
app.all(["/mcp/ac", "/mcp/aesthetic.computer"], directFn("ac-connector"));
app.get(["/.well-known/oauth-protected-resource/mcp/ac", "/.well-known/oauth-protected-resource/mcp/aesthetic.computer"], directFn("ac-connector"));
app.all("/api/oskie/*rest", directFn("oskie"));
// Deliver the installed engine without copying private implementation into core.
app.get("/oskie/engine/:file", (req, res) => {
  if (req.params.file === "ComicRelief-Regular.woff2") {
    res.set("Cache-Control", "no-cache");
    return res.sendFile(join(PUBLIC, "papers.aesthetic.computer", "foundry", "fonts", req.params.file));
  }
  // (oskiewar-engine.js is what an own game runs on; oskiewar-fight.js is oskiewar on it; oskiewar.js, the two joined, for older players)
  if (!["oskiewar-engine.js", "oskiewar-fight.js", "oskiewar.js", "scene3d.mjs", "scene3d-webgl.mjs", "oskiewar-sfx.mjs"].includes(req.params.file))
    return res.sendStatus(404);
  res.set("Cache-Control", "no-cache");
  res.sendFile(join(__dirname, "..", "xbox", "live", req.params.file));
});
// 🥊 oskiewar as one .oskie file: the installed fight, to run inside the engine
// (GAME-SPEC.md "Inside the engine"), with no module drawn over it. Built from
// the installed game, so it is always the build oskiewar.com runs.
let oskiewarCartridge = null;
app.get(["/oskie/war.oskie", "/oskie/examples/oskiewar.oskie"], (req, res) => {
  try {
    const path = join(__dirname, "..", "xbox", "live", "oskiewar-fight.js");
    const enginePath = join(__dirname, "..", "xbox", "live", "oskiewar-engine.js");
    // (the engine's mtime too: a release stamps its buildVersion there)
    const mtimeMs = statSync(path).mtimeMs + ":" + statSync(enginePath).mtimeMs;
    if (oskiewarCartridge?.mtimeMs !== mtimeMs) {
      const fight = readFileSync(path, "utf8");
      const engine = readFileSync(enginePath, "utf8");
      const build = Number(/\bconst buildVersion = (\d+);/.exec(engine + fight)?.[1]) || undefined;
      oskiewarCartridge = { mtimeMs, body: JSON.stringify({ format: "ac.oskiewar.game", version: 1,
        manifest: { slug: "oskiewar", title: "oskiewar", author: "@jeffrey", description: "The fighting game the engine was made for.",
          mode: "overlay", runtime: "oskiewar-1", ...(build ? { engine: build } : {}), entry: null, inside: ["oskiewar-fight.js"] },
        files: { "oskiewar-fight.js": { type: "text/javascript", text: fight } } }) };
    }
    res.set({ "Content-Type": "application/vnd.aesthetic.oskie+json", "Cache-Control": "no-cache",
      "Content-Disposition": req.path === "/oskie/war.oskie" ? 'inline; filename="war.oskie"' : 'inline; filename="oskiewar.oskie"' });
    res.send(oskiewarCartridge.body);
  } catch (error) {
    res.sendStatus(error?.code === "ENOENT" ? 404 : 500);
  }
});
app.get(["/oskie", "/oskie/", "/oskie/:id"], (req, res, next) => {
  if (req.params.id && !/^[a-f0-9]{32}$/.test(req.params.id)) return next();
  res.set({"Cache-Control":"no-store", "Referrer-Policy":"no-referrer"});
  res.sendFile(join(PUBLIC, "oskie", "index.html"));
});
app.all("/mcp", directFn("mcp-remote"));
// MCP OAuth discovery; mcp-remote answers it on notepaint.art only.
app.get("/.well-known/oauth-protected-resource", directFn("mcp-remote"));
app.get("/.well-known/oauth-protected-resource/*rest", directFn("mcp-remote"));
// AC OAuth: the network's one authorization server (backend/ac-oauth.mjs).
app.get("/.well-known/oauth-authorization-server", directFn("ac-oauth"));
app.get("/.well-known/oauth-authorization-server/*rest", directFn("ac-oauth"));
app.all("/oauth/*rest", directFn("ac-oauth"));
app.all("/m4l-plugins", directFn("m4l-plugins"));
app.all("/slash", directFn("slash"));
app.all("/sotce-blog/*rest", directFn("sotce-blog"));
app.all("/profile/*rest", directFn("profile"));
app.all("/client/*rest", directFn("client-media"));

// Menu Band crash-log intake → MongoDB collection "menuband-logs". Body is
// the raw .ips text; metadata comes from headers. The text-body parser
// runs only for this route so other routes' JSON parsing stays untouched.
app.post("/menuband-logs",
  express.text({ type: "*/*", limit: "5mb" }),
  directFn("menuband-logs"));

// Static files
// Checkout capabilities must not be embedded in another site's frame or cached.
app.use(['/braincells', '/mint'], (_req, res, next) => {
  res.set({ 'Content-Security-Policy':"frame-ancestors 'none'", 'X-Frame-Options':'DENY',
    'Referrer-Policy':'no-referrer', 'Cache-Control':'no-store' });
  next();
});
app.use(express.static(PUBLIC, { extensions: ["html"], dotfiles: "allow" }));

// --- keeps-social: SSR meta tags for social crawlers on keep/buy.kidlisp.com ---
const CRAWLER_RE = /twitterbot|facebookexternalhit|linkedinbot|slackbot|discordbot|telegrambot|whatsapp|applebot/i;
const OBJKT_GRAPHQL = "https://data.objkt.com/v3/graphql";

async function keepsSocialMiddleware(req, res, next) {
  const host = (req.headers.host || "").split(":")[0].toLowerCase();
  const isBuy = host.includes("buy.kidlisp.com");
  const isKeep = host.includes("keep.kidlisp.com");
  if (!isBuy && !isKeep) return next();

  const seg = req.path.replace(/^\/+/, "").split("/")[0];
  if (!seg.startsWith("$") || seg.length < 2) return next();

  const ua = req.headers["user-agent"] || "";
  if (!CRAWLER_RE.test(ua)) return next();

  const code = seg.slice(1);
  try {
    const [tokenData, ogImage] = await Promise.all([
      fetchKeepsTokenData(code),
      resolveKeepsImageUrl(`https://oven.aesthetic.computer/preview/1200x630/$${code}.png`),
    ]);

    // Get the HTML from the index function
    if (!functions["index"]) return next();
    const event = toEvent(req);
    const result = await functions["index"](event, { clientContext: {} });
    let html = result.body || "";

    const title = `$${code}`;
    const subdomain = isBuy ? "buy" : "keep";
    const description = buildKeepsDescription(tokenData, isBuy);
    const permalink = `https://${subdomain}.kidlisp.com/$${code}`;

    html = html.replace(/<meta property="og:url"[^>]*\/>/, `<meta property="og:url" content="${permalink}" />`);
    html = html.replace(/<meta property="og:title"[^>]*\/>/, `<meta property="og:title" content="${escapeAttr(title)}" />`);
    html = html.replace(/<meta property="og:description"[^>]*\/>/, `<meta property="og:description" content="${escapeAttr(description)}" />`);
    html = html.replace(/<meta property="og:image" content="[^"]*"[^>]*\/>/, `<meta property="og:image" content="${ogImage}" />`);
    html = html.replace(/<meta name="twitter:title"[^>]*\/>/, `<meta name="twitter:title" content="${escapeAttr(title)}" />`);
    html = html.replace(/<meta name="twitter:description"[^>]*\/>/, `<meta name="twitter:description" content="${escapeAttr(description)}" />`);
    html = html.replace(/<meta name="twitter:image" content="[^"]*"[^>]*\/>/, `<meta name="twitter:image" content="${ogImage}" />`);

    res.set("Content-Type", "text/html; charset=utf-8");
    res.set("Cache-Control", "public, max-age=3600");
    return res.status(200).send(html);
  } catch (err) {
    console.error("[keeps-social] error:", err);
    return next();
  }
}

async function fetchKeepsTokenData(code) {
  const contract = "KT1Q1irsjSZ7EfUN4qHzAB2t7xLBPsAWYwBB";
  const query = `query { token(where: { fa_contract: { _eq: "${contract}" } name: { _eq: "$${code}" } }) { token_id name thumbnail_uri } listing_active(where: { fa_contract: { _eq: "${contract}" } token: { name: { _eq: "$${code}" } } } order_by: { price_xtz: asc } limit: 1) { price_xtz seller_address } }`;
  const r = await fetch(OBJKT_GRAPHQL, { method: "POST", headers: { "Content-Type": "application/json" }, body: JSON.stringify({ query }) });
  if (!r.ok) return null;
  const json = await r.json();
  const tokens = json?.data?.token || [];
  if (tokens.length === 0) return null;
  return { token: tokens[0], listing: (json?.data?.listing_active || [])[0] || null };
}

function buildKeepsDescription(tokenData, isBuy) {
  if (!tokenData) return isBuy ? "Buy KidLisp generative art on Tezos." : "KidLisp generative art preserved on Tezos.";
  const { listing } = tokenData;
  if (listing) {
    const xtz = (Number(listing.price_xtz) / 1_000_000).toFixed(2);
    return isBuy ? `Buy now — ${xtz} XTZ | KidLisp generative art on Tezos` : `For Sale — ${xtz} XTZ | KidLisp generative art on Tezos`;
  }
  return isBuy ? "Buy KidLisp generative art on Tezos." : "KidLisp generative art preserved on Tezos.";
}

function escapeAttr(str) {
  return str.replace(/&/g, "&amp;").replace(/"/g, "&quot;").replace(/</g, "&lt;").replace(/>/g, "&gt;");
}

async function resolveKeepsImageUrl(url) {
  try {
    const r = await fetch(url, { method: "HEAD", redirect: "follow" });
    if (r.ok && r.url) return r.url;
  } catch (e) {
    console.error("[keeps-social] image resolve error:", e);
  }
  return url;
}

app.use(keepsSocialMiddleware);

// SPA fallback → index function
app.use(async (req, res) => {
  if (functions["index"]) {
    req.params = { fn: "index" };
    return handleFunction(req, res);
  }
  res.status(404).send("Not found");
});

// --- Start server ---
let server;
if (DEV && HAS_SSL) {
  const opts = {
    cert: readFileSync(SSL_CERT),
    key: readFileSync(SSL_KEY),
  };
  server = createHttpsServer(opts, app).listen(PORT, () => {
    console.log(`lith listening on https://localhost:${PORT}`);
  });
} else {
  // Production sits behind Caddy on the same host; binding loopback keeps the
  // origin off the public interface, where it answered direct :8888 requests
  // that skipped Cloudflare and Caddy (aespatchercron security audit, 2026-10-26).
  // Dev keeps every interface so phones on the LAN can reach the Mac.
  const host = DEV ? undefined : "127.0.0.1";
  // reusePort: a successor binds this port beside its predecessor during a
  // handoff (below), so the port never goes unanswered.
  server = createHttpServer(app);
  server.once("error", (error) => {
    // A predecessor bound without reusePort (code older than handoffs) leaves
    // a successor nowhere to listen: it says so and its predecessor carries on.
    console.error(`[lith] cannot listen on ${PORT}: ${error.code || error.message}`);
    process.exit(75);
  });
  server.listen(DEV ? { port: Number(PORT) } : { port: Number(PORT), host, reusePort: true }, () => {
    console.log(`lith listening on http://${host || "localhost"}:${PORT}${process.env.LITH_PREDECESSOR ? ` beside pid ${process.env.LITH_PREDECESSOR}` : ""}`);
  });
}

// 🔁 Jobs that must run in one lith at a time (account deletions, credit and
// purchase reconciliation, metrics): a successor started by a handoff waits
// for its predecessor to exit before it schedules them, and a lith retiring
// stops its own at once.
const jobTimers = new Set();
let jobsStopped = false;
const predecessorPid = Number(process.env.LITH_PREDECESSOR) || 0;
const predecessorGone = new Promise((resolve) => {
  if (!predecessorPid) return resolve();
  const check = setInterval(() => {
    try { process.kill(predecessorPid, 0); } catch { clearInterval(check); console.log(`[lith] pid ${predecessorPid} has exited; starting scheduled jobs`); resolve(); }
  }, 1000);
  check.unref();
});
function scheduleJob(run, firstMs, everyMs) {
  predecessorGone.then(() => {
    if (jobsStopped) return;
    const first = setTimeout(run, firstMs); first.unref(); jobTimers.add(first);
    const every = setInterval(run, everyMs); every.unref(); jobTimers.add(every);
  });
}
function stopJobs() { jobsStopped = true; for (const timer of jobTimers) clearTimeout(timer); jobTimers.clear(); }

// Share authentication, concurrency guards and durable quotas with the HTTP lane.
rax.attach(server);
const musicalAPI = await import(pathToFileURL(join(SYSTEM, "netlify/functions/aesel-musical-jev.mjs")).href);
const musicalSocket = attachMusicalSocket(server, {authenticate:musicalAPI.authenticateMusical, decide:musicalAPI.musicalDecision});
const whistlegraph = await optionalProduct(new URL("./whistlegraph-socket.mjs", import.meta.url));
let whistlegraphSocket;
if (whistlegraph) {
  const whistlegraphAPI = await import(pathToFileURL(join(SYSTEM, "netlify/functions/whistlegraph.mjs")).href);
  whistlegraphSocket = whistlegraph.attachWhistlegraphSocket(server, {authenticate:whistlegraphAPI.authenticateWhistlegraph, store:whistlegraphAPI.whistlegraphStore});
}

// --- Account deletions ---
// Purges accounts whose grace period has ended (system/backend/
// account-deletion.mjs). A failed step backs off and resumes on a later run.
// Set ACCOUNT_DELETION_RUNNER=off to pause purges without losing requests.
if (!DEV && process.env.ACCOUNT_DELETION_RUNNER !== "off") {
  let purging = false;
  const runAccountDeletions = async () => {
    if (purging) return;
    purging = true;
    let database;
    try {
      const { connect } = await import(pathToFileURL(join(SYSTEM, "backend", "database.mjs")).href);
      const { runDueDeletions } = await import(pathToFileURL(join(SYSTEM, "backend", "account-deletion.mjs")).href);
      const { productionDeps } = await import(pathToFileURL(join(SYSTEM, "backend", "account-deletion-deps.mjs")).href);
      database = await connect();
      const results = await runDueDeletions(await productionDeps(database));
      if (results.length) console.log("[lith] account deletions:", JSON.stringify(results));
    } catch (error) {
      console.error("[lith] account deletion run failed:", error?.message || error);
    } finally {
      await database?.disconnect?.();
      purging = false;
    }
  };
  scheduleJob(runAccountDeletions, 60_000, 15 * 60_000);
}

// Recover durable settlements and expired, unmetered holds after interruption.
if (!DEV) {
  let reconcilingCredits=false;
  const reconcileCredits=async()=>{
    if(reconcilingCredits)return;
    reconcilingCredits=true;
    try {
      const paid=await import(pathToFileURL(join(SYSTEM,"backend","aesel-paid-credits.mjs")).href);
      const {connect}=await import(pathToFileURL(join(SYSTEM,"backend","database.mjs")).href);
      const speech = await optionalProduct(pathToFileURL(join(SYSTEM,"backend","whistlegraph-speech-billing.mjs")));
      if (speech) await speech.speechBilling((await connect()).db).reconcile();
      const noPaint = await optionalProduct(pathToFileURL(join(SYSTEM,"backend","nopaint-billing.mjs")));
      if (noPaint) await noPaint.noPaintBilling((await connect()).db).reconcile();
      const count=await paid.withWallets(w=>paid.reconcilePaidHolds(w));
      if(count)console.log("[lith] recovered credit holds:",count);
    } catch { console.error("[lith] credit reconciliation failed; will retry"); }
    finally { reconcilingCredits=false; }
  };
  scheduleJob(reconcileCredits, 30_000, 60_000);
}

// Refund retries remain active even when new App Store sales are paused.
if (!DEV && whistlegraph) {
  let reconcilingWhistlegraph = false;
  const reconcileWhistlegraph = async () => {
    if (reconcilingWhistlegraph) return;
    reconcilingWhistlegraph = true;
    try {
      const { reconcileWhistlegraphPurchases } = await import(pathToFileURL(join(SYSTEM, "backend", "whistlegraph-iap-store.mjs")).href);
      const result = await reconcileWhistlegraphPurchases();
      if (result.applied) console.log("[lith] reconciled Whistlegraph purchases:", result.applied);
    } catch { console.error("[lith] Whistlegraph purchase reconciliation failed; will retry"); }
    finally { reconcilingWhistlegraph = false; }
  };
  scheduleJob(reconcileWhistlegraph, 45_000, 60_000);
}

// --- Daily metrics ---
// Folds each finished day of visits, downloads and app opens into
// `metrics-daily` (system/backend/metrics-daily.mjs). Idempotent, so an
// hourly check is enough to catch the day turning over.
if (!DEV) {
  const rollupMetrics = async () => {
    let database;
    try {
      const { connect } = await import(pathToFileURL(join(SYSTEM, "backend", "database.mjs")).href);
      const { rollupMissingDays } = await import(pathToFileURL(join(SYSTEM, "backend", "metrics-daily.mjs")).href);
      database = await connect();
      const written = await rollupMissingDays(database.db);
      if (written.length) console.log("[lith] metrics-daily:", written.join(", "));
    } catch (error) {
      console.error("[lith] metrics-daily failed:", error?.message || error);
    } finally {
      await database?.disconnect?.();
    }
  };
  scheduleJob(rollupMetrics, 90_000, 60 * 60_000);
}

// --- Graceful shutdown ---
// On SIGTERM (sent by systemctl restart), first let long work finish (a paid
// No Paint move runs up to three minutes) while still serving everything
// else, so a deploy never cuts a move off mid-paint; handlers turn new long
// work away meanwhile (system/backend/long-work.mjs). Then stop accepting
// connections and wait for in-flight requests to finish before exiting.
// lith.service's TimeoutStopSec covers both waits.
const LONG_WORK_TIMEOUT = 185_000;
const DRAIN_TIMEOUT = 10_000; // 10s max wait

let shuttingDown = false;
// `retiring`: a successor already listens on this port (a handoff), so this
// lith stops taking connections at once instead of serving while its long
// work drains; it still lets that work finish.
let retiring = false;
async function gracefulShutdown(signal, { retire = false } = {}) {
  if (shuttingDown) return;
  shuttingDown = true;
  if (retire) {
    retiring = true;
    stopJobs();
    server.close();                    // the successor answers new connections from now on
    server.closeIdleConnections?.();   // Caddy's idle keep-alives go to the successor too
    console.log(`[lith] handed over; finishing long work, then exiting`);
  } else console.log(`[lith] ${signal} received, finishing long work...`);
  const unfinished = await drainLongWork(LONG_WORK_TIMEOUT);
  if (unfinished) console.warn(`[lith] ${unfinished} long request(s) still running, cutting them off`);
  console.log(`[lith] draining connections...`);
  musicalSocket.close();
  whistlegraphSocket?.close();
  await rax.close();
  // (A retiring lith closed its listener when it handed over; it exits below, once its connections are done.)
  if (!retiring) server.close(() => {
    console.log("[lith] all connections drained, exiting");
    process.exit(0);
  });
  // Sever Caddy's idle keep-alive sockets cleanly — a request reused on a
  // dying keep-alive can ECONNRESET mid-flight, which the proxy's dial
  // retry (lb_try_duration) can't cover for non-idempotent methods.
  server.closeIdleConnections?.();
  // Ordinary requests get up to three seconds to finish; then the streams and
  // long polls, which would otherwise hold the whole drain timeout every
  // deploy, are closed for their clients to reconnect to the new process.
  const until = Date.now() + 3000;
  while (Date.now() < until && [...inflight].some((res) => !longLived(res))) await new Promise((r) => setTimeout(r, 100));
  console.log(`[lith] closing ${inflight.size} stream(s) and long poll(s)`);
  server.closeAllConnections?.();
  if (retiring) setTimeout(() => { console.log("[lith] retired, exiting"); process.exit(0); }, 250).unref();
  // Force exit if connections don't drain in time
  setTimeout(() => {
    console.warn("[lith] drain timeout, forcing exit");
    process.exit(1);
  }, DRAIN_TIMEOUT).unref();
}

process.on("SIGTERM", () => gracefulShutdown("SIGTERM"));
process.on("SIGINT", () => gracefulShutdown("SIGINT"));

// 🔁 Zero-downtime handoff (2026-12-03, @jeffrey). release.sh sends SIGUSR2
// to lith's main process when lith's code changed but its environment and
// unit did not. This lith starts its successor (the same command, new code
// from disk) inside the same unit; the successor binds the port beside it
// (reusePort), loads, listens and says it is ready; this lith then makes it
// systemd's main process, checks that took, and retires. Anything that fails
// along the way stops the successor and leaves this lith serving, and
// release.sh falls back to a plain restart. Requires NotifyAccess=all
// (lith.service). /run/lith/handoff.pid names the lith that can hand off:
// code older than this dies on SIGUSR2 (Node's default), so release.sh only
// sends it to a pid written here.
const HANDOFF_PID = "/run/lith/handoff.pid";
const HANDOFF_READY_MS = 45_000;
// Retiring lith: Caddy's keep-alive connections are closed after each answer, so the next request lands on the successor.
server.prependListener("request", (req, res) => { if (retiring) res.setHeader("Connection", "close"); });
let handingOff = false;
async function handOff() {
  if (DEV || handingOff || shuttingDown) return;
  handingOff = true;
  const began = Date.now();
  console.log("[lith] SIGUSR2: starting a successor to hand over to");
  rax.release?.(); // the successor takes rax up; two liths must not both restart it
  let child;
  const ready = await new Promise((resolve) => {
    try {
      child = spawn(process.execPath, process.argv.slice(1), {
        cwd: __dirname,
        env: { ...process.env, LITH_PREDECESSOR: String(process.pid) },
        stdio: ["ignore", "inherit", "inherit", "ipc"],
      });
    } catch (error) { console.error("[lith] could not start a successor:", error.message); return resolve(false); }
    const timer = setTimeout(() => resolve(false), HANDOFF_READY_MS);
    child.once("message", (m) => { if (m?.lith === "ready") { clearTimeout(timer); resolve(true); } });
    child.once("exit", (code, signal) => { clearTimeout(timer); console.error(`[lith] successor exited before it was ready (${signal || code})`); resolve(false); });
  });
  let moved = false;
  if (ready) {
    for (let attempt = 0; attempt < 5 && !moved; attempt++) {
      spawnSync("systemd-notify", [`--pid=${child.pid}`], { stdio: "ignore" });
      for (let i = 0; i < 10 && !moved; i++) {
        moved = spawnSync("systemctl", ["show", "lith", "-p", "MainPID", "--value"], { encoding: "utf8" }).stdout?.trim() === String(child.pid);
        if (!moved) await new Promise((r) => setTimeout(r, 50));
      }
    }
    if (!moved) console.error("[lith] systemd did not take the successor as lith's main process");
  }
  if (!ready || !moved) {
    if (child && child.exitCode === null) child.kill("SIGTERM"); // never yet main: it drains and exits
    rax.resume?.();
    handingOff = false;
    console.error(`[lith] handoff failed after ${Date.now() - began} ms; still serving`);
    return;
  }
  child.disconnect?.();
  child.unref();
  console.log(`[lith] handed over to pid ${child.pid} in ${Date.now() - began} ms`);
  gracefulShutdown("handoff", { retire: true });
}
if (!DEV) process.on("SIGUSR2", () => { handOff().catch((error) => { console.error("[lith] handoff error:", error?.message); handingOff = false; rax.resume?.(); }); });

// Ready: listening, sockets attached, jobs scheduled (or waiting on the predecessor).
function announceReady() {
  if (DEV) return;
  try { mkdirSync("/run/lith", { recursive: true }); writeFileSync(HANDOFF_PID, String(process.pid)); }
  catch (error) { console.warn("[lith] cannot write", HANDOFF_PID, error.message); }
  if (process.send) process.send({ lith: "ready" });
}
if (server.listening) announceReady(); else server.once("listening", announceReady);

// ⏩ Start-up is done (sockets attached, workers scheduled): import every
// handler no request has asked for yet, one at a time (see PREWARM above).
setTimeout(() => warmRemainingFunctions().catch((err) => console.warn("[lith] background function load failed:", err?.message)), 250);
