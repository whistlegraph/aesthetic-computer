// Instagram is an opt-in fourth output. Only this operator sees the API
// grant. Only the verified RTMPS destination goes to the private relay.
import { execFile, execFileSync } from "node:child_process";
import { readFile, lstat } from "node:fs/promises";
import { homedir } from "node:os";
import { join } from "node:path";
import { parseEnv, promisify } from "node:util";
import { setTimeout as sleep } from "node:timers/promises";
import { studioSession } from "./studio.mjs";

export const instagramUrl = "https://www.instagram.com/whistlegraph/live/";
const name = "whistlegraph";
const ingest = "rtmps://live-upload.instagram.com:443/rtmp/";
const finished = new Set(["STOPPED", "EXPIRED"]);
const numeric = id => typeof id === "string" && /^[1-9][0-9]{4,29}$/.test(id);
const requireThat = (ok, reason = "Instagram verification failed") => {
  if (!ok) throw Error(reason);
};

// Never downgrade a configured vault grant if authentication fails.
export async function hasLiveGrant(vault = process.env.AC_VAULT ||
    join(homedir(), "aesthetic-computer/aesthetic-computer-vault")) {
  const raw = await readFile(join(vault,"whistlegraph/instagram.env"),"utf8")
    .catch(error=>{if(error.code!=="ENOENT")throw error;});
  if (raw === undefined) return false;
  const cfg=parseEnv(raw);
  return !!(cfg.WHISTLEGRAPH_IG_LIVE_PAGE_TOKEN || cfg.WHISTLEGRAPH_IG_LIVE_USER_ID);
}

// A separate, optional Facebook Login on the seat has an explicit expiry.
// Leave time to end the show and recover even on a slow connection.
export function validLogin(grant,minutes=0,now=Date.now()) {
  requireThat(numeric(grant?.user) && typeof grant.token==="string" &&
    /^[A-Za-z0-9_.~+/=-]{35,4096}$/.test(grant.token) && Number.isSafeInteger(grant.expires));
  return grant.expires*1000>now+(minutes+5)*60000;
}

async function localLogin(minutes) {
  const path=join(homedir(),".local/state/rax-tv/instagram-grant.gpg");
  const stat=await lstat(path).catch(e=>{if(e.code!=="ENOENT")throw e;});
  if(!stat)return;
  requireThat(stat.isFile() && !(stat.mode & 0o077) && stat.uid===process.getuid() && stat.size<65536);
  const {stdout}=await exec("gpg",["--quiet","--batch","--no-tty","--decrypt",path],
    {timeout:9000,maxBuffer:65536});
  const grant=JSON.parse(stdout);
  if(validLogin(grant,minutes))return grant;
}

export async function seatLiveGrant(minutes) {
  return await hasLiveGrant() || !!await localLogin(minutes);
}

export function instagramTarget(server, key) {
  // Live API also hands out a regional Meta edge for this one broadcast.
  requireThat(typeof server === "string" && (server === ingest ||
    /^rtmps:\/\/edgetee-upload-[a-z0-9-]{1,63}\.xx\.fbcdn\.net:443\/rtmp\/$/.test(server)) &&
    typeof key === "string" &&
    /^[A-Za-z0-9_-][A-Za-z0-9_.-]{4,255}(?:\?[A-Za-z0-9_.=%&~+:/-]{1,2048})?$/.test(key),
    "Unexpected Instagram destination");
  return [server, key];
}

async function credentials(mode, minutes, vault = process.env.AC_VAULT ||
    join(homedir(), "aesthetic-computer/aesthetic-computer-vault")) {
  const path = "whistlegraph/instagram.env";
  let cfg = parseEnv(await readFile(join(vault, path), "utf8"));
  if (mode === "api") {
    if (!cfg.WHISTLEGRAPH_IG_LIVE_PAGE_TOKEN && !cfg.WHISTLEGRAPH_IG_LIVE_USER_ID) {
      const grant=await localLogin(minutes);
      if(grant)return grant;
    }
    // An Instagram Login token cannot start a Live API broadcast. Never
    // transmit it to Facebook or try another account when a grant is absent.
    requireThat(cfg.WHISTLEGRAPH_IG_LIVE_PAGE_TOKEN,
      "Missing Whistlegraph Live API grant");
    return {token: cfg.WHISTLEGRAPH_IG_LIVE_PAGE_TOKEN,
      user: cfg.WHISTLEGRAPH_IG_LIVE_USER_ID};
  }
  requireThat(mode === "producer");
  // An unlocked worktree may predate the live preset. Read the already
  // fetched encrypted version in memory, without changing that worktree.
  if (!cfg.WHISTLEGRAPH_IG_LIVE_KEY && !cfg.WHISTLEGRAPH_IG_LIVE_SERVER) {
    const options = {timeout: 9000, stdio: ["pipe", "pipe", "pipe"], maxBuffer: 65536};
    const encrypted = execFileSync("git", ["-C", vault, "show", "origin/main:" + path + ".gpg"], options);
    const newer = parseEnv(execFileSync("gpg", ["--quiet", "--batch", "--no-tty", "--decrypt"],
      {...options, input: encrypted, encoding: "utf8"}));
    requireThat(newer.WHISTLEGRAPH_IG_USER_ID === cfg.WHISTLEGRAPH_IG_USER_ID);
    cfg = newer;
  }
  const {WHISTLEGRAPH_IG_TOKEN: token, WHISTLEGRAPH_IG_USER_ID: user,
    WHISTLEGRAPH_IG_LIVE_SERVER: server, WHISTLEGRAPH_IG_LIVE_KEY: key} = cfg;
  requireThat(token && numeric(user) && typeof server === "string" &&
    (server === ingest || /^rtmps:\/\/edgetee-upload-[a-z0-9-]+\.xx\.fbcdn\.net:443\/rtmp\/$/.test(server)));
  instagramTarget(ingest, key);
  return {token, user, server, key};
}

export function graph(token, mode, request = fetch) {
  requireThat(token && ["api","producer"].includes(mode));
  const host = mode === "api" ? "graph.facebook.com" : "graph.instagram.com";
  return async (path, params, post = false) => {
    requireThat(/^(?:me|[0-9]+)(?:\/(?:live_media|comments))?$/.test(path) &&
      (!post || (mode === "api" && !path.endsWith("/comments"))));
    const url = new URL("https://" + host + "/v27.0/" + path);
    const data = new URLSearchParams(params);
    if (!post) url.search = data;
    try {
      const res = await request(url, {method: post ? "POST" : "GET", redirect: "error",
        signal: AbortSignal.timeout(7000), headers: {Authorization: "Bearer " + token},
        ...(post && {body: data})});
      if (res.ok) {
        const value = await res.json();
        if (value && !value.error) return value;
      }
    } catch {}
    throw Error("Instagram request failed");
  };
}

function eligible(account) {
  requireThat(account?.username === name && Number.isSafeInteger(account.followers_count) &&
    account.followers_count >= 1000, "Check Whistlegraph account and Live eligibility");
}

export function liveApi(call, user) {
  async function account() {
    if (!user) user = (await call("me", {fields: "instagram_business_account"})).instagram_business_account?.id;
    requireThat(numeric(user));
    const profile = await call(user, {fields: "id,username,followers_count"});
    requireThat(profile.id === user && profile.username === name);
    return profile;
  }
  async function list() {
    const result = await call(user + "/live_media", {fields: "id,live_status", limit: "25"});
    requireThat(Array.isArray(result.data) && result.data.every(row => numeric(row.id) &&
      ["PREVIEW","STARTED","INTERRUPTED","STOPPED","EXPIRED"].includes(row.live_status)));
    return result.data.filter(row => !finished.has(row.live_status));
  }
  async function inspect(state) {
    requireThat(numeric(state.id) && state.account === user);
    const data = await call(state.id, {fields: "id,live_status,live_title,live_url,current_live_viewer_count,ingest_state," +
      "ingest_is_ready_to_start,ingest_video_width,ingest_video_height,ingest_last_heartbeat_time"});
    requireThat(data.id === state.id && (finished.has(data.live_status) ||
      (data.live_title === state.title && data.live_url === instagramUrl)));
    return data;
  }
  return {
    async check() {
      eligible(await account());
      requireThat((await list()).length === 0, "An Instagram session is already open");
    },
    async create(state, persist, validate) {
      await this.check();
      validate();
      const result = await call(user + "/live_media", {title: state.title, is_practice: "false"}, true);
      requireThat(numeric(result.id));
      state.id = result.id;
      state.account = user;
      await persist();
      requireThat(result.status === "preview");
      return instagramTarget(result.ingest_url, result.ingest_key);
    },
    async ready(state, now = Date.now()) {
      const row = await inspect(state);
      requireThat(row.live_status === "PREVIEW");
      const age = now - Number(row.ingest_last_heartbeat_time) * 1000;
      return row.ingest_is_ready_to_start === true && row.ingest_state === "RECEIVING" &&
        row.ingest_video_width === 720 && row.ingest_video_height === 1280 &&
        age >= -3000 && age < 12000;
    },
    async start(state, validate) {
      requireThat(await this.ready(state));
      validate();
      await call(state.id, {status: "started"}, true);
    },
    async sample(state) {
      const row = await inspect(state);
      return {status:row.live_status, viewers:row.current_live_viewer_count ?? null};
    },
    async comments(state) {
      requireThat(state.account === user && numeric(state.id));
      return commentPage(call, state.id);
    },
    async end(state) {
      if (!state.id) return;
      await account();
      if (finished.has((await inspect(state)).live_status)) return;
      // The recorded ID must still be an active object on this exact account.
      requireThat((await list()).some(row => row.id === state.id));
      await call(state.id, {status: "ended"}, true);
      await until(() => inspect(state).then(row => finished.has(row.live_status)), 20000);
    },
  };
}

async function commentPage(call, id) {
  const page = await call(id + "/comments", {fields:"id,text,timestamp,from,username", limit:"50"});
  requireThat(Array.isArray(page.data));
  return {kind:"api", rows:page.data};
}

async function until(test, ms, signal) {
  const end = Date.now() + ms;
  while (Date.now() < end) {
    signal?.throwIfAborted();
    if (await test()) return;
    await sleep(1250, null, {signal});
  }
  throw Error("Instagram confirmation timed out");
}

const exec = promisify(execFile);
async function dashboard(action, state, preset, signal) {
  // The public inputs include only a title and our window reference. A preset
  // is passed in memory for a constant-time comparison, never on argv.
  const job = exec("python3", ["-B", join(import.meta.dirname, "studio_instagram.py"), action],
    {signal, timeout: action === "prepare" ? 55000 : action === "open" ? 25000 :
      action === "end" ? 18000 : 10000, maxBuffer: 131072});
  job.child.stdin.on("error", () => {});
  job.child.stdin.end(JSON.stringify({window: state?.window, title: state?.title, preset}));
  try {
    const {stdout} = await job;
    return JSON.parse(stdout);
  } catch {
    throw Error("Check the signed-in Whistlegraph Live Producer");
  }
}

export function producer(call, cfg, browser = dashboard) {
  const preset = [cfg.server, cfg.key];
  async function verify() {
    const account = await call("me", {fields:"username,user_id,followers_count"});
    requireThat(account.username === name && String(account.user_id) === cfg.user);
    return account;
  }
  async function room() {
    const {data} = await call("me/live_media", {fields: "id,username,media_type"});
    requireThat(Array.isArray(data) && data.length <= 1);
    if (!data.length) return null;
    const media = data[0];
    requireThat(media.username === name && media.media_type === "BROADCAST" && numeric(media.id));
    return media.id;
  }
  async function owned(state) {
    requireThat(state.account === cfg.user && numeric(state.id) && await room() === state.id);
  }
  return {
    async check() {
      eligible(await verify());
      requireThat(await room() === null, "An Instagram session is already open");
      requireThat(await browser("check") === true);
    },
    async create(state, persist, validate) {
      await this.check();
      validate();
      state.account = cfg.user;
      state.window = await browser("open", state);
      await persist();
      requireThat(await room() === null);
      validate();
      const matched = await browser("prepare", state, preset);
      // A changed preset may still create a preview. Save its ID for
      // cancellation only when this exact window owns a preview.
      if (matched !== true) {
        if (await browser("status", state) === "PREVIEW") {
          state.id = await room();
          await persist();
        }
        throw Error("Instagram preset changed");
      }
      await until(async () => {
        state.id = await room();
        return state.id;
      }, 15000);
      await persist();
      return instagramTarget(ingest, cfg.key);
    },
    async ready(state) {
      await owned(state);
      return await browser("ready", state, preset) === true;
    },
    async start(state, validate, signal) {
      await owned(state);
      validate();
      requireThat(await browser("publish", state, preset, signal) === true);
    },
    async sample(state) {
      const id = await room();
      if (!id) return {status:"STOPPED"};
      requireThat(state.account === cfg.user && state.id === id);
      // Instagram Login lists previews too. Only a LIVE indicator and an
      // active End control on our scoped producer confirm the public state.
      const {status, viewers}=await browser("sample", state);
      return {status, viewers:status==="STARTED" && Number.isInteger(viewers) &&
        viewers>=0 && viewers<1e9 ? viewers : null};
    },
    async comments(state) {
      requireThat(state.account === cfg.user && numeric(state.id));
      // Instagram Login can return an empty array even for an account with
      // visible comments. Only use the live dialog of the window we opened.
      const page = await commentPage(call, state.id).catch(() => null);
      if (page?.rows.length) return page;
      const rows = await browser("comments", state);
      requireThat(Array.isArray(rows));
      return {kind:"producer", rows};
    },
    async end(state) {
      if (!state.window) return;
      await verify();
      const id = await room();
      if (id) {
        requireThat(id === state.id && state.account === cfg.user);
        requireThat(await browser("end", state) === true);
        await until(async () => await room() === null, 25000);
      }
      requireThat(await browser("close", state) === true);
    },
  };
}

export async function instagram(mode,minutes=0) {
  const cfg = await credentials(mode,minutes);
  const call = graph(cfg.token, mode);
  return mode === "api" ? liveApi(call, cfg.user) : producer(call, cfg);
}

export async function checkInstagram(mode,minutes=0) {
  try {
    const client = await instagram(mode,minutes);
    await client.check();
    return client;
  } catch (error) {
    if (error.message === "An Instagram session is already open") console.error(error.message);
    else if (mode === "api") console.error("Check the Whistlegraph Live API grant and linked Page in the vault.");
    else console.error("Check the Whistlegraph preset, signed-in Chrome and desktop accessibility.");
    throw Error("Instagram preflight failed");
  }
}

// An opt-in can only attach to the verified, bounded GPU studio. No
// destination, access token or key is ever stored in the operator journal.
export async function joinInstagram(show, {save, remote, receiving, signal, client, wait = until}) {
  const state = show.instagram;
  requireThat(show.mode === "gpu" && show.saved && show.published &&
    Number.isSafeInteger(show.until) && state.phase === "requested");
  const dir = studioSession(show.session).directory;
  const validate = () => {
    signal.throwIfAborted();
    requireThat(Date.now() + 10000 < show.until, "Too close to cutoff");
  };
  const account = client || await instagram(state.mode);
  try {
    validate();
    state.phase = "preparing";
    await save(show);
    const [server, key] = await account.create(state, () => save(show), validate);
    validate();
    const input = instagramTarget(server, key);
    await remote("cd " + dir + " && test -f instagram.enabled && test ! -e stop" +
      " && test ! -e instagram.stop && umask 077 && set -C && cat > instagram.tmp" +
      " && mv instagram.tmp instagram.go", JSON.stringify(input));
    state.phase = "preview";
    await save(show);
    await wait(async () => {
      validate();
      return await receiving() && await account.ready(state);
    }, 55000, signal);
    validate();
    state.phase = "starting";
    await save(show);
    requireThat(await receiving());
    validate();
    await account.start(state, validate, signal);
    await wait(async () => (await account.sample(state)).status === "STARTED", 22000, signal);
    validate();
    await remote("cd " + dir + " && test ! -e stop && touch instagram.public");
    state.phase = "live";
    await save(show);
  } catch {
    // Cleanup must also run on a timeout after a successful POST. Never
    // create another broadcast to disambiguate a lost acknowledgment.
    state.phase = "unconfirmed";
    await save(show);
    throw Error("Instagram did not confirm live");
  }
}

export async function endInstagram(show, remote, client) {
  const state = show.instagram;
  if (!state || state.phase === "ended" || state.phase === "requested") return;
  const dir = studioSession(show.session).directory;
  const cut = () => remote("test ! -e " + dir + " || (cd " + dir +
    " && touch instagram.stop && rm -f instagram.tmp instagram.go instagram.public)");
  try {
    if (state.seat) {
      requireThat(client);
      await client.end(state);
    } else if (state.id || state.window) await (client || await instagram(state.mode)).end(state);
  } finally {
    await cut();
  }
  state.phase = "ended";
}


// One confirmed session owns the fourth writer and the incoming reader.
// Failures stay isolated from YouTube, TikTok, Twitch and GPU cleanup.
export async function runInstagram(show, options) {
  const {signal, remote, events, client, audience, save, receiving, log = console.log} = options;
  const {instagramComments} = await import("./studio-instagram-chat.mjs");
  const state = show.instagram;
  const dir = studioSession(show.session).directory;
  try {
    await joinInstagram(show, options);
    const read = instagramComments();
    log("Instagram live " + instagramUrl);
    let checked = 0, failures = 0, lastSeen = Date.now();
    while (!signal.aborted && Date.now() < show.until) {
      if (Date.now() - checked >= 12000) {
        const snapshot = await client.sample(state).catch(() => null);
        if (signal.aborted || finished.has(snapshot?.status)) break;
        if (snapshot?.status === "STARTED" && await receiving().catch(() => false)) {
          await remote("cd " + dir + " && test ! -e stop && touch instagram.public");
          checked = lastSeen = Date.now();
          audience({viewers:snapshot.viewers});
        } else {
          audience(null);
          events.emit("status", "lost");
          if (Date.now() - lastSeen > 45000) break;
          await sleep(4500, null, {signal});
          continue;
        }
      }
      try {
        const page = await client.comments(state);
        if (signal.aborted || Date.now() >= show.until) break;
        if (Date.now() - lastSeen >= 20000) continue;
        const rows = read(page);
        if (rows.length) events.emit("status", "incoming");
        for (const row of rows) events.emit("comment", row);
        failures = 0;
      } catch {
        events.emit("status", "lost");
        failures++;
      }
      await sleep(Math.min(12000, 4000 * (1 + failures)), null, {signal});
    }
  } catch {
    if (!signal.aborted) console.warn("Instagram interrupted. Other channels continue.");
  } finally {
    audience(null);
    events.emit("status", "lost");
    await endInstagram(show, remote, client);
    await save(show);
  }
}

if (import.meta.main) {
  const args = process.argv.slice(2);
  if (args.length === 1 && args[0] === "mode") {
    try { console.log(await hasLiveGrant() ? "api" : "none"); }
    catch { process.exitCode=1; }
  } else if (args.length !== 1 || !["api","producer"].includes(args[0])) process.exitCode = 2;
  else {
    try {
      await checkInstagram(args[0]);
      console.log("Instagram preflight passed. No broadcast started.");
    } catch {
      process.exitCode = 1;
    }
  }
}
