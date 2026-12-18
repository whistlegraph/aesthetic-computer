import { randomBytes } from "node:crypto";
import { BASE, ORIGIN, PATH, normalizeHandle, suggestedHandle } from "./identity.mjs";
import { CLIENT, authorization, finishAccount, startAccount } from "./auth0.mjs";
import { actionSecret, clientSecret, equal, random, sha, FLOW_MS, PROOF_MS } from "./storage.mjs";
import { providerSub } from "./subjects.mjs";
import { page, done, failed } from "./pages.mjs";

const COOKIE = "__Host-ac-bluesky";
const cookie = value => `${COOKIE}=${value}; Path=/; Secure; HttpOnly; SameSite=Lax; Max-Age=${value ? 600 : 0}`;
const common = {
  "Cache-Control": "no-store", "Referrer-Policy": "strict-origin", "X-Content-Type-Options": "nosniff",
  "X-Frame-Options": "DENY", "X-Robots-Tag": "noindex, nofollow",
  "Content-Security-Policy": "default-src 'none'; frame-ancestors 'none'; base-uri 'none'; style-src 'unsafe-inline'; font-src https://assets.aesthetic.computer; img-src https://cdn.bsky.app https://oven.aesthetic.computer https://art.aesthetic.computer/backdrop/kidlisp/; form-action 'self' https://bsky.social https://at.aesthetic.computer https://hi.aesthetic.computer https://aesthetic.us.auth0.com https://rax.ac",
};
export const json = (statusCode, data) => ({ statusCode, headers: { ...common, "Content-Type": "application/json" }, body: JSON.stringify(data) });
const html = (statusCode, body, headers) => ({ statusCode, headers: { ...common, "Content-Type": "text/html; charset=utf-8", ...headers }, body });
const redirect = (Location, token = "") => html(303, "", { Location, "Set-Cookie": cookie(token) });
const expired = () => html(400, failed("This sign-in expired or was cancelled. Please try again."));
const closed = title => html(200, done(title), { "Set-Cookie": cookie("") });
export const unavailable = () => html(503, done("Bluesky sign-in is unavailable"));
const bad = () => json(400, { error: "invalid_request" });
const conflict = () => html(409, failed("One of these accounts is already connected. Disconnect it before linking another."));
const readCookie = headers => (headers.cookie || "").split(/;\s*/).find(c => c.startsWith(COOKIE + "="))?.slice(COOKIE.length + 1);
const oneEach = params => [...params.keys()].every(key => params.getAll(key).length === 1);
function form(event) {
  if (event.isBase64Encoded || typeof event.body !== "string" || event.body.length > 4096 ||
      !/^application\/x-www-form-urlencoded(?:;|$)/i.test(event.headers["content-type"] || "")) return null;
  const params = new URLSearchParams(event.body);
  return oneEach(params) ? params : null;
}
function auth0Client(headers, params, secret) {
  if (!params) return false;
  let id = params.get("client_id"), password = params.get("client_secret");
  if (headers.authorization) {
    if (!headers.authorization.startsWith("Basic ") || password) return false;
    const credentials = Buffer.from(headers.authorization.slice(6), "base64").toString();
    const pos = credentials.indexOf(":");
    if (pos < 0 || (id && id !== CLIENT)) return false;
    id = credentials.slice(0, pos);
    password = credentials.slice(pos + 1);
  }
  return id === CLIENT && equal(password, secret);
}

// Lith is an AT OAuth client towards Bluesky and a single-client OAuth
// provider towards Auth0. Never hand AT credentials to the browser or Auth0.
export function createLogin({ root, identity, store, accounts, handleFor, available, accountLocked,
    authenticate = finishAccount, now = Date.now }) {
  const { links, read, save } = store;
  const counters = new Map();
  const active = async sub => !await store.locked(sub) && !await accountLocked(sub);
  const fresh = proof => proof && Number.isFinite(proof.authenticatedAt) &&
    proof.authenticatedAt <= now() + 5000 && now() - proof.authenticatedAt < PROOF_MS;
  async function checkAccount(proof) {
    if (!fresh(proof) || !await active(proof.sub)) throw Error("Stale account");
    await accounts.check(proof.sub);
    const handle = await handleFor(proof.sub);
    if (!handle || typeof handle !== "string" || (proof.handle && proof.handle !== handle)) throw Error("Account changed");
    return { ...proof, handle };
  }
  async function current(id) {
    const link = await links.findOne({ _id: id });
    if (!link || link.disconnecting || !await active(link.sub)) throw Error("Inactive account");
    return link;
  }
  async function step(tx, name, location, alert) {
    tx.step = name;
    tx.csrf = random();
    const token = random();
    await save("browser", token, tx, tx.until, tx.account?.sub);
    if (location) return redirect(location, token);
    return html(200, page(tx, alert), { "Set-Cookie": cookie(token) });
  }
  function back(tx, params) {
    return redirect(tx.outer.redirect + "?" + new URLSearchParams({ ...params, state: tx.outer.state }));
  }
  async function grant(tx, link) {
    if (!tx.outer) return closed("Bluesky connected");
    await current(link._id);
    const code = random();
    await save("code", code, { id: link._id, redirect: tx.outer.redirect, challenge: tx.outer.challenge },
      now() + 60_000, link.sub);
    return back(tx, { code });
  }
  async function token(event) {
    const params = form(event);
    if (!auth0Client(event.headers, params, clientSecret(root))) return json(401, { error: "invalid_client" });
    const verifier = params.get("code_verifier");
    if (params.get("grant_type") !== "authorization_code" || !/^[a-zA-Z0-9._~-]{43,128}$/.test(verifier || "")) return bad();
    const code = await read("code", params.get("code"), true);
    if (!code || code.redirect !== params.get("redirect_uri") || !equal(sha(verifier), code.challenge)) {
      return json(400, { error: "invalid_grant" });
    }
    const link = await current(code.id);
    const access = random();
    await save("profile", access, { id: link._id }, now() + 60_000, link.sub);
    return json(200, { access_token: access, token_type: "Bearer", expires_in: 60, scope: "profile" });
  }
  async function profile(headers) {
    const access = /^Bearer ([A-Za-z0-9_-]{43})$/.exec(headers.authorization || "")?.[1];
    const ref = await read("profile", access, true);
    if (!ref) return json(401, { error: "invalid_token" });
    const link = await current(ref.id);
    // A linked user already has an Auth0 profile. Unlinking can leave the
    // secondary identity in Auth0, so keep its public details only in AC.
    if (link.sub !== providerSub(link._id)) return json(200, { user_id: link._id });
    return json(200, { user_id: link._id, nickname: link.handle || "Bluesky",
      name: link.displayName || link.handle || "Bluesky", picture: link.avatar });
  }
  async function binding(event) {
    if (!equal(event.headers["x-ac-bluesky"], actionSecret(root))) return json(403, { error: "forbidden" });
    if (typeof event.body !== "string" || event.body.length > 1024) return bad();
    const { subject, identityId } = JSON.parse(event.body);
    if (typeof subject !== "string" || typeof identityId !== "string" ||
        !/^(?:bluesky\|)?[a-f0-9]{32}$/.test(identityId)) return bad();
    const id = identityId.replace(/^bluesky\|/, "");
    const link = await current(id);
    if (![link.sub, providerSub(id)].includes(subject)) return bad();
    await accounts.bind(link, subject, identityId);
    await current(id);
    const handle = await handleFor(link.sub);
    const suggestion = !handle && suggestedHandle(link.handle);
    return json(200, { subject: link.sub, handle: handle || null,
      suggestion: suggestion && await available(suggestion) ? suggestion : "" });
  }

  async function continueFlow(tx, params) {
    const choice = params.get("choice");
    if (choice === "cancel") return tx.outer ? back(tx, { error: "access_denied" }) : redirect(ORIGIN + "/prompt");
    if (tx.step === "start" && choice === "start") {
      tx.attempts = (tx.attempts || 0) + 1;
      if (tx.attempts > 5) return expired();
      const input = params.get("handle")?.trim() || "";
      const handle = normalizeHandle(input);
      if (input && !handle) return step(tx, "start", null, "Enter a full handle like you.bsky.social or leave it blank.");
      tx.state = random();
      try {
        const { url, pending } = await identity.start(handle, tx.state);
        tx.pending = pending;
        return step(tx, "callback", url);
      } catch {
        return step(tx, "start", null, "Couldn’t reach that account. Check the handle or leave it blank to sign in at Bluesky.");
      }
    }
    if (["choose", "manage"].includes(tx.step) && choice === "existing") {
      const { proof, url } = startAccount();
      tx.proof = proof;
      return step(tx, "account-callback", url);
    }
    if (tx.step === "disconnect" && choice === "disconnect") {
      const { sub } = await checkAccount(tx.account);
      const match = { _id: tx.link, sub };
      const link = await links.findOneAndUpdate(match, { $set: { disconnecting: true } },
        { returnDocument: "after", includeResultMetadata: false });
      if (!link || link.sub === providerSub(link._id)) return conflict();
      await accounts.disconnect(link);
      await links.deleteOne(match);
      return closed("Bluesky disconnected");
    }
    const creating = tx.step === "choose" && choice === "create" && tx.outer && !tx.account;
    const linking = tx.step === "confirm" && choice === "link" && tx.account;
    if (!(creating || linking) || !tx.profile?.did || !fresh(tx.verified)) return expired();
    const _id = randomBytes(16).toString("hex");
    const sub = creating ? providerSub(_id) : (await checkAccount(tx.account)).sub;
    const link = { ...tx.profile, _id, sub, createdAt: new Date(now()) };
    try { await links.insertOne(link); }
    catch (error) { if (error.code === 11000) return conflict(); throw error; }
    return grant(tx, link);
  }

  async function callback(tx, query) {
    if (tx.step === "account-callback") {
      try {
        tx.account = await checkAccount(await authenticate(query, tx.proof));
      } catch {
        return html(400, failed("Use your original AC sign-in. You’ll need a verified email and an AC handle to connect Bluesky."));
      }
      delete tx.proof;
      const other = await links.findOne({ sub: tx.account.sub });
      if (other && tx.profile) return conflict();
      if (other) {
        tx.link = other._id;
        tx.profile = { handle: other.handle, displayName: other.displayName, avatar: other.avatar };
        return step(tx, "disconnect", BASE + "/review");
      }
      return step(tx, tx.profile ? "confirm" : "start", BASE + "/review");
    }
    const verified = await identity.finish(query, tx.pending, tx.state);
    delete tx.pending;
    delete tx.state;
    tx.profile = verified;
    tx.verified = { authenticatedAt: now() };
    const existing = await links.findOne({ did: verified.did });
    if (existing) {
      if (tx.account || existing.disconnecting || !await active(existing.sub)) return conflict();
      // Never reassign ownership when a handle changes.
      await links.updateOne({ _id: existing._id, did: verified.did }, { $set: {
        handle: verified.handle, displayName: verified.displayName || "", avatar: verified.avatar || "",
      } });
      return grant(tx, existing);
    }
    return step(tx, tx.account ? "confirm" : "choose", BASE + "/review");
  }

  return async function login(event) {
    const { headers, httpMethod: method, path } = event;
    if (headers.host !== "aesthetic.computer" || !path.startsWith(PATH + "/")) return bad();
    const route = path.slice(PATH.length + 1);
    try {
      if (route === "client-metadata.json" && method === "GET") return json(200, identity.clientMetadata);
      if (route === "jwks.json" && method === "GET") return json(200, identity.jwks);
      if (route === "token" && method === "POST") return await token(event);
      if (route === "userinfo" && method === "GET") return await profile(headers);
      if (route === "binding" && method === "POST") return await binding(event);
      if ((event.rawUrl || "").length > 8192) return bad();
      const query = new URL(event.rawUrl || path, ORIGIN).searchParams;
      if (!oneEach(query)) return bad();
      if (method === "GET" && ["authorize", "manage"].includes(route)) {
        const ip = headers["cf-connecting-ip"] || headers["x-real-ip"] || headers["x-forwarded-for"]?.split(",")[0] || "?";
        for (const [key, rate] of counters) if (rate.until <= now()) counters.delete(key);
        const rate = counters.get(ip) || { until: now() + 60000, count: 0 };
        if (counters.size >= 10000 || ++rate.count > 30) return json(429, { error: "slow_down" });
        counters.set(ip, rate);
        const tx = { until: now() + FLOW_MS };
        if (route === "authorize") tx.outer = authorization(query);
        return await step(tx, tx.outer ? "start" : "manage");
      }
      const browser = readCookie(headers);
      const tx = await read("browser", browser);
      if (!tx) return expired();
      if (method === "GET" && route === "review") return html(200, page(tx));
      if (method === "POST" && route === "continue") {
        const params = form(event);
        if (headers.origin !== ORIGIN || !equal(params?.get("csrf"), tx.csrf)) return json(403, { error: "forbidden" });
        if (!await read("browser", browser, true)) return expired();
        return await continueFlow(tx, params);
      }
      if (method === "GET" && route === tx.step && ["callback", "account-callback"].includes(route)) {
        const expected = route === "callback" ? tx.pending.key : tx.proof.state;
        if (!equal(query.get("state"), expected) || !await read("browser", browser, true)) return expired();
        if (query.has("error")) return tx.outer ? back(tx, { error: "access_denied" }) : expired();
        return await callback(tx, query);
      }
      return bad();
    } catch {
      // OAuth errors can contain codes, DPoP keys, profile fields and state.
      return ["token", "userinfo", "binding"].includes(route) ? json(400, { error: "invalid_grant" }) : expired();
    }
  };
}
