import { randomUUID } from "node:crypto";
import { fakeDb } from "./account-deletion-fakes.mjs";
import { createLogin } from "../backend/bluesky/login.mjs";
import { BASE, ORIGIN } from "../backend/bluesky/identity.mjs";
import { AUTH, CLIENT } from "../backend/bluesky/auth0.mjs";
import { random, sha, storage, clientSecret, actionSecret } from "../backend/bluesky/storage.mjs";

export const root = "only-fixture-key";
export const did = "did:plc:abcdefghijklmnopqrstuvwx";
export const profile = { did, handle: "butterfly.bsky.social", displayName: "Butterfly",
  avatar: "https://cdn.bsky.app/img/avatar/plain/" + did + "/example@jpeg" };
export const primary = "auth0|primary";
export const outer = {
  client_id: CLIENT, redirect_uri: AUTH + "/login/callback", response_type: "code",
  code_challenge_method: "S256", scope: "profile",
};
export const formHeaders = { "content-type": "application/x-www-form-urlencoded", origin: ORIGIN };
export const read = response => JSON.parse(response.body);
export const csrf = response => /name="csrf" value="([^"]+)"/.exec(response.body)?.[1];
export const location = response => new URL(response.headers.Location);
export const bearer = secret => ({ authorization: "Bearer " + secret });

function memory() {
  const db = fakeDb();
  return { collection(name) {
    const collection = db.collection(name);
    return {
      ...collection, async createIndex() {},
      async insertOne(doc) {
        if (name === "bluesky-logins" && db.all(name).some(x => x.did === doc.did || x.sub === doc.sub)) {
          throw Object.assign(Error("Conflict"), { code: 11000 });
        }
        return collection.insertOne(doc);
      },
      async findOneAndDelete(query) {
        const row = await collection.findOne(query);
        return row && (await collection.deleteOne(query)).deletedCount ? row : null;
      },
    };
  } };
}

export async function fixture(t, overrides = {}) {
  let db = memory();
  const port = process.env.AC_BLUESKY_TEST_PORT;
  if (port) {
    if (!/^\d{1,5}$/.test(port)) throw Error("Expected a local MongoDB port");
    const { MongoClient } = await import("mongodb");
    const client = await MongoClient.connect("mongodb://127.0.0.1:" + port, { directConnection: true });
    db = client.db("bluesky_fixture_" + randomUUID().replaceAll("-", ""));
    t.after(async () => { try { await db.dropDatabase(); } finally { await client.close(); } });
  }
  const state = { now: Date.now(), profile: { ...profile }, checked: [], binds: [], disconnects: [],
    primary, handle: "pal", available: true, callbacks: 0 };
  const now = () => state.now;
  const store = await storage(db, root, now);
  const identity = {
    async start(handle, nonce) {
      state.typed = handle;
      state.oauthKey = random();
      return { url: "https://bsky.social/oauth/authorize", pending: { key: state.oauthKey, nonce, verifier: "private-pkce" } };
    },
    async finish(query, pending, nonce) {
      if (query.get("code") !== "valid" || pending.nonce !== nonce) throw Error("sensitive callback error");
      state.callbacks++;
      return { ...state.profile };
    },
  };
  const login = createLogin({
    root, store, now, identity,
    accounts: {
      async check(sub) { state.checked.push(sub); if (state.blocked) throw Error("Inactive"); },
      async bind(...args) { state.binds.push(args); },
      async disconnect(link) { state.disconnects.push(link); },
    },
    authenticate: async () => ({ sub: state.primary, authenticatedAt: state.now }),
    accountLocked: async () => !!state.locked,
    handleFor: async sub => sub === primary ? state.handle : null,
    available: async () => state.available,
    ...overrides,
  });
  const send = (route, method = "GET", headers = {}, body = null) => {
    const url = new URL(BASE + "/" + route);
    return login({ httpMethod: method, headers: { host: "aesthetic.computer", ...headers },
      path: url.pathname, rawUrl: url.href, queryStringParameters: Object.fromEntries(url.searchParams), body });
  };
  function browser() {
    let cookie;
    const verifier = random(), outerState = random();
    const begin = (extra = {}) => visit("authorize?" + new URLSearchParams({
      ...outer, code_challenge: sha(verifier), state: outerState, ...extra,
    }));
    async function visit(path, params, headers = {}) {
      const result = await send(path, params ? "POST" : "GET", { cookie, ...(params && formHeaders), ...headers },
        params && new URLSearchParams(params).toString());
      if (result.headers["Set-Cookie"]) cookie = result.headers["Set-Cookie"].split(";")[0];
      return result;
    }
    const submit = (page, choice, extra = {}) => visit("continue", { choice, csrf: csrf(page), ...extra });
    const pending = async () => store.read("browser", cookie?.split("=")[1]);
    async function start() {
      await submit(await begin(), "start", { handle: "@Butterfly.BSKY.SOCIAL" });
      return "callback?code=valid&state=" + (await pending()).pending.key;
    }
    async function choose() {
      await visit(await start());
      return visit("review");
    }
    async function reauth(screen) {
      const result = await submit(screen, "existing");
      const state = location(result).searchParams.get("state");
      await visit("account-callback?code=proof&state=" + state);
      return visit("review");
    }
    const exchange = (result, extra = {}) => send("token", "POST", formHeaders, new URLSearchParams({
      client_id: CLIENT, client_secret: clientSecret(root), grant_type: "authorization_code",
      code: location(result).searchParams.get("code"), code_verifier: verifier, redirect_uri: outer.redirect_uri, ...extra,
    }).toString());
    return { visit, begin, submit, choose, start, reauth, exchange, outerState, pending, cookie: () => cookie };
  }
  const bind = (subject, identityId) => send("binding", "POST", { "x-ac-bluesky": actionSecret(root) },
    JSON.stringify({ subject, identityId }));
  return { db, state, store, browser, send, login, bind };
}
