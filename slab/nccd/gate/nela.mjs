// nela.mjs — the gate signs in to the club's Authentik as its owner, so the
// owner's NCCd windows open the club's wiki and code already signed in.
//
// It walks what a browser would: the wiki's /auth/oidc sends it to Authentik,
// Authentik's flow executor (/api/v3/flows/executor/<flow>/) asks for the
// username and the password, and the flow's redirect goes back through the
// authorize URL to the wiki, which sets its accessToken cookie. What it hands
// back is the cookies a browser would then hold for the club's hosts: the
// wiki's and Authentik's own session, which signs the code (Forgejo) in with
// one click. A stage it does not know (a second factor, a captcha) stops it,
// and NCCd's own login stays as it was.

const HOPS = 20;

// A small cookie jar: enough for a login walk across a few hosts.
export class Jar {
  constructor() {
    this.cookies = new Map(); // `${domain}\t${path}\t${name}` → cookie
  }

  take(url, res) {
    const lines = typeof res.headers.getSetCookie === "function" ? res.headers.getSetCookie() : [];
    for (const line of lines) {
      const c = parseCookie(line, new URL(url));
      const key = `${c.domain}\t${c.path}\t${c.name}`;
      if (c.expires !== null && c.expires <= Date.now() / 1000) this.cookies.delete(key);
      else this.cookies.set(key, c);
    }
  }

  matching(url) {
    const u = new URL(url);
    return [...this.cookies.values()].filter(
      (c) =>
        (u.hostname === c.domain || (!c.hostOnly && u.hostname.endsWith(`.${c.domain}`))) &&
        u.pathname.startsWith(c.path) &&
        (!c.secure || u.protocol === "https:"),
    );
  }

  header(url) {
    return this.matching(url).map((c) => `${c.name}=${c.value}`).join("; ");
  }

  get(host, name) {
    return [...this.cookies.values()].find((c) => c.name === name && (c.domain === host || host.endsWith(`.${c.domain}`)))?.value;
  }

  all() {
    return [...this.cookies.values()];
  }
}

export function parseCookie(line, url) {
  const [pair, ...attrs] = line.split(";");
  const eq = pair.indexOf("=");
  const c = {
    name: pair.slice(0, eq).trim(),
    value: pair.slice(eq + 1).trim(),
    domain: url.hostname,
    hostOnly: true,
    path: "/",
    expires: null, // seconds since 1970, or null for a session cookie
    secure: false,
    httpOnly: false,
    sameSite: null,
  };
  for (const a of attrs) {
    const i = a.indexOf("=");
    const k = (i < 0 ? a : a.slice(0, i)).trim().toLowerCase();
    const v = i < 0 ? "" : a.slice(i + 1).trim();
    if (k === "domain" && v) (c.domain = v.replace(/^\./, "").toLowerCase()), (c.hostOnly = false);
    else if (k === "path" && v.startsWith("/")) c.path = v;
    else if (k === "expires" && c.expires === null) {
      const t = Date.parse(v);
      if (!Number.isNaN(t)) c.expires = Math.floor(t / 1000);
    } else if (k === "max-age") c.expires = Math.floor(Date.now() / 1000) + Number(v);
    else if (k === "secure") c.secure = true;
    else if (k === "httponly") c.httpOnly = true;
    else if (k === "samesite") c.sameSite = v;
  }
  return c;
}

// What to answer a stage with. Unknown stages stop the walk.
export function answer(ch, { user, password }) {
  switch (ch.component) {
    case "ak-stage-identification":
      return ch.password_fields ? { uid_field: user, password } : { uid_field: user };
    case "ak-stage-password":
      return { password };
    case "ak-stage-user-login":
      return { remember_me: true };
    case "ak-stage-consent":
      return { token: ch.token };
    default:
      return null;
  }
}

function why(ch) {
  const errs = Object.values(ch.response_errors || {}).flat().map((e) => e.string || e.message || String(e));
  return errs.length ? errs.join("; ") : ch.error_message || ch.component;
}

// Sign in to the wiki and, if given, the forge. Returns { cookies, hosts } for
// the hosts it signed in (the wiki's, Authentik's, the forge's). A jar from an
// earlier sign-in carries Authentik's session, so the password is only asked
// for when that has ended.
export async function signIn({
  user, password, jar = new Jar(), fetchImpl = fetch, log = () => {},
  wiki = "https://wiki.nela.computer", forge = null, forgeLogin = "/user/oauth2/authentik",
}) {
  const get = async (url, init = {}) => {
    const headers = { "user-agent": "nccd-gate", accept: "text/html,application/json", ...(init.headers || {}) };
    const cookie = jar.header(url);
    if (cookie) headers.cookie = cookie;
    const res = await fetchImpl(url, { ...init, headers, redirect: "manual" });
    jar.take(url, res);
    return res;
  };
  const hosts = new Set();
  // Follow a browser's way from `url`; where it ends.
  const walk = async (url) => {
    for (let hop = 0; hop < HOPS; hop++) {
      const u = new URL(url);
      const flow = u.pathname.match(/^\/if\/flow\/([\w-]+)\/?$/);
      if (flow) {
        hosts.add(u.hostname);
        url = await walkFlow({ base: u.origin, slug: flow[1], query: u.search.slice(1), get, jar, user, password, log });
        continue;
      }
      const res = await get(url);
      log(`${res.status} ${u.hostname}${u.pathname}`);
      if (res.status >= 300 && res.status < 400 && res.headers.get("location")) {
        if (/\/application\/o\/authorize\/?$/.test(u.pathname)) hosts.add(u.hostname);
        url = new URL(res.headers.get("location"), url).toString();
        continue;
      }
      await res.arrayBuffer().catch(() => {});
      return { host: u.hostname, path: u.pathname, status: res.status };
    }
    throw new Error("the club's login went round too many times");
  };

  const wikiHost = new URL(wiki).hostname;
  const w = await walk(`${wiki.replace(/\/$/, "")}/auth/oidc`);
  if (w.host !== wikiHost || w.status !== 200 || !jar.get(wikiHost, "accessToken")) {
    throw new Error(`the club's login ended at ${w.host}${w.path} (${w.status}) without signing in to the wiki`);
  }
  hosts.add(wikiHost);
  if (forge) {
    const forgeHost = new URL(forge).hostname;
    try {
      const f = await walk(`${forge.replace(/\/$/, "")}${forgeLogin}`);
      if (f.host === forgeHost && f.status === 200 && !/^\/user\/(login|link_account|sign_up)/.test(f.path)) hosts.add(forgeHost);
      else log(`the forge's login ended at ${f.host}${f.path} (${f.status})`);
    } catch (e) {
      log(`the forge's login: ${e.message}`);
    }
  }
  const cookies = jar.all().filter((c) => [...hosts].some((h) => c.domain === h || h.endsWith(`.${c.domain}`)));
  return { cookies, hosts: [...hosts] };
}

// The owner's club session, kept in memory and renewed when it is 12 hours old,
// when a window says the club refused it (at most every 10 minutes), or when
// the wiki's cookie has a week left.
export class Nela {
  constructor({ login, wiki, forge, signIn: sign = signIn, now = Date.now, log = () => {} }) {
    Object.assign(this, { login, wiki, forge, sign, now, log });
    this.jar = new Jar();
    this.last = null; // {cookies, hosts, at}
    this.running = null;
  }

  stale(fresh) {
    if (!this.last) return true;
    const age = this.now() - this.last.at;
    if (fresh) return age > 10 * 60_000;
    const token = this.last.cookies.find((c) => c.name === "accessToken");
    return age > 12 * 3600_000 || !token || (token.expires && token.expires * 1000 - this.now() < 7 * 86_400_000);
  }

  async session({ fresh = false } = {}) {
    if (!this.stale(fresh)) return this.last;
    this.running ||= this.sign({ ...this.login, jar: this.jar, wiki: this.wiki, forge: this.forge, log: this.log })
      .then((r) => (this.last = { ...r, at: this.now() }))
      .finally(() => (this.running = null));
    return this.running;
  }
}

async function walkFlow({ base, slug, query, get, jar, user, password, log }) {
  const api = `${base}/api/v3/flows/executor/${slug}/?query=${encodeURIComponent(query)}`;
  let res = await get(api, { headers: { accept: "application/json" } });
  for (let step = 0; step < HOPS; step++) {
    // After an answer, the executor redirects back to itself for the next stage.
    for (let r = 0; r < 5 && res.status >= 300 && res.status < 400 && res.headers.get("location"); r++) {
      res = await get(new URL(res.headers.get("location"), api).toString(), { headers: { accept: "application/json" } });
    }
    if (!res.ok) throw new Error(`the club's login answered ${res.status} at its ${slug} flow`);
    const ch = await res.json();
    log(`flow ${slug}: ${ch.component}`);
    if (ch.component === "xak-flow-redirect") return new URL(ch.to, base).toString();
    if (ch.response_errors && Object.keys(ch.response_errors).length) throw new Error(`the club's login refused: ${why(ch)}`);
    const body = answer(ch, { user, password });
    if (!body) throw new Error(`the club's login asks for ${ch.component}, which the gate cannot answer`);
    const csrf = jar.get(new URL(base).hostname, "authentik_csrf");
    res = await get(api, {
      method: "POST",
      headers: { accept: "application/json", "content-type": "application/json", ...(csrf ? { "x-authentik-csrf": csrf } : {}) },
      body: JSON.stringify({ component: ch.component, ...body }),
    });
  }
  throw new Error(`the club's ${slug} flow did not finish`);
}
