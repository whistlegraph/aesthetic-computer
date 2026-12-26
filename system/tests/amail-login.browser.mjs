// amail's login, end to end in Chrome, with Auth0 and /api/mail faked.
// node system/tests/amail-login.browser.mjs
import assert from "node:assert/strict";
import { readFile } from "node:fs/promises";
import { chromium } from "playwright";

const root = new URL("../", import.meta.url);
const read = (path) => readFile(new URL(path, root), "utf8");
const page_ = await read("public/amail.aesthetic.computer/index.html");
const sdk = await read("public/aesthetic.computer/dep/auth0-spa-js.production.js");
const forwarder = (await read("netlify/functions/index.mjs")).match(/<script>\s*\/\/ 📬[\s\S]*?<\/script>/)[0];
const SITE = "https://aesthetic.computer", HI = "https://hi.aesthetic.computer";
const CLIENT = "LVdZaMbyXctkGfZDnpzDATB5nR0ZhmMt";
const part = (value) => Buffer.from(JSON.stringify(value)).toString("base64url");

const browser = await chromium.launch({ channel: "chrome", headless: true });

// `hosted`: signed in at hi. `answer`: what its visible login page does.
async function visit({ hosted = false, answer = "code", handed, path = "/amail" } = {}) {
  const context = await browser.newContext();
  const seen = { authorize: [], popups: 0, tokens: [] };
  let nonce;
  await context.addInitScript(() => Object.defineProperty(navigator, "webdriver", { get: () => false }));
  if (handed) await context.addInitScript((token) => {
    if (!sessionStorage.getItem("seeded")) {
      sessionStorage.setItem("seeded", "1");
      localStorage.setItem("session-aesthetic", btoa(JSON.stringify({ accessToken: token, account: { id: "x", label: "x" } })));
    }
  }, handed);
  await context.route("**/*", async (route) => {
    const url = new URL(route.request().url());
    const html = (body) => route.fulfill({ contentType: "text/html", body });
    const json = (body, status = 200) => route.fulfill({ status, json: body, headers: { "access-control-allow-origin": SITE, "access-control-allow-headers": "*" } });
    if (url.origin === HI && url.pathname === "/authorize") {
      const silent = url.searchParams.get("prompt") === "none";
      seen.authorize.push(silent ? "silent" : "shown");
      nonce = url.searchParams.get("nonce");
      const to = new URL(url.searchParams.get("redirect_uri"));
      to.searchParams.set("state", url.searchParams.get("state"));
      if (silent ? hosted : answer === "code") to.searchParams.set("code", "c");
      else { to.searchParams.set("error", silent ? "login_required" : "access_denied"); to.searchParams.set("error_description", "no"); }
      return html(`<script>location.replace(${JSON.stringify(to.href)})</script>`);
    }
    if (url.origin === HI && url.pathname === "/oauth/token") {
      const now = Math.floor(Date.now() / 1000);
      return json({ access_token: "fresh", refresh_token: "r", expires_in: 3600, scope: "openid profile email offline_access",
        id_token: `${part({ alg: "RS256", kid: "k" })}.${part({ iss: HI + "/", aud: CLIENT, sub: "auth0|1", nonce, iat: now, exp: now + 3600 })}.x` });
    }
    if (url.pathname === "/amail") return html(page_);
    if (url.pathname === "/") return html(`<!doctype html><head>${forwarder}</head><body>root</body>`);
    if (url.pathname.endsWith("auth0-spa-js.production.js")) return route.fulfill({ contentType: "text/javascript", body: sdk });
    if (url.pathname === "/api/mail") {
      const token = (route.request().headers().authorization || "").slice(7);
      seen.tokens.push(token);
      if (!["fresh", "handed-good"].includes(token)) return json({ message: "unauthorized" }, 401);
      return json(url.searchParams.has("count") ? { unread: 0 } : { inbox: [], sent: [], unread: 0, addresses: ["@test"] });
    }
    return route.fulfill({ status: 404, body: "" });
  });
  const page = await context.newPage();
  context.on("page", () => seen.popups++);
  await page.goto(SITE + path);
  return { page, seen, context };
}
const opened = (page) => page.waitForSelector("#app:not([hidden])", { timeout: 8000 });
const gated = (page) => page.waitForSelector("#login:not([hidden])", { timeout: 8000 });

const tests = {
  async "signed in at hi: opens with no click, hash kept, URL clean"() {
    const { page, seen } = await visit({ hosted: true, path: "/amail#with=@friend" });
    await opened(page);
    assert.deepEqual(seen.authorize, ["silent"]);
    await page.waitForFunction(() => document.getElementById("to").value === "@friend");
    assert.equal(page.url(), SITE + "/amail");
  },
  async "signed out: asks quietly once, then the button is a full-page trip"() {
    const { page, seen } = await visit();
    await gated(page);
    assert.match(await page.textContent("#gate-text"), /^Log in with/);
    await page.reload(); await gated(page);
    assert.deepEqual(seen.authorize, ["silent"]);
    await page.click("#login"); await opened(page);
    assert.deepEqual(seen.authorize, ["silent", "shown"]);
    assert.equal(seen.popups, 0);
    assert.equal(page.url(), SITE + "/amail");
  },
  async "cancelled login says so and can be tried again"() {
    const { page } = await visit({ answer: "cancel" });
    await gated(page); await page.click("#login");
    await page.waitForFunction(() => document.getElementById("gate-text").textContent === "Login was cancelled.");
    assert.equal(await page.isEnabled("#login"), true);
  },
  async "the prompt's handed session opens amail without Auth0"() {
    const { page, seen } = await visit({ handed: "handed-good" });
    await opened(page);
    assert.deepEqual(seen.authorize, []);
  },
  async "an expired handed session gives way to a fresh login"() {
    const { page, seen } = await visit({ handed: "handed-old", hosted: true });
    await opened(page);
    assert.equal(seen.tokens.at(-1), "fresh");
    assert.equal(await page.evaluate(() => localStorage.getItem("session-aesthetic")), null);
  },
  async "another page's login is left at the root"() {
    const { page } = await visit();
    await gated(page);
    await page.evaluate(() => sessionStorage.setItem("amail-login", JSON.stringify({ state: "mine" })));
    await page.goto(SITE + "/?code=c&state=other");
    await page.waitForTimeout(300);
    assert.equal(new URL(page.url()).pathname, "/");
  },
};
let failed = 0;
for (const [name, run] of Object.entries(tests)) {
  try { await run(); console.log("ok   " + name); }
  catch (err) { failed++; console.log("FAIL " + name + "\n     " + err.message); }
}
await browser.close();
process.exit(failed ? 1 : 0);
