import test from "node:test";
import assert from "node:assert/strict";
import { readFile, mkdir } from "node:fs/promises";
import { createServer } from "node:https";
import { execFileSync } from "node:child_process";
import { chromium } from "playwright";
import { fixture, profile, outer, root, bearer, read, formHeaders, did, primary } from "./bluesky-login-fixture.mjs";
import { BASE, ORIGIN } from "../backend/bluesky/identity.mjs";
import { AUTH, CALLBACK, SPA, CLIENT } from "../backend/bluesky/auth0.mjs";
import { providerSub } from "../backend/bluesky/subjects.mjs";
import { random, sha, clientSecret } from "../backend/bluesky/storage.mjs";

const rax = "https://rax.ac";
const file = path => readFile(new URL(path, import.meta.url));
const part = claims => Buffer.from(JSON.stringify(claims)).toString("base64url");

async function phone(t, { width = 390, colorScheme = "light" } = {}) {
  const f = await fixture(t);
  // A synthetic Playwright response cannot intercept a second origin after
  // an HTTP redirect. Route every hostname to one ephemeral TLS server.
  const pem = execFileSync("openssl", ["req", "-x509", "-newkey", "ec", "-pkeyopt", "ec_paramgen_curve:P-256",
    "-nodes", "-subj", "/CN=localhost", "-days", "1", "-keyout", "-", "-out", "-"], { stdio: ["ignore", "pipe", "pipe"] });
  const server = createServer({ key: pem, cert: pem }, (req, res) => serve(req, res).catch(error => {
    errors.push(error.message);
    res.writeHead(500).end();
  }));
  await new Promise(resolve => server.listen(0, "127.0.0.1", resolve));
  t.after(() => { server.closeAllConnections(); server.close(); });
  const browser = await chromium.launch({ headless: true, channel: process.env.PLAYWRIGHT_CHANNEL,
    args: ["--no-proxy-server", "--host-resolver-rules=MAP * 127.0.0.1:" + server.address().port] });
  t.after(() => browser.close());
  const page = await browser.newPage({ viewport: { width, height: width === 320 ? 568 : 844 },
    isMobile: true, hasTouch: true, colorScheme, ignoreHTTPSErrors: true });
  page.setDefaultTimeout(8000);
  const errors = [];
  page.on("pageerror", error => errors.push(error.message));
  page.on("console", msg => { if (msg.text().includes("Content Security Policy")) errors.push(msg.text()); });
  let auth, sub;
  const verifier = random(), state = random();
  const authorize = BASE + "/authorize?" + new URLSearchParams({ ...outer, code_challenge: sha(verifier), state });

  // Keep the real Rax account module, Auth0 SPA SDK, cookies, redirects,
  // form posts, PKCE and AC server. Simulate only the remote providers.
  async function serve(req, res) {
    const url = new URL(req.url, "https://" + req.headers.host);
    const chunks = [];
    for await (const chunk of req) chunks.push(chunk);
    const data = Buffer.concat(chunks).toString();
    const send = (type, body) => res.writeHead(200, { "content-type": type }).end(body);
    const html = body => send("text/html", '<meta name="viewport" content="width=device-width">' + body);
    const script = body => send("text/javascript", body);
    const jump = location => res.writeHead(303, { location }).end();
    if (url.hostname === "assets.aesthetic.computer") {
      res.setHeader("Access-Control-Allow-Origin", "*");
      return send("font/woff", await file("../public/type/webfonts/ywft-processing-bold.woff"));
    }
    // The public backdrop redirects to the art host. Exercise the same CSP boundary.
    if (url.hostname === "oven.aesthetic.computer") return jump("https://art.aesthetic.computer/backdrop/kidlisp/v2/pool/test.webp");
    if (url.hostname === "art.aesthetic.computer") return send("image/webp",
      await file("../../papers/arxiv-kidlisp/figures/kidlisp-backdrop.webp"));
    if (url.hostname === "cdn.bsky.app") return send("image/svg+xml", await file("../public/purple-pals.svg"));
    if (url.origin === rax) {
      if (url.pathname === "/account.mjs") return script(await file("../../rax/account.mjs"));
      if (url.pathname === "/pair-desk.mjs") return script("export const secondPlayer = false");
      if (url.pathname === "/auth0.js") return script(await file("../public/aesthetic.computer/dep/auth0-spa-js.production.js"));
      return html(`<button>Sign up</button><script type="module">
        import { askAccount, accountToken } from "/account.mjs";
        document.querySelector("button").onclick = () => askAccount();
        if (await accountToken()) document.body.textContent = "Rax signed in";
      </script>`);
    }
    if (url.origin === AUTH && url.pathname === "/authorize") {
      if (url.searchParams.get("redirect_uri") === CALLBACK)
        return jump(CALLBACK + "?code=proof&state=" + url.searchParams.get("state"));
      auth = url.searchParams;
      assert.equal(auth.get("client_id"), SPA);
      assert.equal(auth.get("redirect_uri"), rax);
      assert.equal(auth.get("code_challenge_method"), "S256");
      return html('<a href="' + authorize + '">Continue with Bluesky</a>');
    }
    if (url.origin === AUTH && url.pathname === "/login/callback") {
      assert.equal(url.searchParams.get("state"), state);
      const exchange = await f.send("token", "POST", formHeaders, new URLSearchParams({
        client_id: CLIENT, client_secret: clientSecret(root), code: url.searchParams.get("code"),
        code_verifier: verifier, grant_type: "authorization_code", redirect_uri: outer.redirect_uri,
      }).toString());
      assert.equal(exchange.statusCode, 200);
      const user = read(await f.send("userinfo", "GET", bearer(read(exchange).access_token)));
      const binding = read(await f.bind(providerSub(user.user_id), user.user_id));
      sub = binding.subject;
      f.state.suggestion = binding.suggestion;
      return jump(rax + "/?code=fixture&state=" + encodeURIComponent(auth.get("state")));
    }
    if (url.origin === AUTH && url.pathname === "/oauth/token") {
      res.setHeader("Access-Control-Allow-Origin", rax);
      res.setHeader("Access-Control-Allow-Headers", "auth0-client, content-type");
      if (req.method === "OPTIONS") return res.writeHead(204).end();
      const payload = data.startsWith("{") ? JSON.parse(data) : Object.fromEntries(new URLSearchParams(data));
      assert.equal(sha(payload.code_verifier), auth.get("code_challenge"));
      const now = Math.floor(Date.now() / 1000);
      const claims = { iss: AUTH + "/", aud: SPA, sub, nonce: auth.get("nonce"), iat: now, exp: now + 3600 };
      return send("application/json", JSON.stringify({ access_token: "fixture", token_type: "Bearer", expires_in: 3600,
        id_token: [part({ alg: "RS256" }), part(claims), "fixture"].join(".") }));
    }
    if (url.origin === "https://bsky.social") return jump(BASE + "/callback?code=valid&state=" + f.state.oauthKey);
    if (url.origin === ORIGIN && url.href.startsWith(BASE + "/")) {
      const result = await f.login({ path: url.pathname, rawUrl: url.href, httpMethod: req.method, body: data, headers: req.headers });
      return res.writeHead(result.statusCode, result.headers).end(result.body);
    }
    res.writeHead(404).end();
  }
  async function capture(name) {
    await page.evaluate(() => document.fonts.ready);
    assert.ok(await page.evaluate(() => document.documentElement.scrollWidth <= innerWidth));
    assert.ok(await page.locator("button").evaluateAll(bs => bs.every(b => b.getBoundingClientRect().height >= 44)));
    const dir = process.env.AC_BLUESKY_EVIDENCE_DIR;
    if (dir) {
      await mkdir(dir, { recursive: true });
      await page.screenshot({ path: dir + "/" + name + ".png", fullPage: true });
    }
  }
  const tap = name => page.getByRole("button", { name, exact: true }).tap();
  async function start() {
    await page.goto(rax);
    await tap("Sign up");
    await page.getByText("Continue with Bluesky").tap();
    await page.getByLabel("Bluesky handle").waitFor();
  }
  async function landed() {
    await page.getByText("Rax signed in").waitFor();
    assert.equal(page.url(), rax + "/");
    assert.deepEqual(errors, []);
  }
  return { page, start, tap, capture, landed, errors, ...f };
}

test("phone signup from Rax completes the SPA redirect and proposes a name without email", async t => {
  const f = await phone(t);
  await f.start();
  await f.capture("bluesky-start");
  await f.page.getByLabel("Bluesky handle").fill("missing-domain");
  await f.tap("Continue to Bluesky");
  await f.page.getByRole("alert").waitFor();
  await f.page.getByLabel("Bluesky handle").fill("@ButterFly.bsky.social");
  await f.tap("Continue to Bluesky");
  await f.page.getByText("@" + profile.handle).waitFor();
  await f.capture("bluesky-join");
  assert.equal(f.state.typed, profile.handle);
  await f.tap("Create an AC account");
  await f.landed();
  assert.equal(f.state.suggestion, "butterfly");
  assert.equal((await f.page.context().cookies(ORIGIN)).find(c => c.name === "__Host-ac-bluesky"), undefined);
});

test("a small dark phone can link, return to Rax, then disconnect after reauthentication", async t => {
  const f = await phone(t, { width: 320, colorScheme: "dark" });
  await f.start();
  await f.tap("Continue to Bluesky");
  await f.tap("I have an AC account");
  await f.page.getByText("Connect to @pal?").waitFor();
  await f.capture("bluesky-link");
  await f.tap("Connect Bluesky");
  await f.landed();
  assert.equal((await f.store.links.findOne({ did })).sub, primary);
  await f.page.goto(BASE + "/manage");
  await f.tap("Sign in to AC");
  await f.page.getByText("Bluesky on @pal").waitFor();
  await f.capture("bluesky-disconnect");
  await f.tap("Disconnect Bluesky");
  await f.page.getByText("Bluesky disconnected").waitFor();
  assert.equal(await f.store.links.findOne({ did }), null);
  assert.deepEqual(f.errors, []);
});
