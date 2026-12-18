import test from "node:test";
import assert from "node:assert/strict";
import { readFile, mkdir } from "node:fs/promises";
import { chromium } from "playwright";

async function preview(page) {
  await page.waitForFunction(() => {
    const canvas = document.querySelector(".portrait canvas");
    return canvas?.getContext("2d").getImageData(145, 148, 1, 1).data[3] === 255;
  }, null, { timeout: 5000 });
  return page.locator(".portrait canvas").evaluate(c => c.toDataURL());
}

async function fixture(options = {}) {
  const browser = await chromium.launch({ headless: true, channel: process.env.PLAYWRIGHT_CHANNEL });
  const context = await browser.newContext({ hasTouch: options.touch, reducedMotion: options.motion ? "no-preference" : "reduce", viewport: options.viewport || { width: 1280, height: 900 } });
  if (options.optOut) await context.addInitScript(() => Object.defineProperty(navigator, "globalPrivacyControl", { value: true }));
  const state = { verified: false, handle: null, taken: true, statusFailure: false, requests: [], events: [], resends: 0 };
  await context.route("**/*", async route => {
    const request = route.request(), url = new URL(request.url());
    const authHeaders = { "Access-Control-Allow-Origin": "https://aesthetic.computer",
      "Access-Control-Allow-Credentials": "true", "Access-Control-Allow-Headers": "content-type",
      "Access-Control-Allow-Methods": "POST, OPTIONS" };
    if (request.method() === "OPTIONS") return route.fulfill({ status: 204, headers: authHeaders });
    if (url.hostname === "pay.aesthetic.computer") return route.fulfill({ contentType: "text/html", body: "Stripe fixture" });
    if (url.pathname === "/kidlisp-backdrop.webp") return route.fulfill({ contentType: "image/webp", body: await readFile(new URL("../../papers/arxiv-kidlisp/figures/kidlisp-backdrop.webp", import.meta.url)) });
    if (url.hostname === "assets.aesthetic.computer") return route.fulfill({ contentType: "font/woff", body: await readFile(new URL("../public/type/webfonts/ywft-processing-bold.woff", import.meta.url)) });
    if (["/aesthetic.computer/cursors/precise.svg", "/aesthetic.computer/cursors/active.svg"].includes(url.pathname))
      return route.fulfill({ contentType: "image/svg+xml", body: await readFile(new URL("../public" + url.pathname, import.meta.url)) });
    if (url.pathname === "/style.css") return route.fulfill({ contentType: "text/css", body: await readFile(new URL("../public/aesthetic.computer/style.css", import.meta.url), "utf8") });
    if (url.pathname === "/api/signup-track") {
      state.events.push(JSON.parse(request.postData()));
      return route.fulfill({ status: 204 });
    }
    if (url.pathname === "/api/handle-colors" && request.method() === "GET") {
      return route.fulfill({ json: { colors: options.colors || null } });
    }
    if (url.pathname === "/api/give" || url.pathname === "/api/handle-colors") {
      assert.equal(request.headers().authorization, "Bearer fixture-token");
      state.requests.push(JSON.parse(request.postData()));
      if (url.pathname === "/api/handle-colors") return route.fulfill({ json: { saved: true } });
      return route.fulfill({ json: { url: options.checkout || "https://pay.aesthetic.computer/test" } });
    }
    if (url.pathname === "/api/give-status") {
      assert.equal(request.headers().authorization, "Bearer fixture-token");
      return route.fulfill(options.supportFailure ? { status: 503, json: {} }
        : { json: { monthlySupporter: options.supporter === true } });
    }
    if (url.pathname === "/api/signup-status") {
      state.requests.push(url.pathname);
      assert.equal(request.headers().authorization, "Bearer fixture-token");
      if (state.statusFailure) return route.fulfill({ status: 503, json: { message: "unavailable" } });
      if (request.method() === "POST") { state.resends++; return route.fulfill({ json: { sent: true } }); }
      return route.fulfill({ json: { verified: state.verified, handle: state.handle } });
    }
    if (url.pathname === "/api/handle-hold") return route.fulfill({ json: request.method() === "POST"
      ? { held: true, until: new Date(Date.now() + 600000).toISOString() } : { status: "free" } });
    if (url.pathname === "/passwordless/start") return route.fulfill({ headers: authHeaders, json: { sent: true } });
    if (url.pathname === "/co/authenticate") {
      if (JSON.parse(request.postData()).otp !== "123456")
        return route.fulfill({ status: 400, headers: authHeaders, json: { error: "access_denied", error_description: "Wrong email or verification code." } });
      return route.fulfill({ headers: authHeaders, json: { login_ticket: "fixture-ticket" } });
    }
    if (url.pathname === "/authorize") return route.fulfill({ contentType: "text/html", body:
      `<script>parent.postMessage({type:"authorization_response",response:{code:"fixture-code",state:${JSON.stringify(url.searchParams.get("state"))}}},"https://aesthetic.computer")</script>` });
    if (url.pathname === "/oauth/token") return route.fulfill({ headers: authHeaders, json: {
      access_token: "fixture-token", expires_in: 3600,
      id_token: `fixture.${Buffer.from(JSON.stringify({ sub: "auth0|fixture", email: "new@example.test" })).toString("base64url")}.fixture`,
    } });
    if (url.pathname === "/handle" && request.method() === "GET" && url.searchParams.has("for")) return route.fulfill({ json: { handle: state.handle } });
    if (url.pathname === "/handle" && request.method() === "POST") {
      state.requests.push(JSON.parse(request.postData()));
      if (state.taken) return route.fulfill({ status: 500, json: { message: "taken" } });
      state.handle = JSON.parse(request.postData()).handle;
      return route.fulfill({ json: { handle: state.handle } });
    }
    if (url.pathname.endsWith(".mjs")) {
      const filename = url.pathname.split("/").at(-1);
      assert.ok(["rax-avatar.mjs", "rax-hair.mjs", "rax-handle-preview.mjs", "signup-support.mjs", "signup-flow.mjs", "signup-model.mjs", "visit-model.mjs", "text.mjs", "auth0-otp.mjs"].includes(filename));
      return route.fulfill({ contentType: "text/javascript", body: await readFile(new URL(`../public/aesthetic.computer/lib/${filename}`, import.meta.url), "utf8") });
    }
    return route.fulfill({ contentType: "text/html", body: `<!doctype html><meta name="viewport" content="width=device-width,initial-scale=1"><link rel="stylesheet" href="/style.css"><style>body{background:#cdc9a3;font:18px system-ui;margin:32px}button{font:inherit;padding:12px}</style><main><h1>AC test piece</h1><button id="join">I'm new</button></main><script type="module">
      import {createSignupFlow} from '/aesthetic.computer/lib/signup-flow.mjs';
      window.acSignup = createSignupFlow(window, document, {clientId: 'fixture-client',
        bluesky: async () => ${options.bluesky === true},
        social: async connection => { window.fixtureProvider = connection; return null; },
      });
      window.auth = {getTokenSilently: async () => 'fixture-token'};
      window.addEventListener('ac:handle-created', () => sessionStorage.setItem('fixture:handle-created', 'yes'));
      document.querySelector('#join').onclick=()=>acSignup.${options.codeFlow ? "open" : "start"}('signup');
      window.ready = true;
    </script>` });
  });
  const page = await context.newPage();
  await page.goto("https://aesthetic.computer" + (options.path || "/laer-klokken"));
  await page.waitForFunction(() => window.ready);
  return { browser, context, page, state };
}

test("Bluesky can start before a handle hold, then return to the piece without a billing email or resend", async () => {
  const f = await fixture({ codeFlow: true, bluesky: true, path: "/notepat", touch: true, viewport: { width: 360, height: 740 } });
  try {
    const { page, state } = f;
    await page.getByRole("button", { name: "I'm new" }).tap();
    const button = page.getByRole("button", { name: "Continue with Bluesky" });
    await button.tap();
    assert.equal(await page.evaluate(() => window.fixtureProvider), "bluesky");
    assert.equal(await page.evaluate(() => JSON.parse(sessionStorage.getItem("ac:signup:v1")).handle || null), null);
    state.verified = true;
    state.handle = "butterfly";
    await page.evaluate(() => window.acSignup.resume(window.auth, {
      sub: "oauth2|bluesky|" + "a".repeat(32), "https://aesthetic.computer/handle-created": true,
    }));
    await page.waitForFunction(() => sessionStorage.getItem("ac:signup:v1") === null);
    assert.equal(new URL(page.url()).pathname, "/notepat");
    assert.deepEqual(state.requests, ["/api/signup-status"]);
    assert.equal(state.resends, 0);
  } finally { await f.browser.close(); }
});

test("the login door only offers Bluesky when available", async () => {
  for (const enabled of [false, true]) {
    const f = await fixture({ codeFlow: true, bluesky: enabled });
    try {
      await f.page.evaluate(() => window.acSignup.open("login"));
      assert.equal(await f.page.getByRole("button", { name: "Continue with Bluesky" }).count(), Number(enabled));
      assert.equal(await f.page.getByLabel("Email").count(), 1);
    } finally { await f.browser.close(); }
  }
});

test("email-code signup reaches Laklok from home, keeps a starting piece, and recovers from a wrong code", async () => {
  for (const [path, destination, viewport] of [
    ["/", "/laklok", { width: 390, height: 844 }],
    ["/laklok", "/laklok", { width: 1280, height: 900 }],
    ["/notepat", "/notepat", { width: 390, height: 844 }],
  ]) {
    const f = await fixture({ codeFlow: true, path, viewport });
    try {
      const { page, state } = f;
      state.taken = false;
      await page.getByRole("button", { name: "I'm new" }).click();
      await page.getByRole("heading", { name: "Pick your @handle" }).waitFor();
      assert.match(await page.locator("dialog .description").textContent(), /Laklok/);
      await page.getByLabel("Handle", { exact: true }).fill("new.pal");
      await page.getByRole("button", { name: "Continue", exact: true }).click();
      await page.getByLabel("Email", { exact: true }).fill("new@example.test");
      await page.getByRole("button", { name: "Send code", exact: true }).click();
      if (path === "/") {
        await page.getByLabel("Code", { exact: true }).fill("000000");
        await page.getByRole("status").filter({ hasText: /that code doesn.t match/ }).waitFor();
        assert.equal(new URL(page.url()).pathname, "/");
      }
      await page.getByLabel("Code", { exact: true }).fill("123456");
      await page.getByRole("heading", { name: "Welcome @new.pal", exact: true }).waitFor();
      assert.equal(await page.locator("dialog .description").textContent(), "Customize your handle colors");
      await page.getByRole("button", { name: "Enter", exact: true }).click();
      await page.waitForURL(`https://aesthetic.computer${destination}`);
      await page.waitForFunction(() => sessionStorage.getItem('fixture:handle-created') === 'yes');
      assert.equal(state.handle, "new.pal");
      assert.equal(await page.evaluate(() => sessionStorage.getItem('ac:signup:v1')), null);
      assert.ok(state.events.some(event => event.stages.includes("completed")));
      assert.equal(await page.getByRole("dialog").count(), 0);
    } finally { await f.browser.close(); }
  }
});

test("signup survives the redirect, verifies email, handles a taken name and returns to the original piece", async () => {
  const f = await fixture();
  try {
    const { page, state } = f;
    await page.evaluate(() => { acSignup.remember(location.href); history.pushState({}, '', '/prompt'); });
    await page.getByRole("button", { name: "I'm new" }).click();
    await page.goto("https://aesthetic.computer/?code=private-code&state=private-state");
    await page.waitForFunction(() => window.ready);
    await page.evaluate(async () => { acSignup.track('auth_returned'); await acSignup.resume(auth, { email: 'private@example.com' }); });
    await page.getByRole("heading", { name: "Check your email" }).waitFor();
    await page.getByRole("button", { name: "Resend email" }).click();
    await page.getByRole("status").filter({ hasText: "Verification email sent" }).waitFor();
    assert.equal(state.resends, 1);
    assert.equal(await page.getByRole("button", { name: "Resend email" }).isDisabled(), true);
    state.verified = true;
    await page.getByRole("button", { name: "I’ve verified my email" }).click();
    await page.getByRole("heading", { name: "Choose your @handle" }).waitFor();
    await page.getByLabel("Handle", { exact: true }).fill("@new.pal");
    await page.getByRole("button", { name: "Create handle", exact: true }).click();
    await page.getByRole("status").filter({ hasText: "That handle is taken" }).waitFor();
    state.taken = false;
    await page.getByLabel("Handle", { exact: true }).fill("new.pal2");
    if (process.env.AC_SIGNUP_EVIDENCE_DIR) {
      await mkdir(process.env.AC_SIGNUP_EVIDENCE_DIR, { recursive: true });
      await page.screenshot({ path: `${process.env.AC_SIGNUP_EVIDENCE_DIR}/handle-desktop.png` });
      await page.setViewportSize({ width: 390, height: 844 });
      await page.screenshot({ path: `${process.env.AC_SIGNUP_EVIDENCE_DIR}/handle-mobile.png` });
    }
    await page.getByRole("button", { name: "Create handle", exact: true }).click();
    await page.getByRole("heading", { name: "Welcome @new.pal2", exact: true }).waitFor();
    if (process.env.AC_SIGNUP_EVIDENCE_DIR) {
      await preview(page);
      await page.evaluate(() => document.fonts.ready);
      await page.screenshot({ path: `${process.env.AC_SIGNUP_EVIDENCE_DIR}/support-mobile.png` });
      await page.setViewportSize({ width: 1280, height: 900 });
      await page.screenshot({ path: `${process.env.AC_SIGNUP_EVIDENCE_DIR}/support-desktop.png` });
    }
    await page.getByRole("button", { name: "Enter", exact: true }).click();
    await page.waitForURL("https://aesthetic.computer/laer-klokken");
    assert.equal(await page.evaluate(() => sessionStorage.getItem('ac:signup:v1')), null);
    assert.equal(await page.evaluate(() => sessionStorage.getItem('fixture:handle-created')), 'yes');
    const completed = state.events.find(row => row.stages.includes("completed"));
    assert.ok(completed);
    for (const stage of ["started", "auth_returned", "verification_shown", "verification_resent", "verified", "handle_shown", "handle_failed", "completed"])
      assert.ok(completed.stages.includes(stage), stage);
    assert.equal(new Set(state.events.map(row => row.id)).size, 1);
    assert.doesNotMatch(JSON.stringify(state.events), /private|new\.pal|fixture-token/);
    assert.ok(state.events.every(row => row.automated));
  } finally { await f.browser.close(); }
});

test("privacy opt-out retains navigation without sending funnel events; status failures are recoverable", async () => {
  const f = await fixture({ optOut: true });
  try {
    const { page, state } = f;
    await page.getByRole("button", { name: "I'm new" }).click();
    state.statusFailure = true;
    await page.evaluate(() => acSignup.resume(auth, {}));
    await page.getByRole("heading", { name: "Finish signing up" }).waitFor();
    state.statusFailure = false; state.verified = true;
    await page.getByRole("button", { name: "Try again" }).click();
    await page.getByRole("heading", { name: "Choose your @handle" }).waitFor();
    assert.equal(state.events.length, 0);
    assert.equal(await page.evaluate(() => JSON.parse(sessionStorage.getItem('ac:signup:v1')).id), null);
    await page.getByLabel("Handle", { exact: true }).fill("bad name");
    await page.getByRole("button", { name: "Create handle", exact: true }).click();
    assert.ok(!state.requests.some(row => typeof row === "object"));
    await page.getByRole("button", { name: "Close", exact: true }).click();
    assert.equal(await page.getByRole("dialog").count(), 0);
  } finally { await f.browser.close(); }
});

test("ordinary and expired sessions do not open onboarding, and cancellation stops verification polling", async () => {
  const f = await fixture();
  try {
    const { page, state } = f;
    await page.evaluate(() => acSignup.resume(auth, {}));
    assert.equal(state.requests.length, 0);
    await page.evaluate(() => sessionStorage.setItem('ac:signup:v1', JSON.stringify({at: Date.now()-86400001, mode:'signup',stages:[]})));
    await page.evaluate(() => acSignup.resume(auth, {}));
    assert.equal(state.requests.length, 0);
    await page.clock.install();
    await page.getByRole("button", { name: "I'm new" }).click();
    await page.evaluate(() => acSignup.resume(auth, {}));
    await page.getByRole("heading", { name: "Check your email" }).waitFor();
    await page.getByRole("button", { name: "Close", exact: true }).click();
    const count = state.requests.length;
    await page.clock.runFor(31000);
    assert.equal(state.requests.length, count);
  } finally { await f.browser.close(); }
});

test("an account without a handle is asked once a day, sees names checked live, and closing stays on the piece", async () => {
  const f = await fixture();
  try {
    const { page, state } = f;
    state.verified = true; state.taken = false;
    assert.equal(await page.evaluate(() => acSignup.shouldAsk()), true);
    await page.evaluate(() => acSignup.resume(auth, {}, true));
    await page.getByRole("heading", { name: "Choose your @handle" }).waitFor();
    await page.getByLabel("Handle", { exact: true }).fill("new.pal");
    await page.locator("#ac-signup-check").filter({ hasText: "@new.pal is free." }).waitFor();
    await page.getByRole("button", { name: "Close", exact: true }).click();
    assert.equal(await page.getByRole("dialog").count(), 0);
    assert.equal(new URL(page.url()).pathname, "/laer-klokken");
    assert.equal(await page.evaluate(() => acSignup.shouldAsk()), false);
    assert.equal(await page.evaluate(() => sessionStorage.getItem("ac:signup:v1")), null);
    for (let i = 0; i < 40 && !state.events.some(row => row.stages.includes("handle_dismissed")); i++) await new Promise(r => setTimeout(r, 50));
    const dismissed = state.events.find(row => row.stages.includes("handle_dismissed"));
    assert.ok(dismissed);
    assert.equal(dismissed.mode, "handle");
    assert.ok(dismissed.stages.includes("handle_shown"));
    // Asked again a day later, the name is claimed and the support step follows as after any signup.
    await page.evaluate(() => localStorage.removeItem("ac:handle:asked"));
    assert.equal(await page.evaluate(() => acSignup.shouldAsk()), true);
    await page.evaluate(() => acSignup.resume(auth, {}, true));
    await page.getByLabel("Handle", { exact: true }).fill("new.pal");
    await page.getByRole("button", { name: "Create handle", exact: true }).click();
    await page.getByRole("heading", { name: "Welcome @new.pal", exact: true }).waitFor();
    assert.equal(state.handle, "new.pal");
    await page.getByRole("button", { name: "Enter", exact: true }).click();
    await page.waitForURL("https://aesthetic.computer/laer-klokken");
    await page.waitForFunction(() => window.ready && sessionStorage.getItem("ac:signup:v1") === null);
    // An account that already has a handle is left alone: no dialog, no navigation.
    await page.evaluate(() => localStorage.removeItem("ac:handle:asked"));
    await page.evaluate(() => acSignup.resume(auth, {}, true));
    await page.waitForFunction(() => sessionStorage.getItem("ac:signup:v1") === null);
    assert.equal(await page.getByRole("dialog").count(), 0);
    assert.equal(new URL(page.url()).pathname, "/laer-klokken");
    // A failed status check on an ordinary session is silent.
    state.handle = null; state.statusFailure = true;
    await page.evaluate(() => acSignup.resume(auth, {}, true));
    await page.waitForFunction(() => sessionStorage.getItem("ac:signup:v1") === null);
    assert.equal(await page.getByRole("dialog").count(), 0);
  } finally { await f.browser.close(); }
});

test("closing while account status is in flight does not reopen onboarding", async () => {
  const f = await fixture();
  try {
    const { page } = f;
    await page.getByRole("button", { name: "I'm new" }).click();
    await page.evaluate(async () => {
      let release;
      const delayedAuth = {getTokenSilently: () => new Promise(resolve => { release = resolve; })};
      const pending = acSignup.resume(delayedAuth, {});
      acSignup.close();
      release('fixture-token');
      await pending;
    });
    assert.equal(await page.getByRole("dialog").count(), 0);
  } finally { await f.browser.close(); }
});

test("support is optional after signup, skips existing supporters and failures, and respects privacy", async () => {
  for (const options of [{ supporter: true }, { supportFailure: true }, { action: "color" }, { action: "escape", optOut: true }, { action: "enter" }]) {
    const f = await fixture(options);
    try {
      f.state.verified = true; f.state.taken = false;
      const { page, state } = f;
      await page.getByRole("button", { name: "I'm new" }).click();
      await page.evaluate(() => acSignup.resume(auth, {}));
      await page.getByLabel("Handle", { exact: true }).fill("new.pal");
      // Make the return navigation observable even when signup began on the destination.
      await page.evaluate(() => history.replaceState({}, "", "/prompt"));
      await page.getByRole("button", { name: "Create handle", exact: true }).click();
      if (options.action) {
        await page.getByRole("heading", { name: "Welcome @new.pal", exact: true }).waitFor();
        if (options.action === "color") {
          await page.getByRole("button", { name: /^Subscribe/ }).click();
          await page.waitForURL("https://pay.aesthetic.computer/test");
          await page.goto("https://aesthetic.computer/handle");
          await page.evaluate(() => acSignup.resume(auth, {})).catch(() => {});
        }
        else if (options.action === "escape") await page.keyboard.press("Escape");
        else await page.getByRole("button", { name: "Enter", exact: true }).click();
      }
      await page.waitForURL("https://aesthetic.computer/laer-klokken");
      await page.waitForFunction(() => sessionStorage.getItem("ac:signup:v1") === null);
      assert.equal(await page.evaluate(() => sessionStorage.getItem("ac:signup:v1")), null);
      if (options.optOut) assert.equal(state.events.length, 0);
      else {
        assert.ok(state.events.some(row => row.stages.includes("completed")));
        assert.equal(state.events.some(row => row.stages.includes("support_shown")), !!options.action);
        assert.equal(state.events.some(row => row.stages.includes("support_clicked")), options.action === "color");
      }
    } finally { await f.browser.close(); }
  }
});

test("new hosted handle, verification, monthly checkout, subscription check, colors and return", async () => {
  const options = { path: "/notepat", viewport: { width: 390, height: 844 } };
  const { browser, page, state } = await fixture(options);
  try {
    state.handle = "new.pal";
    await page.evaluate(() => acSignup.start("login")); // switched to Create account on Auth0
    await page.goto("https://aesthetic.computer/");
    await page.evaluate(() => acSignup.resume(auth, { "https://aesthetic.computer/handle-created": true }));
    assert.equal(await page.locator("dialog:modal").count(), 1);
    assert.equal(await page.locator("button[autofocus]").textContent(), "Enter");
    const subscribe = page.getByRole("button", { name: /^Subscribe/ });
    assert.equal(await subscribe.textContent(), "Subscribe $8 / month");
    assert.equal(await page.locator(".portrait .greeting").innerText(), "Welcome!");
    assert.equal(await page.locator(".or,.dismiss").count(), 0);
    const free = page.getByRole("button", { name: "Enter" });
    const bounds = await free.boundingBox();
    const paidBounds = await subscribe.boundingBox();
    assert.ok(bounds.y + bounds.height < paidBounds.y);
    const model = await page.locator(".portrait canvas").boundingBox();
    const name = await page.locator(".name").boundingBox();
    assert.ok(model.y + model.height <= name.y && name.y < bounds.y);
    assert.equal(bounds.width, paidBounds.width);
    assert.equal(bounds.height, paidBounds.height);
    assert.ok(bounds.y + bounds.height <= page.viewportSize().height);
    assert.equal(await free.evaluate(node => node === document.activeElement), true);
    assert.equal(await page.locator(".swatch,.tour").count(), 0);
    await page.getByRole("button", { name: "Choose another amount" }).click();
    await subscribe.click();
    await page.getByText(/Open your verification email/).waitFor();
    assert.ok(!state.requests.some(r => r.recurring));
    state.verified = true;
    await page.getByLabel("Amount in US dollars per month").fill("5.50");
    await subscribe.click();
    await page.waitForURL("https://pay.aesthetic.computer/test");
    assert.deepEqual(state.requests.filter(r => r.recurring), [
      { amount: 550, currency: "usd", recurring: true, source: "signup" },
    ]);
    await page.goto("https://aesthetic.computer/handle?support=return");
    await page.evaluate(() => acSignup.resume(auth, {}));
    await page.getByRole("button", { name: "Check again" }).waitFor();
    assert.equal(await subscribe.count(), 0);
    assert.equal(await page.locator('input[type="color"]').count(), 0);
    options.supporter = true;
    await page.getByRole("button", { name: "Check again" }).click();
    await page.getByRole("button", { name: "Save colors" }).waitFor();
    const before = await preview(page);
    assert.deepEqual(await page.locator(".name input").evaluateAll(nodes => nodes.map(n => n.value)),
      ["#ffd700", ...Array(7).fill("#ff69b4")]);
    if (process.env.AC_SIGNUP_EVIDENCE_DIR) {
      await mkdir(process.env.AC_SIGNUP_EVIDENCE_DIR, { recursive: true });
      await page.emulateMedia({ colorScheme: "dark" });
      await page.evaluate(() => document.fonts.ready);
      await page.screenshot({ path: process.env.AC_SIGNUP_EVIDENCE_DIR + "/colors-mobile.png" });
    }
    const at = page.getByLabel("Color for @ at position 1");
    await at.fill("#1234ab");
    assert.ok(await at.evaluate(input => parseFloat(getComputedStyle(input.parentElement).webkitTextStrokeWidth) > 0));
    assert.notEqual(await preview(page), before);
    assert.ok(!state.requests.some(r => r.colors));
    await page.getByRole("button", { name: "Save colors" }).click();
    await page.waitForURL("https://aesthetic.computer/notepat");
    const save = state.requests.find(r => r.colors);
    assert.equal(save.handle, "new.pal");
    assert.equal(save.colors.length, 8);
    assert.deepEqual(save.colors[0], { r: 18, g: 52, b: 171 });
    assert.deepEqual(save.colors[1], { r: 255, g: 105, b: 180 });
    assert.equal(await page.evaluate(() => sessionStorage.getItem("ac:signup:v1")), null);
  } finally { await browser.close(); }
});

test("existing hosted handles skip the offer even when coming through signup", async () => {
  const { browser, page, state } = await fixture();
  try {
    state.handle = "old.pal"; state.verified = true;
    await page.evaluate(() => acSignup.start("signup"));
    await page.goto("https://aesthetic.computer/");
    await page.evaluate(() => acSignup.resume(auth, {}));
    await page.waitForURL("https://aesthetic.computer/laer-klokken");
    assert.ok(!state.events.some(r => r.stages.includes("support_shown")));
  } finally { await browser.close(); }
});

test("a failed checkout keeps the free path available and rejects an unrelated payment host", async () => {
  const { browser, page, state } = await fixture({ checkout: "https://pay.aesthetic.computer.example.org/" });
  try {
    state.handle = "new.pal"; state.verified = true;
    await page.evaluate(() => acSignup.start("signup"));
    await page.goto("https://aesthetic.computer/");
    await page.evaluate(() => acSignup.resume(auth, { "https://aesthetic.computer/handle-created": true }));
    await page.getByRole("button", { name: /^Subscribe/ }).click();
    await page.getByRole("status").filter({ hasText: /open checkout/ }).waitFor();
    await page.getByRole("button", { name: "Enter" }).click();
    await page.waitForURL("https://aesthetic.computer/laer-klokken");
    assert.equal(await page.evaluate(() => sessionStorage.getItem("ac:signup:v1")), null);
  } finally { await browser.close(); }
});

test("the hosted return covers the piece during account checks and hands focus to the welcome", async () => {
  const { browser, page, state } = await fixture({ path: "/prompt" });
  try {
    state.verified = true;
    state.handle = "old.pal";
    await page.evaluate(() => acSignup.start("login"));
    await page.goto("https://aesthetic.computer/?state=test&code=test");
    await page.evaluate(() => {
      const uncover = acSignup.coverReturn();
      acSignup.track("auth_returned");
      window.checks = [];
      const client = { getTokenSilently: () => new Promise(resolve => {
        window.checks.push(() => resolve("fixture-token"));
      }) };
      window.finished = acSignup.resume(client, {}).finally(uncover);
    });
    const cover = page.locator(".ac-signup-return:modal");
    assert.equal(await cover.count(), 1);
    assert.match(await cover.evaluate(el => getComputedStyle(el, "::backdrop").backgroundImage), /kidlisp-backdrop/);
    await page.evaluate(() => document.querySelector("#join").focus());
    assert.equal(await page.evaluate(() => document.activeElement.id === "join"), false);
    await page.evaluate(() => window.checks[0]());
    await page.waitForFunction(() => window.checks.length === 2);
    assert.equal(await cover.count(), 1);
    await page.evaluate(() => { window.checks[1](); return window.finished; });
    assert.equal(await cover.count(), 0);
    assert.equal(await page.locator(".ac-support-card:modal .enter:focus").count(), 1);
  } finally { await browser.close(); }
});

test("the return backdrop skips popups, expired attempts and handle checks and cannot trap a stalled login", async () => {
  const { browser, page } = await fixture();
  try {
    await page.clock.install();
    const covered = () => page.locator(".ac-signup-return:modal").count();
    await page.evaluate(() => {
      acSignup.coverReturn();
      sessionStorage.setItem("ac:signup:v1", JSON.stringify({at: Date.now()-86400001, mode:"login", stages:["started"]}));
      acSignup.coverReturn();
      acSignup.start("handle");
      acSignup.coverReturn();
      acSignup.start("signup");
      window.name = "ac-login-popup";
      acSignup.coverReturn();
    });
    assert.equal(await covered(), 0);
    await page.evaluate(() => { window.name = ""; acSignup.coverReturn(); });
    assert.equal(await covered(), 1);
    await page.clock.fastForward(120001);
    assert.equal(await covered(), 0);
  } finally { await browser.close(); }
});

test("login greets returning handles with just Enter and the handle, and leaves restores alone", async () => {
  for (const supporter of [false, true]) {
    const colors = [0xff63a8, ...Array(7).fill(0x7fffd4)]
      .map(v => ({ r: v >> 16, g: v >> 8 & 255, b: v & 255 }));
    const { browser, page, state } = await fixture({ supporter, colors, path: "/prompt", viewport: { width: 390, height: 844 } });
    try {
      state.verified = true;
      state.handle = "old.pal";
      await page.evaluate(() => acSignup.start("login"));
      await page.goto("https://aesthetic.computer/");
      await page.evaluate(() => { acSignup.track("auth_returned"); return acSignup.resume(auth, {}); });
      await page.getByRole("heading", { name: "Welcome back @old.pal" }).waitFor();
      const card = page.getByRole("dialog");
      assert.equal(await card.locator(".portrait .greeting").innerText(), "Welcome back");
      assert.doesNotMatch(await card.innerText(), /\bOR\b|Thanks for supporting|Edit handle colors|Subscribe|×/i);
      assert.equal(await card.getByRole("button").count(), 2);
      const handle = card.getByRole("button", { name: supporter ? "Edit handle colors for @old.pal" : "See color options for @old.pal" });
      assert.equal(await handle.innerText(), "@old.pal");
      await preview(page);
      if (supporter) await page.waitForFunction(() => document.querySelector(".name span").style.color === "rgb(255, 99, 168)");
      await page.evaluate(() => document.fonts.ready);
      const model = await card.locator("canvas").boundingBox(), name = await handle.locator(".name").boundingBox();
      assert.ok(name.y - (model.y + model.height) >= 16);
      assert.ok((await handle.boundingBox()).height >= 44);
      if (process.env.AC_SIGNUP_EVIDENCE_DIR) {
        await mkdir(process.env.AC_SIGNUP_EVIDENCE_DIR, { recursive: true });
        await page.emulateMedia({ colorScheme: "dark" });
        await page.screenshot({ path: process.env.AC_SIGNUP_EVIDENCE_DIR + (supporter ? "/welcome-supporter.png" : "/welcome.png") });
      }
      await handle.hover();
      assert.equal(await card.locator(".hint").innerText(), supporter ? "Edit colors" : "Color options");
      assert.equal(await card.locator(".hint").isVisible(), true);
      assert.equal(await card.locator("input,form").count(), 0);
      await page.mouse.move(0, 0);
      assert.equal(await card.locator(".greeting").isVisible(), true);
      assert.equal(await page.evaluate(() => document.activeElement.textContent), "Enter");
      await page.keyboard.press("Enter");
      await page.waitForURL("https://aesthetic.computer/prompt");
      await page.waitForFunction(() => window.ready);
      await page.evaluate(() => acSignup.resume(auth, {}));
      assert.equal(await page.locator("dialog").count(), 0);
      assert.ok(!state.events.some(row => row.stages.includes("support_shown")));
      assert.equal(state.requests.filter(r => r.recurring).length, 0);
    } finally { await browser.close(); }
  }
});

test("tapping a handle after code login reveals the optional offer without starting checkout", async () => {
  const { browser, page, state } = await fixture({ path: "/prompt", touch: true, viewport: { width: 844, height: 390 } });
  try {
    state.handle = "old.pal";
    await page.evaluate(() => acSignup.open("login"));
    await page.getByLabel("Email", { exact: true }).fill("old@example.test");
    await page.getByRole("button", { name: "Send code" }).click();
    await page.getByLabel("Code", { exact: true }).fill("123456");
    await page.getByRole("heading", { name: "Welcome back @old.pal" }).waitFor();
    assert.equal(await page.getByRole("button", { name: /^Subscribe/ }).count(), 0);
    assert.ok(!state.events.some(row => row.stages.includes("support_shown")));
    await page.locator(".name").tap();
    await page.getByRole("button", { name: "Subscribe $8 / month" }).waitFor();
    assert.equal(await page.locator('.or,.dismiss,input[type="color"]').count(), 0);
    assert.equal(await page.evaluate(() => document.activeElement.textContent), "Enter");
    await page.evaluate(() => document.fonts.ready);
    assert.ok(await page.locator("dialog").evaluate(d => d.scrollHeight <= d.clientHeight && d.scrollWidth <= d.clientWidth));
    await page.keyboard.press("Escape");
    await page.waitForFunction(() => window.ready && !sessionStorage.getItem("ac:signup:v1"));
    assert.equal(new URL(page.url()).pathname, "/prompt");
    assert.ok(state.events.some(row => row.stages.includes("support_shown")));
    assert.ok(!state.events.some(row => row.stages.includes("support_clicked")));
    assert.ok(!state.requests.some(row => row.colors || row.recurring));
  } finally { await browser.close(); }
});

test("keyboard editing waits for saved colors and a long handle can be left without saving", async () => {
  const { browser, page, state } = await fixture({ supporter: true, viewport: { width: 320, height: 568 } });
  try {
    state.handle = "abcdefghijklmnop";
    state.verified = true;
    const colors = Array.from({ length: 17 }, (_, i) => ({ r: 255, g: i, b: 0 }));
    let release;
    const palette = new Promise(resolve => { release = resolve; });
    await page.route("**/api/handle-colors?*", async route => {
      await palette;
      await route.fulfill({ json: { colors } });
    });
    await page.evaluate(() => acSignup.start("login"));
    await page.goto("https://aesthetic.computer/");
    await page.evaluate(() => { acSignup.track("auth_returned"); return acSignup.resume(auth, {}); });
    await page.keyboard.press("Shift+Tab");
    assert.equal(await page.locator(".hint").isVisible(), true);
    assert.equal(await page.locator(".name input").count(), 0);
    await page.keyboard.press("Space");
    assert.equal(await page.getByRole("button", { name: /Edit handle colors/ }).isDisabled(), true);
    assert.equal(await page.locator(".name input").count(), 0);
    release();
    await page.getByRole("group", { name: "Handle colors" }).waitFor();
    assert.equal(await page.locator(".name input").count(), 17);
    assert.equal(await page.locator(".name input").last().inputValue(), "#ff1000");
    assert.equal(await page.locator(".name input").first().evaluate(n => n === document.activeElement), true);
    await page.evaluate(() => document.fonts.ready);
    assert.ok(await page.locator("dialog").evaluate(d => d.scrollHeight <= d.clientHeight && d.scrollWidth <= d.clientWidth));
    await page.locator(".name input").last().fill("#ff9900");
    await page.getByRole("button", { name: "Enter without saving" }).click();
    await page.waitForURL("https://aesthetic.computer/laer-klokken");
    assert.ok(!state.requests.some(row => row.colors || row.recurring));
  } finally { await browser.close(); }
});

test("a returning subscriber can retry a failed palette read, preview a change and save without checkout", async () => {
  const colors = Array.from({ length: 8 }, () => ({ r: 255, g: 113, b: 181 }));
  const { browser, page, state } = await fixture({ supporter: true, colors, touch: true, viewport: { width: 390, height: 844 } });
  try {
    state.verified = true;
    state.handle = "old.pal";
    await page.route("**/api/handle-colors?*", route => route.fulfill({ status: 503 }), { times: 1 });
    await page.evaluate(() => acSignup.start("login"));
    await page.goto("https://aesthetic.computer/");
    await page.evaluate(() => { acSignup.track("auth_returned"); return acSignup.resume(auth, {}); });
    await page.getByText(/Couldn’t load colors/).waitFor();
    assert.equal(await page.locator('input[type="color"]').count(), 0);
    await page.locator(".name").tap();
    const letter = page.getByLabel("Color for l at position 3");
    assert.equal(await letter.inputValue(), "#ff71b5");
    const before = await preview(page);
    await letter.fill("#41ffc9");
    assert.notEqual(await preview(page), before);
    assert.ok(!state.requests.some(r => r.colors || r.recurring));
    if (process.env.AC_SIGNUP_EVIDENCE_DIR) {
      await page.emulateMedia({ colorScheme: "dark" });
      await page.evaluate(() => document.fonts.ready);
      await page.screenshot({ path: process.env.AC_SIGNUP_EVIDENCE_DIR + "/live.png" });
    }
    await page.getByRole("button", { name: "Save colors" }).click();
    await page.waitForURL("https://aesthetic.computer/laer-klokken");
    const expected = [...colors];
    expected[2] = { r: 65, g: 255, b: 201 };
    assert.deepEqual(state.requests.filter(r => r.colors || r.recurring), [{ handle: "old.pal", colors: expected }]);
  } finally { await browser.close(); }
});

test("the left pal idles with a translucent waving friend and respects reduced motion", async () => {
  const { browser, page, state } = await fixture({ supporter: true, motion: true });
  try {
    state.handle = "fifi";
    state.verified = true;
    await page.evaluate(() => acSignup.start("login"));
    await page.goto("https://aesthetic.computer/");
    await page.evaluate(() => { acSignup.track("auth_returned"); return acSignup.resume(auth, {}); });
    await preview(page);
    const canvas = page.locator(".portrait canvas");
    const halves = () => canvas.evaluate(c => {
      const ctx = c.getContext("2d");
      function sample(x, y, w, h) {
        const data = ctx.getImageData(x, y, w, h).data;
        let hash = 0, opacity = 0;
        for (let i = 0; i < data.length; i++) {
          hash = (hash * 31 + data[i]) | 0;
          if (i % 4 === 3) opacity = Math.max(opacity, data[i]);
        }
        return { hash, opacity };
      }
      return { hair: sample(90, 0, 120, 30), player: sample(0, 0, 195, 300), friend: sample(275, 0, 205, 300), wave: sample(375, 0, 105, 118) };
    });
    const start = await halves();
    assert.equal(start.player.opacity, 255);
    assert.ok(start.friend.opacity > 0 && start.friend.opacity < 255);
    const moving = new Set(), waves = new Set();
    for (let i = 0; i < 5; i++) {
      await page.waitForTimeout(120);
      const frame = await halves();
      moving.add(frame.player.hash);
      waves.add(frame.wave.hash);
    }
    assert.ok(moving.size > 1 && waves.size > 1);
    await page.emulateMedia({ reducedMotion: "reduce" });
    await page.getByRole("button", { name: "Edit handle colors" }).click();
    const still = await halves();
    await page.waitForTimeout(220);
    assert.deepEqual(await halves(), still);
    await page.getByLabel("Color for i at position 3").fill("#ff0066");
    const edited = await halves();
    assert.notDeepEqual(edited.player, still.player);
    assert.equal(still.hair.opacity, 255);
    assert.deepEqual(edited.hair, still.hair);
    assert.deepEqual(edited.friend, still.friend);
  } finally { await browser.close(); }
});

test("samples blend automatically and leave the account untouched", async () => {
  const { browser, page, state } = await fixture({ motion: true });
  try {
    state.handle = "new.pal";
    state.verified = true;
    await page.evaluate(() => acSignup.start("signup"));
    await page.goto("https://aesthetic.computer/");
    await page.clock.install();
    await page.evaluate(() => acSignup.resume(auth, { "https://aesthetic.computer/handle-created": true }));
    await preview(page);
    const sample = async () => {
      const [at, ...letters] = await page.locator(".name span").evaluateAll(nodes => nodes.map(n => n.style.color));
      assert.equal(new Set(letters).size, 1);
      assert.notEqual(at, letters[0]);
      return at + letters[0];
    };
    const first = await sample();
    await page.clock.fastForward(2600);
    const middle = await sample();
    await page.clock.fastForward(500);
    const second = await sample();
    assert.notEqual(first, middle);
    assert.notEqual(middle, second);
    const seen = new Set([first, second]);
    for (let i = 0; i < 4; i++) {
      await page.clock.fastForward(3000);
      seen.add(await sample());
    }
    assert.equal(seen.size, 5);
    assert.equal(await sample(), first);
    assert.ok(!state.requests.some(r => r.colors || r.recurring));
  } finally { await browser.close(); }
});

test("only the left pal looks toward the pointer across the backdrop and AC cursors follow controls", async () => {
  const { browser, page, state } = await fixture({ motion: true });
  try {
    state.handle = "new.pal";
    state.verified = true;
    await page.evaluate(() => acSignup.start("signup"));
    await page.goto("https://aesthetic.computer/");
    await page.evaluate(() => acSignup.resume(auth, { "https://aesthetic.computer/handle-created": true }));
    await preview(page);
    const card = page.locator(".ac-support-card");
    assert.match(await card.evaluate(c => getComputedStyle(c).cursor), /precise\.svg/);
    assert.match(await card.evaluate(c => getComputedStyle(c, "::backdrop").cursor), /precise\.svg/);
    assert.match(await card.locator(".secondary").evaluate(c => getComputedStyle(c).cursor), /active\.svg/);
    // Compare pupil location to the eye sockets, independent of the idle pose.
    const gaze = () => card.locator("canvas").evaluate(c => {
      const { data } = c.getContext("2d").getImageData(0, 0, c.width, 115);
      let white = 0, dark = 0, x = 0, y = 0, baseX = 0, baseY = 0, ghost = 0;
      for (let i = 0; i < data.length; i += 4) {
        const u = (i / 4) % c.width, v = Math.floor(i / 4 / c.width);
        const pupil = data[i] === 255 && data[i+1] === 255 && data[i+2] === 244;
        const socket = data[i] === 18 && data[i+1] === 12 && data[i+2] === 33;
        if (!pupil && !socket) continue;
        if (u > c.width / 2) { ghost++; continue; }
        dark++; baseX += u; baseY += v;
        if (pupil) { white++; x += u; y += v; }
      }
      return [x / white - baseX / dark, y / white - baseY / dark, ghost];
    });
    await page.mouse.move(12, 10);
    await page.waitForTimeout(350);
    const [left, up, ghost] = await gaze();
    assert.equal(ghost, 0);
    assert.ok(left < -1 && up < 0, [left, up].join(","));
    await page.mouse.move(1260, 890);
    await page.waitForTimeout(350);
    const [right, down] = await gaze();
    assert.ok(right > 1 && down > 1, [right, down].join(","));
  } finally { await browser.close(); }
});

test("signup and welcome cards draw the handle's raX hair and smile", async () => {
  for (const [handle, cut] of [["fifi", "yellow"], ["Lenko", "black"], ["jeffrey", "brown"], ["plain", null]]) {
    const signup = handle === "fifi";
    const colors = Array.from({ length: handle.length + 1 }, () => ({ r: 127, g: 255, b: 212 }));
    const { browser, page, state } = await fixture({
      supporter: !signup, colors, viewport: { width: 390, height: 844 },
    });
    try {
      state.verified = true;
      state.handle = handle;
      await page.evaluate(signup => acSignup.start(signup ? "signup" : "login"), signup);
      await page.goto("https://aesthetic.computer/");
      await page.evaluate(signup => {
        acSignup.track("auth_returned");
        return acSignup.resume(auth, signup ? { "https://aesthetic.computer/handle-created": true } : {});
      }, signup);
      await preview(page);
      if (!signup) await page.waitForFunction(() => document.querySelector(".name span").style.color === "rgb(127, 255, 212)");
      if (process.env.AC_SIGNUP_EVIDENCE_DIR) {
        await mkdir(process.env.AC_SIGNUP_EVIDENCE_DIR, { recursive: true });
        await page.evaluate(() => document.fonts.ready);
        await page.screenshot({ path: process.env.AC_SIGNUP_EVIDENCE_DIR + "/preview-" + handle + ".png" });
      }
      const counts = await page.locator(".portrait canvas").evaluate(c => {
        const w = c.width / 2, data = c.getContext("2d").getImageData(0, 0, w, 115).data;
        const pixels = { yellow: 0, black: 0, brown: 0, smile: 0, clipped: 0 };
        for (let i = 0; i < data.length; i += 4) {
          if (!data[i+3]) continue;
          const r = data[i], g = data[i+1], b = data[i+2];
          if (i < w * 4) pixels.clipped++;
          if (r === 48 && g === 29 && b === 49) pixels.smile++;
          if (i >= w * 4 * 48) continue;
          if (r > 200 && g > 150 && b < 120) pixels.yellow++;
          if (r === g && b < 80) pixels.black++;
          if (r > 60 && r > g * 1.25 && g < 140 && b < g) pixels.brown++;
        }
        return pixels;
      });
      assert.equal(counts.clipped, 0, handle);
      assert.ok(counts.smile > 10, JSON.stringify(counts));
      for (const color of ["yellow", "black", "brown"])
        assert.equal(counts[color] > 100, cut === color, handle + " " + JSON.stringify(counts));
    } finally { await browser.close(); }
  }
});
