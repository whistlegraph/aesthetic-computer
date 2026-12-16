// Exercise the default AC prompt in the real runtime, with a deterministic catalog and guest frames.
import assert from "node:assert/strict";
import { spawn } from "node:child_process";
import { createRequire } from "node:module";
import { fileURLToPath } from "node:url";
import { chromium, webkit } from "playwright";

const req = createRequire(import.meta.url);
const ac = fileURLToPath(new URL("../../system/public/aesthetic.computer/", import.meta.url));

async function check(fn, { engine = "chrome", width = 976, height = 680 } = {}) {
  const server = spawn(process.execPath, ["tests/browser/ac-static-server.mjs", ac, "0"]);
  let browser;
  try {
    const base = await new Promise((resolve, reject) => {
      server.once("error", reject);
      server.once("exit", (code) => reject(new Error("Local test server exited " + code)));
      server.stdout.on("data", (v) => {
        const url = v.toString().match(/http:\/\/localhost:\d+/);
        if (url) resolve(url[0]);
      });
    });
    browser =
      engine === "webkit"
        ? await webkit.launch()
        : await chromium.launch({ channel: process.env.AC_CHROME_CHANNEL || "chrome" });
    const ctx = await browser.newContext({
      viewport: { width, height },
      serviceWorkers: "block",
      hasTouch: true,
    });
    const docs = {
      pieces: {
        notepat: { desc: "Play notes" },
        notes: { desc: "Take notes" },
        notebook: { desc: "Open a notebook" },
        list: { desc: "Browse the piece index" },
        line: { desc: "Draw a line" },
      },
      prompts: { notice: { desc: "Display a message" } },
    };
    const problems = [];
    await ctx.route("**/*", async (route) => {
      const r = route.request();
      const u = new URL(r.url());
      if (u.origin !== base) return route.abort();
      if (r.resourceType() === "document" && ["/rax/", "/mime-reel", "/mime/"].includes(u.pathname))
        return route.fulfill({
          contentType: "text/html",
          body: `<!doctype html><html lang="en"><title>Local frame</title>
          <body style="font:1.2rem system-ui;background:white;color:#151331">
          <p>This frame stands in for the content of the selected guest.</p>
          <button style="font:inherit">Back to AC prompt</button>
          <script>
            const rax = location.pathname === '/rax/';
            const send = action => parent.postMessage({ type: (rax ? "rax" : "mime") + ":sheet:" + action }, location.origin);
            const finish = () => send(rax ? "leave" : "back");
            document.querySelector("button").onclick = finish;
            addEventListener("keydown", e => { if (e.key === "Escape") finish(); });
            send("hello");
          </script></body></html>`,
        });
      if (u.pathname === "/docs.json") return route.fulfill({ json: docs });
      if (
        u.pathname.startsWith("/api/") ||
        u.pathname.startsWith("/handle") ||
        u.pathname.includes(".netlify/functions/")
      ) {
        if (u.pathname === "/api/pieces-search") {
          const q = u.searchParams.get("q");
          if (q === "not") {
            await new Promise((r) => setTimeout(r, 1100));
            return route.fulfill({
              json: { pieces: [{ enter: "notable", name: "Notable", handle: "@test" }] },
            });
          }
        }
        return route.fulfill({
          json: { handles: [], pieces: [], messages: [], moods: [], count: 0 },
        });
      }
      return route.continue();
    });
    await ctx.routeWebSocket("**/*", (ws) => ws.close());
    const p = await ctx.newPage();
    p.setDefaultTimeout(15000);
    const log = (...x) => console.log(...x);
    p.on("pageerror", (e) => {
      problems.push(e.message);
      log("ERROR", e.message.slice(0, 192));
    });
    p.on("console", (m) => {
      if (
        /(act failure|paint fail|referenceerror|syntaxerror|typeerror|uncaught|invalid or unexpected|failed to load disk|missing module|module script)/i.test(
          m.text(),
        ) &&
        problems.length < 5
      ) {
        problems.push(m.text());
        log(m.type(), m.text().slice(0, 232));
      }
    });
    const wait = (ms) => new Promise((r) => setTimeout(r, ms));
    const snap = async (name) => {
      log(
        name,
        "focus",
        await p.evaluate(
          () =>
            document.activeElement.id ||
            document.activeElement.dataset.action ||
            document.activeElement.tagName,
        ),
        "url",
        new URL(p.url()).pathname,
        (await p.locator("body").ariaSnapshot()).slice(0, 880),
      );
    };
    const field = p.getByRole("combobox", { name: "AC prompt" });
    const axe = async () => {
      await p.addScriptTag({ path: req.resolve("axe-core/axe.min.js") });
      const v = await p.evaluate(async () => {
        const { violations } = await axe.run(document, {
          runOnly: {
            type: "tag",
            values: ["wcag2a", "wcag2aa", "wcag21a", "wcag21aa", "wcag22aa"],
          },
        });
        return violations.map((rule) => [
          rule.id,
          rule.nodes
            .map((n) => n.target)
            .flat()
            .slice(0, 4),
        ]);
      });
      return v;
    };
    try {
      await p.goto(base + "/prompt", { waitUntil: "domcontentloaded", timeout: 15500 });
      await field.waitFor({ state: "attached", timeout: 16200 });
      await fn({ p, field, wait, log, axe, engine });
      assert.deepEqual(problems, []);
    } catch (e) {
      await snap("failure").catch(() => {});
      throw e;
    }
  } finally {
    await browser?.close();
    server.kill();
  }
}
async function journey({ p, field, wait, log, axe, engine }) {
  const key = (k) => p.keyboard.press(k);
  const tab = () => key(engine === "webkit" && process.platform === "darwin" ? "Alt+Tab" : "Tab");
  const focused = (locator) => locator.evaluate((el) => el === document.activeElement);
  const list = p.getByRole("listbox", { name: "Suggestions" });
  const first = p.getByRole("option", { name: /^notepat / });
  const semantics = p.locator("#ac-prompt-controls");
  const canvasOnly = async () => {
    assert.deepEqual(
      await semantics.evaluate((root) => {
        const css = getComputedStyle(root);
        return [
          css.opacity,
          css.pointerEvents,
          root.offsetWidth,
          root.offsetHeight,
          !!root.querySelector("#ac-prompt-panel"),
          !!document.elementFromPoint(24, 52)?.closest("#ac-prompt-controls"),
        ];
      }),
      ["0", "none", 1, 1, false, false],
      "All visible prompt controls belong to the game",
    );
  };
  const editor = p.locator("#software-keyboard-input");
  const waitText = async (value) =>
    p.waitForFunction(
      (v) => document.getElementById("software-keyboard-input")?.value === v,
      value,
    );
  const selected = async () => {
    await key("ArrowDown");
    await p
      .getByRole("option", { name: /^notepat /, selected: true })
      .waitFor({ state: "attached" });
    const id = await first.getAttribute("id");
    assert.ok(id);
    assert.equal(await field.getAttribute("aria-activedescendant"), id);
    assert.ok(await focused(field));
    return id;
  };
  const back = async (path) => {
    await p.waitForURL((u) => u.pathname === "/" + path);
    await field.waitFor({ state: "detached" });
    await wait(700); // Let the piece finish its first paint before sending Escape.
    await key("Escape");
    await field.waitFor({ state: "attached" });
    await p.waitForFunction(() => document.activeElement?.getAttribute("role") === "combobox");
    assert.equal(await editor.count(), 1);
    assert.equal(await p.getByRole("main").count(), 1);
  };
  await p.getByRole("button", { name: "Log in" }).waitFor({ state: "attached" });
  await p.waitForFunction(() => document.querySelectorAll("iframe").length === 2);
  assert.equal(await p.locator("iframe:not([inert])").count(), 0);
  assert.deepEqual(await axe(), []);
  for (const name of ["Log in", "I'm new", "Open Rax", "Browse media"]) {
    const button = p.getByRole("button", { name, exact: true });
    await button.waitFor({ state: "attached" });
    await tab();
    await canvasOnly();
    assert.ok(await focused(button), "Expected keyboard focus on " + name);
  }
  for (const [id, title] of [
    ["rax", "rax"],
    ["mimes", "mime"],
  ]) {
    const button = p.locator('button[data-action="' + id + '"]');
    await button.focus();
    await key("Enter");
    await p.waitForFunction(
      (t) =>
        document.querySelector("main").inert &&
        document.activeElement.title === t &&
        !document.activeElement.inert,
      title,
    );
    await key("Escape");
    await p.waitForFunction(
      (id) => !document.querySelector("main").inert && document.activeElement.dataset.action === id,
      id,
    );
    assert.equal(await p.locator("iframe:not([inert])").count(), 0);
  }
  log(engine, "PASS main buttons, guest frames, focus return, initial axe scan");
  await field.focus();
  await p.keyboard.type("not", { delay: 70 });
  await first.waitFor({ state: "attached" });
  assert.equal(await p.getByRole("option").count(), 4);
  const id = await selected();
  await p.getByRole("option", { name: /Notable/ }).waitFor({ state: "attached" });
  assert.equal(await field.getAttribute("aria-activedescendant"), id);
  await p.getByRole("status").filter({ hasText: "5 suggestions" }).waitFor({ state: "attached" });
  await canvasOnly();
  await key("Tab");
  await waitText("notepat");
  assert.ok(await focused(field));
  assert.equal(new URL(p.url()).pathname, "/prompt");
  log(engine, "PASS four options, selected result survives delayed fifth, Tab completes in place");
  await field.fill("not");
  await first.waitFor({ state: "attached" });
  await key("Escape");
  await list.waitFor({ state: "hidden" });
  await wait(1500); // The injected remote result must not reopen a dismissed list.
  assert.equal(await field.inputValue(), "not");
  assert.equal(await field.getAttribute("aria-expanded"), "false");
  assert.equal(await field.getAttribute("aria-activedescendant"), null);
  await key("ArrowDown");
  await first.waitFor({ state: "attached" });
  await selected();
  await key("Shift+Enter");
  await p.getByRole("textbox", { name: "AC multiline prompt" }).waitFor({ state: "attached" });
  await waitText("not\n");
  await p.keyboard.type("abc", { delay: 50 });
  await waitText("not\nabc");
  await editor.fill("not");
  await first.waitFor({ state: "attached" });
  await selected();
  await key("Enter");
  await back("notepat");
  log(
    engine,
    "PASS Escape keeps draft, Shift+Enter keeps the highlighted draft, Notepat opens and returns",
  );
  // The first pixel row starts at (6, 20) in AC's 2x game viewport.
  // Press the game itself. The semantic options have no hittable DOM area.
  await field.fill("not");
  await first.waitFor({ state: "attached" });
  await wait(500);
  await p.touchscreen.tap(46, 52);
  await waitText("notepat");
  assert.ok(await focused(field), "Tapping a game row retains input focus");
  assert.equal(new URL(p.url()).pathname, "/prompt");
  log(engine, "PASS in-game suggestion tap fills the draft");
  await field.fill("line");
  await wait(500);
  await key("Enter");
  await back("line");
  await wait(250);
  await key("ArrowUp");
  await waitText("line");
  log(engine, "PASS exact command and history");
  await p.setViewportSize({ width: 320, height: 620 });
  await p.addStyleTag({
    content:
      ":root{font-size:200%!important}#ac-suggestions *{line-height:1.5!important;letter-spacing:.12em!important;word-spacing:.16em!important}",
  });
  await field.fill("not");
  await first.waitFor({ state: "attached" });
  await selected();
  await canvasOnly();
  assert.deepEqual(await axe(), []);
  await key("Tab");
  await waitText("notepat");
  assert.ok(await focused(field));
  await list.waitFor({ state: "hidden" });
  await key("Tab");
  assert.ok(!(await focused(field)), "Tab can leave a completed command");
  log(engine, "PASS no DOM overlay, 320 CSS pixels, expanded axe scan, Tab exits after completion");
  assert.equal(await editor.count(), 1);
}

for (const engine of ["chrome", "webkit"]) await check(journey, { engine });
