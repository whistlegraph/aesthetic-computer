import "./own-ink.mjs";
import test from "node:test";
import assert from "node:assert/strict";
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";
import { MASTHEAD, fetchMasthead, footnote, readMasthead, saveMasthead, validMasthead } from "../src/masthead.mjs";
import { gateLook } from "../src/account-entry.mjs";
import { cleanText, headerAction, renderFrame } from "../src/render.mjs";
import { easel, stamp } from "../bin/site-installer.mjs";

// aesel.app's masthead is said once, in system/public/aesel/masthead.json. The
// TUI fetches it; these hold its offline default and the installer to it.
const repo = join(dirname(fileURLToPath(import.meta.url)), "..", "..");
const site = JSON.parse(readFileSync(join(repo, "system/public/aesel/masthead.json"), "utf8"));
const scratch = () => mkdtempSync(join(tmpdir(), "aesel-masthead-"));

test("the TUI's built-in masthead is aesel.app's", () => {
  assert.deepEqual(validMasthead(site), MASTHEAD);
});

test("the installer's title and slogan are stamped from aesel.app's masthead", () => {
  const script = readFileSync(join(repo, "system/public/aesel.sh"), "utf8");
  assert.equal(stamp(script, site), script, "run node aesel/bin/site-installer.mjs");
  assert.equal(readFileSync(join(repo, "system/public/easel.sh"), "utf8"), easel(script));
  const shout = stamp(script, { ...site, slogan: 'Say "$HOME" `now`!' });
  assert.match(shout, /^LEDE="Say \\"\\\$HOME\\" \\`now\\`!"$/m, "quoted for sh");
});

test("only a masthead a terminal can draw safely is used", () => {
  assert.ok(validMasthead(site));
  for (const bad of [
    null, "Ae5el", {},
    { ...site, slogan: "free\x1b]8;;https://example.com\x07!" },
    { ...site, title: "Ae5el\n" },
    { ...site, sup: "t‮ui" },
    { ...site, slogan: "x".repeat(81) },
    { ...site, ink: { title: "chartreuse", sup: "pink" } },
    { ...site, ink: undefined },
  ]) assert.equal(validMasthead(bad), null, JSON.stringify(bad));
  assert.deepEqual(Object.keys(validMasthead({ ...site, asterisk: "https://aesel.app/#x", extra: 1 })).sort(), ["asterisk", "ink", "slogan", "spelled", "spoken", "sup", "title"]);
  // The asterisk is optional, and a bad one is dropped rather than fatal.
  for (const asterisk of ["javascript:alert(1)", "http://aesel.app/", "https://aesel.app/\x1b[2J", "https://a b", 7]) {
    const kept = validMasthead({ ...site, asterisk });
    assert.ok(kept && !("asterisk" in kept), String(asterisk));
  }
  assert.equal(footnote({ ...MASTHEAD, asterisk: "https://aesel.app/#allowance" }), "* aesel.app/#allowance");
  assert.equal(footnote({ ...MASTHEAD, asterisk: undefined }), "");
});

test("a fetched masthead is checked, then kept for the next open", async () => {
  const dir = scratch();
  try {
    const file = join(dir, "aesel", "masthead.json");
    const next = { ...MASTHEAD, slogan: "A new line from the site." };
    let asked;
    const fetch = async (url, init) => { asked = { url, init }; return { ok: true, status: 200, json: async () => next }; };
    const got = await fetchMasthead({ fetch, url: "https://aesel.app/masthead.json" });
    assert.equal(asked.init.cache, "no-store");
    assert.deepEqual(got, next);
    assert.equal(saveMasthead(got, file), true);
    assert.deepEqual(readMasthead(file), next);
    assert.equal(saveMasthead(got, file), false, "unchanged, so not rewritten");
    await assert.rejects(fetchMasthead({ fetch: async () => ({ ok: true, json: async () => ({ ...next, slogan: "\x1b[2J" }) }) }));
    await assert.rejects(fetchMasthead({ fetch: async () => ({ ok: false, status: 404 }) }));
    writeFileSync(file, "{ not json");
    assert.equal(readMasthead(file), null, "a damaged cache falls back to the default");
  } finally { rmSync(dir, { recursive: true, force: true }); }
});

test("the door and the thread letterhead draw the masthead they are given", () => {
  const masthead = { ...MASTHEAD, slogan: "A new line from the site." };
  const door = gateLook().letterhead("1.2.3", { ...masthead, asterisk: "https://aesel.app/#allowance" });
  assert.match(door, /✦ AE5EL · Terminal User Interface · v1\.2\.3/, "the sparkle, the name in capitals, the sup spelled out, the version");
  assert.ok(gateLook({ color: true, truecolor: true }).letterhead("1.2.3", MASTHEAD).includes("\x1b[38;2;216;92;158m*"), "the asterisk in pink");
  assert.match(door, /A new line from the site\.\n.*\* aesel\.app\/#allowance/, "the fine print under the slogan");
  const state = { entries: [{ kind: "user", text: "hi" }], input: "", aeselVersion: "1.2.3", modelLabel: "m", workspace: "/tmp", status: "ready", masthead };
  const rows = cleanText(renderFrame(state, 80, 24, false)).split("\n");
  const name = rows.findIndex(row => row.includes("✦ AE5EL · Terminal User Interface · v1.2.3"));
  assert.ok(name >= 0);
  assert.match(rows[name + 1], /A new line from the site\./, "the slogan sits under the name");
  assert.ok(cleanText(renderFrame({ ...state, masthead: undefined }, 80, 24, false)).includes(MASTHEAD.slogan), "the default without one");
  // A slogan with fine print clicks through to it; one without opens Aesel's page.
  const x = rows[name + 1].indexOf("A new") + 3, y = name + 2;
  // (headerAction reads the zones the last frame drew, so each is drawn first.)
  const { asterisk, ...plain } = masthead;
  for (const [shown, action] of [[{ ...masthead, asterisk: "https://aesel.app/#allowance" }, "asterisk"], [plain, "aesel"]]) {
    const drawn = { ...state, masthead: shown };
    renderFrame(drawn, 80, 24, false);
    assert.equal(headerAction(drawn, 80, 24, x, y), action);
  }
});
