import assert from "node:assert/strict";
import test from "node:test";
import { appLink, findApp, forgetApp, preferApp, schemeHandler } from "../src/ac-link.mjs";

test("pieces, profiles and codes map to the app's scheme with their path intact", () => {
  assert.equal(appLink("https://aesthetic.computer/"), "aesthetic://prompt");
  assert.equal(appLink("https://aesthetic.computer/notepat"), "aesthetic://notepat");
  assert.equal(appLink("https://aesthetic.computer/@jeffrey"), "aesthetic://@jeffrey");
  assert.equal(appLink("https://aesthetic.computer/@jeffrey/snake"), "aesthetic://@jeffrey/snake");
  assert.equal(appLink("https://aesthetic.computer/$cow"), "aesthetic://$cow");
  assert.equal(appLink("https://aesthetic.computer/line~3:red"), "aesthetic://line~3:red");
});

test("checkout, sign-in, documents and other sites stay on the web", () => {
  for (const url of [
    "https://aesthetic.computer/braincells/", "https://aesthetic.computer/aesel", "https://aesthetic.computer/api/profile/@x",
    "https://aesthetic.computer/privacy-policy.html", "https://aesthetic.computer/prompt?code=abc", "https://aesthetic.computer/a#b",
    "http://aesthetic.computer/notepat", "https://mime.ac/abc", "https://aesel.app/", "https://evil.example/aesthetic.computer/x",
    "/Users/me/piece.mjs", "not a url",
  ]) assert.equal(appLink(url), null, url);
});

test("links go to the app only once one answers the scheme", async () => {
  forgetApp();
  const piece = "https://aesthetic.computer/@jeffrey/snake";
  assert.equal(preferApp(piece), piece);
  assert.equal(await findApp({ platform: "linux", run: async () => "aesthetic-computer.desktop" }), true);
  assert.equal(preferApp(piece), "aesthetic://@jeffrey/snake");
  assert.equal(preferApp("https://aesthetic.computer/rax/"), "aesthetic://rax");
  assert.equal(preferApp("https://aesthetic.computer/braincells/"), "https://aesthetic.computer/braincells/");
  assert.equal(preferApp("/tmp/a.png"), "/tmp/a.png");
  forgetApp();
  assert.equal(await findApp({ platform: "linux", run: async () => "" }), false);
  assert.equal(preferApp(piece), piece);
  forgetApp();
});

test("each platform asks its own registry, and others have no app", async () => {
  const calls = [];
  const run = async (command, args) => { calls.push([command, args[0]]); return "x"; };
  await schemeHandler("darwin", run); await schemeHandler("linux", run);
  assert.deepEqual(calls, [["/usr/bin/osascript", "-l"], ["xdg-mime", "query"]]);
  assert.equal(await schemeHandler("win32", run), "");
});
