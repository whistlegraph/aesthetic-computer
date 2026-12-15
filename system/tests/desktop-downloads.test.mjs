// The desktop piece offers only builds that exist, and names the visitor's
// system correctly. Each case runs in its own process because the platform
// library reads the user agent once, at import.

import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import test from "node:test";

const piece = new URL("../public/aesthetic.computer/disks/desktop.mjs", import.meta.url).href;

const UA = {
  mac: "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/131.0.0.0 Safari/537.36",
  win: "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/131.0.0.0 Safari/537.36",
  linux: "Mozilla/5.0 (X11; Linux x86_64; rv:133.0) Gecko/20100101 Firefox/133.0",
  iphone: "Mozilla/5.0 (iPhone; CPU iPhone OS 18_1 like Mac OS X) AppleWebKit/605.1.15 (KHTML, like Gecko) Version/18.1 Mobile/15E148 Safari/604.1",
  android: "Mozilla/5.0 (Linux; Android 14; SM-S911B) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/131.0.0.0 Mobile Safari/537.36",
};
const macOnly = { version: "0.1.55", platforms: { mac: { url: "https://releases.test/mac.zip" } } };
const macAndLinux = { version: "0.2.0", platforms: { mac: { url: "https://releases.test/mac.zip" }, linux: { url: "https://releases.test/linux.AppImage" } } };

// Boot and paint the piece as `userAgent` would see it, then press every
// platform name. Returns what it wrote, which buttons it drew and what opened.
function visit(userAgent, release) {
  const script = `
    const { userAgent, release, piece } = JSON.parse(process.argv[1]);
    Object.defineProperty(globalThis, "navigator", { value: { userAgent, vendor: "" }, configurable: true });
    globalThis.fetch = async () => (release ? { ok: true, json: async () => release } : { ok: false });
    console.warn = () => {};
    const writes = [], drawn = [], opened = {};
    class TextButton {
      constructor(label) {
        this.label = label;
        this.btn = { box: { contains: () => false }, act: (e, press) => e.press === label && press() };
      }
      paint() { drawn.push(this.label); }
    }
    const pen = { write: (text) => (writes.push(text), pen) };
    const screen = { width: 480, height: 320 };
    const $ = { wipe() {}, cursor() {}, line() {}, box() {}, screen, ui: { TextButton }, ink: () => pen, write: pen.write, num: { wave: () => 0 } };
    const disk = await import(piece);
    if (disk.system?.startsWith("nopaint")) throw new Error("Downloads must open without a saved painting");
    await disk.boot($);
    await new Promise((done) => setTimeout(done, 5));
    disk.paint($);
    for (const press of ["Mac", "Windows", "Linux"]) {
      disk.act({ event: { press, pointer: {}, is: () => false }, jump() {}, net: { web: (url) => (opened[press] = url) }, screen });
    }
    console.log(JSON.stringify({ writes, drawn, opened }));
  `;
  const out = execFileSync(process.execPath, ["--input-type=module", "-e", script, JSON.stringify({ userAgent, release, piece })], { encoding: "utf8" });
  return JSON.parse(out.trim().split("\n").pop());
}

test("a Mac browser is offered the Mac build and nothing else", () => {
  const { writes, drawn, opened } = visit(UA.mac, macOnly);
  assert.deepEqual(drawn, ["Mac"]);
  assert.ok(writes.includes("macOS detected"));
  assert.ok(writes.includes("v0.1.55"));
  assert.deepEqual(opened, { Mac: "https://releases.test/mac.zip" });
});

test("a Windows browser is told there is no Windows build, with no dead button", () => {
  const { writes, drawn, opened } = visit(UA.win, macOnly);
  assert.deepEqual(drawn, ["Mac"]);
  assert.ok(writes.includes("No Windows build yet"));
  assert.equal(opened.Windows, undefined);
  assert.equal(opened.Linux, undefined);
});

test("a build that the manifest lists gets its button", () => {
  const { writes, drawn, opened } = visit(UA.linux, macAndLinux);
  assert.deepEqual(drawn, ["Mac", "Linux"]);
  assert.ok(writes.includes("Linux detected"));
  assert.equal(opened.Linux, "https://releases.test/linux.AppImage");
});

test("a phone is not mistaken for the desktop system its user agent names", () => {
  const iphone = visit(UA.iphone, macOnly);
  assert.ok(!iphone.writes.includes("macOS detected"));
  assert.ok(iphone.writes.includes("For Mac"));
  const android = visit(UA.android, macAndLinux);
  assert.ok(!android.writes.includes("Linux detected"));
  assert.ok(android.writes.includes("For Mac + Linux"));
});

test("an unreachable manifest offers nothing and invents no version", () => {
  const { writes, drawn, opened } = visit(UA.mac, null);
  assert.deepEqual(drawn, []);
  assert.deepEqual(opened, {});
  assert.ok(writes.includes("No download right now"));
  assert.ok(!writes.some((text) => /^v\d/.test(text)));
});
