import assert from "node:assert/strict";
import { chmodSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import test from "node:test";
import { writeClipboard } from "../src/clipboard.mjs";

// Only these temporary helpers can run. Never change the developer's clipboard.
test("clipboard helpers receive literal text on stdin and signal failures", { skip: process.platform === "win32" }, async t => {
  const dir = mkdtempSync(join(tmpdir(), "aesel-clipboard-test-"));
  t.after(() => rmSync(dir, { recursive: true, force: true }));
  const env = { PATH: dir, OUTPUT: join(dir, "out"), WAYLAND_DISPLAY: "fixture" };
  const words = "東 📬 e\u0301\n$HOME 'quoted' & more";
  const helper = (name, fail = false) => {
    const path = join(dir, name);
    writeFileSync(path, '#!/bin/sh\nprintf "%s %s" "$0" "$*" > "$OUTPUT.args"\n/bin/cat > "$OUTPUT"\nexit ' + Number(fail) + "\n");
    chmodSync(path, 0o700);
  };
  const check = async (platform, name, args = "") => {
    assert.equal(await writeClipboard(words, platform, env), true);
    assert.equal(readFileSync(env.OUTPUT + ".args", "utf8"), join(dir, name) + " " + args);
    assert.equal(readFileSync(env.OUTPUT, platform === "win32" ? "utf16le" : "utf8"), words);
  };
  assert.equal(await writeClipboard(words, "linux", env), false);
  helper("pbcopy");
  await check("darwin", "pbcopy");
  helper("pbcopy", true);
  assert.equal(await writeClipboard(words, "darwin", env), false);
  helper("clip.exe");
  await check("win32", "clip.exe");
  helper("wl-copy");
  helper("xclip");
  helper("xsel");
  await check("linux", "wl-copy");
  helper("wl-copy", true);
  await check("linux", "xclip", "-selection clipboard");
  delete env.WAYLAND_DISPLAY;
  helper("xclip", true);
  await check("linux", "xsel", "--clipboard --input");
});
