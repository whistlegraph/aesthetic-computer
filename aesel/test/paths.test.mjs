import assert from "node:assert/strict";
import test from "node:test";
import { join } from "node:path";
import { cacheDir, configDir, dataDir, historyDir, journalDir, mediaDir, mediaName, transcriptsDir, workspaceDir, workspaceName } from "../src/paths.mjs";

const home = "/home/tester";

test("settings, data and caches live under the aesel name", () => {
  const env = {};
  assert.equal(configDir({ env, home }), join(home, ".config/aesel"));
  assert.equal(dataDir({ env, home }), join(home, ".local/share/aesel"));
  assert.equal(historyDir({ env, home }), join(home, ".local/share/aesel/history"));
  assert.equal(transcriptsDir({ env, home }), join(home, ".local/share/aesel/transcripts"));
  assert.equal(journalDir({ env, home }), join(home, ".local/share/aesel/journal"));
  assert.equal(cacheDir({ env, home }), join(home, ".cache/aesel"));
});

test("AESEL_CONFIG_DIR, AESEL_HISTORY_DIR, AESEL_TRANSCRIPTS and XDG_CACHE_HOME override", () => {
  const env = { AESEL_CONFIG_DIR: "/c", AESEL_HISTORY_DIR: "/h", AESEL_TRANSCRIPTS: "/t", XDG_CACHE_HOME: "/x" };
  assert.equal(configDir({ env, home }), "/c");
  assert.equal(historyDir({ env, home }), "/h");
  assert.equal(transcriptsDir({ env, home }), "/t");
  assert.equal(cacheDir({ env, home }), "/x/aesel");
});

test("a workspace keeps its state in .aesel and .aesel-media", () => {
  assert.equal(workspaceDir("/w"), "/w/.aesel");
  assert.equal(mediaDir("/w"), "/w/.aesel-media");
  assert.equal(workspaceName("/w"), ".aesel");
  assert.equal(mediaName("/w"), ".aesel-media");
});
