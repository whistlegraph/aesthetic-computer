import test from "node:test";
import assert from "node:assert/strict";
import { mkdirSync, mkdtempSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { deployCheckout, selfEditInstructions } from "../src/self-edit.mjs";

function checkout(root) {
  mkdirSync(join(root, ".git"), { recursive: true });
  mkdirSync(join(root, "aesel/src"), { recursive: true });
  mkdirSync(join(root, "aesel/test"), { recursive: true });
  writeFileSync(join(root, "aesel/src/tui.mjs"), "");
  writeFileSync(join(root, "aesel/test/render.test.mjs"), "");
}

test("a workspace inside the repository names its own checkout", () => {
  const home = mkdtempSync(join(tmpdir(), "aesel-self-"));
  checkout(join(home, "repo"));
  const text = selfEditInstructions(join(home, "repo/aesel"), "/installed", { home });
  assert.match(text, new RegExp(join(home, "repo/aesel")));
});

test("a workspace outside any repository is pointed at the deployment checkout", () => {
  const home = mkdtempSync(join(tmpdir(), "aesel-self-"));
  const root = join(home, ".local/share/ac-deploy/foni");
  checkout(root);
  assert.equal(deployCheckout(home), root);
  const text = selfEditInstructions(home, "/installed", { home });
  assert.match(text, new RegExp(join(root, "aesel")));
  assert.match(text, /installed copy at \/installed/);
});

test("a machine with no checkout hears nothing about self-editing", () => {
  const home = mkdtempSync(join(tmpdir(), "aesel-self-"));
  assert.equal(deployCheckout(home), "");
  assert.equal(selfEditInstructions(home, "/installed", { home }), "");
});
