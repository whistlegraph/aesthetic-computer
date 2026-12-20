import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import { copyFileSync, mkdirSync, mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { after, test } from "node:test";

// Run the real CLI in an empty checkout. Stop at the workspace import
// unless a test supplies a local page and a read-only git stub.
const root = mkdtempSync(join(tmpdir(), "ac-deploy-test-"));
after(() => rmSync(root, { recursive: true, force: true }));
const bin = join(root, "slab", "bin");
const tool = join(bin, "ac-deploy");
mkdirSync(bin, { recursive: true });
mkdirSync(join(root, "toolchain"));
copyFileSync(new URL("../bin/ac-deploy", import.meta.url), tool);
writeFileSync(join(root, "package.json"), '{"type":"module"}');
const reachedWorkspace = 73;
writeFileSync(join(root, "toolchain", "private-products.mjs"), `
  export const workspace = null, releaseState = null;
  if (!process.env.TEST_PAGE) process.exit(${reachedWorkspace});
  globalThis.fetch = async url => new Response(new URL(url).pathname.endsWith("/")
    ? process.env.TEST_PAGE : "export {};");
`);

function run(args, env = {}) {
  const result = spawnSync(process.execPath, [tool, ...args], {
    cwd: root, encoding: "utf8", timeout: 5000,
    env: { HOME: root, PATH: bin, AC_DEPLOY_PUSHED: "a".repeat(40), ...env },
  });
  assert.ifError(result.error);
  return result;
}

test("help exits before workspace access, even beside a release command", () => {
  for (const args of [
    ["--help"], ["-h"], ["help"], ["help", "rax"], ["rax", "--help"],
    ["aesel", "--push", "-h"], ["products", "--help"], ["device", "--help"], ["device", "help"],
  ]) {
    const { status, stdout, stderr } = run(args);
    assert.equal(status, 0, args.join(" "));
    assert.match(stdout, /ac-deploy --verify/);
    assert.match(stdout, /ac-deploy rax/);
    assert.equal(stderr, "");
  }
});

test("invalid input cannot fall through to a deployment", () => {
  for (const args of [
    [""], ["--"], ["--hepl"], ["--version"], ["--verfiy"], ["raxx"],
    ["rax", "unexpected"], ["rax", "--reload"], ["rax", "--reload", "--push"],
    ["rax", "--reload", "blueberry,,here"], ["rax", "--wait-round", "--verify"],
    ["--wait", "bad-sha"], ["--push"], ["--wait-round"], ["rax", "--wait-roud"], ["--verify", "rax"], ["products", "--push"],
    ["aesel", "--reload", "here"], ["aesel", "--push", "--verify"],
    ["rax", "--push", "--push"], ["rax", "--push", "--wait"],
    ["device"], ["device", "invalid"], ["device", "list", "extra"],
  ]) {
    const { status, stderr } = run(args);
    assert.equal(status, 2, args.join(" "));
    assert.match(stderr, /ac-deploy --help/);
  }
});

test("documented release, verification and enrollment commands still reach the workspace", () => {
  for (const args of [
    [], ["--verify"], ["--wait"], ["--wait", "1234567"], ["--wait", "a".repeat(40)],
    ["rax"], ["rax", "--verify"], ["rax", "--reload", "here"],
    ["rax", "--push", "--wait-round", "--reload", "blueberry,here"],
    ["aesel"], ["aesel", "--push"], ["aesel", "--verify"],
    ["products"], ["products", "--verify"], ["device", "passkey"], ["device", "list"],
    ["device", "abcdefghijklmnopqrstuv"],
  ]) assert.equal(run(args).status, reachedWorkspace, args.join(" "));
});

test("rax --verify reads both sites, ignores server stamps and catches a stale page", () => {
  writeFileSync(join(bin, "git"), `#!/bin/sh
    shift 2 # -C and the temporary checkout
    case "$1" in
      config) echo "Test (@jeffrey)" ;;
      fetch|diff) ;;
      rev-parse) echo 0123456789abcdef0123456789abcdef01234567 ;;
      show) case "$2" in
        *:rax/index.html) printf '%s' "$TEST_INDEX" ;;
        *:rax/*.mjs) printf 'export {};' ;;
        *) exit 1 ;;
      esac ;;
      *) exit 1 ;;
    esac
  `, { mode: 0o755 });
  const index = '<meta name="rax-build"><script type="importmap">{"imports":{"other":"other"}}</script>';
  const page = index.replace('name="rax-build"', `name="rax-build" content="abc" data-version="0123456789" data-live='{"base":"abc","modules":{}}'`)
    .replace('"other":', '"./view.mjs":"./view.mjs?v=abc","other":');
  const verify = html => run(["rax", "--verify"], { TEST_INDEX: index, TEST_PAGE: html });
  const checked = verify(page);
  assert.equal(checked.status, 0, checked.stderr);
  assert.match(checked.stdout, /rax\.ac verified/);
  assert.match(checked.stdout, /aesthetic\.computer verified/);
  const stamped = page.replace(" data-live=", ' data-revision="0123456789abcdef0123456789abcdef01234567" data-live=');
  const current = verify(stamped);
  assert.equal(current.status, 0, current.stderr);
  const mismatch = verify(stamped.replace('data-version="0123456789"', 'data-version="9876543210"'));
  assert.notEqual(mismatch.status, 0);
  assert.match(mismatch.stderr, /differs from .*index\.html/);
  const stale = verify(stamped + "stale");
  assert.notEqual(stale.status, 0);
  assert.match(stale.stderr, /differs from .*index\.html/);
});
