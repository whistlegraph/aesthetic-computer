import assert from "node:assert/strict";
import { execFileSync, spawnSync } from "node:child_process";
import { mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import test from "node:test";

test("a stale social preview cannot revert a Rax release", (t) => {
  const root = mkdtempSync(join(tmpdir(), "lith-webhook-"));
  t.after(() => rmSync(root, { recursive: true, force: true }));
  const origin = join(root, "origin");
  const live = join(root, "live");
  const git = (cwd, ...args) => execFileSync("git", args, { cwd, encoding: "utf8" }).trim();
  const commit = () => {
    git(origin, "add", ".");
    git(origin, "-c", "user.name=Test", "-c", "user.email=test@example.org", "commit", "-qm", "update");
    return git(origin, "rev-parse", "HEAD");
  };
  const script = readFileSync(new URL("./webhook.sh", import.meta.url), "utf8")
    .replace('REMOTE_DIR="/opt/ac"', 'REMOTE_DIR="$PWD"')
    .replace("/run/ac-deploy", '"$PWD/claims"');
  assert.ok(script.includes('REMOTE_DIR="$PWD"'));
  const deploy = (expected, status = 0) => {
    const result = spawnSync("bash", ["-c", script], {
      cwd: live, encoding: "utf8",
      env: { PATH: process.env.PATH, HOME: root, EXPECTED_COMMIT: expected },
    });
    assert.equal(result.status, status, result.stdout + result.stderr);
  };
  git(root, "init", "-q", "-b", "main", origin);
  for (const dir of ["rax", "xbox/live", "xbox/tools"]) mkdirSync(join(origin, dir), { recursive: true });
  writeFileSync(join(origin, "xbox/live/render-social-preview.mjs"), "process.exit(1)");
  writeFileSync(join(origin, "xbox/tools/precompress-live.sh"), "exit 0");
  const ocean = "rax/bowl-ship.mjs";
  writeFileSync(join(origin, ocean), "flat");
  const initial = commit();
  git(root, "clone", "-q", origin, live);
  mkdirSync(join(live, "system/public"), { recursive: true });

  // A scoped release writes files ahead of the mirror's git checkout.
  writeFileSync(join(live, ocean), "waves");
  deploy(initial);
  assert.equal(readFileSync(join(live, ocean), "utf8"), "waves");
  writeFileSync(join(origin, ocean), "waves");
  const waves = commit();
  deploy(initial, 3);
  deploy(waves);
  assert.equal(git(live, "rev-parse", "HEAD"), waves);
  assert.equal(readFileSync(join(live, ocean), "utf8"), "waves");

  // A change to the product itself still has to pass its preview check.
  writeFileSync(join(origin, "xbox/live/index.html"), "changed");
  deploy(commit(), 1);
  assert.equal(git(live, "rev-parse", "HEAD"), waves);
});
