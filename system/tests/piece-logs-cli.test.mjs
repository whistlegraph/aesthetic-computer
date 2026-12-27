import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import { copyFileSync, existsSync, mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import test from "node:test";
import { fileURLToPath } from "node:url";

const fish = fileURLToPath(new URL("../../dotfiles/fish/functions/ac-piece-logs.fish", import.meta.url));
const cli = new URL("../backend/piece-logs-cli.mjs", import.meta.url);

function shell(t, stub, command, ...args) {
  const result = spawnSync("fish", ["--no-config", "-c", [
    'source "$argv[1]"',
    "function _ac_piece_logs_ssh_key; echo fixture-key; end",
    "function ssh; " + stub + "; end",
    command,
  ].join("\n"), fish, ...args], { encoding: "utf8", timeout: 5000 });
  if (result.error?.code === "ENOENT") return t.skip("fish not installed");
  assert.ifError(result.error);
  return result;
}

test("a fresh fish session passes the search pattern as data to a fixed SSH command", (t) => {
  const pattern = "one two|three's \\b(four)\\b\n$five; \"six\"";
  const result = shell(t, 'printf "%s\\0" "$argv[-2]" "$argv[-1]"; cat',
    'ac-piece-logs-grep "$argv[2]" --limit 3', pattern);
  if (!result) return;
  assert.equal(result.status, 0, result.stderr);
  const [host, command, ...args] = result.stdout.split("\0");
  assert.equal(host, "root@lith.aesthetic.computer");
  assert.match(command, /node --env-file=system\/\.env system\/backend\/piece-logs-cli\.mjs/);
  assert.doesNotMatch(command, /source|five|fixture-key/);
  assert.deepEqual(args, ["--grep", pattern, "--limit", "3", ""]);
});

test("fish accepts JSON from old and new servers and preserves SSH failures", (t) => {
  for (const prefix of ["echo 'driver startup'; ", ""]) {
    const result = shell(t, 'cat >/dev/null; ' + prefix + 'printf "[\\n  1\\n]\\n"', "ac-piece-logs-json");
    if (!result) return;
    assert.equal(result.status, 0, result.stderr);
    assert.deepEqual(JSON.parse(result.stdout), [1]);
  }
  const failed = shell(t, 'cat >/dev/null; return 25', "ac-piece-logs-errors --json");
  assert.equal(failed.status, 25);
});

// Exercise the real CLI with a stand-in for the connection, never a real DB.
function run(t, failure = "") {
  const cwd = mkdtempSync(join(tmpdir(), "ac-piece-logs-"));
  t.after(() => rmSync(cwd, { force: true, recursive: true }));
  copyFileSync(cli, join(cwd, "piece-logs-cli.mjs"));
  writeFileSync(join(cwd, ".env"), 'FIXTURE="private value with spaces & punctuation"\n');
  writeFileSync(join(cwd, "database.mjs"), [
    'import { writeFileSync } from "node:fs";',
    'export function closePool() { writeFileSync("closed", "yes"); }',
    "export function connect() {",
    '  console.log("connection log", process.env.FIXTURE);',
    '  if (process.env.FAIL === "connect") throw new Error(process.env.FIXTURE);',
    "  const cursor = {",
    "    sort() { return this; },",
    "    limit() { return this; },",
    "    toArray() {",
    '      if (process.env.FAIL === "query") throw new Error(process.env.FIXTURE);',
    '      return [{events: [{message: "x".repeat(300000)}]}];',
    "    }",
    "  };",
    "  return { db: { collection: () => ({ find: () => cursor }) } };",
    "}",
  ].join("\n"));
  const result = spawnSync(process.execPath, ["--env-file=.env", "piece-logs-cli.mjs", "--events", "--json"], {
    cwd, env: { FAIL: failure }, encoding: "utf8", timeout: 5000,
  });
  assert.equal(existsSync(join(cwd, "closed")), true, result.stderr);
  assert.doesNotMatch(result.stdout + result.stderr, /private value|connection log/);
  return result;
}

test("large event results drain as valid JSON without driver output", (t) => {
  const result = run(t);
  assert.equal(result.status, 0, result.stderr);
  assert.equal(result.stderr, "");
  assert.equal(JSON.parse(result.stdout)[0].events[0].message.length, 300000);
});

for (const phase of ["connect", "query"]) {
  test(phase + " failure closes the pool and keeps driver details private", (t) => {
    const result = run(t, phase);
    assert.equal(result.status, 1);
    assert.equal(result.stdout, "");
    assert.match(result.stderr, /check database access/);
  });
}
