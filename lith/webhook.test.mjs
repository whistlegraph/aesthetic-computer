import assert from "node:assert/strict";
import { execFile, execFileSync } from "node:child_process";
import { once } from "node:events";
import { copyFileSync, mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { createServer } from "node:net";
import { tmpdir } from "node:os";
import { join } from "node:path";
import test from "node:test";
import { promisify } from "node:util";
import { startRax } from "./rax-child.mjs";

function fixture(t) {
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
  const env = { PATH: process.env.PATH, HOME: root };
  const deploy = async (expected, status = 0) => {
    const command = promisify(execFile)("bash", ["-c", script], {
      cwd: live, timeout: 20000, env: { ...env, EXPECTED_COMMIT: expected },
    });
    if (status) return assert.rejects(command, { code: status });
    return (await command).stdout;
  };
  git(root, "init", "-q", "-b", "main", origin);
  for (const dir of ["rax", "xbox/live", "xbox/tools"]) mkdirSync(join(origin, dir), { recursive: true });
  writeFileSync(join(origin, "xbox/live/render-social-preview.mjs"), "process.exit(1)");
  writeFileSync(join(origin, "xbox/tools/precompress-live.sh"), "exit 0");
  const install = () => {
    const initial = commit();
    git(root, "clone", "-q", origin, live);
    mkdirSync(join(live, "system/public"), { recursive: true });
    return initial;
  };
  return { root, origin, live, env, install, deploy, commit, git };
}

test("a stale social preview cannot revert a Rax release", async (t) => {
  const { origin, live, install, deploy, commit, git } = fixture(t);
  const ocean = "rax/bowl-ship.mjs";
  writeFileSync(join(origin, ocean), "flat");
  const initial = install();

  // A scoped release writes files ahead of the mirror's git checkout.
  writeFileSync(join(live, ocean), "waves");
  await deploy(initial);
  assert.equal(readFileSync(join(live, ocean), "utf8"), "waves");
  writeFileSync(join(origin, ocean), "waves");
  const waves = commit();
  await deploy(initial, 3);
  await deploy(waves);
  assert.equal(git(live, "rev-parse", "HEAD"), waves);
  assert.equal(readFileSync(join(live, ocean), "utf8"), "waves");

  // A change to the product itself still has to pass its preview check.
  writeFileSync(join(origin, "xbox/live/index.html"), "changed");
  await deploy(commit(), 1);
  assert.equal(git(live, "rev-parse", "HEAD"), waves);
});

test("a mirror push loads new Rax routes, leaving matching and page-only builds running", async (t) => {
  const { root, origin, live, env, install, deploy, commit } = fixture(t);
  mkdirSync(join(origin, "lith"));
  copyFileSync(new URL("./rax-build.mjs", import.meta.url), join(origin, "lith/rax-build.mjs"));
  copyFileSync(new URL("../rax/env.mjs", import.meta.url), join(origin, "rax/env.mjs"));
  // Like the production child, this process imports routes once. It answers
  // health even if the client on disk now needs a route it hasn't loaded.
  writeFileSync(join(origin, "lith/rax-process.mjs"), `
    import { createServer } from "node:http";
    import { writeFileSync, rmSync } from "node:fs";
    import { raxBuild } from "./rax-build.mjs";
    import { routes } from "../rax/server.mjs";
    const port = Number(process.env.RAX_PORT);
    const card = process.env.RAX_STATE_DIR + "/process-" + port + ".json";
    const build = raxBuild();
    createServer((req, res) => res.writeHead(routes.includes(req.url) ? 200 : 404).end())
      .listen(port, "127.0.0.1", () => writeFileSync(card, JSON.stringify({ pid: process.pid, port, build })));
    process.on("SIGINT", () => { rmSync(card); process.exit(0); });
  `);
  const server = join(origin, "rax/server.mjs");
  writeFileSync(server, 'export const routes = ["/rax/health"];');
  install();
  // A scoped release reached the server before its mirror notification.
  const scoped = 'export const routes = ["/rax/health", "/rax/view.mjs"];';
  writeFileSync(join(live, "rax/server.mjs"), scoped);
  const socket = createServer().listen(0, "127.0.0.1");
  await once(socket, "listening");
  const { port } = socket.address();
  await new Promise(resolve => socket.close(resolve));
  env.RAX_PORT = String(port);
  env.RAX_STATE_DIR = root;
  const child = startRax({ env, port, entry: join(live, "lith/rax-process.mjs") });
  try {
    assert.ok(await child.ready);
    const pid = () => JSON.parse(readFileSync(join(root, "process-" + port + ".json"))).pid;
    const before = pid();
    writeFileSync(server, scoped);
    await deploy(commit());
    assert.equal(pid(), before);

    writeFileSync(join(origin, "rax/client.mjs"), "import './flower-music.mjs';");
    writeFileSync(join(origin, "rax/flower-music.mjs"), "export {};");
    writeFileSync(server, 'export const routes = ["/rax/health", "/rax/view.mjs", "/rax/flower-music.mjs"];');
    await deploy(commit());
    assert.equal((await fetch("http://127.0.0.1:" + port + "/rax/flower-music.mjs")).status, 200);
    const after = pid();
    assert.notEqual(after, before);
    writeFileSync(join(origin, "rax/flower-music.mjs"), "export const bars = 16;");
    await deploy(commit());
    assert.equal(pid(), after);
  } finally {
    await child.close({ stop: true });
  }
});
