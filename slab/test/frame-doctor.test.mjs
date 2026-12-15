import test from "node:test";
import assert from "node:assert/strict";
import { execFile } from "node:child_process";
import { promisify } from "node:util";
import { mkdtemp, writeFile, rm } from "node:fs/promises";
import { join } from "node:path";
import { tmpdir } from "node:os";

test("Frame probes overlap and preserve all results through an SSH failure", async t => {
  const dir = await mkdtemp(join(tmpdir(), "frame-doctor-"));
  t.after(() => rm(dir, { recursive: true, force: true }));
  const config = join(dir, "machines.json");
  await writeFile(config, JSON.stringify({ machines: { slow: {}, down: {}, fast: {} } }));
  await writeFile(join(dir, "ssh"), `#!/bin/sh
cat >/dev/null
case "$*" in
  *" slow "*)
    for i in $(seq 1 100); do
      if test -f "$HOME/ready"; then echo "FRAME_STATUS yes 2"; exit 0; fi
      sleep .02
    done
    exit 1 ;;
  *" fast "*) touch "$HOME/ready"; echo "FRAME_STATUS no unknown" ;;
  *) exit 255 ;;
esac
`, {mode: 0o755});
  const { stdout } = await promisify(execFile)(process.execPath, ["slab/bin/frame.mjs", "doctor"], {
    env: { HOME: dir, PATH: dir + ":/usr/bin:/bin", SLAB_PUPPET_CONFIG: config },
  });
  const rows = stdout.split("\n");
  assert.match(rows[0], /^slow: SlabMenubar running .*Screen Recording granted/);
  assert.match(rows[1], /^down: UNREACHABLE/);
  assert.match(rows[2], /^fast: SlabMenubar NOT running .*Screen Recording unknown/);
  assert.match(stdout, /^xbox: UNREACHABLE/m);
});
