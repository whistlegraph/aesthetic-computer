import test from "node:test";
import assert from "node:assert/strict";
import { mkdtemp, readdir, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { carriedPath, fetchTectonic, texEngine } from "../src/media/tectonic.mjs";

test("a Tectonic download that fails its checksum is refused and leaves nothing behind", async () => {
  const home = await mkdtemp(join(tmpdir(), "aesel-tectonic-"));
  try {
    const fetcher = async () => new Response("not tectonic");
    await assert.rejects(fetchTectonic({ home, platform: "linux", arch: "x64", fetcher }), /checksum/);
    assert.deepEqual(await readdir(join(home, ".local/share/aesel/toolchains")), []);
  } finally { await rm(home, { recursive: true, force: true }); }
});

test("an unknown platform asks for a TeX on PATH instead of guessing a build", async () => {
  await assert.rejects(fetchTectonic({ platform: "sunos", arch: "sparc" }), /No Tectonic .* sunos-sparc/);
});

test("without a download, a machine with no TeX gets a plain refusal", async () => {
  const home = await mkdtemp(join(tmpdir(), "aesel-tectonic-"));
  try {
    await assert.rejects(texEngine("auto", { download: false, home, env: { PATH: "" } }), /requires Tectonic or XeLaTeX/);
    assert.match(carriedPath({ home }), /toolchains\/tectonic-0\.17\.0\/tectonic$/);
  } finally { await rm(home, { recursive: true, force: true }); }
});
