import { test } from "node:test";
import assert from "node:assert/strict";
import { createHash } from "node:crypto";
import {
  mkdtempSync,
  mkdirSync,
  readFileSync,
  rmSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { openNative, syncNativePieces } from "../src/ac-os.mjs";

test("shell opens native drafts, upgrades both bundled pieces and preserves local edits", (t) => {
  const root = mkdtempSync(join(tmpdir(), "aesel-native-test-"));
  t.after(() => rmSync(root, { recursive: true, force: true }));
  const assets = join(root, "release");
  assert.throws(() => openNative("gun", root, assets), /AC OS machine/);
  for (const dir of ["pieces", "tmp", "mnt", "release"])
    mkdirSync(join(root, dir));
  for (const file of ["ac-native", "mnt/booted-version"])
    writeFileSync(join(root, file), "");
  const release = (name, body) => {
    const hash = createHash("sha256").update(body).digest("hex");
    writeFileSync(
      join(assets, name + ".mjs"),
      "// aesel-native sha256 " + hash + "\n" + body,
    );
  };
  release("aesel", "editor");
  release("rax", "viewer");
  openNative("enemy", root, assets);
  const read = (path) => readFileSync(join(root, path), "utf8");
  assert.equal(read("tmp/ac-jump"), "aesel");
  assert.equal(read("tmp/aesel-say"), "/rax enemy");
  assert.throws(() => openNative("gun", root, assets), /pending/);
  rmSync(join(root, "tmp/aesel-say"));
  release("rax", "second viewer");
  syncNativePieces(root, assets);
  for (const dir of ["pieces", "mnt/pieces"])
    assert.match(read(dir + "/rax.mjs"), /second viewer$/);
  assert.equal(read("tmp/ac-jump"), "aesel");
  openNative("room", root, assets);
  assert.equal(read("tmp/ac-jump"), "rax");
  assert.equal(read("tmp/rax-view"), "room");
  openNative("3d", root, assets);
  assert.equal(read("tmp/ac-jump"), "rax");
  assert.equal(read("tmp/rax-view"), "3d");
  writeFileSync(join(root, "mnt/pieces/aesel.mjs"), "user edit");
  release("rax", "third viewer");
  assert.throws(() => openNative("room", root, assets), /Local edits/);
  assert.equal(read("mnt/pieces/aesel.mjs"), "user edit");
  assert.match(read("pieces/rax.mjs"), /second viewer$/);
});
