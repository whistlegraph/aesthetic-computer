import test from "node:test";
import assert from "node:assert/strict";
import { chmodSync, mkdtempSync, mkdirSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { toolboxInstructions, warmToolbox } from "../src/workspace-tools.mjs";

function folderWith(...names) {
  const dir = mkdtempSync(join(tmpdir(), "aesel-toolbox-"));
  for (const name of names) { writeFileSync(join(dir, name), "#!/bin/sh\n"); chmodSync(join(dir, name), 0o755); }
  return dir;
}

test("the toolbox names the commands on PATH and skips folders that are not there", () => {
  const dir = folderWith("rg", "jq");
  try {
    const text = toolboxInstructions({ PATH: [join(dir, "missing"), "/no/such/folder", dir].join(":") });
    assert.match(text, /rg — ripgrep/);
    assert.match(text, /jq — JSON/);
    assert.doesNotMatch(text, /gh — GitHub/);
    assert.equal(toolboxInstructions({ PATH: "/no/such/folder" }), "");
  } finally { rmSync(dir, { recursive: true, force: true }); }
});

test("the toolbox is worked out once per PATH, in the background or at once, with the same text", async () => {
  const dir = folderWith("fd");
  const later = folderWith("gh");
  try {
    const PATH = `/no/such/folder:${dir}`;
    const warmed = await warmToolbox({ PATH });
    assert.match(warmed, /fd — find files/);
    assert.equal(toolboxInstructions({ PATH }), warmed);
    // Once known, a PATH is not looked through again: a command added later is
    // not seen until the PATH itself changes.
    writeFileSync(join(dir, "gh"), "#!/bin/sh\n");
    assert.equal(toolboxInstructions({ PATH }), warmed);
    assert.match(toolboxInstructions({ PATH: `${PATH}:${later}` }), /gh — GitHub/);
    // Asked for twice before it finishes, the background look is shared.
    const other = `${later}:/no/such/folder`;
    const [first, second] = await Promise.all([warmToolbox({ PATH: other }), warmToolbox({ PATH: other })]);
    assert.equal(first, second);
    assert.equal(toolboxInstructions({ PATH: other }), first);
  } finally { rmSync(dir, { recursive: true, force: true }); rmSync(later, { recursive: true, force: true }); }
});
