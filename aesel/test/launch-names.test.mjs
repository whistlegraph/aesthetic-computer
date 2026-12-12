import test from "node:test";
import assert from "node:assert/strict";
import { accessSync, constants, readFileSync } from "node:fs";
import { fileURLToPath } from "node:url";

const bin = (name) => fileURLToPath(new URL(`../bin/${name}`, import.meta.url));

// Every name the terminal program answers to runs the shared launcher. `easel`
// is the name it had before 0.8.107: an install from then links `ac` and
// `aesel` to bin/easel and its updater refuses an archive without it, so the
// name stays in the archive for as long as such installs are out there.
test("aesel, a, aes and the old easel all hand over to bin/launch", () => {
  for (const name of ["aesel", "a", "aes", "easel"]) {
    assert.doesNotThrow(() => accessSync(bin(name), constants.X_OK), `${name} is executable`);
    assert.match(readFileSync(bin(name), "utf8"), /source "\$\{script_path%\/\*\}\/launch"/, `${name} sources launch`);
  }
  assert.doesNotThrow(() => accessSync(bin("launch"), constants.X_OK));
});
