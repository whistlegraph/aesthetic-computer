#!/usr/bin/env node
// Fast check of the mathematical definitions, independent of the Rattle build.
import { spawnSync } from "node:child_process";
import { mkdtempSync, mkdirSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";

const root = process.env.RATTLE_ROOT;
if (!root) throw new Error("Set RATTLE_ROOT to the rattle/ directory in Anthropic's repository");
const dir = mkdtempSync(join(tmpdir(), "kidlisp-antt-"));
try {
  mkdirSync(join(dir, "src"));
  writeFileSync(join(dir, "antt-project.json"), JSON.stringify({
    name: "ACNumber",
    mounts: {
      RattleIeee: resolve(root, "logic/semantics/ieee"),
      RattleIntegers: resolve(root, "logic/semantics/integers"),
      native: resolve(root, "antt/lib/native"),
      std: resolve(root, "antt/lib"),
    },
    "native-extensions": ["nat"],
  }));
  const spec = readFileSync(new URL("./crate/specs/Lib.antt", import.meta.url), "utf8");
  const check = source => {
    writeFileSync(join(dir, "src/Lib.antt"), source);
    const result = spawnSync(process.env.ANTT || "antt", ["check", "--no-cache", "src/Lib.antt"],
      { cwd: dir, encoding: "utf8" });
    if (result.error) throw result.error;
    return { status: result.status, log: result.stdout + result.stderr };
  };
  const good = check(spec);
  if (good.status !== 0 || !/0 rejected, 0 with holes/.test(good.log)) throw new Error(good.log);
  console.log(good.log.trim());
  const wrong = check(spec.replace("cond (eq b zero) a (div", "cond (eq b zero) zero (div"));
  if (wrong.status === 0 || !/TypeMismatch: in .skip_zero./.test(wrong.log) ||
      !/TypeMismatch: in .example./.test(wrong.log)) throw new Error("Expected both witness proofs to fail.\n" + wrong.log);
  console.log("Both division proofs rejected the changed specification.");
  const roz = readFileSync(new URL("./roz/crate/specs/Lib.antt", import.meta.url), "utf8");
  const fusion = check(roz);
  if (fusion.status !== 0 || !/0 rejected, 0 with holes/.test(fusion.log)) throw new Error(fusion.log);
  console.log(fusion.log.trim());
  const reversed = check(roz.replace("get_or spin (get_or zoom i 0) 0", "get_or zoom (get_or spin i 0) 0"));
  if (reversed.status === 0 || !/TypeMismatch: in .fuse./.test(reversed.log)) {
    throw new Error("Expected the reversed $roz lookup to fail.\n" + reversed.log);
  }
  console.log("The $roz proof rejected the reversed lookup.");
  const misplaced = check(roz.replace("line (address spin zoom (scroll i))", "line i"));
  if (misplaced.status === 0 || !/TypeMismatch: in .frame./.test(misplaced.log)) {
    throw new Error("Expected drawing the line at the destination to fail.\n" + misplaced.log);
  }
  console.log("The $roz proof rejected drawing the line at the destination.");
} finally {
  rmSync(dir, { recursive: true, force: true });
}
