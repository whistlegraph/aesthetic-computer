// Run in a dedicated Rattle checkout. A failed Bazel invocation can leave
// an old verdict, so always require a successful build before reading it.
import { createHash } from "node:crypto";
import { spawnSync } from "node:child_process";
import { cpSync, existsSync, mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { basename, join, resolve } from "node:path";
import { fileURLToPath } from "node:url";

const sha256 = bytes => createHash("sha256").update(bytes).digest("hex");

function createPackage(root, source, mutate) {
  // Stable labels let Bazel reuse checked actions when only the inputs change.
  // Concurrent runs get private directories and never touch each other's files.
  const name = "ac_kidlisp_" + sha256(source).slice(0, 24) + (mutate ? "_wrong" : "");
  const directory = join(root, "build", name);
  try {
    mkdirSync(directory);
    return directory;
  } catch (error) {
    if (error.code !== "EEXIST") throw error;
    return mkdtempSync(directory + "_");
  }
}

function changeDivision(directory) {
  const path = join(directory, "src/math.rt");
  const good = readFileSync(path, "utf8");
  const wrong = good.replace("if b == 0.0 { return a; }", "if b == 0.0 { return 0.0; }");
  if (wrong === good) throw new Error("Division mutation did not apply");
  writeFileSync(path, wrong);
}

export function buildRattle(source, options) {
  if (typeof source !== "string") throw new TypeError("Expected generated Rattle source");
  return buildCrate("./crate", source, options);
}

export function buildRoz(root) {
  return buildCrate("./roz/crate", null, { root });
}

function buildCrate(folder, source, { root = process.env.RATTLE_ROOT, mutate = false } = {}) {
  if (!root) throw new Error("Set RATTLE_ROOT to Anthropic's rattle/ folder with build/rattle installed");
  root = resolve(root);
  if (!existsSync(join(root, "build/rattle"))) throw new Error("Missing Rattle compiler in " + root);
  const template = fileURLToPath(new URL(folder, import.meta.url));
  const directory = createPackage(root, source ?? "roz-128-v1", mutate);
  const label = "build/" + basename(directory);
  try {
    cpSync(template, directory, { recursive: true, errorOnExist: true, force: false });
    if (source !== null) writeFileSync(join(directory, "src/expressions.rt"), source, { flag: "wx" });
    if (mutate) changeDivision(directory);
    // checked=off disables importing precomputed library proofs from build/checked.
    const build = spawnSync("bazel", ["build", "--define", "checked=off", "--jobs=2",
      "--color=no", "--curses=no", "--noshow_progress", `//${label}:kidlisp`], {
      cwd: root, encoding: "utf8", maxBuffer: 8 * 1024 * 1024,
    });
    if (build.error) throw build.error;
    const log = build.stdout + build.stderr;
    if (mutate) {
      if (build.status === 0) throw new Error("Rattle accepted the wrong division rule");
      if (!/error: .math-over. has goals/.test(log) || !/goal returns-then-b-eq0,/.test(log)) {
        throw new Error(log || "Missing rejection of the zero-divisor branch");
      }
      return { rejected: true, log };
    }
    if (build.status !== 0) throw new Error(log || "Build interrupted");
    const path = join(root, "bazel-bin", label, "kidlisp");
    const binary = readFileSync(path);
    if (!binary.length || !readFileSync(path + ".verdict").equals(binary)) {
      throw new Error("Executable differs from the checked verdict");
    }
    return { binary, digest: sha256(binary), log };
  } finally {
    rmSync(directory, { recursive: true, force: true });
  }
}

export function encodeRequest(tag, values) {
  if (!Number.isInteger(tag) || tag < 0 || tag > 31 || !Array.isArray(values) || values.length > 32) {
    throw new RangeError("Invalid row");
  }
  const packet = Buffer.alloc(1 + 8 * values.length);
  packet[0] = tag;
  for (const [i, value] of values.entries()) {
    if (typeof value !== "number") throw new TypeError("Expected binary64 inputs");
    packet.writeDoubleLE(value, 1 + i * 8);
  }
  return packet;
}

export function runRattle(binary, requests) {
  const output = executeBinary(binary, Buffer.concat(requests), requests.length * 8);
  return requests.map((_, i) => output.readDoubleLE(i * 8));
}

export function executeBinary(binary, input, size) {
  const dir = mkdtempSync(join(process.cwd(), ".ac-rattle-"));
  try {
    const path = join(dir, "kidlisp");
    writeFileSync(path, binary, { mode: 0o700, flag: "wx" });
    const result = spawnSync(path, [], {
      input, timeout: 60000, maxBuffer: Math.max(size, 65536),
    });
    if (result.error) throw result.error;
    if (result.status !== 0) throw new Error(`Rattle execution failed (${result.signal || result.status}) ${result.stderr}`);
    if (result.stdout.length !== size) throw new Error("Wrong number of output bytes");
    return result.stdout;
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}
