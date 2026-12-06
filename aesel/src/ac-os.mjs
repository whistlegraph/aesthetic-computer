// The native runtime watches /tmp/ac-jump. Pieces kept on the boot drive
// are restored to /pieces by init. Only release-owned copies are updated.
import { createHash, randomUUID } from "node:crypto";
import {
  existsSync,
  mkdirSync,
  readFileSync,
  renameSync,
  rmSync,
  writeFileSync,
} from "node:fs";
import { join } from "node:path";
import { fileURLToPath } from "node:url";

const bundle = fileURLToPath(new URL("../ac-os/", import.meta.url));
const names = ["rax", "aesel"];
function owns(source) {
  const end = source.indexOf("\n");
  const hash = createHash("sha256")
    .update(source.slice(end + 1))
    .digest("hex");
  return source.slice(0, end) === "// aesel-native sha256 " + hash;
}

function replace(file, text) {
  const tmp = file + "." + randomUUID() + ".tmp";
  try {
    writeFileSync(tmp, text, { flag: "wx" });
    renameSync(tmp, file);
  } finally {
    rmSync(tmp, { force: true });
  }
}

export function isNativeHost(root = "/") {
  return ["ac-native", "pieces", "mnt/booted-version"].every((p) =>
    existsSync(join(root, p)),
  );
}

export function syncNativePieces(root = "/", assets = bundle) {
  if (!isNativeHost(root) || !existsSync(assets)) return;
  const keep = join(root, "mnt/pieces");
  mkdirSync(keep, { recursive: true });
  const writes = [];
  for (const name of names) {
    const file = name + ".mjs";
    const source = readFileSync(join(assets, file), "utf8");
    if (!owns(source)) throw Error("Invalid native bundle for " + name);
    const persistent = join(keep, file);
    const alreadyKept = existsSync(persistent);
    for (const dest of [persistent, join(root, "pieces", file)]) {
      const current = existsSync(dest) ? readFileSync(dest, "utf8") : null;
      if (current === source) continue;
      if (
        (dest === persistent || alreadyKept) &&
        current !== null &&
        !owns(current)
      )
        throw Error("Local edits in " + dest + " need review.");
      writes.push([dest, source]);
    }
  }
  for (const [dest, source] of writes) replace(dest, source);
}

export function openNative(target = "aesel", root = "/", assets = bundle) {
  if (!["aesel", "room", "3d", "gun", "enemy"].includes(target))
    throw Error("Use aesel, room, 3d, gun or enemy.");
  if (!isNativeHost(root))
    throw Error(
      "Open this command on the AC OS machine connected to the display.",
    );
  syncNativePieces(root, assets);
  const piece = (target === "room" || target === "3d") ? "rax" : "aesel";
  if (!existsSync(join(root, "pieces", piece + ".mjs")))
    throw Error(
      "This AC OS image needs a shell release with native Rax support.",
    );
  if (target === "gun" || target === "enemy") {
    const say = join(root, "tmp/aesel-say");
    if (existsSync(say)) throw Error("Native Aesel has a pending command.");
    replace(say, "/rax " + target);
  }
  if (piece === "rax") replace(join(root, "tmp/rax-view"), target);
  replace(join(root, "tmp/ac-jump"), piece);
}
