// tex-engine.mjs — the shell command that builds one paper.
//
// xelatex + bibtex when TeX Live is installed. Without it, Tectonic: the one
// binary Aesel carries (aesel/src/media/tectonic.mjs), from PATH or from
// Aesel's toolchains folder. Tectonic runs XeTeX, BibTeX and the reruns
// itself and keeps the .log beside the PDF, so the log checks still work.
import { execSync } from "child_process";
import { existsSync } from "fs";
import { homedir } from "os";
import { join } from "path";

const has = (name) => {
  try { return execSync(`command -v ${name}`, { encoding: "utf8", stdio: ["ignore", "pipe", "ignore"] }).trim() || null; }
  catch { return null; }
};

export function tectonicPath() {
  const carried = join(homedir(), ".local/share/aesel/toolchains/tectonic-0.17.0/tectonic");
  return has("tectonic") || (existsSync(carried) ? carried : null);
}

// `cd <dir> && …` building <tex>.tex into <tex>.pdf beside it.
export function texBuildCommand(paperDir, tex) {
  if (has("xelatex")) {
    const x = `xelatex -interaction=nonstopmode "${tex}.tex"`;
    return `cd "${paperDir}" && ${x}; bibtex "${tex}" 2>/dev/null; ${x}; ${x}`;
  }
  const tectonic = tectonicPath();
  if (tectonic) return `cd "${paperDir}" && "${tectonic}" -X compile --keep-logs "${tex}.tex"`;
  throw new Error("No TeX engine: install TeX Live (xelatex) or run `node aesel/src/media/tectonic.mjs` to fetch Tectonic.");
}
