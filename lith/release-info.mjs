import fs from "node:fs";
import path from "node:path";
import { execFile } from "node:child_process";
import { promisify } from "node:util";

const exec = promisify(execFile);
let lastCommit, lookup;

// Read the exact served revision even when the remote has already moved on.
export function commitInfo(root, revision) {
  if (!root || !/^[a-f0-9]{7,40}$/.test(revision)) return null;
  if (revision !== lastCommit) {
    lastCommit = revision;
    lookup = exec("git", ["-C", root, "show", "-s", "--format=%h%x00%cI%x00%an%x00%s", revision],
      { timeout: 3000 }).then(({ stdout }) => {
      const [hash, date, author, message] = stdout.trimEnd().split("\0");
      return { hash: hash.slice(0, 7), date, author, message };
    }).catch(() => null);
  }
  return lookup;
}

// Empty notices come from older deployers. Each concurrent deploy owns its file.
let stageSince = 0;
let checkedAt = 0, phase = 0;
export function deployPhase() {
  const now = Date.now();
  if (now - checkedAt < 1000) return phase;
  checkedAt = now;
  phase = 0;
  stageSince = 0;
  try {
    const dir = "/run/ac-deploy";
    for (const name of fs.readdirSync(dir).sort()) {
      if (!/^notice\.[a-zA-Z0-9]+$/.test(name)) continue;
      const file = path.join(dir, name);
      const modified = fs.statSync(file, { throwIfNoEntry: false })?.mtimeMs;
      if (!modified || now - modified >= 900000) continue;
      let stage = 1;
      try {
        const value = fs.readFileSync(file, "utf8").trim();
        if (/^[1-5]$/.test(value)) stage = Number(value);
      } catch { /* Older notices can be readable only by the deploy user. */ }
      if (!phase || stage < phase) {
        phase = stage;
        stageSince = modified;
      }
    }
  } catch { /* No deployment directory on development machines. */ }
  return phase;
}

export function deployStageAge() {
  deployPhase();
  return stageSince ? Math.max(0, Date.now() - stageSince) : null;
}
