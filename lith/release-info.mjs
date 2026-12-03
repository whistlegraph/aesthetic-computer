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
let checkedAt = 0, phase = 0, subject = "";
export function deployPhase() {
  const now = Date.now();
  if (now - checkedAt < 1000) return phase;
  checkedAt = now;
  phase = 0;
  stageSince = 0;
  subject = "";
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
        try { subject = fs.readFileSync(file + ".subject", "utf8").trim().slice(0, 150); }
        catch { subject = ""; }
      }
    }
  } catch { /* No deployment directory on development machines. */ }
  return phase;
}

export function upcomingSubject() {
  deployPhase();
  return subject;
}

// ⏱️ How long recent deploys took, stage by stage (deploy.fish appends one line per deploy).
const HISTORY = "/var/lib/ac-deploy/history.jsonl";
let historyAt = 0, history = [];
export function deployHistory() {
  const now = Date.now();
  if (now - historyAt < 10000) return history;
  historyAt = now;
  try {
    history = fs.readFileSync(HISTORY, "utf8").trim().split("\n").slice(-8).flatMap((line) => {
      try {
        const d = JSON.parse(line);
        return Array.isArray(d.stages) && Number.isFinite(d.total)
          ? [{ at: d.at, commit: String(d.commit || "").slice(0, 7), stages: d.stages.slice(0, 5).map(Number), total: d.total }] : [];
      } catch { return []; }
    });
  } catch { history = []; }
  return history;
}

export function deployStageAge() {
  deployPhase();
  return stageSince ? Math.max(0, Date.now() - stageSince) : null;
}
