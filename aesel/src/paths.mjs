// Where Aesel keeps things, in one place.
//
// Settings live in ~/.config/aesel, history and transcripts in
// ~/.local/share/aesel, caches in ~/.cache/aesel, and a workspace's own state
// in `.aesel/` beside the project.
import "./env.mjs";
import { homedir } from "node:os";
import { join } from "node:path";

const envOf = (options) => options.env || process.env;
const homeOf = (options) => options.home || envOf(options).HOME || homedir();

export function configDir(options = {}) {
  const env = envOf(options);
  if (env.AESEL_CONFIG_DIR) return env.AESEL_CONFIG_DIR;
  return join(homeOf(options), ".config", "aesel");
}

export const dataDir = (options = {}) => join(homeOf(options), ".local", "share", "aesel");
const data = (name) => (options = {}) => join(dataDir(options), name);

// Saved piece revisions (revisions.mjs).
export function historyDir(options = {}) {
  return envOf(options).AESEL_HISTORY_DIR || data("history")(options);
}

// The local session log history-cli reads back (transcript.mjs).
export function transcriptsDir(options = {}) {
  return envOf(options).AESEL_TRANSCRIPTS || join(dataDir(options), "transcripts");
}

// Shareable .aesel transcripts (transcript-journal.mjs), apart from the
// session log above.
export const journalDir = data("journal");

// Toolchains fetched on demand, e.g. GBDK for Game Boy builds.
export const toolchainsDir = data("toolchains");

export function cacheDir(options = {}) {
  const root = envOf(options).XDG_CACHE_HOME || join(homeOf(options), ".cache");
  return join(root, "aesel");
}

export const workspaceDir = (cwd) => join(cwd, ".aesel");
export const mediaDir = (cwd) => join(cwd, ".aesel-media");
// The same two as names relative to cwd, for code that joins them itself.
export const workspaceName = () => ".aesel";
export const mediaName = () => ".aesel-media";
