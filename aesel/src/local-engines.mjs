// The engines already on this computer: the ones Aesel can run with no
// Aesthetic.Computer account, because the person's own sign-in or key pays.
//
// Only presence is checked. A CLI is found on PATH and its sign-in by the file
// or keychain entry it keeps; a key by its variable's name or the file that
// holds it. Nothing here reads a secret into Aesel or sends one anywhere (the
// keychain query asks whether the entry exists, without -w, so the secret is
// never printed).
import { execFile } from "node:child_process";
import { accessSync, constants, existsSync } from "node:fs";
import { homedir } from "node:os";
import { delimiter, join } from "node:path";
import { openAIKey, openRouterKey } from "./open-key.mjs";

// What the door calls each one.
import { LOCAL_IDS, LOCAL_SERVERS, localModels } from './local-models.mjs';

export const ENGINE_NAMES = { claude: "Claude", codex: "Codex", open: "OpenRouter", openai: "OpenAI" };

export function onPath(command, { env = process.env } = {}) {
  for (const directory of String(env.PATH || "").split(delimiter)) {
    if (!directory) continue;
    try { accessSync(join(directory, command), constants.X_OK); return true; } catch {}
  }
  return false;
}

// Whether the macOS keychain holds an entry by this service name.
function keychainHas(service) {
  return new Promise(resolve => execFile("security", ["find-generic-password", "-s", service], { timeout: 2000 }, error => resolve(!error)));
}

// [{id, name, how}] for each engine that can run here now, in the order the
// door offers them. `how` says what pays: a sign-in or a key.
export async function findEngines({ env = process.env, home = homedir(), platform = process.platform, keychain = keychainHas, fetch = globalThis.fetch } = {}) {
  const found = [];
  if (onPath("claude", { env })) {
    const signedIn = Boolean(env.ANTHROPIC_API_KEY || env.ANTHROPIC_AUTH_TOKEN)
      || existsSync(join(home, ".claude", ".credentials.json"))
      || (platform === "darwin" && await keychain("Claude Code-credentials"));
    if (signedIn) found.push({ id: "claude", name: ENGINE_NAMES.claude, how: "signed in here" });
  }
  if (onPath("codex", { env }) && existsSync(join(env.CODEX_HOME || join(home, ".codex"), "auth.json"))) {
    found.push({ id: "codex", name: ENGINE_NAMES.codex, how: "signed in here" });
  }
  if (openRouterKey({ env, home })) found.push({ id: "open", name: ENGINE_NAMES.open, how: "key found" });
  if (openAIKey({ env, home })) found.push({ id: "openai", name: ENGINE_NAMES.openai, how: "key found" });
  // A model server running on this computer with a model loaded: free, and private.
  const running = await Promise.all(LOCAL_IDS.map((id) => localModels(id, { env, fetch, timeout: 300 }).then((models) => models.length ? id : "", () => "")));
  for (const id of running.filter(Boolean)) found.push({ id, name: LOCAL_SERVERS[id].name, how: "running here", pays: "free, on this computer" });
  return found;
}
