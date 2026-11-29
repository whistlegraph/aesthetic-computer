// elevenlabs-key.mjs — one ElevenLabs key loader for every pop script.
//
// Two accounts:
//   ac     (default) — AC's own key: vault lith/.env, then .devcontainer envs.
//   fuser            — the Fuser client key: vault fuser/elevenlabs.env.
//
// Pick one with ELEVENLABS_ACCOUNT=fuser (or ac). An explicit
// ELEVENLABS_API_KEY in the environment always wins.
//
//   ELEVENLABS_ACCOUNT=fuser node pop/bin/sfx-local.mjs ...

import { readFileSync, existsSync } from "node:fs";
import { join, resolve, dirname } from "node:path";
import { fileURLToPath } from "node:url";

const ROOT = resolve(dirname(fileURLToPath(import.meta.url)), "../..");
const VAULT = process.env.AC_VAULT || join(ROOT, "aesthetic-computer-vault");

export const ACCOUNTS = {
  ac: [join(VAULT, "lith/.env"), join(VAULT, ".devcontainer/envs/devcontainer.env")],
  fuser: [join(VAULT, "fuser/elevenlabs.env")],
};

export function elevenLabsAccount() {
  return (process.env.ELEVENLABS_ACCOUNT || "ac").toLowerCase();
}

export function elevenLabsKey(account = elevenLabsAccount()) {
  if (process.env.ELEVENLABS_API_KEY) return process.env.ELEVENLABS_API_KEY;
  const files = ACCOUNTS[account];
  if (!files) throw new Error(`unknown ELEVENLABS_ACCOUNT "${account}" (use ${Object.keys(ACCOUNTS).join(" or ")})`);
  for (const path of files) {
    if (!existsSync(path)) continue;
    const m = readFileSync(path, "utf8").match(/^ELEVENLABS_API_KEY=(.*)$/m);
    if (m) return m[1].trim().replace(/^['"]|['"]$/g, "");
  }
  throw new Error(`no ElevenLabs key for account "${account}" (looked in ${files.join(", ")})`);
}
