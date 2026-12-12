import { existsSync, readdirSync } from "node:fs";
import { homedir } from "node:os";
import { dirname, join } from "node:path";
import { harnessText } from "./harness-text.mjs";

const isSource = (dir) => existsSync(join(dir, "src/tui.mjs")) && existsSync(join(dir, "test/render.test.mjs"));

// The repository `ac-deploy` releases from, when this machine has one. A
// session opened in the home folder is in no repository, and without this it
// spent its first rounds finding where Aesel's source lives, or edited the
// installed copy, which the next update replaces.
export function deployCheckout(home = process.env.HOME || homedir()) {
  const base = join(home, ".local", "share", "ac-deploy");
  let names = [];
  try { names = readdirSync(base).sort(); } catch { return ""; }
  for (const name of names) {
    const root = join(base, name);
    if (existsSync(join(root, ".git")) && isSource(join(root, "aesel"))) return root;
  }
  return "";
}

// Stop at the workspace's enclosing repository, including a linked worktree.
export function selfEditInstructions(cwd, runtime, { home, maintainer = false } = {}) {
  for (let dir = cwd; ; dir = dirname(dir)) {
    if (existsSync(join(dir, ".git"))) {
      const source = join(dir, "aesel");
      if (isSource(source)) return harnessText("pro-self-edit", { source, runtime });
      break;
    }
    if (dirname(dir) === dir) break;
  }
  const root = deployCheckout(home);
  if (root) return harnessText("pro-self-edit-checkout", { source: join(root, "aesel"), root, runtime });
  // No source anywhere on this machine: the maintainer can still release what
  // Aesel changes about itself, straight from the install (deploy-self.mjs).
  return maintainer && existsSync(join(runtime, "install.json")) ? harnessText("pro-self-edit-install", { runtime }) : "";
}
