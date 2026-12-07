import { existsSync } from "node:fs";
import { dirname, join } from "node:path";
import { harnessText } from "./harness-text.mjs";

// Stop at the workspace's enclosing repository, including a linked worktree.
export function selfEditInstructions(cwd, runtime) {
  for (let dir = cwd; ; dir = dirname(dir)) {
    if (existsSync(join(dir, ".git"))) {
      const source = join(dir, "aesel");
      if (!existsSync(join(source, "src/tui.mjs")) || !existsSync(join(source, "test/render.test.mjs"))) return "";
      return harnessText("pro-self-edit", { source, runtime });
    }
    if (dirname(dir) === dir) return "";
  }
}
