// One small, replaceable watermark per saved Claude thread. A missing or
// damaged file is an unknown baseline. Never block a turn on the cache.
import { createHash, randomUUID } from "node:crypto";
import { mkdirSync, readFileSync, renameSync, rmSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { cacheDir } from "./paths.mjs";
import { usageCounts } from "./usage-receipt.mjs";

function counters({costUSD, models}) {
  const rows = Object.entries(models || {}).filter(([name])=>/^[\w./:\[\]-]{1,160}$/.test(name));
  return { costUSD:usageCounts({costUSD}).costUSD,
    models:Object.fromEntries(rows.map(([name,row])=>[name,usageCounts(row)])) };
}

export function usageBaseline({ root = join(cacheDir(), "usage"), owner = "" } = {}) {
  const file = id => join(root, createHash("sha256").update(JSON.stringify(["anthropic", owner, id])).digest("hex"));
  return {
    read(threadId) {
      try { return { ...counters(JSON.parse(readFileSync(file(threadId), "utf8"))), threadId }; }
      catch { return null; }
    },
    save(baseline) {
      if (!baseline?.threadId) return;
      const path = file(baseline.threadId);
      const temp = path + "." + randomUUID();
      try {
        mkdirSync(root, {recursive:true,mode:0o700});
        writeFileSync(temp, JSON.stringify(counters(baseline)), {mode:0o600,flag:"wx"});
        renameSync(temp, path);
      } catch { try { rmSync(temp,{force:true}); } catch {} }
    },
  };
}
