// One opted-in seat watches its own append-only transcript files. Coalesce
// bursts so model streaming never causes an upload per token or filesystem event.
import {watch, existsSync} from "node:fs";
import {join} from "node:path";
import {setTimeout as delay} from "node:timers/promises";
import {petName,creatureSeed} from "../../fedac/native/lib/aesel-bridge.mjs";
import {dashboardReport} from "../src/dashboard-report.mjs";
import {weekSnapshot} from "../src/metrics-cli.mjs";
import {configDir,transcriptsDir} from "../src/paths.mjs";
import {linkedSession,publish} from "./publish-dash-metrics.mjs";

const root = transcriptsDir(), flag = join(configDir(),"tool-metrics.enabled");
let dirty = true, lastSent = 0, retry = 0, lastMeasurements;
const watcher = watch(root,{recursive:true},(_event,file) => {
  if (!file || /(?:^|[/\\])(?:meta\.json|events\.jsonl)$/.test(file) || !file.includes(".")) dirty = true;
});
watcher.on("error",error=>{console.error(error.message);process.exit(1);});
for (;;) {
  if (existsSync(flag) && (dirty || Date.now()-lastSent >= 60000)) {
    dirty = false;
    try {
      const link = linkedSession(), handle = link.session.handle;
      if (!handle) throw Error("A linked handle is required");
      const report = dashboardReport(weekSnapshot(Date.now(),root,{
        handleFilter:handle, threadName:id=>petName(creatureSeed(id)),
      }));
      const {window, ...measurements} = report;
      const fingerprint = JSON.stringify(measurements);
      if (fingerprint !== lastMeasurements || Date.now()-lastSent >= 60000) {
        await publish(report,link);
        lastMeasurements = fingerprint;
        lastSent = Date.now();
      }
      retry = 0;
    } catch (error) {
      console.error(error.message);
      dirty = true;
      retry = Math.min(60_000,Math.max(3000,retry*2));
    }
  }
  await delay(retry || 2000);
}
