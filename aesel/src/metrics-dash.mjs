import { execFileSync } from "node:child_process";
import { mkdirSync, readFileSync, renameSync, rmSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { parseArgs } from "node:util";
import { configDir, cacheDir } from "./paths.mjs";
import { weekSnapshot } from "./metrics-cli.mjs";
import { metricsHTML } from "./metrics-view.mjs";
import { previewCommand } from "./open-preview.mjs";

function scheduledHost() {
  try { return readFileSync(join(configDir(),"dash-host"),"utf8").trim(); }
  catch (error) { if (error.code !== "ENOENT") throw error; }
}

function readReport(file) {
  if (file) return JSON.parse(readFileSync(file,"utf8"));
  const host = scheduledHost();
  if (!host) return weekSnapshot();
  if (!/^[a-zA-Z0-9][a-zA-Z0-9@._-]*$/.test(host)) throw Error("Invalid dash-host SSH destination");
  return JSON.parse(execFileSync("ssh",["-o","BatchMode=yes","-o","ConnectTimeout=6","--",host,
    "cat ~/.local/share/aesel/metrics/latest.json"],{encoding:"utf8",timeout:15000,maxBuffer:2**20}));
}

try {
  const {values} = parseArgs({options:{snapshot:{type:"string"},json:{type:"boolean"}}});
  const report = readReport(values.snapshot);
  const content = metricsHTML(report);
  if (values.json) console.log(JSON.stringify(report));
  else {
    const dir = join(cacheDir(),"dash");
    mkdirSync(dir,{recursive:true,mode:0o700});
    const page = join(dir,"metrics.html");
    const temp = join(dir,`metrics-${process.pid}.tmp`);
    try {
      writeFileSync(temp,`<!doctype html><html lang="en"><meta charset="utf-8">
<meta name="viewport" content="width=device-width,initial-scale=1">
<meta http-equiv="Content-Security-Policy" content="default-src 'none'; style-src 'unsafe-inline'">
<title>Aesel dash · Harness metrics</title><style>
:root{color-scheme:light dark;font:16px/1.5 system-ui}body{max-width:68rem;margin:2rem auto;padding:0 1rem}
h1,h3{line-height:1.2}.wide-table{overflow:auto}table{border-collapse:collapse;width:100%;font-variant-numeric:tabular-nums}
td,th{text-align:left;padding:.45em .65em;border-bottom:1px solid GrayText}th{white-space:nowrap}
</style><main><h1>Aesel dash · Harness metrics</h1>${content}</main></html>`,{mode:0o600,flag:"wx"});
      renameSync(temp,page);
    } finally { rmSync(temp,{force:true}); }
    console.log(page);
    execFileSync(...previewCommand(page),{stdio:"ignore"});
  }
} catch (error) {
  console.error("Aesel dash: " + error.message);
  process.exitCode = 1;
}
