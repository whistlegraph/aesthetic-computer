// Run hourly on the scheduler. The SSH alias identifies a single opted-in seat.
// Keep the latest successful rolling week and one observation per UTC date.
import {execFileSync} from "node:child_process";
import {mkdirSync, readFileSync, renameSync, rmSync, writeFileSync} from "node:fs";
import {homedir} from "node:os";
import {join} from "node:path";
import {fileURLToPath} from "node:url";
import {parseArgs} from "node:util";

export function archive(raw,dir,now=Date.now()) {
  const report = JSON.parse(raw);
  const until = Date.parse(report.window?.until), age = now-until;
  if (report.schema !== 1 || !Number.isSafeInteger(report.totals?.turns) ||
      !Number.isSafeInteger(report.coverage?.sessionsWithTurns) || !Array.isArray(report.byTool) ||
      until-Date.parse(report.window?.from) !== 7*86400000 || age < -300000 || age > 2*3600000) {
    throw Error("Invalid or stale seven-day metrics snapshot");
  }
  mkdirSync(dir,{recursive:true,mode:0o700});
  const latest = join(dir,"latest.json");
  let last;
  try { last = JSON.parse(readFileSync(latest,"utf8")); }
  catch (error) { if (error.code !== "ENOENT") throw error; }
  if (last && Date.parse(last.window.until) > until) throw Error("Snapshot would move backwards");
  const temp = join(dir,`.metrics-${process.pid}.tmp`);
  try {
    for (const path of [join(dir,new Date(until).toISOString().slice(0,10)+".json"),latest]) {
      writeFileSync(temp,raw,{mode:0o600,flag:"wx"});
      renameSync(temp,path);
    }
  } finally { rmSync(temp,{force:true}); }
  return report;
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  const dir = join(homedir(),".local","share","aesel","metrics");
  const {values} = parseArgs({options:{source:{type:"string"},inbox:{type:"string"},hosted:{type:"boolean"}}});
  if (Object.keys(values).length !== 1) throw Error("Specify --source SSH_ALIAS, --inbox FILE or --hosted");
  if (values.source && !/^[a-zA-Z0-9][a-zA-Z0-9._-]*$/.test(values.source)) throw Error("Invalid SSH alias");
  let raw;
  if (values.hosted) {
    const {linkedSession} = await import("./publish-dash-metrics.mjs");
    const {USER_AGENT, AUTH_DOMAIN} = await import("../src/ac-session.mjs");
    const {createHash} = await import("node:crypto");
    const {session,destination} = linkedSession();
    const token = await session.token();
    const headers = {Authorization:"Bearer "+token,"User-Agent":USER_AGENT};
    // Pin this exact token before archiving, including during an account switch.
    const user = await fetch("https://"+AUTH_DOMAIN+"/userinfo",{headers,redirect:"error",signal:AbortSignal.timeout(12000)});
    if (!user.ok || createHash("sha256").update((await user.json()).sub).digest("hex") !== destination)
      throw Error("Account changed before archive read");
    const response = await fetch("https://aesthetic.computer/api/aesel-harness-metrics",{
      headers,redirect:"error",signal:AbortSignal.timeout(30000)});
    if (!response.ok) throw Error("Dash read failed (HTTP "+response.status+")");
    raw = JSON.stringify((await response.json()).report);
  } else {
    raw = values.inbox ? readFileSync(values.inbox,"utf8") : execFileSync("ssh",
      ["-o","BatchMode=yes","-o","StrictHostKeyChecking=yes","-o","ConnectTimeout=10","--",values.source,
        "~/.local/bin/ac metrics --snapshot"],{encoding:"utf8",timeout:90000,maxBuffer:2**20});
  }
  const report = archive(raw,dir);
  console.log(report.window.until + " · " + report.totals.turns + " turns");
}
