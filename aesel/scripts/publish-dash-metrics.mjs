// Publish only when explicitly linked to the same signed-in account. The API
// also checks the binding against the subject verified from the bearer token.
import {createHash} from "node:crypto";
import {readFileSync} from "node:fs";
import {homedir} from "node:os";
import {join} from "node:path";
import {ACSession, USER_AGENT} from "../src/ac-session.mjs";
import {fileURLToPath} from "node:url";
import {dashboardReport} from "../src/dashboard-report.mjs";
export function linkedSession() {
  const destination = readFileSync(join(homedir(),".config","aesel","dash-owner.sha256"),"utf8").trim();
  const session = new ACSession();
  if (!/^[a-f0-9]{64}$/.test(destination) ||
      createHash("sha256").update(session.read()?.user?.sub || "").digest("hex") !== destination)
    throw Error("Sign in with the account linked to the dash collector");
  return {session,destination};
}

export async function publish(report, {session,destination}) {
  const token = await session.token();
  const response = await fetch("https://aesthetic.computer/api/aesel-harness-metrics",{
    method:"POST",redirect:"error",signal:AbortSignal.timeout(30000),
    headers:{Authorization:"Bearer "+token,"Content-Type":"application/json","User-Agent":USER_AGENT},
    body:JSON.stringify({destination,report:dashboardReport(report)}),
  });
  if (!response.ok) throw Error("Dash upload failed (HTTP " + response.status + ")");
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  const link = linkedSession();
  const report = JSON.parse(readFileSync(join(homedir(),".local/share/aesel/metrics/latest.json"),"utf8"));
  await publish(report,link);
  console.log("Shared harness metrics through " + report.window.until);
}
