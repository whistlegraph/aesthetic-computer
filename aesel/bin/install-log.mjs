#!/usr/bin/env node
// install-log.mjs — what the Aesel installer reported, newest run first: the
// installs counterpart to AC's boot logs. One run is one `curl … | sh`; its
// steps read start → node → download → unpack → links → done, or end in ✗fail
// with the message the person saw.
//
//   node aesel/bin/install-log.mjs [--limit N] [--json]
//
// Admin only: it signs in with ~/.ac-token (shared/ac-token.mjs).

import { freshSession } from "../../shared/ac-token.mjs";

const args = process.argv.slice(2);
const at = args.indexOf("--limit");
const limit = at >= 0 ? Number(args[at + 1]) || 20 : 20;
const { access_token: token } = await freshSession();
const response = await fetch(`https://aesthetic.computer/api/aesel-install?limit=${limit}`, {
  headers: { Authorization: `Bearer ${token}` },
});
if (!response.ok) {
  console.error(`aesel-install: ${response.status} ${await response.text()}`);
  process.exit(1);
}
const { runs } = await response.json();
if (args.includes("--json")) {
  console.log(JSON.stringify(runs, null, 2));
  process.exit(0);
}
if (!runs.length) console.log("No installs reported in the last 35 days.");
for (const { run, steps } of runs) {
  const first = steps[0];
  const when = new Date(first.receivedAt).toISOString().slice(0, 16).replace("T", " ");
  const pick = (key) => steps.find((step) => step[key])?.[key] || "";
  const shape = [first.os, first.arch, first.shell, pick("node") && `node ${pick("node")}`, pick("shortcut") && `a ${pick("shortcut")}`, first.via]
    .filter(Boolean).join(" · ");
  const version = pick("version");
  const failed = steps.find((step) => !step.ok);
  const seconds = Math.round((steps.at(-1).at ?? 0) / 1000);
  console.log(`${when}  ${run.slice(0, 8)}  ${shape}${version ? `  v${version}` : ""}  ${seconds}s`);
  console.log(`    ${steps.map((step) => (step.ok ? "" : "✗") + step.step).join(" → ")}`);
  if (failed?.detail) console.log(`    ${failed.detail}`);
}
