// Fold a sweep's results.json into the small file `list` reads:
//   node summarize.mjs out/results.json > tested-pieces.json
// A load passes when the boot finished, no script error was thrown, the page
// drew more than two colours, and the address still names the piece.
import { readFileSync } from "node:fs";
const results = JSON.parse(readFileSync(process.argv[2], "utf8"));
const when = process.argv[3] || new Date().toISOString().slice(0, 10);
const profiles = [...new Set(results.map((r) => r.profile))];
const stayed = (r) => {
  const path = decodeURIComponent((r.url || "").split("?")[0]).replace(/^\/+|\/+$/g, "");
  return path === r.piece || path.startsWith(r.piece + "~") || path.startsWith(r.piece + ":");
};
const pass = (r) => !r.crash && r.completed && !r.pageErrors?.length && r.colours > 2 && stayed(r);
const pieces = {};
for (const r of results) {
  const row = (pieces[r.piece] ||= [0, 0]);
  row[1]++;
  if (pass(r)) row[0]++;
}
const sorted = Object.fromEntries(Object.entries(pieces).sort(([a], [b]) => a.localeCompare(b)));
console.log(JSON.stringify({ when, profiles, note: "loads that passed, loads tried; a pass is a finished boot that drew, not a tested feature", pieces: sorted }, null, 1));
