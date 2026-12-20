// Shared by the packaged command and the account dash. Treat imported JSON as untrusted.
const escape = value => String(value).replace(/[&<>"']/g, c => ({
  "&":"&amp;", "<":"&lt;", ">":"&gt;", '"':"&quot;", "'":"&#39;",
})[c]);
const count = n => Number.isFinite(n) && n >= 0 ? n.toLocaleString("en-US") : "—";
const ms = n => Number.isFinite(n) && n >= 0 ? (n < 1000 ? count(n) + " ms" : (n / 1000).toFixed(2) + " s") : "—";
const ratio = (n, total) => total ? count(n) + "/" + count(total) : "—";
const row = cells => "<tr>" + cells.map(v => "<td>" + escape(v) + "</td>").join("") + "</tr>";
function table(headers, rows) {
  return '<div class="wide-table"><table><thead><tr>' +
    headers.map(h => "<th scope=col>" + escape(h) + "</th>").join("") +
    "</tr></thead><tbody>" + rows.map(row).join("") + "</tbody></table></div>";
}

export function metricsHTML(report) {
  if (report?.schema !== 1 || !report.totals?.submitToFinish || !report.coverage ||
      !Array.isArray(report.byTool)) throw Error("Choose an Aesel metrics JSON report.");
  const {totals: t, coverage: c, byTool} = report;
  const until = Date.parse(report.window?.until), from = Date.parse(report.window?.from);
  const period = Number.isFinite(until) && Number.isFinite(from)
    ? new Date(from).toISOString().slice(0, 16).replace("T"," ") + " through " + new Date(until).toISOString().slice(0, 16).replace("T"," ") + " UTC"
    : "Collection period unavailable";
  const summary = [
    ["Turns", count(t.turns), count(c.sessionsWithTurns) + " sessions"],
    ["Observed tokens", t.turnsWithTokens ? count(t.tokens) : "—", ratio(t.turnsWithTokens,t.turns) + " turns"],
    ...(Number.isFinite(t.lastInput) ? [["Last measured input",count(t.lastInput),"One complete request, including cache"]] : []),
    ...(Number.isFinite(t.input) ? [["Fresh / cache read / cache write", [t.input, t.cacheRead, t.cacheWrite].map(count).join(" / "), "Recorded input tokens"]] : []),
    ...(Number.isFinite(t.output) ? [["Output", count(t.output), Number.isFinite(t.reasoningTokens) ? count(t.reasoningTokens) + " reported reasoning tokens included" : "Recorded output tokens"]] : []),
    ["Reported cost", t.turnsWithUSD ? "$" + Number(t.reportedUSD).toFixed(5) : "—",
      ratio(t.turnsWithUSD,t.turns) + " turns · " + count(c.turnsWithPartialUSD) + " partially priced"],
    ...(c.claudeTurnsAdjusted || c.claudeTurnsUnpriced ? [["Older Claude estimates", count(c.claudeTurnsAdjusted) + " reconstructed", count(c.claudeTurnsUnpriced) + " without a reliable baseline"]] : []),
    ...(c.unpricedResumes ? [["Resumed turns", count(c.unpricedResumes) + " unpriced", "Missing or stale baseline"]] : []),
    ...(c.remainderTokens ? [["Outside streamed responses", count(c.remainderTokens) + " tokens", "Included in total"]] : []),
    ["Submit to finish · p50 / p95", ms(t.submitToFinish.p50Ms) + " / " + ms(t.submitToFinish.p95Ms),
      ratio(t.submitToFinish.samples,t.turns) + " turns"],
  ];
  const origins = {aesel:"Aesel built-in", packed:"Packaged", host:"System", extension:"Extension", unresolved:"Unresolved", unknown:"Unknown"};
  const callsBySource = new Map();
  for (const r of byTool) callsBySource.set(r.origin,(callsBySource.get(r.origin) || 0) + r.calls);
  const sourceTotals = ["aesel","packed","host","extension","unresolved","unknown"]
    .filter(origin => ["aesel","packed","host","unknown"].includes(origin) || callsBySource.has(origin))
    .map(origin => origins[origin] + " " + count(callsBySource.get(origin) || 0)).join(" · ");
  const commands = Object.entries(report.leadingCommands || {}).sort((a,b) => b[1]-a[1])
    .map(([name,n]) => escape(name) + " × " + count(n)).join(" · ");
  const versions = Object.entries(report.byVersion || {}).sort((a,b) => b[1].turns-a[1].turns);
  const releases = versions.length ? "<h3>Harness versions</h3>" + table(
    ["Version","Turns","Completed","Tokens / measured turn","Priced turns","p50 end to end","Timed turns"],
    versions.map(([version,v]) => [version,count(v.turns),ratio(v.completed,v.turns),
      v.turnsWithTokens ? count(Math.round(v.tokens/v.turnsWithTokens)) : "—", ratio(v.turnsWithUSD,v.turns),
      ms(v.submitToFinish.p50Ms),count(v.submitToFinish.samples)])) : "";
  const recent = report.threads?.length ? "<h3>Threads</h3>" + table(
    ["Thread","Latest turn","Last event (UTC)","Turns","Tool calls","Observed tokens","Reported cost"],
    report.threads.map(t => [t.name, t.status === "open" ? "Open" : t.status,
      new Date(t.lastAt).toISOString().slice(5,19).replace("T"," "), count(t.turns), count(t.tools),
      t.turnsWithTokens ? count(t.tokens) : "—", t.turnsWithUSD ? "$"+Number(t.reportedUSD).toFixed(5) : "—"])) +
    (c.sessionsWithTurns > report.threads.length ? "<p>Showing the 100 most recently active threads.</p>" : "") : "";
  return "<p>" + period + "</p>" + table(["Metric","Observed","Coverage"],summary) + recent +
    "<h3>Tool use</h3><p>" + sourceTotals + "</p><p>" + count(c.detailedToolCalls) + " detailed calls · " +
    count(c.legacyToolCalls) + " older calls without origin · " + count(c.privateSkipped) + " private sessions skipped</p>" +
    (byTool.length ? table(["Tool","Source","Calls","p50","p95","Timed","Failed / known","Repeated / known","Result bytes"],
      byTool.map(r => [r.tool, Object.hasOwn(origins,r.origin) ? origins[r.origin] : "Unknown", count(r.calls),
        ms(r.duration.p50Ms), ms(r.duration.p95Ms), count(r.duration.samples), ratio(r.failed,r.knownOutcomes),
        ratio(r.repeats,r.repeatSamples), r.byteSamples ? count(r.bytes) : "—"])) : "<p>No tool calls in this period.</p>") +
    (commands ? "<h3>Leading shell commands</h3><p>" + commands + "</p><p>Shell counts use the leading command as written. A Bash receipt identifies the shell executable.</p>" : "") + releases;
}
