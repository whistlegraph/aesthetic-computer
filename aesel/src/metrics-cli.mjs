// On-demand, local TUI metrics. Only fixed categories and numeric observations
// leave the transcript reader. Older sessions have fewer measurable fields.
import { accessSync, constants, mkdirSync, rmSync, statSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { configDir } from "./paths.mjs";
import { parseArgs } from "node:util";
import { fileURLToPath } from "node:url";
import { Transcript, defaultRoot } from "./transcript.mjs";
import { counterDelta } from "./claude-usage.mjs";
import { tokenBuckets, responseInput, usageKey } from "./usage-receipt.mjs";

const tools = new Set(("ac_surface ac_source read_tool_result bash search lookup_file read_file edit_file write_file aesel_settings ac_api ac_frame ac_preview ac_outline ac_symbol ac_references edit_piece write_piece read_piece artifact_create").split(" "));
const programs = new Set(("rg grep sed cat head tail ls find fd git jq node npm pnpm bun python python3 swift ffmpeg make ac").split(" "));
const engines = new Set(["ac","claude","codex","open","openai"]);
const origins = new Set(["aesel","packed","host","extension","unresolved"]);
const numeric = value => Number.isFinite(value) && value >= 0;
function tokenCount(receipt) {
  if (numeric(receipt.totalTokens)) return receipt.totalTokens;
  const fields = [receipt.input,receipt.output,receipt.cacheRead,receipt.cacheWrite].filter(numeric);
  return fields.length ? fields.reduce((sum,value) => sum+value,0) : null;
}
const bump = (object, key) => { object[key] = (object[key] || 0) + 1; };
const toolName = name => tools.has(name) ? name : "other";

// Recognize only the leading literal program (optionally after a simple cd).
// This describes submitted commands. Only tool_receipt attests to a launch.
function commandHint(input) {
  if (typeof input !== "string") return;
  const match = /^\s*(?:cd\s+(?:"[^"$\n]*"|'[^'\n]*'|[\w./~@-]+)\s*(?:&&|;)\s*)?([\w-]+)(?:\s|$)/.exec(input);
  return programs.has(match?.[1]) ? match[1] : null;
}

function bucket() {
  return { turns: 0, completed: 0, failed: 0, interrupted: 0, open: 0,
    input: null, cacheRead: null, cacheWrite: null, output: null, reasoningTokens: null, lastInput: null,
    tokens: 0, turnsWithTokens: 0, reportedUSD: 0, turnsWithUSD: 0, elapsed: [] };
}

function summarizeTimes(samples) {
  samples.sort((a,b) => a-b);
  const at = p => samples.length ? samples[Math.ceil(samples.length*p)-1] : null;
  return { samples: samples.length, p50Ms: at(.5), p95Ms: at(.95) };
}

function blankTurn(e, engine, submit) {
  return { id: e.id, start: e.ts, submit, engine: engines.has(e.engine) ? e.engine : engine, version: /^\d+\.\d+\.\d+(?:-[a-zA-Z0-9.-]+)?$/.test(e.version) ? e.version : "unknown", responses: new Map(), details: new Map(), calls: new Map() };
}

// Older Claude bridges stored the CLI's running total as the turn price.
// Reconstruct deltas before applying date and version filters. No writes to
// the transcript. An unidentified baseline cannot establish a turn price.
function normalizeClaudeHistory(turns, watermarks) {
  for (const t of turns) {
    if (t.engine !== "claude") continue;
    const rows = [...t.responses.values()];
    const thread = rows.find(r => r.threadId)?.threadId;
    const identified = thread && rows.every(r => r.provider === "anthropic" && r.threadId === thread);
    const index = Number(/^turn-(\d+)$/.exec(t.id)?.[1]);
    const previous = identified && watermarks.get(thread);
    const next = previous && t.launch === previous.launch && index === previous.index + 1;
    const resumed = previous && t.launch !== previous.launch && previous.at <= t.start;
    const cost = t.end?.costUSD;
    const scoped = t.end?.costScope === "turn";
    const reading = scoped ? t.end.counterUSD : cost;
    if (identified) watermarks.set(thread, {index, launch:t.launch, at:t.start, cost:numeric(reading) ? reading : null});
    if (scoped) continue;
    // A relaunched CLI may restore the same thread's total or reset it.
    // Missing turns within a launch leave an unknown baseline.
    const baseline = next ? previous.cost : resumed && numeric(previous.cost)
      ? (cost < previous.cost ? 0 : previous.cost) : index === 1 && !previous ? 0 : null;
    if (identified && t.end) t.end = {...t.end, tokens:null};
    if (!numeric(cost)) continue;
    const delta = identified ? counterDelta(cost, baseline) : null;
    t.legacyUSD = delta === null ? "unknown" : "adjusted";
    t.end = {...t.end, costUSD:delta};
  }
}

export function aggregate({ root = defaultRoot(), since = -Infinity, until = Infinity, engineFilter, versionFilter, includePrivate = false, threadName, handleFilter } = {}) {
  const all = bucket(), byEngine = {}, byVersion = {}, byTool = {}, shellHints = {}, byMix = {};
  const coverage = { sessionsScanned: 0, sessionsWithTurns: 0, privateSkipped: 0, responses: 0, pricedResponses: 0,
    cacheReadTokens: 0, cacheWriteTokens: 0, responsesWithCacheRead: 0, responsesWithCacheWrite: 0, incompleteResponses: 0,
    turnsWithPartialUSD: 0, legacyToolCalls: 0, detailedToolCalls: 0,
    claudeTurnsAdjusted: 0, claudeTurnsUnpriced: 0, unpricedResumes: 0, remainderTokens: 0 };
  const threads = [], countedResponses = new Set(), watermarks = new Map();
  const lastInputAt = new WeakMap();
  let thread;
  function addTool(name, origin, elapsed, bytes, outcome, repeated) {
    const key = origin + "/" + name;
    const row = byTool[key] ||= { tool:name, origin, calls:0, durations:[], bytes:0, byteSamples:0,
      failed:0, interrupted:0, knownOutcomes:0, repeats:0, repeatSamples:0 };
    row.calls++;
    if (thread) thread.tools++;
    if (numeric(elapsed)) row.durations.push(elapsed);
    if (numeric(bytes)) { row.bytes += bytes; row.byteSamples++; }
    if (["ok","failed","interrupted"].includes(outcome)) {
      row.knownOutcomes++; if (outcome !== "ok") row[outcome]++;
    }
    if (typeof repeated === "boolean") { row.repeatSamples++; if (repeated) row.repeats++; }
  }
  function finish(t) {
    if (!t || t.start < since || t.start >= until || (engineFilter && t.engine !== engineFilter) || (versionFilter && t.version !== versionFilter)) return false;
    const end = t.end || {}, totals = [all, byEngine[t.engine] ||= bucket(), byVersion[t.version] ||= bucket()];
    if (t.legacyUSD === "adjusted") coverage.claudeTurnsAdjusted++;
    if (t.legacyUSD === "unknown") coverage.claudeTurnsUnpriced++;
    if (end.counterScope === "unknown" && !numeric(end.costUSD)) coverage.unpricedResumes++;
    if (thread) totals.push(thread);
    const responses = [];
    let replayTokens = 0, replayUSD = 0;
    for (const receipt of t.responses.values()) {
      const id = receipt.providerResponseId || receipt.responseId || (receipt.provider === "codex" && receipt.roundId);
      if (id) {
        const key = JSON.stringify([receipt.provider, id]);
        if (countedResponses.has(key)) {
          replayTokens += tokenCount(receipt) || 0;
          replayUSD += numeric(receipt.costUSD) ? receipt.costUSD : 0;
          continue;
        }
        countedResponses.add(key);
      }
      responses.push(receipt);
    }
    const cost = responses.filter(r => numeric(r.costUSD));
    for (const r of responses) {
      if (r.scope === "turn-remainder") coverage.remainderTokens += tokenCount(r) || 0;
      const size=responseInput(r), at=r.observedAt ?? r.ts ?? t.start;
      if (numeric(size) && numeric(at)) for (const row of totals) {
        if (at < (lastInputAt.get(row) ?? 0)) continue;
        lastInputAt.set(row,at);
        row.lastInput=size;
      }
      for (const field of tokenBuckets) {
        if (numeric(r[field])) for (const row of totals) row[field] = (row[field] ?? 0) + r[field];
      }
    }
    const observedReasoning=responses.map(r=>r.reasoningTokens).filter(numeric);
    if (observedReasoning.length || (!replayTokens && numeric(end.reasoningTokens))) {
      const reasoning=Math.max(observedReasoning.reduce((sum,n)=>sum+n,0),
        !replayTokens && numeric(end.reasoningTokens) ? end.reasoningTokens : 0);
      for (const row of totals) row.reasoningTokens=(row.reasoningTokens ?? 0)+reasoning;
    }
    const tokenRows = responses.map(tokenCount).filter(numeric);
    const fromReceipts = tokenRows.length ? tokenRows.reduce((a,b) => a+b,0) : null;
    const tokens = numeric(end.tokens) ? Math.max(end.tokens-replayTokens, fromReceipts ?? 0) : fromReceipts;
    const usd = numeric(end.costUSD) ? Math.max(0,end.costUSD-replayUSD) : cost.length ? cost.reduce((n,r) => n+r.costUSD,0) : null;
    coverage.responses += responses.length; coverage.pricedResponses += cost.length;
    if (end.partiallyPriced || (cost.length && cost.length < responses.length)) coverage.turnsWithPartialUSD++;
    const mixes = new Map();
    for (const r of t.details.values()) {
      const name = toolName(r.tool), origin = origins.has(r.origin) ? r.origin : "unresolved";
      coverage.detailedToolCalls++;
      addTool(name, origin, r.elapsedMs, r.resultBytes, r.outcome, r.repeated);
      const group = mixes.get(r.roundId) || new Set();
      group.add(origin + "/" + name); mixes.set(r.roundId,group);
    }
    for (const [id,pair] of t.calls) {
      const hint = (!pair.start?.itemType || pair.start.itemType === "commandExecution") && !pair.start?.input?.includes?.(" · ") && commandHint(pair.start?.input);
      if (hint) bump(shellHints,hint);
      if (t.details.has(id) || (id.startsWith("tool-") && t.details.has(id.slice(5)))) continue;
      coverage.legacyToolCalls++;
      const legacyName = pair.start?.name || pair.end?.name;
      const type = pair.start?.itemType || pair.end?.itemType;
      const head = typeof pair.start?.input === "string" ? pair.start.input.split(/\s/,1)[0] : "";
      const known = ["Read","Grep","Glob","Edit","Write","Bash","apply_patch","exec_command",...tools].includes(head);
      const name = type === "commandExecution" ? "shell" : type === "mcpToolCall" ? "MCP tool" :
        legacyName === "change" ? "file change" : known ? head : "unclassified tool";
      const ms = pair.start && pair.end ? pair.end.ts-pair.start.ts : null;
      addTool(name,"unknown",ms,null,pair.end?.outcome,null);
    }
    for (const r of responses) {
      if (!r.complete) coverage.incompleteResponses++;
      if (numeric(r.cacheRead)) { coverage.cacheReadTokens+=r.cacheRead;coverage.responsesWithCacheRead++; }
      if (numeric(r.cacheWrite)) { coverage.cacheWriteTokens+=r.cacheWrite;coverage.responsesWithCacheWrite++; }
      const mix = mixes.get(r.roundId);
      const label = !mix?.size ? "no linked tool" : mix.size === 1 ? [...mix][0] : "mixed tools";
      const group = byMix[label] ||= { responses:0, pricedResponses:0, reportedUSD:0,
        tokenSamples:0, tokens:0, outputTokens:0, cacheReadTokens:0, cacheWriteTokens:0, elapsed:[] };
      if (numeric(tokenCount(r))) {
        group.tokenSamples++;
        group.tokens += tokenCount(r);
        if (numeric(r.output)) group.outputTokens += r.output;
        if (numeric(r.cacheRead)) group.cacheReadTokens += r.cacheRead;
        if (numeric(r.cacheWrite)) group.cacheWriteTokens += r.cacheWrite;
      }
      if (numeric(r.elapsedMs)) group.elapsed.push(r.elapsedMs);
      group.responses++;
      if (numeric(r.costUSD)) { group.pricedResponses++; group.reportedUSD += r.costUSD; }
    }
    if (thread) {
      thread.lastAt = t.end?.ts ?? t.lastAt ?? t.start;
      thread.status = ["completed","failed","interrupted"].includes(end.status) ? end.status : "open";
    }
    for (const row of totals) {
      row.turns++; const status = ["completed","failed","interrupted"].includes(end.status) ? end.status : "open";
      row[status]++;
      if (tokens !== null) { row.tokens += tokens; row.turnsWithTokens++; }
      if (usd !== null) { row.reportedUSD += usd; row.turnsWithUSD++; }
      if (t.submit != null && end.ts >= t.submit) row.elapsed.push(end.ts-t.submit);
    }
    return true;
  }

  for (const meta of Transcript.list(root).sort((a,b) => String(a.started || "").localeCompare(String(b.started || "")))) {
    if (handleFilter && String(meta.handle || "").replace(/^@/, "") !== handleFilter) continue;
    if (meta.private && !includePrivate) { coverage.privateSkipped++; continue; }
    coverage.sessionsScanned++;
    if (threadName) {
      const data = statSync(join(root,meta.session_id,"events.jsonl"),{throwIfNoEntry:false});
      if (!data || data.mtimeMs < since) continue;
    }
    thread = threadName ? {...bucket(), name:threadName(meta.session_id), tools:0} : null;
    const turns = [], latestById = new Map();
    let t, engine = engines.has(meta.engine) ? meta.engine : "other", submit, seen = false, launch = {};
    for (const e of Transcript.read(meta.session_id, root)) {
      if (e.ts >= until) continue;
      if (t && e.kind !== "turn" && e.kind !== "user" && e.ts < until) t.lastAt = e.ts;
      if (e.kind === "engine" && engines.has(e.engine)) {
        engine = e.engine;
        if (e.status === "closed") submit = null;
        else launch = {};
      }
      else if (e.kind === "user" && !e.steered) submit = e.ts;
      else if (e.kind === "turn" && e.status === "started") {
        t = blankTurn(e,engine,submit); submit = null;
        t.launch = launch;
        turns.push(t); latestById.set(t.id,t);
      } else if (t && e.kind === "turn" && (!e.id || e.id === t.id)) {
        t.end = e; t = null;
      } else if (e.kind === "response_receipt" && usageKey(e)) {
        // Codex can send its final reading after turn/completed.
        const target = latestById.get(e.turnId);
        target?.responses.set(usageKey(e),e);
      } else if (t && e.turnId === t.id && e.kind === "tool_receipt" && e.toolId) t.details.set(e.toolId,e);
      else if (t && (e.kind === "tool_call" || e.kind === "tool_result") && typeof e.id === "string") {
        const pair = t.calls.get(e.id) || {};
        if (e.kind === "tool_call") pair.start ??= e;
        else pair.end = e;
        t.calls.set(e.id,pair);
      }
    }
    normalizeClaudeHistory(turns, watermarks);
    for (const turn of turns) seen = finish(turn) || seen;
    if (seen) {
      coverage.sessionsWithTurns++;
      if (thread) threads.push(thread);
    }
  }
  for (const row of [all,...Object.values(byEngine),...Object.values(byVersion),...threads]) {
    row.submitToFinish = summarizeTimes(row.elapsed); delete row.elapsed;
  }
  for (const row of Object.values(byMix)) { row.duration = summarizeTimes(row.elapsed); delete row.elapsed; }
  for (const row of Object.values(byTool)) {
    row.duration = summarizeTimes(row.durations); delete row.durations;
  }
  return { schema:1, coverage, ...(threadName && {threads:threads.sort((a,b)=>b.lastAt-a.lastAt).slice(0,100)}), totals:all, byEngine, byVersion, byTool:Object.values(byTool).sort((a,b)=>b.calls-a.calls),
    leadingCommands:shellHints, responseToolMix:byMix };
}

// A scheduled collection has a finite, explicit observation window and requires
// readable local storage. A missing mount must not replace a successful report.
export function weekSnapshot(until = Date.now(), root = defaultRoot(), {threadName, handleFilter} = {}) {
  accessSync(root, constants.R_OK | constants.X_OK);
  const since = until - 7 * 86400000;
  return { ...aggregate({root, since, until, threadName, handleFilter}), window: {
    from: new Date(since).toISOString(), until: new Date(until).toISOString(),
  }};
}

function display(report) {
  const {coverage:c,totals:t} = report;
  const ms = n => n === null ? "—" : (n/1000).toFixed(2)+"s";
  const parts = [["input","fresh"],["cacheRead","cached"],["cacheWrite","written"],["output","out"],["reasoningTokens","reasoning within output"],["lastInput","last measured input"]]
    .filter(([key]) => numeric(t[key])).map(([key,label]) => t[key].toLocaleString("en-US")+" "+label);
  return [
    `${c.sessionsWithTurns} local sessions with ${t.turns} turns · ${t.completed} completed · ${t.failed} failed · ${t.interrupted} interrupted · ${t.open} without a finish`,
    `${t.tokens.toLocaleString("en-US")} observed tokens (${t.turnsWithTokens}/${t.turns} turns) · ${t.turnsWithUSD ? "$" + t.reportedUSD.toFixed(6) + " reported" : "price unknown"} (${t.turnsWithUSD}/${t.turns} turns)`,
    ...(parts.length ? [parts.join(" · ")] : []),
    ...(c.remainderTokens ? [c.remainderTokens.toLocaleString("en-US")+" tokens outside streamed responses (included)"] : []),
    ...(c.unpricedResumes ? [c.unpricedResumes+" resumed turns without a reliable price"] : []),
    ...(c.claudeTurnsAdjusted || c.claudeTurnsUnpriced ? [`Older Claude estimates · ${c.claudeTurnsAdjusted} reconstructed · ${c.claudeTurnsUnpriced} without a reliable baseline`] : []),
    `Submit to finish p50 ${ms(t.submitToFinish.p50Ms)} · p95 ${ms(t.submitToFinish.p95Ms)} · ${t.submitToFinish.samples} paired turns`,
    `${c.detailedToolCalls} detailed tool calls · ${c.legacyToolCalls} calls without detailed receipts · ${c.privateSkipped} private sessions skipped`, "",
    "Tool (origin)               Calls   p50      p95      Fail/known  Repeat/known  Result bytes",
    ...report.byTool.map(r=>`${(r.tool+" ("+r.origin+")").padEnd(28)}${String(r.calls).padEnd(8)}${ms(r.duration.p50Ms).padEnd(9)}${ms(r.duration.p95Ms).padEnd(9)}${(r.knownOutcomes ? r.failed+"/"+r.knownOutcomes : "—").padEnd(12)}${(r.repeatSamples ? r.repeats+"/"+r.repeatSamples : "—").padEnd(14)}${r.byteSamples ? r.bytes.toLocaleString("en-US") : "—"}`),
    "", "Leading command hints: "+Object.entries(report.leadingCommands).sort((a,b)=>b[1]-a[1]).slice(0,12).map(([name,n])=>name+" "+n).join(", "),
  ].join("\n");
}
function main() {
  try {
    const {values} = parseArgs({options:{snapshot:{type:"boolean"},enable:{type:"boolean"},disable:{type:"boolean"},json:{type:"boolean"},days:{type:"string"},until:{type:"string"},engine:{type:"string"},version:{type:"string"},"include-private":{type:"boolean"}}});
    if (values.snapshot) {
      if (Object.keys(values).length !== 1) throw Error("Use --snapshot on its own.");
      console.log(JSON.stringify(weekSnapshot()));
      return;
    }
    if (values.enable || values.disable) {
      if (Object.keys(values).length !== 1) throw Error("Use --enable or --disable on its own.");
      const dir = configDir(), flag = join(dir,"tool-metrics.enabled");
      if (values.enable) {
        mkdirSync(dir,{recursive:true,mode:0o700});
        writeFileSync(flag,"",{mode:0o600});
      } else rmSync(flag,{force:true});
      console.log("Detailed local metrics " + (values.enable ? "enabled" : "disabled") + " for new or reified non-private TUI sessions.");
      return;
    }
    const days = values.days === undefined ? Infinity : Number(values.days);
    if (!(days > 0)) throw Error("--days must be positive");
    const until = values.until === undefined ? Date.now()+1 : Date.parse(values.until);
    if (!Number.isFinite(until)) throw Error("--until requires an ISO date or timestamp");
    if (values.engine && !engines.has(values.engine)) throw Error("Unknown --engine");
    const report = aggregate({since:until-days*86400000,until,engineFilter:values.engine,versionFilter:values.version,includePrivate:values["include-private"]});
    console.log(values.json ? JSON.stringify(report,null,2) : display(report));
  } catch (error) { console.error(error.message); process.exitCode=1; }
}

if (process.argv[1] === fileURLToPath(import.meta.url)) main();
