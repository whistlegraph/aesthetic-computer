// The hosted dash accepts only the measurements it displays. Shell fragments,
// prompts, paths, tool results and raw session identifiers have no representation here.
const toolNames = new Set([
  "bash","search","lookup_file","read_file","write_file","edit_file","aesel_settings",
  "ac_api","ac_frame","ac_preview","ac_outline","ac_symbol","ac_references","ac_source","ac_surface","read_tool_result","edit_piece",
  "write_piece","read_piece","artifact_create","other","shell","MCP tool","file change",
  "Read","Grep","Glob","Edit","Write","Bash","apply_patch","exec_command","unclassified tool",
]);
const origins = new Set(["aesel","packed","host","extension","unresolved","unknown"]);
const commands = new Set("rg grep sed cat head tail ls find fd git jq node npm pnpm bun python python3 swift ffmpeg make ac".split(" "));
const version = /^(?:unknown|\d{1,4}\.\d{1,4}\.\d{1,4}(?:-(?:alpha|beta|rc)[.-]?\d{0,4})?)$/;
function number(n) {
  if (!Number.isFinite(n) || n < 0 || n > Number.MAX_SAFE_INTEGER) throw Error("Invalid measurement");
  return n;
}
function fields(obj, keys) {
  return Object.fromEntries(keys.split(" ").map(k => [k,number(obj[k])]));
}
function times(t) {
  return {samples:number(t.samples),p50Ms:t.p50Ms === null ? null : number(t.p50Ms),
    p95Ms:t.p95Ms === null ? null : number(t.p95Ms)};
}
function bucket(t) {
  return {...fields(t,"turns completed tokens turnsWithTokens turnsWithUSD reportedUSD"),submitToFinish:times(t.submitToFinish)};
}
export function dashboardReport(input, now = Date.now()) {
  const from = Date.parse(input?.window?.from), until = Date.parse(input?.window?.until);
  if (input?.schema !== 1 || until-from !== 7*86400000 || until > now+300000 ||
      !Array.isArray(input.byTool) || input.byTool.length > 256) throw Error("Invalid weekly snapshot");
  const byTool = input.byTool.map(r => {
    if (!toolNames.has(r.tool) || !origins.has(r.origin)) throw Error("Unknown tool category");
    return {tool:r.tool,origin:r.origin,duration:times(r.duration),
      ...fields(r,"calls knownOutcomes failed repeats repeatSamples byteSamples bytes")};
  });
  const byVersion = Object.entries(input.byVersion).filter(([v]) => version.test(v));
  if (byVersion.length > 128) throw Error("Too many versions");
  let threads;
  if (input.threads !== undefined) {
    if (!Array.isArray(input.threads) || input.threads.length > 100) throw Error("Invalid thread list");
    threads = input.threads.map(t => {
      if (typeof t.name !== "string" || !/^(?:[bdfgklmnprstvz][aeiou]){1,3}[bdfgklmnprstvz]?$/.test(t.name) ||
          t.name.length < 3 || t.name.length > 6 ||
          !["open","completed","failed","interrupted"].includes(t.status)) throw Error("Invalid thread");
      return {name:t.name,status:t.status,...fields(t,"turns tools tokens turnsWithTokens reportedUSD turnsWithUSD lastAt")};
    });
  }
  return {schema:1,...(threads && {threads}),window:{from:new Date(from).toISOString(),until:new Date(until).toISOString()},
    coverage:fields(input.coverage,"sessionsWithTurns turnsWithPartialUSD detailedToolCalls legacyToolCalls privateSkipped"),
    totals:bucket(input.totals),byTool,byVersion:Object.fromEntries(byVersion.map(([v,t]) => [v,bucket(t)])),
    leadingCommands:Object.fromEntries(Object.entries(input.leadingCommands)
      .filter(([name]) => commands.has(name)).map(([name,n]) => [name,number(n)]))};
}
